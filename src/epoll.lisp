(in-package :web-skeleton)

;;; ===========================================================================
;;; Linux epoll FFI bindings (via sb-alien)
;;;
;;; Wraps the three epoll syscalls, fcntl for O_NONBLOCK, and raw
;;; read/write for non-blocking I/O.  Everything here is a thin shim
;;; over the kernel interface — no policy, no buffering.
;;; ===========================================================================

;;; ---------------------------------------------------------------------------
;;; Constants (from <sys/epoll.h>, <fcntl.h>, <errno.h>)
;;; ---------------------------------------------------------------------------

;;; epoll_ctl operations
(defconstant +epoll-ctl-add+ 1)
(defconstant +epoll-ctl-del+ 2)
(defconstant +epoll-ctl-mod+ 3)

;;; epoll event flags
(defconstant +epollin+  #x001)    ; fd is readable
(defconstant +epollout+ #x004)    ; fd is writable
(defconstant +epollerr+ #x008)    ; error condition
(defconstant +epollhup+ #x010)    ; hang up
(defconstant +epollet+  (ash 1 31))  ; edge-triggered

;;; struct epoll_event layout
;;;
;;; Linux UAPI declares struct epoll_event with __attribute__((packed))
;;; on x86_64 only (see include/uapi/linux/eventpoll.h). Every other
;;; arch follows natural alignment, so the u64 data union forces 4
;;; bytes of padding after the u32 events field:
;;;
;;;   x86_64:   events@0 (4) + data@4 (8)                = 12 bytes
;;;   arm64:    events@0 (4) + pad@4 (4) + data@8 (8)    = 16 bytes
;;;
;;; Hardcoding 12 everywhere would silently break the framework on
;;; aarch64: epoll_wait would overflow the caller-supplied buffer
;;; (heap corruption) and the per-event field offsets would be
;;; off-by-(4*index) (garbage fd reads). Fail loudly at load time on
;;; any target we haven't verified instead of assuming a layout.
(defconstant +epoll-event-size+
  #+x86-64 12
  #+arm64  16
  #-(or x86-64 arm64)
  (error "epoll struct layout not verified for this SBCL target. ~
          Patch src/epoll.lisp after consulting include/uapi/linux/eventpoll.h."))

(defconstant +epoll-event-data-offset+
  #+x86-64 4
  #+arm64  8
  #-(or x86-64 arm64)
  (error "epoll struct layout not verified for this SBCL target."))

;;; fcntl commands and flags
(defconstant +f-getfl+ 3)
(defconstant +f-setfl+ 4)
(defconstant +o-nonblock+ #o4000)  ; 2048 decimal

;;; errno values we care about
(defconstant +eagain+      11)
(defconstant +ewouldblock+ 11)    ; same as EAGAIN on Linux
(defconstant +eintr+        4)
(defconstant +efault+      14)    ; an address the call cannot write or read
(defconstant +einprogress+ 115)   ; non-blocking connect in progress

;;; ---------------------------------------------------------------------------
;;; errno access
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-routine ("__errno_location" errno-location)
    (sb-alien:* sb-alien:int))

(defun errno-name (errno)
  "Return a human-readable name for common errno values, or nil.

   Linux's numbering, which x86-64 and arm64 share (asm-generic/errno.h),
   the two architectures this file's structure layouts are checked for.
   The set is the errnos this server's own calls can raise: the socket,
   epoll and pipe calls, accept, and an outbound connect."
  (case errno
    (1   "EPERM")
    (2   "ENOENT")
    (4   "EINTR")
    (9   "EBADF")
    (11  "EAGAIN")
    (12  "ENOMEM")
    (13  "EACCES")
    (14  "EFAULT")
    (17  "EEXIST")
    (22  "EINVAL")
    ;; asm-generic/errno-base.h: ENFILE is 23 ("file table overflow",
    ;; system-wide) and EMFILE is 24 ("too many open files", per-process).
    ;; Easy to transpose, and the two have different remedies: EMFILE says
    ;; raise this process's RLIMIT_NOFILE, ENFILE says the host is out of
    ;; file handles entirely. An operator reading "ENFILE (24)" out of an
    ;; accept loop reaches for fs.file-max when the ulimit is what ran out.
    (23  "ENFILE")
    (24  "EMFILE")
    (28  "ENOSPC")
    (32  "EPIPE")
    (98  "EADDRINUSE")
    (99  "EADDRNOTAVAIL")
    (101 "ENETUNREACH")
    (103 "ECONNABORTED")
    (104 "ECONNRESET")
    (105 "ENOBUFS")
    (107 "ENOTCONN")
    (110 "ETIMEDOUT")
    (111 "ECONNREFUSED")
    (113 "EHOSTUNREACH")
    (115 "EINPROGRESS")
    (t   nil)))

(defun errno-string (errno)
  "Format errno as 'NAME (N)' or just 'errno N' if unnamed."
  (let ((name (errno-name errno)))
    (if name
        (format nil "~a (~d)" name errno)
        (format nil "errno ~d" errno))))

(defun get-errno ()
  "Return the current errno value."
  (sb-alien:deref (errno-location)))

;;; ---------------------------------------------------------------------------
;;; Lisp vectors the kernel writes
;;;
;;; An SBCL without soft card marks (ARM64's before 2.3.11) finds out what
;;; was written since a collection by write-protecting pages of the heap. A
;;; store from Lisp or from a C library faults, and SBCL's handler lifts the
;;; protection and lets the store go on. The kernel, writing there for a
;;; system call, does not fault that way: the call fails with EFAULT. So
;;; every call that has the kernel write into a Lisp vector is made through
;;; RETRYING-EFAULT.
;;; ---------------------------------------------------------------------------

(defconstant +efault-tries+ 10
  "How many times RETRYING-EFAULT makes a call. A retry meets a protected
   page again only if a collection ran since the protection was lifted.")

(defun lift-write-protection (sap nbytes)
  "Store a byte back where it is on each page of the NBYTES at SAP, the
   memory of a pinned Lisp vector, so that SBCL makes each one writable.
   Steps by 4096, the smallest page there is."
  (flet ((store-back (i)
           (setf (sb-sys:sap-ref-8 sap i) (sb-sys:sap-ref-8 sap i))))
    (when (plusp nbytes)
      (loop for i from 0 below nbytes by 4096 do (store-back i))
      (store-back (1- nbytes)))))

(defmacro retrying-efault (regions call)
  "The result of CALL, a system call that writes into REGIONS, each a
   (SAP NBYTES) in a Lisp vector the caller has pinned. When it fails with
   EFAULT the regions are made writable and it is made again, up to
   +EFAULT-TRIES+ times in all. Any other failure is returned as it came,
   errno with it.

   Nothing is lost to the failed call: epoll_wait keeps an event it could
   not deliver, edge-triggered or not, and read(2) leaves what it could not
   copy to be read again."
  (let ((n (gensym "N"))
        (try (gensym "TRY"))
        (saps (loop for nil in regions collect (gensym "SAP")))
        (sizes (loop for nil in regions collect (gensym "NBYTES"))))
    `(let (,@(mapcar (lambda (var region) (list var (first region)))
                     saps regions)
           ,@(mapcar (lambda (var region) (list var (second region)))
                     sizes regions))
       (loop for ,try of-type fixnum from 1
             for ,n = ,call
             while (and (minusp ,n)
                        (< ,try +efault-tries+)
                        (= (get-errno) +efault+))
             do (progn
                  ,@(mapcar (lambda (sap size)
                              `(lift-write-protection ,sap ,size))
                            saps sizes))
             finally (return ,n)))))

;;; ---------------------------------------------------------------------------
;;; epoll syscalls
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-routine ("epoll_create1" %epoll-create1) sb-alien:int
  (flags sb-alien:int))

(sb-alien:define-alien-routine ("epoll_ctl" %epoll-ctl) sb-alien:int
  (epfd sb-alien:int)
  (op sb-alien:int)
  (fd sb-alien:int)
  (event (sb-alien:* t)))

(sb-alien:define-alien-routine ("epoll_wait" %epoll-wait) sb-alien:int
  (epfd sb-alien:int)
  (events (sb-alien:* t))
  (maxevents sb-alien:int)
  (timeout sb-alien:int))

;;; ---------------------------------------------------------------------------
;;; fcntl
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-routine ("fcntl" %fcntl) sb-alien:int
  (fd sb-alien:int)
  (cmd sb-alien:int)
  (arg sb-alien:int))

;;; ---------------------------------------------------------------------------
;;; Raw read/write
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-routine ("read" %read) sb-alien:long
  (fd sb-alien:int)
  (buf (sb-alien:* t))
  (nbytes sb-alien:unsigned-long))

(sb-alien:define-alien-routine ("write" %write) sb-alien:long
  (fd sb-alien:int)
  (buf (sb-alien:* t))
  (nbytes sb-alien:unsigned-long))

(sb-alien:define-alien-routine ("close" %close) sb-alien:int
  (fd sb-alien:int))

(sb-alien:define-alien-routine ("shutdown" %shutdown) sb-alien:int
  (fd sb-alien:int)
  (how sb-alien:int))

(defconstant +shut-wr+ 1
  "shutdown(2)'s HOW for the write side alone: the peer reads a FIN after
   whatever was already written, and the read side stays open.")

(sb-alien:define-alien-routine ("eventfd" %eventfd) sb-alien:int
  (initval sb-alien:unsigned-int)
  (flags sb-alien:int))

(defconstant +efd-cloexec+ #x80000
  "eventfd(2)'s EFD_CLOEXEC, which has O_CLOEXEC's value.")

(defconstant +efd-nonblock+ #o4000
  "eventfd(2)'s EFD_NONBLOCK, which has O_NONBLOCK's value.")

(sb-alien:define-alien-routine ("poll" %poll) sb-alien:int
  (fds (sb-alien:* t))
  (nfds sb-alien:unsigned-long)
  (timeout sb-alien:int))

(sb-alien:define-alien-routine ("setsockopt" %setsockopt) sb-alien:int
  (sockfd sb-alien:int)
  (level sb-alien:int)
  (optname sb-alien:int)
  (optval (sb-alien:* t))
  (optlen sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("getsockopt" %getsockopt) sb-alien:int
  (sockfd sb-alien:int)
  (level sb-alien:int)
  (optname sb-alien:int)
  (optval (sb-alien:* t))
  (optlen (sb-alien:* sb-alien:unsigned-int)))

(sb-alien:define-alien-routine ("getrlimit" %getrlimit) sb-alien:int
  (resource sb-alien:int)
  (rlim (sb-alien:* t)))

(sb-alien:define-alien-routine ("setrlimit" %setrlimit) sb-alien:int
  (resource sb-alien:int)
  (rlim (sb-alien:* t)))

(defconstant +rlimit-nofile+ 7
  "getrlimit(2)'s RESOURCE for the number of open descriptors, 7 on
   x86-64 and arm64 alike. Its struct rlimit is two 64-bit counts, the
   soft limit and then the hard one.")

;;; ===========================================================================
;;; Lisp wrappers — these are the public interface
;;; ===========================================================================

;;; ---------------------------------------------------------------------------
;;; Byte packing (little-endian, for struct fields)
;;; ---------------------------------------------------------------------------

(declaim (inline pack-le-u32 unpack-le-u32))

(defun pack-le-u32 (buf offset value)
  "Write a 32-bit VALUE into BUF at OFFSET as little-endian."
  (setf (aref buf offset)       (logand value #xFF)
        (aref buf (+ offset 1)) (logand (ash value -8) #xFF)
        (aref buf (+ offset 2)) (logand (ash value -16) #xFF)
        (aref buf (+ offset 3)) (logand (ash value -24) #xFF)))

(defun unpack-le-u32 (buf offset)
  "Read a 32-bit little-endian value from BUF at OFFSET."
  (logior (aref buf offset)
          (ash (aref buf (+ offset 1)) 8)
          (ash (aref buf (+ offset 2)) 16)
          (ash (aref buf (+ offset 3)) 24)))

;;; ---------------------------------------------------------------------------
;;; epoll
;;; ---------------------------------------------------------------------------

(defconstant +epoll-cloexec+ #x80000)

(defun epoll-create ()
  "Create a new epoll instance. Returns the epoll file descriptor.
   Sets CLOEXEC to prevent fd leak on fork+exec."
  (let ((fd (%epoll-create1 +epoll-cloexec+)))
    (when (< fd 0)
      (error "epoll_create1 failed: ~a" (errno-string (get-errno))))
    fd))

(defvar *epoll-ctl-buf* nil
  "Pre-allocated struct epoll_event buffer for epoll_ctl calls.
   Bound per-worker. Length is +EPOLL-EVENT-SIZE+ bytes — the
   packed x86_64 layout is 12, arm64's naturally aligned layout
   is 16.")

(defun %epoll-ctl-call (epoll-fd op fd events)
  "Internal: populate the ctl buffer and call epoll_ctl."
  (let ((event (or *epoll-ctl-buf*
                   (make-array +epoll-event-size+
                               :element-type '(unsigned-byte 8)))))
    ;; struct epoll_event: u32 events + epoll_data_t data.
    ;; Stash the fd in the low 32 bits of the data u64.
    (pack-le-u32 event 0 events)
    ;; Zero the 4 bytes of alignment padding between events and data
    ;; on naturally aligned arches. x86_64 packs the struct, so this
    ;; line is elided by the reader and there is nothing to zero.
    #+arm64 (pack-le-u32 event 4 0)
    (pack-le-u32 event +epoll-event-data-offset+       fd)
    (pack-le-u32 event (+ +epoll-event-data-offset+ 4) 0)
    (sb-sys:with-pinned-objects (event)
      (let ((result (%epoll-ctl epoll-fd op fd
                                (sb-sys:vector-sap event))))
        (when (< result 0)
          (error "epoll_ctl failed: ~a" (errno-string (get-errno))))))))

(defun epoll-add (epoll-fd fd events)
  "Register FD with EPOLL-FD, watching for EVENTS (bitmask)."
  (%epoll-ctl-call epoll-fd +epoll-ctl-add+ fd events))

(defun epoll-modify (epoll-fd fd events)
  "Modify the events watched for FD on EPOLL-FD."
  (%epoll-ctl-call epoll-fd +epoll-ctl-mod+ fd events))

(defun epoll-remove (epoll-fd fd)
  "Remove FD from EPOLL-FD."
  (let ((result (%epoll-ctl epoll-fd +epoll-ctl-del+ fd
                            (sb-sys:int-sap 0))))
    (when (< result 0)
      (error "epoll_ctl DEL failed: ~a" (errno-string (get-errno))))))

(define-condition epoll-wait-error (error)
  ((fd    :initarg :fd    :reader epoll-wait-error-fd)
   (errno :initarg :errno :reader epoll-wait-error-errno))
  ;; Named, because EBADF is a claim about this descriptor and nothing
  ;; else, and the bare message cannot distinguish a closed descriptor from
  ;; a wrong one arriving.
  (:report (lambda (c stream)
             (format stream "epoll_wait failed on epoll fd ~d: ~a"
                     (epoll-wait-error-fd c)
                     (errno-string (epoll-wait-error-errno c)))))
  (:documentation
   "An epoll_wait(2) on FD failed, with any errno but EINTR. A type of its
   own so that AWAIT-STOP can tell it from a condition another thread or a
   timer raised while the wait was on."))

(defun epoll-wait (epoll-fd event-buf max-events timeout-ms)
  "Wait for events on EPOLL-FD into pre-allocated EVENT-BUF.
   EVENT-BUF must be at least (* MAX-EVENTS +EPOLL-EVENT-SIZE+) bytes.
   Returns the number of events ready (0 on timeout or interrupt).
   Caller reads events via EPOLL-EVENT-FD and EPOLL-EVENT-FLAGS."
  (sb-sys:with-pinned-objects (event-buf)
    (let ((n (retrying-efault (((sb-sys:vector-sap event-buf)
                                (* max-events +epoll-event-size+)))
               (%epoll-wait epoll-fd (sb-sys:vector-sap event-buf)
                            max-events timeout-ms))))
      (cond
        ((> n 0) n)
        ((zerop n) 0)
        (t
         (let ((err (get-errno)))
           (if (= err +eintr+)
               0
               (error 'epoll-wait-error :fd epoll-fd :errno err))))))))

(declaim (inline epoll-event-fd epoll-event-flags))

(defun epoll-event-fd (event-buf index)
  "Read the fd from event at INDEX in EVENT-BUF. The fd lives in the
   low 32 bits of the epoll_data_t union, which sits at
   +EPOLL-EVENT-DATA-OFFSET+ within each struct epoll_event."
  (unpack-le-u32 event-buf
                 (+ (* index +epoll-event-size+)
                    +epoll-event-data-offset+)))

(defun epoll-event-flags (event-buf index)
  "Read the event flags from event at INDEX in EVENT-BUF."
  (unpack-le-u32 event-buf (* index +epoll-event-size+)))

(defun make-epoll-event-buf (max-events)
  "Allocate a reusable event buffer for MAX-EVENTS.
   Sized at MAX-EVENTS * sizeof(struct epoll_event) for the running
   arch (12 bytes per event on x86_64, 16 on arm64)."
  (make-array (* max-events +epoll-event-size+)
              :element-type '(unsigned-byte 8)))

;;; ---------------------------------------------------------------------------
;;; Socket options
;;; ---------------------------------------------------------------------------

;;; socket option constants
(defconstant +sol-socket+    1)
(defconstant +so-reuseport+ 15)
(defconstant +so-error+      4)
(defconstant +so-rcvtimeo+  20)
(defconstant +so-sndtimeo+  21)

(defun set-socket-option-int (fd level optname value)
  "Set an integer-valued socket option."
  (let ((buf (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
    (pack-le-u32 buf 0 value)
    (sb-sys:with-pinned-objects (buf)
      (let ((result (%setsockopt fd level optname (sb-sys:vector-sap buf) 4)))
        (when (< result 0)
          (error "setsockopt failed: ~a" (errno-string (get-errno))))))))

(defun set-socket-timeout (fd seconds)
  "Set SO_RCVTIMEO and SO_SNDTIMEO on FD.
   SECONDS is a positive real (floats are ceiling'd to the next
   whole second, clamped to a minimum of 1). struct timeval on 64-bit Linux is 16
   bytes: tv_sec (8) + tv_usec (8), both little-endian. We write
   only the low 32 bits of tv_sec via PACK-LE-U32; the upper 32
   bits and tv_usec stay zero from :INITIAL-ELEMENT 0, which is
   correct for every SECONDS under 2^32 (≈136 years)."
  (let ((buf (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
    (pack-le-u32 buf 0 (max 1 (ceiling seconds)))
    (sb-sys:with-pinned-objects (buf)
      (let ((result (%setsockopt fd +sol-socket+ +so-rcvtimeo+
                                 (sb-sys:vector-sap buf) 16)))
        (when (< result 0)
          (error "setsockopt SO_RCVTIMEO failed: ~a" (errno-string (get-errno)))))
      (let ((result (%setsockopt fd +sol-socket+ +so-sndtimeo+
                                 (sb-sys:vector-sap buf) 16)))
        (when (< result 0)
          (error "setsockopt SO_SNDTIMEO failed: ~a" (errno-string (get-errno))))))))

;;; ---------------------------------------------------------------------------
;;; Descriptor limit
;;; ---------------------------------------------------------------------------

(defun descriptor-limits ()
  "The process's RLIMIT_NOFILE, as (values SOFT HARD)."
  (let ((buf (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)))
    (sb-sys:with-pinned-objects (buf)
      (when (< (retrying-efault (((sb-sys:vector-sap buf) 16))
                 (%getrlimit +rlimit-nofile+ (sb-sys:vector-sap buf)))
               0)
        (error "getrlimit failed: ~a" (errno-string (get-errno)))))
    (values (aref buf 0) (aref buf 1))))

(defun raise-descriptor-limit (&optional wanted)
  "Raise the soft descriptor limit to WANTED, or as near as the hard limit
   allows, and to the hard limit itself when WANTED is NIL. Never lowers
   it. Returns the soft limit in force afterwards, and the one before it
   as a second value.

   The soft limit is commonly 1024, systemd's default for a service and
   many a container's, while the hard limit is far higher. Left at 1024,
   a server runs out of descriptors long before *MAX-CONNECTIONS*. The
   soft limit is kept low for two kinds of program, and the cost of each
   is why this raises to what is wanted rather than to the hard limit:
   - one that waits with select(2), which cannot take a descriptor past
     1024. Nothing here does: the event loop waits with epoll, and SBCL's
     own waits use poll(2).
   - one that closes every descriptor up to the limit before it execs a
     child. SBCL's RUN-PROGRAM does, where the kernel lacks close_range(2),
     and the worker that starts getent waits while it does: about 130 ms
     a child at a limit of 524288. See CLOSE-RANGE-AVAILABLE-P.
   A process may raise its soft limit as far as the hard one without
   privilege, and one the kernel refuses to raise is left as it was."
  (multiple-value-bind (soft hard) (descriptor-limits)
    (let ((target (max soft (if wanted (min wanted hard) hard))))
      (if (= target soft)
          (values soft soft)
          (let ((buf (make-array 2 :element-type '(unsigned-byte 64)
                                   :initial-contents (list target hard))))
            (sb-sys:with-pinned-objects (buf)
              (if (< (%setrlimit +rlimit-nofile+ (sb-sys:vector-sap buf)) 0)
                  (values soft soft)
                  (values target soft))))))))

(sb-alien:define-alien-routine ("syscall" %syscall-3) sb-alien:long
  (number sb-alien:long)
  (a sb-alien:unsigned-long)
  (b sb-alien:unsigned-long)
  (c sb-alien:unsigned-long))

(defconstant +sys-close-range+ 436
  "close_range(2)'s syscall number, 436 on x86-64 and arm64 alike.")

(defun close-range-available-p ()
  "Whether the kernel has close_range(2), and a seccomp profile lets it
   through. Asked with an empty range, from the largest descriptor number
   to itself, which closes nothing. Linux has it from 5.9. Without it,
   SBCL's RUN-PROGRAM closes descriptors one at a time up to the soft limit
   in each child before it execs."
  (zerop (%syscall-3 +sys-close-range+ #xFFFFFFFF #xFFFFFFFF 0)))

(defun get-socket-option-int (fd level optname)
  "Get an integer-valued socket option."
  (let ((val-buf (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
        (len-buf (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
    (pack-le-u32 len-buf 0 4)
    (sb-sys:with-pinned-objects (val-buf len-buf)
      (let ((result (retrying-efault (((sb-sys:vector-sap val-buf) 4)
                                      ((sb-sys:vector-sap len-buf) 4))
                      (%getsockopt fd level optname
                                   (sb-sys:vector-sap val-buf)
                                   (sb-sys:vector-sap len-buf)))))
        (when (< result 0)
          (error "getsockopt failed: ~a" (errno-string (get-errno))))))
    (unpack-le-u32 val-buf 0)))

;;; ---------------------------------------------------------------------------
;;; Non-blocking socket setup
;;; ---------------------------------------------------------------------------

(defun set-nonblocking (fd)
  "Set the O_NONBLOCK flag on FD."
  (let ((flags (%fcntl fd +f-getfl+ 0)))
    (when (< flags 0)
      (error "fcntl F_GETFL failed: ~a" (errno-string (get-errno))))
    (let ((result (%fcntl fd +f-setfl+ (logior flags +o-nonblock+))))
      (when (< result 0)
        (error "fcntl F_SETFL failed: ~a" (errno-string (get-errno)))))))

(defun set-blocking (fd)
  "Clear the O_NONBLOCK flag on FD."
  (let ((flags (%fcntl fd +f-getfl+ 0)))
    (when (< flags 0)
      (error "fcntl F_GETFL failed: ~a" (errno-string (get-errno))))
    (let ((result (%fcntl fd +f-setfl+ (logand flags (lognot +o-nonblock+)))))
      (when (< result 0)
        (error "fcntl F_SETFL failed: ~a" (errno-string (get-errno)))))))

(defun socket-fd (socket)
  "Extract the raw file descriptor from an sb-bsd-sockets socket."
  (sb-bsd-sockets:socket-file-descriptor socket))

;;; ---------------------------------------------------------------------------
;;; poll(2) — block until an fd is ready
;;; ---------------------------------------------------------------------------

(defconstant +pollin+  #x001)
(defconstant +pollout+ #x004)

(defvar *poll-buf* nil
  "Pre-allocated 8-byte buffer for poll calls. Bound per-worker.")

(defun poll-one (fd events timeout-ms)
  "Block until FD reports one of EVENTS or TIMEOUT-MS elapses.
   Returns T if it did, NIL on timeout or EINTR. Other poll(2)
   errors (EBADF/EINVAL/EFAULT/ENOMEM) raise — silently masking them
   as timeouts would turn programming mistakes into mysterious hangs.

   The kernel reports an error or a hang-up on FD whatever EVENTS asks
   for, and that answers T as well: the read or write the caller makes
   next is what says which it was."
  ;; struct pollfd: int fd (4) + short events (2) + short revents (2) = 8 bytes
  (let ((buf (or *poll-buf*
                 (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))))
    (pack-le-u32 buf 0 fd)
    (setf (aref buf 4) (logand events #xFF)
          (aref buf 5) (logand (ash events -8) #xFF))
    (sb-sys:with-pinned-objects (buf)
      (let ((n (retrying-efault (((sb-sys:vector-sap buf) 8))
                 (%poll (sb-sys:vector-sap buf) 1 timeout-ms))))
        (cond
          ((> n 0) t)
          ((zerop n) nil)                         ; timeout
          (t (let ((err (get-errno)))
               (if (= err +eintr+)
                   nil                            ; spurious wake-up
                   (error "poll failed: ~a" (errno-string err))))))))))

(defun poll-writable (fd timeout-ms)
  "Block until FD is writable or TIMEOUT-MS elapses. Returns T if
   writable, NIL on timeout or EINTR, and raises as POLL-ONE does."
  (poll-one fd +pollout+ timeout-ms))

(defun poll-readable (fd timeout-ms)
  "Block until FD has something to read, the end of its stream included,
   or TIMEOUT-MS elapses. Returns T if it has, NIL on timeout or EINTR,
   and raises as POLL-ONE does."
  (poll-one fd +pollin+ timeout-ms))

;;; ---------------------------------------------------------------------------
;;; Bounded blocking connect
;;;
;;; SO_RCVTIMEO and SO_SNDTIMEO do not apply to connect(2) — Linux
;;; falls back to tcp_syn_retries (~120s) on a black-holed peer. To
;;; bound a blocking fetch setup under *FETCH-TIMEOUT*, we switch the
;;; socket to non-blocking, let connect(2) return immediately with
;;; EINPROGRESS, poll-wait up to the timeout, check SO_ERROR, then
;;; put the socket back in blocking mode so subsequent read/write use
;;; the familiar blocking semantics (still bounded by SO_RCVTIMEO /
;;; SO_SNDTIMEO which the caller sets beforehand).
;;; ---------------------------------------------------------------------------

(defun blocking-connect (socket ip port timeout-seconds)
  "Connect SOCKET to IP:PORT bounded by TIMEOUT-SECONDS. Uses a
   non-blocking connect + poll(2) because connect(2) itself is not
   bounded by SO_RCVTIMEO/SO_SNDTIMEO. Leaves SOCKET in blocking mode
   on success so subsequent read/write block normally. Raises on
   timeout or any connect failure. Returns SOCKET."
  (let ((fd (socket-fd socket)))
    (set-nonblocking fd)
    ;; Non-blocking connect either succeeds immediately (localhost),
    ;; raises with EINPROGRESS (expected — POLL-WRITABLE will unblock
    ;; on completion), or raises with an immediate failure (EACCES,
    ;; EADDRNOTAVAIL, EHOSTUNREACH cached). Swallowing immediate
    ;; failures would mask the real errno behind a generic 'timed out'
    ;; after the full TIMEOUT-SECONDS — operators diagnosing a config
    ;; error (privileged port, bad local address) would chase the
    ;; wrong thread. Distinguish and re-raise non-EINPROGRESS cleanly.
    (handler-case
        (sb-bsd-sockets:socket-connect socket ip port)
      (sb-bsd-sockets:socket-error (e)
        ;; SOCKET-ERROR-ERRNO is internal to SB-BSD-SOCKETS, not on
        ;; the external symbol list — use the :: accessor.
        (let ((errno (sb-bsd-sockets::socket-error-errno e)))
          (unless (or (= errno +einprogress+)
                      (= errno +eagain+))
            (error "connect: ~a" (errno-string errno))))))
    ;; poll(2) is not covered by SA_RESTART — a signal delivered to this
    ;; thread mid-wait returns early with EINTR, which POLL-WRITABLE maps
    ;; to NIL. NIL therefore means "not writable yet" and conflates a
    ;; genuine timeout with a mere interruption (SIGTERM during drain,
    ;; SIGCHLD from a getent child reaped on a busy worker). A single
    ;; poll + (unless ... error) reported those interruptions as
    ;; "connect: timed out after 30 seconds" a few milliseconds into the
    ;; budget — an operator chasing that message looks at the network,
    ;; not at signal delivery. Loop against a wall-clock deadline and
    ;; re-poll for the time that is actually left: an interrupted wait
    ;; resumes, and a real timeout still lands on the error because the
    ;; remaining budget reaches zero.
    ;;
    ;; ROUND on the remaining milliseconds: POLL-WRITABLE takes an int
    ;; (SB-ALIEN declaration in %POLL), so a fractional *FETCH-TIMEOUT*
    ;; (e.g. 2.5) must not flow through as a float — it would trap or
    ;; truncate at the alien boundary depending on compile safety.
    (let ((deadline (+ (get-internal-real-time)
                       (round (* timeout-seconds
                                 internal-time-units-per-second)))))
      (loop
        (let ((remaining-ms
                (round (* 1000 (- deadline (get-internal-real-time)))
                       internal-time-units-per-second)))
          (when (<= remaining-ms 0)
            (error "connect: timed out after ~a seconds" timeout-seconds))
          (when (poll-writable fd remaining-ms)
            (return)))))
    (let ((err (get-socket-option-int fd +sol-socket+ +so-error+)))
      (unless (zerop err)
        (error "connect: ~a" (errno-string err))))
    (set-blocking fd)
    socket))

;;; ---------------------------------------------------------------------------
;;; Non-blocking read/write
;;; ---------------------------------------------------------------------------

(define-condition fd-io-error (error)
  ((fd        :initarg :fd        :reader fd-io-error-fd)
   (operation :initarg :operation :reader fd-io-error-operation)
   (errno     :initarg :errno     :reader fd-io-error-errno))
  (:report (lambda (c stream)
             (format stream "~a failed: ~a"
                     (fd-io-error-operation c)
                     (errno-string (fd-io-error-errno c)))))
  (:documentation
   "A read(2) or write(2) on FD failed outright: any errno but EAGAIN.

   The descriptor is carried because whoever catches this is not always the
   code whose read or write raised it. HANDLE-CLIENT-READ answers whatever
   escapes its dispatch with a 500, and the right answer depends on whose
   descriptor failed. The client's own means the client is gone and there is
   nobody to answer; a handler's own I/O failing on some other descriptor is
   a failed request, and it is owed its 500."))

(defun nb-read (fd buffer start max-bytes)
  "Non-blocking read into BUFFER starting at START, up to MAX-BYTES.
   Returns bytes read, :AGAIN if EAGAIN/EWOULDBLOCK, or :EOF on close.
   Any other failure signals FD-IO-ERROR, naming FD."
  (sb-sys:with-pinned-objects (buffer)
    (let* ((sap (sb-sys:sap+ (sb-sys:vector-sap buffer) start))
           (n (retrying-efault ((sap max-bytes))
                (%read fd sap max-bytes))))
      (cond
        ((> n 0) n)
        ((zerop n) :eof)
        (t (let ((err (get-errno)))
             (if (or (= err +eagain+) (= err +ewouldblock+))
                 :again
                 (error 'fd-io-error :fd fd :operation "read" :errno err))))))))

(defun nb-write (fd buffer start nbytes)
  "Non-blocking write from BUFFER starting at START, NBYTES bytes.
   Returns bytes written or :AGAIN if EAGAIN/EWOULDBLOCK.

   Linux write(2) on a non-zero count returns > 0 on success or -1
   on error; it never returns 0 for stream sockets. A zero return
   on some exotic fd type — or a kernel oddity we have yet to meet —
   would loop the caller's (incf write-pos 0) forever, so we map
   zero to :AGAIN defensively. The cost is a single extra epoll
   wake-up in the theoretical case and nothing in the real one."
  (sb-sys:with-pinned-objects (buffer)
    (let ((n (%write fd
                     (sb-sys:sap+ (sb-sys:vector-sap buffer) start)
                     nbytes)))
      (cond
        ((> n 0)    n)
        ((zerop n)  :again)
        (t (let ((err (get-errno)))
             (if (or (= err +eagain+) (= err +ewouldblock+))
                 :again
                 (error 'fd-io-error :fd fd :operation "write" :errno err))))))))
