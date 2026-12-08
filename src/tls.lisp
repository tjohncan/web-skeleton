(in-package :web-skeleton)

;;; ===========================================================================
;;; TLS via libssl FFI (OpenSSL 1.1+)
;;;
;;; Outbound HTTPS, two ways: a transport under the event loop's own reads
;;; and writes for HTTP-FETCH, and a blocking connection for
;;; HTTP-FETCH-STREAM.
;;; Loaded by the web-skeleton-tls ASDF system — optional, not part of core.
;;;
;;; On load:
;;;   1. Opens libssl.so and libcrypto.so
;;;   2. Swaps sha1, sha256 and ecdsa-verify-p256 to libssl-backed versions
;;;   3. Registers the outbound TLS transport and the HTTPS stream hook
;;;
;;; On the first connection rather than on load: OPENSSL_init_ssl and the
;;; shared SSL_CTX carrying the system CA roots, both in ENSURE-SSL-CTX.
;;; ===========================================================================

;;; ---------------------------------------------------------------------------
;;; Load shared libraries
;;; ---------------------------------------------------------------------------

(eval-when (:load-toplevel :execute)
  ;; Try versioned SONAMEs first, fall through to the unversioned link.
  ;; Production containers (debian:slim, alpine, distroless/cc) ship
  ;; only libssl.so.3 or libssl.so.1.1 — the bare libssl.so symlink
  ;; comes with the -dev package, which slim images don't install.
  ;; Loading the unversioned name first would have worked on a dev
  ;; workstation and silently failed in the container.
  ;;
  ;; NOT using :dont-save t. The function-cell swaps at the bottom of
  ;; this file (sha1 / sha256 / ecdsa-verify-p256 → libssl-backed
  ;; versions) survive SAVE-LISP-AND-DIE, so the shared library MUST
  ;; be reachable when the dumped image is restored or the first call
  ;; to any swapped function crashes with "undefined alien function"
  ;; deep in the request path. The SBCL default (record the SONAME in
  ;; sb-sys:*shared-objects* and re-dlopen on restore) is exactly the
  ;; contract we need: if libssl is missing at image-restore time,
  ;; SBCL errors loudly at startup rather than deferring to a
  ;; mysterious crash on the hot path. Loading web-skeleton-tls
  ;; commits the image to having libssl at runtime — that's an
  ;; implied contract of the crypto swap, and removing :dont-save t
  ;; makes the contract explicit.
  (labels ((try-load (candidates)
             "Walk CANDIDATES and return the first SONAME that loads,
              or NIL if none did."
             (dolist (name candidates)
               (when (ignore-errors
                      (sb-alien:load-shared-object name)
                      t)
                 (return name)))))
    (let ((crypto (try-load '("libcrypto.so.3" "libcrypto.so.1.1" "libcrypto.so")))
          (ssl    (try-load '("libssl.so.3"    "libssl.so.1.1"    "libssl.so"))))
      (unless (and crypto ssl)
        (error "web-skeleton-tls: failed to load libssl (tried .so.3, .so.1.1, .so).~%~
                Production containers ship libssl.so.3 or libssl.so.1.1; ~
                dev hosts also ship the unversioned libssl.so symlink via ~
                libssl-dev (Debian/Ubuntu), openssl-devel (RHEL), or ~
                openssl-dev (Alpine). Install whichever matches your distro."))
      (log-info "tls: loaded ~a and ~a" crypto ssl))))

;;; ---------------------------------------------------------------------------
;;; FFI bindings
;;; ---------------------------------------------------------------------------

;;; Initialization
(sb-alien:define-alien-routine ("OPENSSL_init_ssl" %openssl-init-ssl)
    sb-alien:int
  (opts sb-alien:unsigned-long)
  (settings (* t)))

;;; Context
(sb-alien:define-alien-routine ("TLS_client_method" %tls-client-method)
    (* t))

(sb-alien:define-alien-routine ("SSL_CTX_new" %ssl-ctx-new) (* t)
  (method (* t)))

(sb-alien:define-alien-routine ("SSL_CTX_free" %ssl-ctx-free) sb-alien:void
  (ctx (* t)))

(sb-alien:define-alien-routine ("SSL_CTX_set_default_verify_paths"
                                %ssl-ctx-set-default-verify-paths) sb-alien:int
  (ctx (* t)))

(sb-alien:define-alien-routine ("SSL_CTX_set_verify" %ssl-ctx-set-verify)
    sb-alien:void
  (ctx (* t))
  (mode sb-alien:int)
  (callback (* t)))

;;; Additional trust anchors. Bound for the integration test, which needs a
;;; CA it generated to be trusted alongside the system roots — additive, so
;;; it does not weaken verification, which is the only reason it is
;;; acceptable to point at the shared context.
(sb-alien:define-alien-routine ("SSL_CTX_load_verify_locations"
                                %ssl-ctx-load-verify-locations) sb-alien:int
  (ctx (* t))
  (ca-file sb-alien:c-string)
  (ca-path sb-alien:c-string))

;;; Connection
(sb-alien:define-alien-routine ("SSL_new" %ssl-new) (* t)
  (ctx (* t)))

(sb-alien:define-alien-routine ("SSL_free" %ssl-free) sb-alien:void
  (ssl (* t)))

(sb-alien:define-alien-routine ("SSL_set_fd" %ssl-set-fd) sb-alien:int
  (ssl (* t))
  (fd sb-alien:int))

(sb-alien:define-alien-routine ("SSL_get_error" %ssl-get-error) sb-alien:int
  (ssl (* t))
  (ret sb-alien:int))

;;; The error queue, and the four calls SSL_get_error explains.
;;;
;;; OpenSSL keeps one error queue per thread, and SSL_get_error reads it
;;; before anything else: if anything is already on it, the answer is
;;; SSL_ERROR_SSL whatever the call that just returned really hit. Its man
;;; page is plain about it — the queue "must be empty before the TLS/SSL I/O
;;; operation is attempted, or SSL_get_error() will not work reliably."
;;;
;;; On a worker that is not a formality. The queue fills from anything on
;;; the thread that fails: a certificate that did not verify, EVP_PKEY_verify
;;; refusing a signature a client sent, a shutdown on a handshake that never
;;; happened. Every drain ends in WANT_READ, so the next one on that worker
;;; is reported as fatal, and a fetch to a healthy upstream fails with a 502.
;;;
;;; Emptied before each call rather than after each failure, because the
;;; things that can fill the queue are an open list and the calls
;;; SSL_get_error explains are these four. So they are bound under -RAW
;;; names, and the names every call site uses are wrappers that empty the
;;; queue first. A call site cannot forget to, and neither can the next one
;;; written.
(sb-alien:define-alien-routine ("ERR_clear_error" %err-clear-error)
    sb-alien:void)

(sb-alien:define-alien-routine ("SSL_connect" %ssl-connect-raw) sb-alien:int
  (ssl (* t)))

(sb-alien:define-alien-routine ("SSL_shutdown" %ssl-shutdown-raw) sb-alien:int
  (ssl (* t)))

(sb-alien:define-alien-routine ("SSL_read" %ssl-read-raw) sb-alien:int
  (ssl (* t))
  (buf (* t))
  (num sb-alien:int))

(sb-alien:define-alien-routine ("SSL_write" %ssl-write-raw) sb-alien:int
  (ssl (* t))
  (buf (* t))
  (num sb-alien:int))

(defun %ssl-connect (ssl)
  (%err-clear-error)
  (%ssl-connect-raw ssl))

(defun %ssl-shutdown (ssl)
  (%err-clear-error)
  (%ssl-shutdown-raw ssl))

(defun %ssl-read (ssl buf num)
  (%err-clear-error)
  (%ssl-read-raw ssl buf num))

(defun %ssl-write (ssl buf num)
  (%err-clear-error)
  (%ssl-write-raw ssl buf num))

;;; Staging a write into foreign memory is a byte copy on the write path,
;;; so it goes through libc rather than a SAP loop.
(sb-alien:define-alien-routine ("memcpy" %memcpy) (* t)
  (dest (* t))
  (src (* t))
  (n sb-alien:unsigned-long))

;;; SNI
(sb-alien:define-alien-routine ("SSL_ctrl" %ssl-ctrl) sb-alien:long
  (ssl (* t))
  (cmd sb-alien:int)
  (larg sb-alien:long)
  (parg (* t)))

;;; Context-level ctrl. SSL_CTX_ctrl and SSL_ctrl are separate libssl
;;; entry points over different struct types — the header macro
;;; SSL_CTX_set_min_proto_version(ctx, v) expands to SSL_CTX_ctrl, and
;;; passing an SSL_CTX* to SSL_ctrl instead reads and writes ssl_st
;;; field offsets inside the smaller ssl_ctx_st allocation: undefined
;;; behavior that can silently pass, hard-fail, or corrupt the context
;;; depending on libssl version and heap layout. Never mix the two.
(sb-alien:define-alien-routine ("SSL_CTX_ctrl" %ssl-ctx-ctrl) sb-alien:long
  (ctx (* t))
  (cmd sb-alien:int)
  (larg sb-alien:long)
  (parg (* t)))

;;; Options, and the library version that decides which ones exist. Both are
;;; functions in 1.1.0 and later; the option bit set below means what it says
;;; only from 3.0, so it is gated on the version rather than on the symbol,
;;; and the options are bound as 3.0 declares them, uint64_t.
(sb-alien:define-alien-routine ("OpenSSL_version_num" %openssl-version-num)
    sb-alien:unsigned-long)

(sb-alien:define-alien-routine ("SSL_CTX_set_options" %ssl-ctx-set-options)
    (sb-alien:unsigned 64)
  (ctx (* t))
  (options (sb-alien:unsigned 64)))

;;; Hostname verification (OpenSSL 1.1.0+)
(sb-alien:define-alien-routine ("SSL_set1_host" %ssl-set1-host) sb-alien:int
  (ssl (* t))
  (hostname sb-alien:c-string))

;;; SNI read-back. Bound for the same reason the GET twin of the
;;; min-proto-version ctrl is: SSL_set_tlsext_host_name reports success
;;; without the name necessarily being what a later handshake will send,
;;; and reading it off the SSL is the only check that distinguishes a
;;; configured SNI from a call that returned 1.
(sb-alien:define-alien-routine ("SSL_get_servername" %ssl-get-servername)
    sb-alien:c-string
  (ssl (* t))
  (type sb-alien:int))

;;; Why a handshake failed. SSL_get_error answers SSL_ERROR_SSL for a
;;; certificate that did not verify and for a protocol failure alike, which
;;; says only that the reason is elsewhere. A certificate's is kept on the
;;; SSL, as its verify result, and a protocol failure's is on the error
;;; queue. HANDSHAKE-FAILURE-REASON reads both.
(sb-alien:define-alien-routine ("SSL_get_verify_result" %ssl-get-verify-result)
    sb-alien:long
  (ssl (* t)))

(sb-alien:define-alien-routine ("X509_verify_cert_error_string"
                                %x509-verify-cert-error-string)
    sb-alien:c-string
  (n sb-alien:long))

(sb-alien:define-alien-routine ("ERR_peek_error" %err-peek-error)
    sb-alien:unsigned-long)

(sb-alien:define-alien-routine ("ERR_reason_error_string"
                                %err-reason-error-string)
    sb-alien:c-string
  (e sb-alien:unsigned-long))

;;; Where SSL_CTX_set_default_verify_paths points a context: the names of
;;; the two environment variables it reads, and the file and directory
;;; compiled into libcrypto that it uses when they are not set.
(sb-alien:define-alien-routine ("X509_get_default_cert_file_env"
                                %x509-get-default-cert-file-env)
    sb-alien:c-string)

(sb-alien:define-alien-routine ("X509_get_default_cert_file"
                                %x509-get-default-cert-file)
    sb-alien:c-string)

(sb-alien:define-alien-routine ("X509_get_default_cert_dir_env"
                                %x509-get-default-cert-dir-env)
    sb-alien:c-string)

(sb-alien:define-alien-routine ("X509_get_default_cert_dir"
                                %x509-get-default-cert-dir)
    sb-alien:c-string)

;;; Constants
(defconstant +x509-v-ok+ 0
  "SSL_get_verify_result of a certificate that verified, and of a handshake
   that never came to verify one.")
(defconstant +ssl-verify-peer+ 1)
(defconstant +ssl-ctrl-set-tlsext-hostname+ 55)
(defconstant +ssl-ctrl-set-min-proto-version+ 123)
(defconstant +ssl-ctrl-get-min-proto-version+ 130
  "GET twin of the SET ctrl above. Used by the test suite to read the
   floor back off the context — a wrong-entry-point SET (the SSL_ctrl /
   SSL_CTX_ctrl mixup) can return 1 while writing to a garbage offset,
   and only the read-back exposes that the floor never landed.")
(defconstant +tls1-2-version+ #x0303)
(defconstant +openssl-3+ #x30000000
  "OpenSSL_version_num of 3.0.0.")
(defconstant +ssl-op-ignore-unexpected-eof+ #x80
  "SSL_OP_BIT(7): OpenSSL 3.0 and later.")
(defconstant +ssl-error-want-read+ 2)
(defconstant +ssl-error-want-write+ 3)
(defconstant +ssl-error-syscall+ 5)
(defconstant +ssl-error-zero-return+ 6)
(defconstant +ssl-write-stage-size+ 16384
  "Bytes staged per SSL_write, one TLS record. Capping here costs nothing:
   CONNECTION-ON-WRITE loops until :AGAIN or empty, and OpenSSL would split
   a larger write into records of about this size anyway.")
(defconstant +tlsext-nametype-host-name+ 0
  "The only SNI name type OpenSSL implements; SSL_get_servername takes it.")

;;; ---------------------------------------------------------------------------
;;; SSL_CTX — shared context, created once
;;; ---------------------------------------------------------------------------

(defvar *ssl-ctx* nil
  "Shared SSL_CTX for outbound TLS connections. Created on first use. A
   process started from a saved image starts without it: see
   FORGET-SSL-CTX.")

(defvar *ssl-ctx-lock* (sb-thread:make-mutex :name "ssl-ctx-init"))

(defun ensure-ssl-ctx ()
  "Create the shared SSL_CTX if not already created. Thread-safe.
   Always takes the mutex rather than double-checked locking: on
   weakly-ordered architectures (aarch64 Graviton, Ampere, Apple
   Silicon), a thread could observe the *SSL-CTX* pointer set before
   the SSL_CTX_new + set_default_verify_paths + set_verify init
   sequence is fully visible. Init happens once per process, so the
   mutex cost is irrelevant — correctness on every supported target
   beats a micro-optimisation on x86 alone."
  (sb-thread:with-mutex (*ssl-ctx-lock*)
    (unless *ssl-ctx*
      ;; Initialize OpenSSL
      (unless (= 1 (%openssl-init-ssl 0 (sb-sys:int-sap 0)))
        (error "OPENSSL_init_ssl failed"))
      ;; Create context with modern TLS client method
      (let ((ctx (%ssl-ctx-new (%tls-client-method)))
            (ready nil))
        (when (sb-sys:sap= (sb-alien:alien-sap ctx) (sb-sys:int-sap 0))
          (error "SSL_CTX_new failed"))
        ;; Free the context on any failure below. Nothing cached it yet —
        ;; *SSL-CTX* is only set on the success path — so without this
        ;; every retry of a failing init leaks another SSL_CTX, and an app
        ;; retries a failing init on every single fetch.
        (unwind-protect
             (progn
               ;; Require TLS 1.2+ (RFC 8996 deprecates 1.0/1.1). SSL_CTX_ctrl
               ;; returns 1 on success, 0 on failure for SET_MIN_PROTO_VERSION.
               ;; A silent failure on OpenSSL 1.1.1 (still shipped by long-tail
               ;; LTS distros, where the default floor is TLS 1.0) would leave
               ;; the client willing to negotiate 1.0 against a misconfigured
               ;; peer; OpenSSL 3.0's default security level already forbids
               ;; 1.0/1.1 so this check is redundant there but free to keep.
               (unless (= 1 (%ssl-ctx-ctrl ctx +ssl-ctrl-set-min-proto-version+
                                           +tls1-2-version+ (sb-sys:int-sap 0)))
                 (error "SSL_CTX set min proto version failed"))
               ;; A peer that closes without close_notify is how an
               ;; HTTP/1.0-style response ends, and SSL-READ-EOF-OR-RAISE
               ;; reads it as the end of the body. OpenSSL 1.1.1 reports it
               ;; as SSL_ERROR_SYSCALL with errno 0, which is the arm that
               ;; reading lives in. OpenSSL 3 reports the same close as a
               ;; fatal SSL_ERROR_SSL, so without this every such response
               ;; would fail — and so would a framed one whose last bytes
               ;; and the close came in one wake-up, before completeness was
               ;; checked. The option makes 3.x report it as
               ;; SSL_ERROR_ZERO_RETURN, a clean end, which puts both
               ;; versions on one reading. Truncation of a framed body is
               ;; caught elsewhere, by a short Content-Length or a missing
               ;; terminator.
               (when (>= (%openssl-version-num) +openssl-3+)
                 (%ssl-ctx-set-options ctx +ssl-op-ignore-unexpected-eof+))
               ;; Point the context at the system's certificate authorities:
               ;; the places TRUST-ANCHOR-PLACES names. A host with none is
               ;; not found out here. This answers 1 whether or not anything
               ;; is there to load: a missing file is no error to it, and a
               ;; directory is only read when a certificate is looked up.
               ;; SSL_VERIFY_PEER is set two lines down, so on such a host
               ;; every handshake fails to verify, which is fail-closed, and
               ;; HANDSHAKE-FAILURE-REASON is where the missing bundle is
               ;; named: in the error of each fetch that met it.
               (when (zerop (%ssl-ctx-set-default-verify-paths ctx))
                 (error "SSL_CTX_set_default_verify_paths failed"))
               ;; Enable peer certificate verification
               (%ssl-ctx-set-verify ctx +ssl-verify-peer+ (sb-sys:int-sap 0))
               (setf *ssl-ctx* ctx
                     ready t)
               (log-info "tls: SSL context initialized"))
          (unless ready
            (%ssl-ctx-free ctx)))))
    *ssl-ctx*))

(defun forget-ssl-ctx ()
  "Leave this process with no shared SSL_CTX, so that its first TLS
   connection makes it one of its own. On SB-EXT:*INIT-HOOKS*, which a
   process started from a saved image runs as it starts: the context it
   was saved with is an address in the process that saved it, and SSL_new
   on it here would read memory that is not there, failing every TLS
   connection with a memory fault. Let go of, not freed, since here there
   is nothing at that address to free.

   Not on SB-EXT:*SAVE-HOOKS*: SBCL runs those before it refuses a save
   with other threads running, and a process going on would leak the
   context it let go of."
  (setf *ssl-ctx* nil))

(pushnew 'forget-ssl-ctx sb-ext:*init-hooks*)

(defun forget-ssl-ctx-first ()
  "Put FORGET-SSL-CTX at the head of SB-EXT:*INIT-HOOKS*, so that a
   process started from the saved image runs it before any hook an
   application added after loading the framework. SBCL runs the hooks in
   their order on the list, and a hook pushed later is nearer its head:
   one that makes an HTTPS fetch, with HTTP-FETCH-STREAM say, would
   otherwise meet the context the image was saved with. On
   SB-EXT:*SAVE-HOOKS*. It only reorders the list, so a save SBCL refuses
   changes nothing that matters."
  (setf sb-ext:*init-hooks*
        (cons 'forget-ssl-ctx (remove 'forget-ssl-ctx sb-ext:*init-hooks*))))

(pushnew 'forget-ssl-ctx-first sb-ext:*save-hooks*)

;;; ---------------------------------------------------------------------------
;;; TLS connection lifecycle
;;; ---------------------------------------------------------------------------

(defun tls-client-ssl (hostname fd)
  "Build an SSL for an outbound client connection on FD, with SNI and
   hostname verification set for HOSTNAME. Returns the SSL pointer, or
   frees it and raises.

   One implementation, shared by the blocking TLS-CONNECT and the
   non-blocking handshake path, because these are the two settings whose
   absence a successful handshake does not report. Without SNI a
   multi-tenant upstream answers with the wrong certificate and the failure
   arrives as an opaque verify error several layers down. Without
   SSL_set1_host the chain is checked for validity but never for whose it
   is, so any certificate a trusted CA ever issued will do. Two copies of
   this would be two chances to omit one, and the omission is silent in
   both directions.

   The read-back is not ceremony. SSL_set_tlsext_host_name answers 1
   without that guaranteeing the name is what a later handshake sends, so
   asking the SSL what its servername is is the only check that separates a
   configured SNI from a call that returned 1 — the same discipline the
   min-proto-version ctrl already gets, and for the same reason."
  (let ((ctx (ensure-ssl-ctx))
        (ssl nil))
    (handler-case
        (progn
          (setf ssl (%ssl-new ctx))
          (when (sb-sys:sap= (sb-alien:alien-sap ssl) (sb-sys:int-sap 0))
            (error "SSL_new failed"))
          ;; Null-terminated: SSL_ctrl reads this with strlen.
          (let ((hostname-bytes
                  (concatenate '(simple-array (unsigned-byte 8) (*))
                               (sb-ext:string-to-octets
                                hostname :external-format :ascii)
                               #(0))))
            (sb-sys:with-pinned-objects (hostname-bytes)
              (unless (= 1 (%ssl-ctrl ssl +ssl-ctrl-set-tlsext-hostname+ 0
                                      (sb-sys:vector-sap hostname-bytes)))
                (error "SSL_set_tlsext_host_name failed for ~a" hostname))))
          (let ((sni (%ssl-get-servername ssl +tlsext-nametype-host-name+)))
            (unless (equal sni hostname)
              (error "SNI did not take: set ~s, SSL reports ~s"
                     hostname sni)))
          (when (zerop (%ssl-set1-host ssl hostname))
            (error "SSL_set1_host failed for ~a" hostname))
          (unless (= 1 (%ssl-set-fd ssl fd))
            (error "SSL_set_fd failed"))
          ssl)
      (error (e)
        (when ssl (ignore-errors (%ssl-free ssl)))
        (error "tls-client-ssl ~a: ~a" hostname e)))))

(defun colon-separated (listed)
  "The names in LISTED, a string with colons between them as SSL_CERT_DIR
   lists directories, without the empty ones."
  (loop with start = 0
        for colon = (position #\: listed :start start)
        for end = (or colon (length listed))
        when (< start end)
          collect (subseq listed start end)
        while colon
        do (setf start (1+ colon))))

(defun trust-anchor-places ()
  "Where OpenSSL looks for the certificate authorities the shared context
   trusts, as (VALUES FILE DIRECTORIES): the file SSL_CERT_FILE names and
   the directories SSL_CERT_DIR lists, when the process has those set, and
   otherwise the file and the directory compiled into libcrypto. The
   variables' names are asked of OpenSSL as the two defaults are."
  (flet ((place (variable compiled-in)
           (or (sb-ext:posix-getenv variable) compiled-in)))
    (values (place (%x509-get-default-cert-file-env)
                   (%x509-get-default-cert-file))
            (colon-separated (place (%x509-get-default-cert-dir-env)
                                    (%x509-get-default-cert-dir))))))

(defun trust-anchors-found-p (file directories)
  "True when FILE can be opened and holds something, or one of DIRECTORIES
   holds a certificate under the name OpenSSL finds one by there: a hash
   of its subject and a number, .0 for the first of a hash.

   FILE is opened and not probed. Where OpenSSL's own package installs
   the file as a link to the bundle another package brings, a host
   without the bundle has the link, and PROBE-FILE answers for a link
   that leads nowhere as for a file.

   A look at the places and no more. A file of something other than
   certificates counts as found, and what OpenSSL says of a handshake is
   then its own reason alone."
  (flet ((native (name &optional as-directory)
           (sb-ext:parse-native-namestring name nil *default-pathname-defaults*
                                           :as-directory as-directory)))
    (and (or (ignore-errors
              (with-open-file (in (native file)
                                  :element-type '(unsigned-byte 8)
                                  :if-does-not-exist nil)
                (and in (plusp (file-length in)))))
             (some (lambda (place)
                     (ignore-errors
                      (directory (merge-pathnames
                                  (make-pathname :name :wild :type "0")
                                  (native place t))
                                 :resolve-symlinks nil)))
                   directories))
         t)))

(defun missing-trust-anchors-hint (file directories)
  "NIL when a certificate authority is found at FILE or in DIRECTORIES, and
   otherwise the sentence saying that none was and what to do about it,
   for the end of a handshake error.

   It is what tells the operator of an image with no CA bundle, a
   distroless or scratch one, why every HTTPS fetch fails. OpenSSL's own
   reason there is that it could not find the certificate's issuer, which
   reads the same for one unknown issuer as for having none at all."
  (unless (trust-anchors-found-p file directories)
    (format nil "No CA certificates were found at ~a~@[ or in ~{~a~^, ~}~]: ~
                 install a CA bundle (ca-certificates), or point ~a or ~a ~
                 at one"
            file directories
            (%x509-get-default-cert-file-env)
            (%x509-get-default-cert-dir-env))))

(defun issuer-not-found-p (verify)
  "True of the verify results OpenSSL gives a certificate whose issuer it
   did not find among those it trusts. They are the ones a host with no
   certificate authorities gives every certificate. Any other refusal, of
   an expired certificate or one issued for another host, got as far as
   an issuer that was found."
  (member verify '(2      ; unable to get issuer certificate
                   18     ; self-signed certificate
                   19     ; self-signed certificate in certificate chain
                   20     ; unable to get local issuer certificate
                   21)))  ; unable to verify the first certificate

(defun handshake-failure-reason (ssl err errno)
  "Why the handshake on SSL failed, as text: ERR is what SSL_get_error
   answered for the SSL_connect that failed, and ERRNO what that call left.

   SSL_get_error's answer alone says almost nothing. An expired
   certificate, one issued for another host, an issuer nobody trusts and a
   peer that does not speak TLS are each SSL_ERROR_SSL, 1. OpenSSL has the
   reason in one of three places:

   - A certificate that did not verify left the check that refused it on
     the SSL, as its verify result. MISSING-TRUST-ANCHORS-HINT follows it
     when this host has no certificate authority to verify against, where
     every certificate is refused. The hint is asked for only after a
     refusal for want of an issuer (ISSUER-NOT-FOUND-P), which is the one
     a missing store causes: asking opens a file and may list a
     directory, on the worker's thread, and an upstream with an expired
     certificate would otherwise have it done for every fetch.
   - A failure that is not the certificate's is on the error queue, and
     the first error there is the one that began it: an alert the peer
     sent, a record that is not TLS.
   - SSL_ERROR_SYSCALL is the socket's failure, which ERRNO names. With
     ERRNO 0 the peer closed in the middle of the handshake.

   Called after SSL_get_error, before anything else touches the queue,
   which %SSL-CONNECT emptied ahead of the call that failed."
  (let ((verify (%ssl-get-verify-result ssl)))
    (cond
      ((/= verify +x509-v-ok+)
       (format nil "certificate verification failed: ~a (verify error ~d)~
                    ~@[. ~a~]"
               (%x509-verify-cert-error-string verify) verify
               (and (issuer-not-found-p verify)
                    (multiple-value-call #'missing-trust-anchors-hint
                      (trust-anchor-places)))))
      ((= err +ssl-error-syscall+)
       (if (zerop errno)
           "the peer closed the connection during the handshake"
           (format nil "transport error ~a" (errno-string errno))))
      (t
       (or (%err-reason-error-string (%err-peek-error))
           (format nil "error ~d" err))))))

(defun ssl-handshake-stepper (ssl)
  "A handshake step function for CONNECTION-HANDSHAKE-FN. Each call runs
   SSL_connect once and answers :DONE, :WANT-READ, :WANT-WRITE, or raises.

   SSL_connect on a non-blocking socket is resumable: it is called again,
   unchanged, until it stops asking. Which direction it is blocked on is
   not the caller's to guess — a handshake sends and receives several
   times, and the direction changes between calls — so the answer carries
   it and the state machine arms what it is told.

   Only the two WANT codes are continuable. Anything else is a failed
   handshake, and treating one as retryable would spin the event loop on a
   connection that is never going to complete. It is raised with
   HANDSHAKE-FAILURE-REASON's account of why."
  (lambda ()
    (let* ((result (%ssl-connect ssl))
           ;; Before SSL_get_error, which can set errno itself.
           (errno (if (= result 1) 0 (get-errno))))
      (if (= result 1)
          :done
          (let ((err (%ssl-get-error ssl result)))
            (cond
              ((= err +ssl-error-want-read+)  :want-read)
              ((= err +ssl-error-want-write+) :want-write)
              (t (error "SSL_connect failed: ~a"
                        (handshake-failure-reason ssl err errno)))))))))

(defun tls-connect (hostname port)
  "Open a blocking TLS connection to HOSTNAME:PORT.
   Returns (values ssl-ptr socket) on success. DNS resolution and the
   TCP connect are both bounded by *FETCH-TIMEOUT*; DNS goes through
   the shared *DNS-RESOLVE-BLOCKING-FN* getent resolver (same one the
   async HTTP path uses) so both v4 and v6 addresses are handled and
   there is exactly one DNS primitive in the framework."
  ;; No CTX binding here: TLS-CLIENT-SSL calls ENSURE-SSL-CTX,
  ;; which is idempotent and mutex-guarded, so touching it twice would
  ;; only be a second place to get the ordering wrong.
  (let ((ssl nil)
        (socket nil))
    (multiple-value-bind (ip family fallbacks)
        (funcall *dns-resolve-blocking-fn* hostname)
      (unless ip
        (error "tls-connect: failed to resolve ~a" hostname))
      (handler-case
          (progn
            (setf socket (blocking-connect-to-any
                          (cons (cons ip family) fallbacks) port
                          :socket-setup (lambda (fd)
                                          (set-socket-timeout fd *fetch-timeout*))))
            (setf ssl (tls-client-ssl
                       hostname
                       (sb-bsd-sockets:socket-file-descriptor socket)))
            ;; The handshake, re-issued after an interruption. SSL_connect
            ;; resumes where it stopped, on a blocking socket as on a
            ;; non-blocking one.
            (call-retrying-eintr
             (lambda ()
               (let* ((result (%ssl-connect ssl))
                      ;; Before SSL_get_error, which can set errno itself.
                      (errno (if (= result 1) 0 (get-errno))))
                 (if (= result 1)
                     :done
                     (let ((err (%ssl-get-error ssl result)))
                       (if (or (= err +ssl-error-want-read+)
                               (= err +ssl-error-want-write+))
                           (blocking-want-or-raise "SSL_connect" errno)
                           (error "SSL_connect failed: ~a"
                                  (handshake-failure-reason
                                   ssl err errno))))))))
            (values ssl socket))
        (error (e)
          (when ssl
            (ignore-errors (%ssl-free ssl)))
          (ignore-errors (sb-bsd-sockets:socket-close socket))
          (error "tls-connect ~a:~d failed: ~a" hostname port e))))))

(defun blocking-want-or-raise (operation errno)
  "Answer a WANT_READ or WANT_WRITE that OPERATION reported on a blocking
   socket carrying SO_RCVTIMEO and SO_SNDTIMEO: :RETRY when ERRNO is EINTR,
   and otherwise the timeout.

   OpenSSL's socket BIO counts EINTR as retryable, beside EAGAIN, so an
   interrupted read(2) or write(2) reaches SSL_get_error as the same WANT
   code a timeout does, and errno is all that tells the two apart. The
   interruption is ordinary. SBCL stops every other thread with a signal
   for each garbage collection, and each DNS lookup's getent child ends
   with a SIGCHLD; per signal(7) a socket call with a timeout installed
   fails with EINTR when a handler interrupts it, whatever SA_RESTART says.
   Taken for a timeout, a collection on any worker would end a fetch on
   another one a few milliseconds into its budget.

   CALL-RETRYING-EINTR acts on :RETRY, and it bounds the sequence by
   *FETCH-TIMEOUT*, since the socket timeouts restart with every call."
  (if (= errno +eintr+)
      :retry
      (error "~a: timed out (no progress within *fetch-timeout*, ~a s)"
             operation *fetch-timeout*)))

(defun ssl-write-retry-or-raise (ssl n &optional
                                       (errno (get-errno))
                                       (err (%ssl-get-error ssl n)))
  "Classify a non-positive SSL_write return on a blocking socket with
   SO_SNDTIMEO installed: :RETRY if the call was interrupted before it
   moved any bytes, and otherwise raise, with the same errno discipline as
   SSL-READ-EOF-OR-RAISE — a SO_SNDTIMEO expiry told apart from a real
   transport failure so operators chasing timeouts can tell them apart in
   the log. Write has no benign-EOF case: every non-positive return is an
   error or a retry.

   The expiry arrives as SSL_ERROR_WANT_WRITE, for the reason
   SSL-BLOCKING-READ-EOF-OR-RAISE gives for WANT_READ on the read side,
   and as WANT_READ when the write had to read first and that timed out;
   some OpenSSL paths report it as SSL_ERROR_SYSCALL with EAGAIN instead.
   All three are the timeout here, and the WANT codes are an interruption
   instead when errno is EINTR, as BLOCKING-WANT-OR-RAISE explains.
   TLS-WRITE-ALL is the only caller, and its socket blocks; the event
   loop's writer has its own classifier.

   ERRNO before ERR, and the ordering is load-bearing: &OPTIONAL defaults
   evaluate left to right, so errno is taken before SSL_get_error runs.
   SSL_get_error is a foreign call and can set errno itself, so reading it
   afterwards reports what that call did rather than what SSL_write did --
   and errno is the entire basis of the split below."
  (cond
    ((or (= err +ssl-error-want-write+) (= err +ssl-error-want-read+))
     (blocking-want-or-raise "SSL_write" errno))
    ((= err +ssl-error-syscall+)
     (cond
       ((= errno +eintr+) :retry)
       ((or (= errno +eagain+) (= errno +ewouldblock+))
        (error "SSL_write: timed out (~a)" (errno-string errno)))
       (t
        (error "SSL_write: transport error ~a" (errno-string errno)))))
    (t (error "SSL_write failed: error ~d" err))))

(defun tls-write-all (ssl bytes)
  "Write all BYTES through the SSL connection. Blocks until complete.
   Surfaces SO_SNDTIMEO as a distinct error from transport failures
   via SSL-WRITE-RETRY-OR-RAISE — symmetric with SSL-READ-EOF-OR-RAISE
   on the read path."
  (let ((pos 0)
        (len (length bytes)))
    (loop while (< pos len)
          do (incf pos
                   ;; Pinned across the retry loop rather than across one
                   ;; call. A retry must present the same address, and a GC
                   ;; between the interrupted call and its retry would move
                   ;; BYTES. A *partial* write is not a retry — it advances
                   ;; POS and issues a fresh call — which is why the pin can
                   ;; end and restart at that boundary and not inside one.
                   (sb-sys:with-pinned-objects (bytes)
                     (call-retrying-eintr
                      (lambda ()
                        (let ((n (%ssl-write
                                  ssl
                                  (sb-sys:sap+ (sb-sys:vector-sap bytes) pos)
                                  (- len pos))))
                          (if (> n 0)
                              n
                              (ssl-write-retry-or-raise ssl n))))))))))

(defun ssl-read-eof-or-raise (ssl n &optional
                                      (errno (get-errno))
                                      (err (%ssl-get-error ssl n)))
  "Classify a non-positive SSL_read return. Returns :EOF if the peer
   cleanly closed the stream, raises otherwise so the outer
   handler-case converts the error into a 502 and fires the fetch
   callback's cleanup sentinel.

   ERRNO is declared before ERR and that ordering is the point, not a
   style: &OPTIONAL defaults evaluate left to right, so errno is taken
   before SSL_get_error is called. SSL_get_error is a foreign call and can
   set errno itself, so reading errno afterwards reports what *it* did
   rather than what SSL_read did. That is not hypothetical: read in the
   other order, a plain EAGAIN can come back as EBADF, and errno is the
   whole basis of the SSL_ERROR_SYSCALL split below.

   Both are passed in by a caller that already sampled them, which is what
   a caller must do if it needed to branch on WANT_READ first.

   ARGUMENT ORDER IS A TRAP, and it belongs up here rather than at the
   bottom because the next caller added is where it costs something.
   ERRNO sits ahead of ERR, so a caller that passes ERR alone positionally
   passes it as ERRNO, silently — and errno is the whole basis of the
   split below, where a wrong value turns a transport failure into a clean
   end of stream. Pass both or neither.

   :AGAIN IS THE CALLER'S TO INTERPRET, because what EAGAIN means depends
   on the socket's mode. On a blocking socket with SO_RCVTIMEO installed
   it means exactly one thing, that the timeout fired, because a blocking
   read does not return would-block unless the receive timeout expired.
   SO_RCVTIMEO does nothing on a non-blocking socket, so there EAGAIN
   means only what it says: nothing to read yet.

   One classification, two readings, each made where the socket's mode is
   known: SSL-CONNECTION-READER passes :AGAIN to the event loop, and
   SSL-BLOCKING-READ-EOF-OR-RAISE turns it into the loud timeout
   DEPLOYMENT.md promises. Deciding it here would mean guessing at a fact
   this function cannot see.

   SSL_ERROR_SYSCALL still conflates several conditions and still must NOT
   be read uniformly as clean EOF:
     errno = 0                  — end of stream with no close_notify.
                                  Benign, and load-bearing: it is the
                                  framing signal for HTTP/1.0-style
                                  servers that never send one. This is
                                  OpenSSL 1.1.1's shape; 3.x reports the
                                  same close as SSL_ERROR_ZERO_RETURN,
                                  because ENSURE-SSL-CTX sets
                                  SSL_OP_IGNORE_UNEXPECTED_EOF.
     errno = EAGAIN/EWOULDBLOCK — would block. :AGAIN, per above.
     errno = EINTR              — a signal arrived before the call moved
                                  any bytes. Nothing is wrong with the
                                  connection and nothing was lost, so the
                                  correction is to issue it again:
                                  :RETRY. CALL-RETRYING-EINTR is the loop,
                                  and the pin belongs outside it.
     errno = anything else      — real transport failure: ECONNRESET,
                                  EPIPE, ETIMEDOUT. This is the MITM
                                  RST-mid-stream case, where an attacker
                                  truncates a response and a silent EOF
                                  here delivers it as success. Loud
                                  raise, always.

   OpenSSL's socket BIO reports an interrupted read as WANT_READ with
   errno EINTR rather than as SYSCALL, so the blocking path meets its
   interruptions in BLOCKING-WANT-OR-RAISE. The EINTR arm answers the same
   way, because an interrupted call is one however it is reported.

   WANT_READ and WANT_WRITE reaching here is a caller bug: both are
   continuable and belong to whoever knows how to continue them."
  (cond
    ((= err +ssl-error-zero-return+) :eof)
    ((= err +ssl-error-syscall+)
     (cond
       ((zerop errno) :eof)
       ((or (= errno +eagain+) (= errno +ewouldblock+)) :again)
       ((= errno +eintr+) :retry)
       (t (error "SSL_read: transport error ~a" (errno-string errno)))))
    ((or (= err +ssl-error-want-read+) (= err +ssl-error-want-write+))
     (error "SSL_read: ~a reached the classifier; it is continuable and ~
             belongs to the caller that knows how to continue it"
            (if (= err +ssl-error-want-read+) "WANT_READ" "WANT_WRITE")))
    (t (error "SSL_read failed: error ~d" err))))

(defun ssl-blocking-read-eof-or-raise (ssl n &optional
                                            (errno (get-errno))
                                            (err (%ssl-get-error ssl n)))
  "SSL-READ-EOF-OR-RAISE for a socket still in blocking mode with
   SO_RCVTIMEO installed.

   The difference is what a would-block means there, and it is not a
   difference of degree: a blocking read does not return would-block
   unless the receive timeout expired or a signal interrupted the wait.
   The timeout gets the loud error DEPLOYMENT.md promises, and the
   interruption is issued again.

   OpenSSL reports both as SSL_ERROR_WANT_READ, not as SSL_ERROR_SYSCALL:
   its socket BIO sees read(2) fail with EAGAIN or EINTR, marks the call
   retryable, and SSL_read returns -1 with the continuable code. On the
   event loop's sockets that code is the caller's to continue, which is
   why the shared classifier refuses it; on this socket nothing will
   continue it, because the wait it asks for is the one that just ended.
   WANT_WRITE means the same thing, from a read that had to send first —
   a renegotiation. BLOCKING-WANT-OR-RAISE tells the two causes apart by
   errno. SYSCALL with EAGAIN, which some OpenSSL paths report for the
   timeout, reaches the same error through :AGAIN.

   :RETRY passes straight through. An interrupted call means the same
   thing on either kind of socket, and the caller's CALL-RETRYING-EINTR
   is what acts on it.

   A wrapper rather than a flag on the classifier: that one answers what
   the transport reported, this one answers what it means on this kind of
   socket, and neither has to know the other's business."
  (when (or (= err +ssl-error-want-read+) (= err +ssl-error-want-write+))
    (return-from ssl-blocking-read-eof-or-raise
      (blocking-want-or-raise "SSL_read" errno)))
  (let ((verdict (ssl-read-eof-or-raise ssl n errno err)))
    (if (eq verdict :again)
        (error "SSL_read: timed out (~a)" (errno-string errno))
        verdict)))

(defun tls-close (ssl socket)
  "Shut down a TLS connection and close the socket."
  (ignore-errors (%ssl-shutdown ssl))
  (ignore-errors (%ssl-free ssl))
  (ignore-errors (sb-bsd-sockets:socket-close socket)))

(defun https-fetch-stream (method host port path headers body on-line)
  "Blocking streaming HTTPS fetch. Calls ON-LINE per response body line.

   The response is read by STREAM-RESPONSE-LINES, the same function the
   plain-HTTP path uses, with SSL-BYTE-READER supplying the bytes. A TLS
   reader of its own would reimplement interim 1xx handling, header caps,
   chunk framing, :HEAD gating and three truncation disciplines the
   shared reader has — two readers of the same bytes, the shape this
   codebase spends the most effort refusing."
  (multiple-value-bind (ssl socket)
      (tls-connect host port)
    (unwind-protect
        (progn
          (tls-write-all ssl (build-outbound-request method host path
                                                     :scheme :https :port port
                                                     :headers headers :body body))
          (stream-response-lines nil on-line
                                 :method method
                                 :read-fn (ssl-byte-reader ssl)))
      (tls-close ssl socket))))

(defun tls-setup-outbound (conn host)
  "Install the TLS transport on an outbound CONN. Called by INITIATE-FETCH
   once the socket exists and the non-blocking connect is under way, before
   the request is queued or epoll is armed.

   It installs a transport as four closures over one SSL: a handshake step,
   a byte source, a byte sink, and a release. Nothing about the outbound
   state machine knows that TLS exists — it asks a connection to read, to
   write, to take one more handshake step, and to let go, through
   CONNECTION-HANDSHAKE-FN, -READ-FN, -WRITE-FN and -CLOSE-FN, which a plain
   connection leaves NIL.

   HOST rather than the connection's peer address, because the certificate
   is checked against the name the caller asked for. Checking it against
   the address DNS produced would verify that whoever answered holds a
   certificate for themselves, which is not a check.

   CLOSE-FN releases in the order the peer needs: the staging buffer, then
   a best-effort close_notify, then the SSL. CONNECTION-CLOSE runs it
   before the descriptor goes, which is what makes the shutdown possible at
   all — it has nothing to send over afterwards. Best-effort because a peer
   that has already vanished must not stop us freeing anything."
  (let ((ssl (tls-client-ssl host (connection-fd conn))))
    (multiple-value-bind (write-fn release-staging) (ssl-connection-writer ssl)
      (setf (connection-handshake-fn conn) (ssl-handshake-stepper ssl)
            (connection-read-fn conn)      (ssl-connection-reader ssl)
            (connection-write-fn conn)     write-fn
            (connection-close-fn conn)
            (lambda ()
              (funcall release-staging)
              (ignore-errors (%ssl-shutdown ssl))
              (%ssl-free ssl))))
    conn))

(defun ssl-connection-writer (ssl)
  "Returns (values WRITE-FN RELEASE-FN) for a CONNECTION over SSL.

   WRITE-FN answers NB-WRITE's contract: bytes written, :AGAIN, or a raise.

   The bytes are copied into a malloc'd staging buffer and SSL_write is
   issued from there, never from the Lisp vector. OpenSSL requires that a
   write retried after WANT_WRITE present the same address and length as
   the call that failed, and SB-SYS:WITH-PINNED-OBJECTS pins only for its
   own dynamic extent — a partial write returns to the event loop, the pin
   is gone, and a GC before the retry may move the vector. Foreign memory
   does not move, so the requirement is met by where the bytes live rather
   than by anything the caller has to keep true.

   The alternative was SSL_MODE_ACCEPT_MOVING_WRITE_BUFFER, and it was
   rejected on a rule rather than a preference: it would make TLS write
   correctness depend on the write queue never mutating what it holds — an
   invariant that lives in connection.lisp, is documented there for an
   entirely different reason (static responses share one vector across
   connections), and would be broken by anyone who later decided to compact
   the queue as an optimisation. They would break static serving and TLS
   writes together, and only one of those has a comment warning them.

   RELEASE-FN frees the staging buffer and is idempotent. It belongs on the
   connection's CLOSE-FN; a seam that allocates without a matching release
   is a leak by construction.

   WANT_READ from a write is the mirror of WANT_WRITE from a read, and comes
   back as :WANT-READ: the retry it asks for is another SSL_write once the
   socket is *readable*. HANDLE-OUTBOUND-WRITE arms readability through
   INVERT-INTEREST and re-issues the same write when it fires, with the
   staged bytes OpenSSL requires a retry to present."
  (let ((stage (sb-alien:make-alien (sb-alien:unsigned 8)
                                    +ssl-write-stage-size+))
        (pending 0))
    (values
     (lambda (buffer start nbytes)
       (let ((n (min nbytes +ssl-write-stage-size+)))
         ;; A retry must be the same call. The queue head does not move
         ;; while a write is outstanding, so a mismatch means something
         ;; changed the plan mid-write and OpenSSL would reject it anyway —
         ;; better to say which invariant broke than to hand it on.
         (when (and (plusp pending) (/= n pending))
           (error "SSL_write retry changed length: staged ~d, now asked ~d"
                  pending n))
         (sb-sys:with-pinned-objects (buffer)
           (%memcpy (sb-alien:alien-sap stage)
                    (sb-sys:sap+ (sb-sys:vector-sap buffer) start)
                    n))
         (let* ((w (%ssl-write ssl (sb-alien:alien-sap stage) n))
                ;; Sampled here, before SSL_get_error. errno belongs to the
                ;; call that just returned, and SSL_get_error is itself a
                ;; foreign call that may set it — reading errno afterwards
                ;; reports whatever that did, and a plain EAGAIN can come
                ;; back looking like EBADF.
                (errno (if (> w 0) 0 (get-errno))))
           (if (> w 0)
               (progn (setf pending 0) w)
               (let ((err (%ssl-get-error ssl w)))
                 (cond
                   ((= err +ssl-error-want-write+) (setf pending n) :again)
                   ;; Mirror of the read side: arm readability, re-issue
                   ;; the write.
                   ((= err +ssl-error-want-read+) (setf pending n) :want-read)
                   ;; errno is in the message for the same reason the fd is
                   ;; in EPOLL-WAIT's: SSL_ERROR_SYSCALL is a pointer at the
                   ;; socket layer and says nothing on its own.
                   ;; OpenSSL reports a would-block on some paths as
                   ;; SSL_ERROR_SYSCALL with errno EAGAIN rather than as
                   ;; WANT_WRITE. It is the same condition and the same
                   ;; answer; treated as an error, a full socket buffer
                   ;; would look like a transport failure.
                   ((and (= err +ssl-error-syscall+)
                         (or (= errno +eagain+) (= errno +ewouldblock+)))
                    (setf pending n)
                    :again)
                   (t (error "SSL_write failed: error ~d (errno ~d: ~a)"
                             err errno (errno-string errno)))))))))
     (lambda ()
       (when stage
         (sb-alien:free-alien stage)
         (setf stage nil))))))

(defun ssl-connection-reader (ssl)
  "A CONNECTION read-fn over SSL. Fills BUFFER[START..START+MAX-BYTES) and
   answers NB-READ's contract: bytes read, :AGAIN, :EOF, or a raise.

   WANT_READ becomes :AGAIN, and that one mapping is what makes
   CONNECTION-READ-AVAILABLE's existing drain loop enforce the SSL_pending
   discipline for free. SSL_read hands back whatever it has already
   decrypted before it goes near the socket and returns at most one record
   per call, so a loop that runs until :AGAIN empties OpenSSL's buffer as
   well as the kernel's. Stopping earlier leaves decrypted bytes in user
   space with nothing left on the fd, and an edge-triggered epoll has no
   reason to wake again — the connection hangs holding its own answer.

   WANT_WRITE is deliberately not :AGAIN, and comes back as :WANT-WRITE. It
   means the SSL wants to send before it can read — a renegotiation or a
   post-handshake message — and what it asks for is another SSL_READ once
   the socket is *writable*. Answered :AGAIN, it would park the connection
   waiting for a readability event that is not coming. CONNECTION-READ-
   AVAILABLE reports it upward, and HANDLE-OUTBOUND-READ arms writability
   through INVERT-INTEREST and re-issues the same read when it fires:
   the state says which operation is in flight, so the retry is the read
   and not a write.

   Everything else defers to SSL-READ-EOF-OR-RAISE, with the error code
   passed along, so the four-way reading of SSL_ERROR_SYSCALL stays in one
   place and this function cannot drift from the blocking path's idea of
   what a clean end of stream is."
  (lambda (buffer start max-bytes)
    ;; The retry loop is here to keep a shared classifier's contract
    ;; total, not because EINTR is expected on this path -- these sockets
    ;; are non-blocking and answer EAGAIN instead. But
    ;; SSL-READ-EOF-OR-RAISE can answer :RETRY, and NB-READ's contract has
    ;; no such value: leaking it would reach CONNECTION-READ-AVAILABLE as
    ;; an unrecognised verdict, a worse failure than any raise. Consuming
    ;; it here costs one loop and cannot be wrong.
    (sb-sys:with-pinned-objects (buffer)
      (call-retrying-eintr
       (lambda ()
         (let* ((n (%ssl-read ssl
                              (sb-sys:sap+ (sb-sys:vector-sap buffer) start)
                              max-bytes))
                ;; Before SSL_get_error, which can set errno itself.
                (errno (if (> n 0) 0 (get-errno))))
           (if (> n 0)
               n
               (let ((err (%ssl-get-error ssl n)))
                 (cond
                   ((= err +ssl-error-want-read+) :again)
                   ;; The state machine can express this: the caller
                   ;; arms writability and re-issues the read. It must be
                   ;; the read -- retrying as a write is a protocol error
                   ;; that surfaces looking like a broken peer.
                   ((= err +ssl-error-want-write+) :want-write)
                   (t (ssl-read-eof-or-raise ssl n errno err)))))))))))

(defun ssl-byte-reader (ssl)
  "Byte source over SSL for STREAM-READER: fill BUF, answer with the
   count, :EOF on a benign close, or raise.

   The classification lives here rather than at the call site because a
   caller supplying its own source has no SSL pointer to hand
   SSL-READ-EOF-OR-RAISE — and that function's four-way reading of
   SSL_ERROR_SYSCALL is not something a second site should restate.

   The raise is load-bearing rather than incidental: READER-FILL treats
   only 0 as end of stream, so answering :EOF for a reset mid-body would
   deliver a truncated response as a clean one."
  (lambda (buf len)
    ;; Pinned outside the retry loop: a re-issued read must present the
    ;; same address, and this is the blocking path, which is the one that
    ;; can be interrupted.
    (sb-sys:with-pinned-objects (buf)
      (call-retrying-eintr
       (lambda ()
         (let* ((n (%ssl-read ssl (sb-sys:vector-sap buf) len))
                ;; Sampled before SSL-READ-EOF-OR-RAISE asks SSL_get_error.
                (errno (if (> n 0) 0 (get-errno))))
           (if (> n 0)
               n
               ;; :EOF for a benign close, :RETRY for an interrupted call,
               ;; a raise for everything else. SSL_ERROR_SYSCALL conflates
               ;; several conditions and only one is an ordinary end of
               ;; stream.
               (ssl-blocking-read-eof-or-raise ssl n errno))))))))

(sb-alien:define-alien-routine ("EVP_MD_CTX_new" %evp-md-ctx-new) (* t))

(sb-alien:define-alien-routine ("EVP_MD_CTX_free" %evp-md-ctx-free) sb-alien:void
  (ctx (* t)))

(sb-alien:define-alien-routine ("EVP_sha1"   %evp-sha1)   (* t))
(sb-alien:define-alien-routine ("EVP_sha256" %evp-sha256) (* t))

(sb-alien:define-alien-routine ("EVP_DigestInit_ex" %evp-digest-init-ex)
    sb-alien:int
  (ctx  (* t))
  (md   (* t))
  (impl (* t)))

(sb-alien:define-alien-routine ("EVP_DigestUpdate" %evp-digest-update)
    sb-alien:int
  (ctx  (* t))
  (data (* t))
  (len  sb-alien:unsigned-long))

(sb-alien:define-alien-routine ("EVP_DigestFinal_ex" %evp-digest-final-ex)
    sb-alien:int
  (ctx    (* t))
  (md     (* t))
  (outlen (* t)))

;;; ---------------------------------------------------------------------------
;;; FFI bindings (ECDSA verify via EVP_PKEY)
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-routine ("d2i_PUBKEY" %d2i-pubkey) (* t)
  (a      (* t))
  (pp     (* t))
  (length sb-alien:long))

(sb-alien:define-alien-routine ("EVP_PKEY_free" %evp-pkey-free) sb-alien:void
  (pkey (* t)))

(sb-alien:define-alien-routine ("EVP_PKEY_CTX_new" %evp-pkey-ctx-new) (* t)
  (pkey   (* t))
  (engine (* t)))

(sb-alien:define-alien-routine ("EVP_PKEY_CTX_free" %evp-pkey-ctx-free)
    sb-alien:void
  (ctx (* t)))

(sb-alien:define-alien-routine ("EVP_PKEY_verify_init" %evp-pkey-verify-init)
    sb-alien:int
  (ctx (* t)))

(sb-alien:define-alien-routine ("EVP_PKEY_verify" %evp-pkey-verify) sb-alien:int
  (ctx    (* t))
  (sig    (* t))
  (siglen sb-alien:unsigned-long)
  (tbs    (* t))
  (tbslen sb-alien:unsigned-long))

;;; ---------------------------------------------------------------------------
;;; SHA via EVP_MD_CTX
;;; ---------------------------------------------------------------------------

(defun %libssl-digest (evp-md data out-len caller)
  "Compute a digest via OpenSSL's EVP interface. EVP-MD is the alien
   pointer returned by %EVP-SHA1 or %EVP-SHA256. DATA is the input, taken
   through OCTETS-ARGUMENT on CALLER's behalf before its address is handed
   to EVP_DigestUpdate: VECTOR-SAP takes any specialized vector, and given
   a character string would hash a prefix of its four-byte-a-character
   storage. OUT-LEN is the expected digest size in bytes (20 for SHA-1, 32
   for SHA-256). Returns a fresh OUT-LEN byte vector."
  (let ((data (octets-argument data caller))
        (ctx (%evp-md-ctx-new)))
    (when (sb-sys:sap= (sb-alien:alien-sap ctx) (sb-sys:int-sap 0))
      (error "EVP_MD_CTX_new failed"))
    (unwind-protect
         (progn
           (unless (= 1 (%evp-digest-init-ex ctx evp-md (sb-sys:int-sap 0)))
             (error "EVP_DigestInit_ex failed"))
           (sb-sys:with-pinned-objects (data)
             (unless (= 1 (%evp-digest-update ctx
                                              (sb-sys:vector-sap data)
                                              (length data)))
               (error "EVP_DigestUpdate failed")))
           (let ((out (make-array out-len :element-type '(unsigned-byte 8))))
             (sb-sys:with-pinned-objects (out)
               ;; NULL out-len argument = skip writing the length back;
               ;; we already know the size for a fixed-digest algorithm.
               (unless (= 1 (%evp-digest-final-ex
                             ctx
                             (sb-sys:vector-sap out)
                             (sb-sys:int-sap 0)))
                 (error "EVP_DigestFinal_ex failed")))
             out))
      (%evp-md-ctx-free ctx))))

(defun sha1-libssl (data)
  "libssl-accelerated SHA-1. SHA1-LISP's contract, by the same function:
   an (unsigned-byte 8) vector in through OCTETS-ARGUMENT, a 20-byte digest
   out."
  (%libssl-digest (%evp-sha1) data 20 'sha1))

(defun sha256-libssl (data)
  "libssl-accelerated SHA-256. SHA256-LISP's contract, by the same
   function: an (unsigned-byte 8) vector in through OCTETS-ARGUMENT, a
   32-byte digest out."
  (%libssl-digest (%evp-sha256) data 32 'sha256))

;;; ---------------------------------------------------------------------------
;;; ECDSA P-256 verify via d2i_PUBKEY + EVP_PKEY_verify
;;; ---------------------------------------------------------------------------

(defparameter *p256-spki-prefix*
  (make-array 27 :element-type '(unsigned-byte 8)
              :initial-contents '(#x30 #x59 #x30 #x13
                                   #x06 #x07 #x2A #x86 #x48 #xCE #x3D #x02 #x01
                                   #x06 #x08 #x2A #x86 #x48 #xCE #x3D #x03 #x01 #x07
                                   #x03 #x42 #x00 #x04))
  "Fixed 27-byte DER prefix for a NIST P-256 SubjectPublicKeyInfo with
   an uncompressed public-key point. Callers append X (32 bytes) and
   Y (32 bytes) for a total 91-byte SPKI that d2i_PUBKEY parses as an
   EVP_PKEY. Byte map:
     30 59                               ; SEQUENCE, 89 bytes content
       30 13                             ; SEQUENCE, 19 bytes content
         06 07 2A 86 48 CE 3D 02 01      ; OID 1.2.840.10045.2.1 ecPublicKey
         06 08 2A 86 48 CE 3D 03 01 07   ; OID 1.2.840.10045.3.1.7 prime256v1
       03 42                             ; BIT STRING, 66 bytes content
         00                              ; 0 unused bits
         04                              ; uncompressed point marker
         (caller appends 32-byte X, 32-byte Y)")

(defun build-p256-spki (x y)
  "Assemble a 91-byte DER SubjectPublicKeyInfo for a P-256 public key
   from raw 32-byte X and Y coordinates. Fresh byte vector each call."
  (let ((out (make-array 91 :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace out *p256-spki-prefix*)
    (replace out x :start1 27 :end1 59)
    (replace out y :start1 59 :end1 91)
    out))

(defun %der-integer-bounds (sig-bytes offset)
  "Return (values START LEN PAD-P) for the minimal DER INTEGER
   encoding of the 32-byte big-endian value at SIG-BYTES[OFFSET..OFFSET+32).
   Strips leading zeros per X.690 8.3.2 and adds a 0x00 pad when
   the first significant byte has bit 7 set (sign preservation)."
  (let ((start offset)
        (end (+ offset 32)))
    ;; Strip leading zeros, keep at least one byte
    (loop while (and (< (1+ start) end)
                     (zerop (aref sig-bytes start)))
          do (incf start))
    (let* ((pad (logbitp 7 (aref sig-bytes start)))
           (raw-len (- end start))
           (len (if pad (1+ raw-len) raw-len)))
      (values start len pad))))

(defun der-encode-ecdsa-signature (sig-bytes)
  "DER-encode a raw 64-byte ECDSA signature (r || s) as a minimal
   ASN.1 SEQUENCE { INTEGER r, INTEGER s }. Strips leading zeros
   and adds sign-preservation padding per X.690 8.3.2."
  (multiple-value-bind (r-start r-len r-pad) (%der-integer-bounds sig-bytes 0)
    (multiple-value-bind (s-start s-len s-pad) (%der-integer-bounds sig-bytes 32)
      (let* ((content-len (+ 2 r-len 2 s-len))
             (out (make-array (+ 2 content-len) :element-type '(unsigned-byte 8)))
             (pos 0))
        (setf (aref out pos) #x30) (incf pos)         ; SEQUENCE tag
        (setf (aref out pos) content-len) (incf pos)   ; SEQUENCE length
        ;; r
        (setf (aref out pos) #x02) (incf pos)          ; INTEGER tag
        (setf (aref out pos) r-len) (incf pos)         ; r length
        (when r-pad (setf (aref out pos) #x00) (incf pos))
        (replace out sig-bytes :start1 pos :start2 r-start :end2 32)
        (incf pos (- 32 r-start))
        ;; s
        (setf (aref out pos) #x02) (incf pos)          ; INTEGER tag
        (setf (aref out pos) s-len) (incf pos)         ; s length
        (when s-pad (setf (aref out pos) #x00) (incf pos))
        (replace out sig-bytes :start1 pos :start2 s-start :end2 64)
        out))))

(defun ecdsa-verify-p256-libssl (hash sig-bytes pubkey-x pubkey-y)
  "libssl-accelerated ECDSA P-256 signature verification. Matches
   ECDSA-VERIFY-P256-LISP's contract — all inputs are (unsigned-byte 8)
   vectors, taken through OCTETS-ARGUMENT, and an argument of another
   type signals; returns T on valid, NIL on any failure to verify. Builds
   a DER SubjectPublicKeyInfo from the raw (X, Y) coordinates, parses it
   to an EVP_PKEY via d2i_PUBKEY, DER-encodes the raw r||s signature,
   then calls EVP_PKEY_verify. Cleanup via unwind-protect regardless of
   path.
   OpenSSL handles r/s range and invalid-curve point rejection
   internally, so those checks are not duplicated here. Both (r, s)
   and (r, n-s) are accepted — RFC 7515 / 7518 do not mandate low-S.

   All four length gates are here because the contract line above is
   load-bearing: TLS.LISP swaps this into ECDSA-VERIFY-P256's function
   cell at load time, so on a libssl machine this *is* the verifier, and
   a gate that exists on only one of the two is a gate that most
   deployments do not have."
  ;; The type contract first, as on the pure-Lisp side: HASH is handed to
  ;; OpenSSL by address, and a character string there would be read as a
  ;; prefix of its four-byte-a-character storage. See OCTETS-ARGUMENT.
  (setf hash      (octets-argument hash 'ecdsa-verify-p256)
        sig-bytes (octets-argument sig-bytes 'ecdsa-verify-p256)
        pubkey-x  (octets-argument pubkey-x 'ecdsa-verify-p256)
        pubkey-y  (octets-argument pubkey-y 'ecdsa-verify-p256))
  ;; HASH is gated for the reason the pure-Lisp path gives at length: a
  ;; digest shorter than 32 bytes is a smaller integer, which is the same
  ;; thing as left-padding it into a different message. OpenSSL takes it
  ;; without complaint — EVP_PKEY_verify does not know what length of
  ;; digest the caller meant — so the refusal has to be here. JWT, the one
  ;; caller, always passes 32 bytes; the gate keeps the two
  ;; implementations answering alike.
  (unless (= (length hash) 32)
    (return-from ecdsa-verify-p256-libssl nil))
  ;; Length-gate like the pure-Lisp path. DER-ENCODE-ECDSA-SIGNATURE
  ;; reads bytes 0..63 from sig-bytes unconditionally, so anything
  ;; other than a 64-byte input must be rejected here before the
  ;; DER builder sees it — otherwise an 80-byte signature would be
  ;; silently truncated to the first 64 bytes and verified against
  ;; whatever that prefix happened to decode to.
  (unless (= (length sig-bytes) 64)
    (return-from ecdsa-verify-p256-libssl nil))
  (unless (and (= (length pubkey-x) 32) (= (length pubkey-y) 32))
    (return-from ecdsa-verify-p256-libssl nil))
  (let ((spki (build-p256-spki pubkey-x pubkey-y))
        (sig-der (der-encode-ecdsa-signature sig-bytes))
        (pkey nil)
        (ctx nil))
    (unwind-protect
         (block verify
           (sb-sys:with-pinned-objects (spki sig-der hash)
             ;; d2i_PUBKEY wants `const unsigned char **` — a pointer to
             ;; a pointer. We allocate PP on the alien stack, seed it
             ;; with the SAP of the SPKI buffer, and pass its address.
             (sb-alien:with-alien ((pp (* t)))
               (setf pp (sb-alien:sap-alien (sb-sys:vector-sap spki) (* t)))
               (setf pkey (%d2i-pubkey (sb-sys:int-sap 0)
                                        (sb-alien:addr pp)
                                        (length spki))))
             (when (sb-sys:sap= (sb-alien:alien-sap pkey) (sb-sys:int-sap 0))
               (setf pkey nil)
               (return-from verify nil))
             (setf ctx (%evp-pkey-ctx-new pkey (sb-sys:int-sap 0)))
             (when (sb-sys:sap= (sb-alien:alien-sap ctx) (sb-sys:int-sap 0))
               (setf ctx nil)
               (return-from verify nil))
             (unless (= 1 (%evp-pkey-verify-init ctx))
               (return-from verify nil))
             (= 1 (%evp-pkey-verify ctx
                                    (sb-sys:vector-sap sig-der)
                                    (length sig-der)
                                    (sb-sys:vector-sap hash)
                                    (length hash)))))
      (when ctx  (%evp-pkey-ctx-free ctx))
      (when pkey (%evp-pkey-free pkey)))))

;;; ---------------------------------------------------------------------------
;;; Registration — hook into the core framework
;;; ---------------------------------------------------------------------------

(eval-when (:load-toplevel :execute)
  ;; Swap the pure-Lisp crypto primitives for libssl-backed versions.
  ;; SHA1-LISP / SHA256-LISP / ECDSA-VERIFY-P256-LISP remain reachable
  ;; internally; TEST-PURE-LISP-CRYPTO uses them to re-verify the
  ;; pure-Lisp paths on a libssl-enabled machine. HMAC-SHA256 is not
  ;; swapped directly — it's pure-Lisp, but its internal SHA-256 calls
  ;; route through the function cell and pick up this swap for free.
  (setf (symbol-function 'sha1)              #'sha1-libssl
        (symbol-function 'sha256)            #'sha256-libssl
        (symbol-function 'ecdsa-verify-p256) #'ecdsa-verify-p256-libssl)
  (log-info "tls: crypto swapped to libssl (sha1, sha256, ecdsa-p256)")
  ;; Registration goes last, after every swap above has returned, so that
  ;; a hook being set means the whole file succeeded and not merely that
  ;; execution reached this form. TLS-LOADED-P reads *HTTPS-STREAM-FN* as
  ;; exactly that signal. Registered before the swaps, a raise from one of
  ;; them (an OpenSSL without EVP_MD_CTX_new, say) would leave TLS
  ;; reporting itself loaded with sha1, sha256 and ecdsa-verify-p256 still
  ;; pure-Lisp. TEST-PURE-LISP-CRYPTO exists to re-verify those on a
  ;; libssl machine, so a half-swap could read as a pass.
  (setf *tls-outbound-setup-fn* #'tls-setup-outbound)
  (setf *https-stream-fn* #'https-fetch-stream)
  (log-info "tls: HTTPS fetch enabled"))
