(in-package :web-skeleton-tests)

;;; ===========================================================================
;;; TLS tests — skipped when web-skeleton-tls is not loaded
;;; ===========================================================================

(defun test-tls ()
  (setf *tests-passed* 0
        *tests-failed* 0
        *failed-names* nil)
  (format t "~%=== TLS Tests ===~%")
  (if (not (tls-loaded-p))
      (progn
        (skip "TLS not loaded")
        (format t "~%0 passed, 0 failed (skipped)~%~%")
        t)
      (progn
        (run-tests
          (test-tls-registration)
          (test-ssl-ctx-init)
          (test-ssl-ctx-a-saved-image-starts-without-it)
          (test-tls-client-ssl)
          (test-tls-end-to-end)
          (test-tls-a-failed-handshake-says-why)
          (test-missing-trust-anchors-hint)
          (test-tls-blocking-read-timeout-is-reported-as-one)
          (test-https-stream-survives-collections)
          (test-tls-ssl-pending)
          (test-tls-connection-write)
          (test-tls-write-retry-after-gc)
          (test-ssl-read-classification)
          (test-port-listening-p)
          (test-ssl-eintr-retry)
          (test-https-fetch-async-e2e)
          (test-https-fetch-on-body-e2e)
          (test-https-on-body-relays-past-the-cap)
          (test-https-close-without-close-notify-ends-the-body)
          (test-https-a-dirty-error-queue-does-not-fail-a-read)
          (test-https-streamed-request-body)
          (test-https-does-not-hold-the-worker))
        (report-suite "TLS")
        (zerop *tests-failed*))))

;;; ---------------------------------------------------------------------------
;;; End-to-end TLS
;;;
;;; The first coverage in this project that puts real TLS bytes on a real
;;; socket, and it exists for one setting in particular. SSL_set1_host is
;;; what makes a certificate be checked for *whose* it is rather than only
;;; for whether a trusted CA signed it; drop it and every certificate any
;;; trusted CA ever issued is accepted for every host. Nothing detects that
;;; from inside the process — the handshake succeeds, the fetch succeeds, and
;;; the only symptom is that a MITM with any valid certificate now works.
;;;
;;; Isolating it needs a certificate that is trusted and wrong. Hence a
;;; generated CA, loaded additively into the shared context, signing two
;;; leaves: one for the name we ask for and one for a name we do not. The
;;; pair is the point. A self-signed certificate would fail for the wrong
;;; reason (untrusted issuer) and would still fail with set1_host removed,
;;; so it proves nothing about the setting.
;;;
;;; openssl s_server is the peer. Writing a TLS server against these
;;; bindings would mean testing this FFI surface with itself, and a bug
;;; common to both sides would cancel out.
;;; ---------------------------------------------------------------------------

(defparameter *tls-fixture-script* "
set -e
mkdir -p \"$1\"
cd \"$1\"
openssl req -x509 -newkey rsa:2048 -nodes -keyout ca.key -out ca.pem -subj /CN=ws-test-ca -days 2 -sha256 >/dev/null 2>&1
for n in right wrong; do
  printf 'subjectAltName=DNS:%s.test\\n' \"$n\" > \"$n.ext\"
  openssl req -newkey rsa:2048 -nodes -keyout \"$n.key\" -out \"$n.csr\" -subj \"/CN=$n.test\" >/dev/null 2>&1
  openssl x509 -req -in \"$n.csr\" -CA ca.pem -CAkey ca.key -CAcreateserial -out \"$n.pem\" -days 2 -sha256 -extfile \"$n.ext\" >/dev/null 2>&1
done
i=0
while [ $i -lt 1024 ]; do printf 'ABCDEFGHIJKLMNOPQRSTUVWXYZ012345ABCDEFGHIJKLMNOPQRSTUVWXYZ012345\\n'; i=$((i+1)); done > body.txt
printf 'TAIL-MARKER\\n' >> body.txt
{ printf 'HTTP/1.0 200 OK\\r\\nContent-Length: %d\\r\\n\\r\\n' \"$(wc -c < body.txt)\"; cat body.txt; } > response.txt
"
  "Generates a CA and two leaves, one per hostname.

   SAN, not CN: modern OpenSSL ignores commonName for hostname
   verification entirely, so a CN-only certificate would fail both cases
   and the pair would prove nothing.

   One command per line, no backslash continuations. A backslash before a
   newline inside a Common Lisp string escapes the newline and is consumed,
   so the shell never receives the continuation and each command silently
   splits in two.")

(defun %pick-free-port ()
  "Bind port 0, read the number, close, return it.

   This is the close-then-rebind race START-SERVER was taught to avoid, and
   it is safe here for a reason that does not generalise: the rebinder is
   openssl s_server, which does not set SO_REUSEPORT, so a collision fails
   its bind loudly instead of silently sharing the port. %WAIT-FOR-ACCEPT
   turns that into a named failure. Do not copy this into the harness."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                               :type :stream :protocol :tcp)))
    (unwind-protect
         (progn (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
                (nth-value 1 (sb-bsd-sockets:socket-name socket)))
      (ignore-errors (sb-bsd-sockets:socket-close socket)))))

(defun %wait-for-accept (port &key (timeout 10))
  "Poll PORT until it accepts a connection. Returns T, or NIL on timeout."
  (let ((deadline (+ (get-internal-real-time)
                     (* timeout internal-time-units-per-second))))
    (loop
      (when (> (get-internal-real-time) deadline) (return nil))
      (let ((s (make-instance 'sb-bsd-sockets:inet-socket
                              :type :stream :protocol :tcp)))
        (handler-case
            (progn (sb-bsd-sockets:socket-connect s #(127 0 0 1) port)
                   (sb-bsd-sockets:socket-close s)
                   (return t))
          (error ()
            (ignore-errors (sb-bsd-sockets:socket-close s))
            (sleep 0.05)))))))

(defun %port-listening-p (port)
  "T when some socket is in LISTEN state on PORT, per /proc/net/tcp and
   /proc/net/tcp6.

   Not %LISTEN-SOCKET-COUNT, for two reasons. That one reads IPv4 only,
   and openssl s_server binds the IPv6 wildcard, so it never appears
   there. And it counts distinct inodes because its caller is asking how
   many workers joined an SO_REUSEPORT listen group — a harder question
   than this one, which needs only whether the port is up yet. The
   seq_file resume that makes counting delicate is harmless here: a row
   skipped on one pass is read on the next poll.

   Field 1 is LOCAL_ADDRESS as HEXIP:HEXPORT, field 3 is the state, and
   0A is TCP_LISTEN."
  (let ((hex (format nil "~4,'0X" port)))
    (dolist (path '("/proc/net/tcp" "/proc/net/tcp6") nil)
      (with-open-file (in path :if-does-not-exist nil)
        (when in
          (read-line in nil nil)          ; column header
          (loop for line = (read-line in nil nil)
                while line
                do (let ((fields (%split-ws line)))
                     (when (>= (length fields) 4)
                       (let* ((local (second fields))
                              (colon (position #\: local)))
                         (when (and colon
                                    (string= (fourth fields) "0A")
                                    (string= hex local :start2 (1+ colon)))
                           (return-from %port-listening-p t)))))))))))

(defun %wait-for-listener (port &key (timeout 10))
  "Poll the kernel's listen table until PORT has a listening socket.
   Returns T, or NIL on timeout.

   The readiness check for a peer that must not be probed. %WAIT-FOR-ACCEPT
   answers the same question by connecting, which relay mode cannot afford:
   s_server -naccept 1 serves exactly one connection, so the probe spends
   the connection the test came for.

   Sleeping a fixed interval instead makes the test a race. The framework's
   own outbound dial does not retry — %TLS-CONNECT-RETRYING is the test
   client's lever, not the event loop's — so a fetch that beats s_server's
   bind gets ECONNREFUSED, and it surfaces as a 502 from the relay rather
   than as anything naming the fixture. Reading /proc/net/tcp asks whether
   the socket is listening without touching it."
  (let ((deadline (+ (get-internal-real-time)
                     (* timeout internal-time-units-per-second))))
    (loop
      (when (%port-listening-p port) (return t))
      (when (> (get-internal-real-time) deadline) (return nil))
      (sleep 0.05))))

(defvar *tls-peer-process* nil
  "The s_server process, bound inside %CALL-WITH-TLS-PEER. A special rather
   than another parameter on FN, so the one test that needs to signal the
   peer can reach it without every other call site growing an argument it
   ignores.")

(defun %call-with-tls-peer (dir leaf fn &key relay-file)
  "Run openssl s_server in DIR presenting LEAF's certificate, call FN with
   the port, then stop it. FN gets NIL if the server never came up.

   With no RELAY-FILE it runs -www, whose canned status page is a few
   hundred bytes. RELAY-FILE instead feeds a file on s_server's stdin,
   which relay mode sends to the client as-is — the way to arrange a
   response bigger than one TLS record, and bigger than the read buffer.

   Relay mode runs non-blocking, -nbio. Blocking, s_server can stop for
   good after its first record on a loaded host, held in a read on the
   socket waiting for a record from a client that sends none, and the rest
   of the file is never relayed. Non-blocking, that read gives up at once
   and the relay goes on.

   Not -HTTP, which looks like the obvious way to serve a large file and
   is not: it truncates at around 10 KB against a reader that consumes in
   4 KiB steps driven by epoll, while delivering the whole file to
   s_client. The cause is s_server's, not ours — a clean close_notify
   arrives mid-body — but a fixture that stops early for reasons belonging
   to the fixture cannot support an assertion about our drain loop."
  (let* ((port (%pick-free-port))
         ;; Bare name with :SEARCH T, matching dns.lisp's getent call. The
         ;; fixture script runs openssl through /bin/sh and so resolves it
         ;; via PATH; hardcoding /usr/bin/openssl here would make the two
         ;; halves disagree about where openssl is on any machine that keeps
         ;; it elsewhere — Homebrew, Nix, /usr/local in a slim image. Cert
         ;; generation would succeed, the peer would not come up, and the
         ;; failure would read as a TLS problem.
         (proc (sb-ext:run-program
                "openssl"
                (append
                 (list "s_server" "-accept" (princ-to-string port)
                       "-cert" (format nil "~a/~a.pem" dir leaf)
                       "-key"  (format nil "~a/~a.key" dir leaf)
                       "-quiet")
                 (if relay-file (list "-naccept" "1" "-nbio") (list "-www")))
                :wait nil :output nil :error nil
                :directory dir :search t
                :input (and relay-file (pathname relay-file)))))
    (unwind-protect
         ;; Relay mode serves exactly one connection, so it cannot be
         ;; probed: a probe that connects consumes the connection the test
         ;; needs and s_server exits before the test arrives. The port goes
         ;; through unprobed and %TLS-CONNECT-RETRYING is the readiness
         ;; check instead.
         (let ((*tls-peer-process* proc))
           (funcall fn (if relay-file port (and (%wait-for-accept port) port))))
      (ignore-errors (sb-ext:process-kill proc 15))
      (ignore-errors (sb-ext:process-wait proc)))))

(defun %tls-connect-retrying (host port &key (attempts 60))
  "TLS-CONNECT, retrying while the peer is still coming up.

   Needed because the relay-mode peer cannot be probed for readiness
   without spending the one connection it will serve. Retrying the real
   connect asks the same question without consuming the answer."
  (loop for i from 1 to attempts
        do (handler-case
               (return (funcall (tls-sym "TLS-CONNECT") host port))
             (error (e)
               (when (= i attempts) (error e))
               (sleep 0.05)))))

(defun test-tls-end-to-end ()
  "A real handshake against a real peer, and a trusted-but-wrong
   certificate rejected.

   The second assertion is the one with no substitute. It is the only check
   in this project that would notice SSL_set1_host going missing, and the
   failure it guards against is silent by construction: without it the
   handshake succeeds, the response arrives, and nothing anywhere reports
   that the certificate was issued for somebody else.

   DNS is overridden rather than mocked around, because https:// to an IP
   literal is refused by design — the certificate has to be checked against
   a name, so the test needs one. A LET suffices: TLS-CONNECT is blocking
   and reads this special on this thread."
  (format t "~%TLS end to end~%")
  (let ((dir (scratch-path "ws-tls")))
    (unwind-protect
         (progn
           (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                               :wait t :output nil :error nil)
           (unless (probe-file (format nil "~a/right.pem" dir))
             (check "tls e2e: fixture certificates generated" nil t)
             (return-from test-tls-end-to-end))
           ;; Additive: the system roots stay trusted, this CA joins them.
           (check "tls e2e: test CA loaded into the shared context"
                  (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                           (funcall (tls-sym "ENSURE-SSL-CTX"))
                           (format nil "~a/ca.pem" dir)
                           nil)
                  1)
           (let ((web-skeleton::*dns-resolve-blocking-fn*
                   (lambda (host)
                     (declare (ignore host))
                     (values #(127 0 0 1) :inet))))
             ;; Right name: the handshake completes and the shared line
             ;; reader reads a real TLS response off a real socket, which is
             ;; the first time it has done so in this suite.
             (%call-with-tls-peer
              dir "right"
              (lambda (port)
                (check "tls e2e: peer came up (right name)" (not (null port)) t)
                (when port
                  (multiple-value-bind (ssl socket)
                      (funcall (tls-sym "TLS-CONNECT") "right.test" port)
                    (unwind-protect
                         (let ((lines nil))
                           (funcall (tls-sym "TLS-WRITE-ALL") ssl
                                    (web-skeleton::build-outbound-request
                                     :GET "right.test" "/" :scheme :https
                                     :port port))
                           (check "tls e2e: shared reader reads a real TLS response"
                                  (web-skeleton::stream-response-lines
                                   nil (lambda (l) (push l lines))
                                   :read-fn (funcall (tls-sym "SSL-BYTE-READER")
                                                     ssl))
                                  200))
                      (ignore-errors
                       (funcall (tls-sym "TLS-CLOSE") ssl socket)))))))
              ;; WANT_READ becomes :AGAIN, asserted on its own because the
              ;; large-response test never reaches it: a peer that sends
              ;; everything and closes ends the drain on close_notify, so
              ;; the mapping is invisible there — removing it changed
              ;; nothing in a full suite run. Here nothing has been
              ;; requested yet, so the socket is genuinely empty and
              ;; SSL_read has no answer but "not yet".
              (%call-with-tls-peer
               dir "right"
               (lambda (port)
                 (check "tls e2e: peer came up (want-read)" (not (null port)) t)
                 (when port
                   (multiple-value-bind (ssl socket)
                       (funcall (tls-sym "TLS-CONNECT") "right.test" port)
                     (unwind-protect
                          (let ((fd (web-skeleton::socket-fd socket))
                                (buf (make-array 4096
                                                 :element-type '(unsigned-byte 8))))
                            (web-skeleton::set-nonblocking fd)
                            ;; The subject raises as readily as it answers,
                            ;; so a raise is converted into a value the CHECK
                            ;; can report. Uncaught, it ends the run
                            ;; mid-file: no failure list, no totals, and 35
                            ;; later assertions never execute — which makes
                            ;; this detector unreadable by the full-list
                            ;; discipline every revert here is read under.
                            ;; Same handler-case, same reason, as the parity
                            ;; arm in test-properties.lisp.
                            (check "tls e2e: an empty TLS socket answers :again"
                                   (handler-case
                                       (funcall
                                        (funcall (tls-sym "SSL-CONNECTION-READER")
                                                 ssl)
                                        buf 0 4096)
                                     (error (e) (princ-to-string e)))
                                   :again))
                      (ignore-errors
                       (funcall (tls-sym "TLS-CLOSE") ssl socket)))))))
             ;; Wrong name, same CA. Trusted issuer, wrong subject.
             (%call-with-tls-peer
              dir "wrong"
              (lambda (port)
                (check "tls e2e: peer came up (wrong name)" (not (null port)) t)
                (when port
                  (check-error
                   "tls e2e: a trusted certificate for another host is refused"
                   (funcall (tls-sym "TLS-CONNECT") "right.test" port)))))))
      (ignore-errors
       (sb-ext:run-program "/bin/rm" (list "-rf" dir) :wait t
                                                      :output nil :error nil)))))

(defparameter *tls-stranger-fixture-script* "
set -e
mkdir -p \"$1\"
cd \"$1\"
openssl req -x509 -newkey rsa:2048 -nodes -keyout ca.key -out ca.pem -subj /CN=ws-test-ca-nobody-trusts -days 2 -sha256 >/dev/null 2>&1
printf 'subjectAltName=DNS:right.test\\n' > right.ext
openssl req -newkey rsa:2048 -nodes -keyout right.key -out right.csr -subj /CN=right.test >/dev/null 2>&1
openssl x509 -req -in right.csr -CA ca.pem -CAkey ca.key -CAcreateserial -out right.pem -days 2 -sha256 -extfile right.ext >/dev/null 2>&1
"
  "Generates a leaf for right.test under a CA that no test loads into the
   shared context.

   The CA is named apart from *TLS-FIXTURE-SCRIPT*'s. The shared context
   keeps every CA a test has loaded, each named ws-test-ca, and an issuer
   found there by name and refused by its key is another failure than an
   issuer not found.")

(defun test-tls-a-failed-handshake-says-why ()
  "A handshake that fails is raised with OpenSSL's reason for it, where
   SSL_get_error's answer, 1 for nearly every one of them, is all it would
   otherwise say. A certificate that does not verify names the check that
   refused it, by its text and its number, and a peer that is not speaking
   TLS names what was made of its bytes.

   Three peers: s_server presenting a leaf whose issuer nothing here
   trusts, s_server presenting a leaf the fixture's CA issued for another
   host, and a listener that answers in plain HTTP. Each is met twice, by
   the blocking TLS-CONNECT and by SSL-HANDSHAKE-STEPPER, the event loop's,
   which is run here on a blocking socket so that a call takes the
   handshake to its end.

   MISSING-TRUST-ANCHORS-HINT ends the first reason when this host has no
   certificate authority where OpenSSL looks for one, and on no other. The
   expected text asks the same question, so the check holds on a host with
   a CA bundle and on one without.

   The hint is a look at the filesystem, made on the thread the handshake
   failed on, so its calls are counted: one for each handshake that failed
   for want of an issuer, which a missing store can cause, and none for a
   certificate issued to another host, which it cannot."
  (format t "~%TLS: a failed handshake says why~%")
  (let ((dir (scratch-path "ws-tls"))
        (stranger (scratch-path "ws-tls-stranger"))
        (hints 0))
    (labels ((blocking (port)
               ;; What TLS-CONNECT raises for the peer on PORT.
               (let ((web-skeleton::*dns-resolve-blocking-fn*
                       (lambda (host)
                         (declare (ignore host))
                         (values #(127 0 0 1) :inet))))
                 (handler-case
                     (multiple-value-bind (ssl socket)
                         (funcall (tls-sym "TLS-CONNECT") "right.test" port)
                       (funcall (tls-sym "TLS-CLOSE") ssl socket)
                       :connected)
                   (error (e) (princ-to-string e)))))
             (stepped (port)
               ;; What the event loop's handshake step raises for it.
               (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                                            :type :stream :protocol :tcp))
                     (ssl nil))
                 (unwind-protect
                      (handler-case
                          (progn
                            (sb-bsd-sockets:socket-connect socket #(127 0 0 1) port)
                            (setf ssl (funcall
                                       (tls-sym "TLS-CLIENT-SSL") "right.test"
                                       (sb-bsd-sockets:socket-file-descriptor
                                        socket)))
                            (loop with step = (funcall
                                               (tls-sym "SSL-HANDSHAKE-STEPPER")
                                               ssl)
                                  repeat 100
                                  when (eq (funcall step) :done)
                                    return :connected
                                  finally (return :unfinished)))
                        (error (e) (princ-to-string e)))
                   (when ssl
                     (ignore-errors (funcall (tls-sym "%SSL-FREE") ssl)))
                   (ignore-errors (sb-bsd-sockets:socket-close socket)))))
             (kind (outcome)
               ;; Which of HANDSHAKE-FAILURE-REASON's arms OUTCOME's reason
               ;; came from, :BARE-CODE being the arm with nothing to say.
               (let* ((mark "SSL_connect failed: ")
                      (at (and (stringp outcome) (search mark outcome)))
                      (reason (and at (subseq outcome (+ at (length mark))))))
                 (flet ((begins (prefix)
                          (eql 0 (search prefix reason))))
                   (cond ((null reason) outcome)
                         ((begins "certificate verification failed: ")
                          :certificate)
                         ((begins "transport error ") :transport)
                         ((begins "the peer closed ") :closed)
                         ((begins "error ") :bare-code)
                         (t :protocol))))))
      (unwind-protect
           (progn
             (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                                 :wait t :output nil :error nil)
             (sb-ext:run-program "/bin/sh"
                                 (list "-c" *tls-stranger-fixture-script* "sh"
                                       stranger)
                                 :wait t :output nil :error nil)
             (unless (and (probe-file (format nil "~a/wrong.pem" dir))
                          (probe-file (format nil "~a/right.pem" stranger)))
               (check "handshake reason: fixture certificates generated" nil t)
               (return-from test-tls-a-failed-handshake-says-why))
             (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                      (funcall (tls-sym "ENSURE-SSL-CTX"))
                      (format nil "~a/ca.pem" dir)
                      nil)
             (sb-int:encapsulate (tls-sym "MISSING-TRUST-ANCHORS-HINT") 'counted
                                 (lambda (real file directories)
                                   (incf hints)
                                   (funcall real file directories)))
             ;; An issuer nothing trusts.
             (%call-with-tls-peer
              stranger "right"
              (lambda (port)
                (check "handshake reason: peer came up (unknown issuer)"
                       (not (null port)) t)
                (when port
                  (let ((reason
                          (format nil "SSL_connect failed: certificate ~
                                       verification failed: unable to get ~
                                       local issuer certificate (verify ~
                                       error 20)~@[. ~a~]"
                                  (multiple-value-call
                                      (tls-sym "MISSING-TRUST-ANCHORS-HINT")
                                    (funcall (tls-sym "TRUST-ANCHOR-PLACES"))))))
                    (setf hints 0)
                    (check "handshake reason: an unknown issuer, from TLS-CONNECT"
                           (blocking port)
                           (format nil "tls-connect right.test:~d failed: ~a"
                                   port reason))
                    (check "handshake reason: an unknown issuer, from the stepper"
                           (stepped port) reason)
                    (check "handshake reason: the CA store was looked for after each"
                           hints 2)))))
             ;; A trusted issuer, and a certificate for somebody else.
             (%call-with-tls-peer
              dir "wrong"
              (lambda (port)
                (check "handshake reason: peer came up (another host's)"
                       (not (null port)) t)
                (when port
                  (flet ((says-mismatch (outcome)
                           (list (kind outcome)
                                 (and (stringp outcome)
                                      (search "hostname mismatch (verify error 62)"
                                              outcome :test #'char-equal)
                                      t))))
                    (setf hints 0)
                    (check "handshake reason: another host's certificate, from TLS-CONNECT"
                           (says-mismatch (blocking port)) '(:certificate t))
                    (check "handshake reason: another host's certificate, from the stepper"
                           (says-mismatch (stepped port)) '(:certificate t))
                    (check "handshake reason: and the CA store was looked for after neither"
                           hints 0)))))
             ;; A peer that answers in plain HTTP, once for each path: the
             ;; listener takes one connection.
             (dolist (path (list (cons "TLS-CONNECT" #'blocking)
                                 (cons "the stepper" #'stepped)))
               (%call-with-scripted-upstream
                (list (crlf "HTTP/1.1 400 Bad Request" "Connection: close") 2)
                (lambda (port)
                  (check (format nil "handshake reason: a peer not speaking TLS, from ~a"
                                 (car path))
                         (kind (funcall (cdr path) port))
                         :protocol))
                :read-request nil)))
        (ignore-errors
         (sb-int:unencapsulate (tls-sym "MISSING-TRUST-ANCHORS-HINT") 'counted))
        (ignore-errors
         (sb-ext:run-program "/bin/rm" (list "-rf" dir stranger) :wait t
                                                                  :output nil
                                                                  :error nil))))))

(defun test-missing-trust-anchors-hint ()
  "MISSING-TRUST-ANCHORS-HINT says that no certificate authority was found
   exactly when the file is absent, empty or a link to nothing, and no
   directory holds a certificate under a hashed name. It names the places
   it looked and the two variables that would point OpenSSL elsewhere.

   This is how a failed handshake on an image with no CA bundle comes to
   say so. The places are handed in, a scratch directory's, since the ones
   a process really has are fixed when it starts."
  (format t "~%TLS: a host with no CA certificates is told so~%")
  (let* ((root (scratch-path "ws-anchors" "/"))
         (bundle (format nil "~abundle/cert.pem" root))
         (empty (format nil "~aempty" root))
         (unhashed (format nil "~aunhashed" root))
         (hashed (format nil "~ahashed" root))
         (absent (format nil "~aabsent" root))
         (hint (tls-sym "MISSING-TRUST-ANCHORS-HINT")))
    (flet ((touch (path)
             (ensure-directories-exist path)
             (with-open-file (out path :direction :output :if-exists :supersede)
               (write-line "placeholder" out))))
      (unwind-protect
           (progn
             (touch bundle)
             (ensure-directories-exist (format nil "~a/" empty))
             (touch (format nil "~a/ca-certificates.crt" unhashed))
             (touch (format nil "~a/4a6481c9.0" hashed))
             (check "anchors: colons separate the directories, and empty names are dropped"
                    (list (funcall (tls-sym "COLON-SEPARATED") "/a:/b/c")
                          (funcall (tls-sym "COLON-SEPARATED") "/a")
                          (funcall (tls-sym "COLON-SEPARATED") ":/a::/b:")
                          (funcall (tls-sym "COLON-SEPARATED") ""))
                    '(("/a" "/b/c") ("/a") ("/a" "/b") nil))
             (check "anchors: no file and no directory is none found, and the hint says where and what to set"
                    (funcall hint absent (list absent))
                    (format nil "No CA certificates were found at ~a or in ~a: ~
                                 install a CA bundle (ca-certificates), or ~
                                 point SSL_CERT_FILE or SSL_CERT_DIR at one"
                            absent absent))
             (check "anchors: an empty directory holds none, nor one of files not named by a hash"
                    (and (funcall hint absent (list empty unhashed)) t)
                    t)
             (check "anchors: the hint lists every directory it looked in"
                    (and (search (format nil " or in ~a, ~a: " empty unhashed)
                                 (funcall hint absent (list empty unhashed)))
                         t)
                    t)
             (check "anchors: with no directory to look in, only the file is named"
                    (and (search (format nil " found at ~a: " absent)
                                 (funcall hint absent nil))
                         t)
                    t)
             (check "anchors: a file that exists is one found, and there is no hint"
                    (funcall hint bundle (list absent)) nil)
             ;; As a host is left where OpenSSL's package brings the file as
             ;; a link to a bundle that another package would have brought.
             (let ((link (format nil "~alink/cert.pem" root))
                   (hollow (format nil "~ahollow/cert.pem" root)))
               (ensure-directories-exist link)
               (ensure-directories-exist hollow)
               (with-open-file (out hollow :direction :output
                                           :if-exists :supersede)
                 (declare (ignorable out)))
               (check "anchors: a link to a bundle that is not there is none found, nor is an empty file"
                      (list (sb-ext:process-exit-code
                             (sb-ext:run-program
                              "ln" (list "-s" (format nil "~anowhere.crt" root)
                                         link)
                              :search t :wait t :output nil :error nil))
                            (and (funcall hint link nil) t)
                            (and (funcall hint hollow nil) t))
                      '(0 t t)))
             (check "anchors: so is a certificate under a hashed name, in any of the directories"
                    (funcall hint absent (list empty hashed)) nil)
             (multiple-value-bind (file directories)
                 (funcall (tls-sym "TRUST-ANCHOR-PLACES"))
               (check "anchors: this process's own places are a file and a list of directories"
                      (list (stringp file)
                            (and (listp directories)
                                 (every #'stringp directories)))
                      '(t t))))
        (ignore-errors
         (sb-ext:run-program "/bin/rm" (list "-rf" root) :wait t
                                                         :output nil
                                                         :error nil))))))

(defun test-tls-blocking-read-timeout-is-reported-as-one ()
  "HTTP-FETCH-STREAM over https:// to a peer that takes the request and
   never answers gives up after *FETCH-TIMEOUT*, and says it timed out.

   The report is the point as much as the bound. OpenSSL reports a
   blocking socket's receive-timeout expiry as SSL_ERROR_WANT_READ, which
   the shared classifier answers as a caller bug, so unless the blocking
   wrapper calls it the timeout, an operator facing a slow upstream is
   sent to read tls.lisp. The classifier checks assert the pairs they are
   handed; this one provokes the real pair.

   The peer is s_server in relay mode with a stdin that never speaks: it
   completes the handshake, reads the request, and has nothing to relay."
  (format t "~%TLS: a blocking read that times out says so~%")
  (let ((dir (scratch-path "ws-tls")))
    (unwind-protect
         (progn
           (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                               :wait t :output nil :error nil)
           (unless (probe-file (format nil "~a/right.pem" dir))
             (check "tls timeout: fixture certificates generated" nil t)
             (return-from test-tls-blocking-read-timeout-is-reported-as-one))
           (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                    (funcall (tls-sym "ENSURE-SSL-CTX"))
                    (format nil "~a/ca.pem" dir)
                    nil)
           (let* ((port (%pick-free-port))
                  (proc (sb-ext:run-program
                         "openssl"
                         (list "s_server" "-accept" (princ-to-string port)
                               "-cert" (format nil "~a/right.pem" dir)
                               "-key"  (format nil "~a/right.key" dir)
                               "-quiet" "-naccept" "1")
                         :wait nil :output nil :error nil
                         :directory dir :search t :input :stream)))
             (unwind-protect
                  (progn
                    (check "tls timeout: the silent peer is listening"
                           (%wait-for-listener port) t)
                    (let ((web-skeleton::*dns-resolve-blocking-fn*
                            (lambda (host)
                              (declare (ignore host))
                              (values #(127 0 0 1) :inet)))
                          (web-skeleton:*fetch-timeout* 1)
                          (start (get-internal-real-time)))
                      (let ((outcome
                              (handler-case
                                  (http-fetch-stream
                                   :get (format nil "https://right.test:~d/" port)
                                   :on-line #'identity)
                                (error (e) (princ-to-string e))))
                            (secs (/ (float (- (get-internal-real-time) start))
                                     internal-time-units-per-second)))
                        (check "tls timeout: the read was bounded by *fetch-timeout*"
                               (< secs 4.0) t)
                        (check "tls timeout: and reported as a timeout"
                               (and (stringp outcome)
                                    (search "SSL_read: timed out" outcome)
                                    t)
                               t))))
               (ignore-errors (close (sb-ext:process-input proc)))
               (ignore-errors (sb-ext:process-kill proc 15))
               (ignore-errors (sb-ext:process-wait proc)))))
      (ignore-errors
       (sb-ext:run-program "/bin/rm" (list "-rf" dir) :wait t
                                                      :output nil :error nil)))))

(defun test-https-stream-survives-collections ()
  "HTTP-FETCH-STREAM over https:// reads a slow body to its end while
   another thread collects garbage throughout.

   Each collection stops every other thread with a signal, and a blocking
   read carrying SO_RCVTIMEO fails with EINTR when one lands in it, which
   OpenSSL reports with the WANT_READ a receive timeout gets. Taken for
   the timeout, the stream ends at the first collection to land in a
   wait. The peer spaces its lines so that every read waits, and the
   collector runs far more often than the lines arrive, so each wait is
   interrupted many times over.

   The handshake gets the same treatment. The peer is stopped before the
   fetch connects and resumed a moment later, so SSL_connect waits on a
   peer that cannot answer yet, and collections land in that wait too.

   The peer is s_server in relay mode, fed from this process: a head
   framed by the close, then the lines, then the end of its input, which
   it answers with close_notify."
  (format t "~%TLS: a blocking stream outlasts collections on another thread~%")
  (let ((dir (scratch-path "ws-tls"))
        (expected (loop for i below 6 collect (format nil "line ~d" i))))
    (unwind-protect
         (progn
           (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                               :wait t :output nil :error nil)
           (unless (probe-file (format nil "~a/right.pem" dir))
             (check "gc stream: fixture certificates generated" nil t)
             (return-from test-https-stream-survives-collections))
           (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                    (funcall (tls-sym "ENSURE-SSL-CTX"))
                    (format nil "~a/ca.pem" dir)
                    nil)
           (let* ((port (%pick-free-port))
                  (proc (sb-ext:run-program
                         "openssl"
                         (list "s_server" "-accept" (princ-to-string port)
                               "-cert" (format nil "~a/right.pem" dir)
                               "-key"  (format nil "~a/right.key" dir)
                               "-quiet" "-naccept" "1")
                         :wait nil :output nil :error nil
                         :directory dir :search t :input :stream))
                  (stop nil)
                  (threads nil))
             (unwind-protect
                  (progn
                    (check "gc stream: the peer is listening"
                           (%wait-for-listener port) t)
                    ;; Stopped, the peer's kernel still completes the TCP
                    ;; connect, and the ClientHello waits unanswered.
                    (sb-ext:process-kill proc 19)
                    (push (sb-thread:make-thread
                           (lambda ()
                             ;; The peer may be gone early when the fetch
                             ;; fails, and a write into its closed input
                             ;; must not end the run.
                             (ignore-errors
                              (sleep 0.4)
                              (sb-ext:process-kill proc 18)
                              (let ((in (sb-ext:process-input proc)))
                                (format in "HTTP/1.1 200 OK~a~
                                            Connection: close~a~a"
                                        *crlf* *crlf* *crlf*)
                                (finish-output in)
                                (dolist (line expected)
                                  (sleep 0.15)
                                  (write-line line in)
                                  (finish-output in))
                                (close in))))
                           :name "gc-stream-feeder")
                          threads)
                    (push (sb-thread:make-thread
                           (lambda ()
                             (loop until stop
                                   do (sb-ext:gc)
                                      (sleep 0.005)))
                           :name "gc-stream-collector")
                          threads)
                    (let* ((lines nil)
                           (outcome
                             (let ((web-skeleton::*dns-resolve-blocking-fn*
                                     (lambda (host)
                                       (declare (ignore host))
                                       (values #(127 0 0 1) :inet)))
                                   (web-skeleton:*fetch-timeout* 10))
                               (handler-case
                                   (http-fetch-stream
                                    :get (format nil "https://right.test:~d/" port)
                                    :on-line (lambda (line) (push line lines)))
                                 (error (e) (princ-to-string e))))))
                      (check "gc stream: the stream ended with its status"
                             outcome 200)
                      (check "gc stream: and delivered every line"
                             (reverse lines) expected)))
               (setf stop t)
               (ignore-errors (sb-ext:process-kill proc 18))
               (dolist (thread threads)
                 (ignore-errors (sb-thread:join-thread thread :timeout 5)))
               (ignore-errors (close (sb-ext:process-input proc)))
               (ignore-errors (sb-ext:process-kill proc 15))
               (ignore-errors (sb-ext:process-wait proc)))))
      (ignore-errors
       (sb-ext:run-program "/bin/rm" (list "-rf" dir) :wait t
                                                      :output nil :error nil)))))

(defun test-tls-ssl-pending ()
  "A TLS response far larger than the read buffer arrives complete, through
   CONNECTION-READ-AVAILABLE over an SSL byte source, driven only by
   edge-triggered epoll.

   This is the trap most likely to bite, and it is a test here rather than
   an argument. SSL_read returns at most one record
   per call and hands back already-decrypted bytes before it touches the
   socket. Consume part of a record and the remainder sits in OpenSSL's
   buffer with nothing left on the fd, so an edge-triggered epoll has no
   transition to report and never fires again. The connection then hangs
   holding its own answer.

   The shape of the assertion is what makes it a test of that and not of
   something easier. Reads are driven exclusively from EPOLL-WAIT, and the
   loop stops the moment epoll goes quiet. A drain that leaves bytes inside
   OpenSSL therefore loses them for good, exactly as it would in the event
   loop, and the body comes up short. Calling CONNECTION-READ-AVAILABLE in a
   plain loop instead would find those bytes on the next call and pass
   against the bug.

   64 KiB of body, against a 4 KiB starting buffer: OpenSSL sends bulk data
   in records up to 16 KiB, so most SSL_read calls here return a partial
   record and leave the rest pending. One record larger than one buffer is
   the condition; this arranges several."
  (format t "~%TLS SSL_pending discipline~%")
  (let ((dir (scratch-path "ws-tls")))
    (unwind-protect
         (progn
           (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                               :wait t :output nil :error nil)
           (unless (probe-file (format nil "~a/response.txt" dir))
             (check "ssl-pending: fixture generated" nil t)
             (return-from test-tls-ssl-pending))
           (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                    (funcall (tls-sym "ENSURE-SSL-CTX"))
                    (format nil "~a/ca.pem" dir) nil)
           (let ((web-skeleton::*dns-resolve-blocking-fn*
                   (lambda (host) (declare (ignore host))
                     (values #(127 0 0 1) :inet)))
                 (expected (with-open-file (s (format nil "~a/body.txt" dir)
                                              :element-type '(unsigned-byte 8))
                             (file-length s))))
             (check "ssl-pending: fixture body is bigger than one record"
                    (> expected 16384) t)
             (%call-with-tls-peer
              dir "right"
              (lambda (port)
                (check "ssl-pending: peer came up" (not (null port)) t)
                (when port
                  (multiple-value-bind (ssl socket)
                      (%tls-connect-retrying "right.test" port)
                    ;; The peer sends the whole response and exits before
                    ;; the first read, so every record waits behind one
                    ;; readability edge: the shape the trap needs, where a
                    ;; drain that stops early gets no second event. Read
                    ;; while the peer is still sending, each record can
                    ;; bring an edge of its own, and the next one rescues a
                    ;; drain that stopped. Ten seconds at most; a peer
                    ;; still running then is read as it sends.
                    (loop repeat 200
                          while (eq (sb-ext:process-status *tls-peer-process*) :running)
                          do (sleep 0.05))
                    (let ((epfd (web-skeleton::epoll-create)))
                      (unwind-protect
                           (let* ((fd (web-skeleton::socket-fd socket))
                                  (reads (list 0))
                                  (conn (web-skeleton::make-connection
                                         :fd fd :socket socket :state :out-read
                                         :outbound-p t
                                         :last-active (web-skeleton::monotonic-seconds)
                                         :read-fn
                                         (let ((inner (funcall
                                                       (tls-sym "SSL-CONNECTION-READER")
                                                       ssl)))
                                           (lambda (b s m)
                                             (incf (car reads))
                                             (funcall inner b s m)))))
                                  (evbuf (make-array
                                          (* 4 web-skeleton::+epoll-event-size+)
                                          :element-type '(unsigned-byte 8)))
                                  (verdicts nil))
                             ;; No request is sent: relay mode pushes the
                             ;; canned response as soon as the handshake
                             ;; completes, and the read path is what is
                             ;; under test.
                             (web-skeleton::set-nonblocking fd)
                             (web-skeleton::epoll-add
                              epfd fd (logior web-skeleton::+epollin+
                                              web-skeleton::+epollet+))
                             ;; Reads happen only when epoll says so. If a
                             ;; drain ever leaves bytes inside OpenSSL, epoll
                             ;; goes quiet and this loop ends short.
                             ;;
                             ;; Quiet is five seconds without an event. Bytes
                             ;; stranded inside OpenSSL raise no event ever,
                             ;; so the stall is caught at any length of wait;
                             ;; the length is for a peer the wait above gave
                             ;; up on, still sending on a loaded host, which
                             ;; is the peer being slow and not the read
                             ;; losing bytes.
                             (loop repeat 200
                                   while (not (member (first verdicts)
                                                      '(:eof :ok-eof)))
                                   do (if (plusp (web-skeleton::epoll-wait
                                                  epfd evbuf 4 5000))
                                          ;; A raising read becomes a verdict
                                          ;; rather than the end of the suite;
                                          ;; the assertions below then report
                                          ;; on what was actually collected.
                                          (let ((v (handler-case
                                                       (web-skeleton::connection-read-available
                                                        conn)
                                                     (error (e)
                                                       (list :raised
                                                             (princ-to-string e))))))
                                            (push v verdicts)
                                            (when (consp v) (return)))
                                          (return)))
                             (let* ((got (web-skeleton::connection-read-pos conn))
                                    (raw (sb-ext:octets-to-string
                                          (subseq (web-skeleton::connection-read-buf conn)
                                                  0 got)
                                          :external-format :latin-1))
                                    (blank (search (format nil "~c~c~c~c"
                                                           #\Return #\Newline
                                                           #\Return #\Newline)
                                                   raw)))
                               (check "ssl-pending: stream ended, not stalled"
                                      (and (member (first verdicts) '(:eof :ok-eof))
                                           t)
                                      t)
                               ;; The discriminating pair. Many SSL_read
                               ;; calls were needed, and they happened
                               ;; *inside* the drain rather than one per
                               ;; epoll wake-up — which is the whole
                               ;; SSL_pending property. A drain that
                               ;; returned after one SSL_read would need
                               ;; one wake-up per record, and the records
                               ;; it had already decrypted would never
                               ;; produce one.
                               ;; Loose on purpose. The exact count depends
                               ;; on OpenSSL's record sizing and on the
                               ;; buffer's doubling schedule, and pinning it
                               ;; would make this test track both. What
                               ;; matters is that it is many, not one.
                               (check "ssl-pending: many SSL_read calls were needed"
                                      (> (car reads) 5) t)
                               (check "ssl-pending: and they ran inside the drain"
                                      (> (car reads) (* 2 (length verdicts))) t)
                               (check "ssl-pending: headers arrived"
                                      (and blank t) t)
                               (check "ssl-pending: the whole body arrived"
                                      (and blank (= (- got (+ blank 4)) expected))
                                      t)
                               (check "ssl-pending: and its last line is intact"
                                      (and (search "TAIL-MARKER" raw) t) t)))
                        (ignore-errors (web-skeleton::%close epfd))
                        (ignore-errors
                         (funcall (tls-sym "TLS-CLOSE") ssl socket)))))))
              :relay-file (format nil "~a/response.txt" dir))))
      (ignore-errors
       (sb-ext:run-program "/bin/rm" (list "-rf" dir) :wait t
                                                      :output nil :error nil)))))

(defun test-tls-write-retry-after-gc ()
  "A blocked SSL_write, a full GC, and then the retry — the exact sequence
   the foreign staging buffer exists for.

   OpenSSL requires a write retried after WANT_WRITE to present the same
   address and length as the call that failed. WITH-PINNED-OBJECTS pins only
   for its own dynamic extent, so a partial write that returns to the event
   loop is unpinned in between and a GC may move the vector. Staging into
   malloc'd memory removes the requirement rather than satisfying it: the
   bytes live somewhere that cannot move.

   The peer is SIGSTOPped, which is the whole reason this is reliable rather
   than a race. A stopped process cannot read, so its receive buffer fills
   and stays full; and unlike a peer that has finished or exited, it cannot
   close the connection underneath the retry. Racing a live peer instead
   risks exactly that — SSL_write failing with SSL_ERROR_SYSCALL because
   the far end had gone away mid-test.

   Small vectors, not one large one: a full GC is free to relocate a 1 KiB
   vector and would leave a multi-megabyte one where it is.

   With staging removed, the retry raises \"SSL_write failed: error 1\" —
   SSL_ERROR_SSL, OpenSSL's bad-write-retry. That is this ruling
   demonstrated rather than argued."
  (format t "~%TLS write retry across a GC~%")
  (let ((dir (scratch-path "ws-tls")))
    (unwind-protect
         (progn
           (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                               :wait t :output nil :error nil)
           (unless (probe-file (format nil "~a/right.pem" dir))
             (check "tls retry: fixture generated" nil t)
             (return-from test-tls-write-retry-after-gc))
           (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                    (funcall (tls-sym "ENSURE-SSL-CTX"))
                    (format nil "~a/ca.pem" dir) nil)
           (let ((web-skeleton::*dns-resolve-blocking-fn*
                   (lambda (h) (declare (ignore h))
                     (values #(127 0 0 1) :inet))))
             (%call-with-tls-peer
              dir "right"
              (lambda (port)
                (check "tls retry: peer came up" (not (null port)) t)
                (when port
                  (multiple-value-bind (ssl socket)
                      (funcall (tls-sym "TLS-CONNECT") "right.test" port)
                    (multiple-value-bind (write-fn release-fn)
                        (funcall (tls-sym "SSL-CONNECTION-WRITER") ssl)
                      (let* ((fd (web-skeleton::socket-fd socket))
                             (peer *tls-peer-process*)
                             (conn (web-skeleton::make-connection
                                    :fd fd :socket socket :state :out-write
                                    :outbound-p t
                                    :last-active (web-skeleton::monotonic-seconds)
                                    :write-fn write-fn :close-fn release-fn)))
                        (unwind-protect
                             (progn
                               ;; Frozen, so it cannot read and cannot close.
                               (sb-ext:process-kill peer 19)
                               (web-skeleton::set-socket-option-int
                                fd web-skeleton::+sol-socket+ +so-sndbuf+ 2048)
                               (web-skeleton::set-nonblocking fd)
                               (loop repeat 4000
                                     do (web-skeleton::connection-append-write
                                         conn
                                         (make-array 1024
                                                     :element-type '(unsigned-byte 8)
                                                     :initial-element 88)))
                               (check "tls retry: the socket actually blocked"
                                      (attempt (web-skeleton::connection-on-write conn))
                                      :continue)
                               ;; The whole point.
                               (sb-ext:gc :full t)
                               (check "tls retry: and the retry survives a full GC"
                                      (attempt (web-skeleton::connection-on-write conn))
                                      :continue))
                          (ignore-errors (sb-ext:process-kill peer 18))
                          (ignore-errors (web-skeleton::connection-close conn))
                          (ignore-errors
                           (funcall (tls-sym "%SSL-FREE") ssl))))))))))) 
      (ignore-errors
       (sb-ext:run-program "/bin/rm" (list "-rf" dir) :wait t
                                                      :output nil :error nil)))))

(defun test-tls-connection-write ()
  "A request written through the connection write queue over real TLS, and
   the staging buffer released afterwards.

   The round trip is the correctness assertion. Counting bytes out would
   pass against a staging copy that dropped or reordered them; a peer that
   parses the request and answers 200 could not.

   The large payload is there for the chunking. It exceeds
   +SSL-WRITE-STAGE-SIZE+ several times over, so CONNECTION-ON-WRITE has to
   come back for more and each pass restages — which is the path the
   foreign buffer exists to make safe.

   Not covered, and it is the same gap as WANT_WRITE on the read side: the
   WANT_WRITE retry itself. Provoking it needs a peer that stops reading
   while its socket buffer fills, and a retry that never happens cannot
   demonstrate that the address held still across it. Review-verified."
  (format t "~%TLS connection write path~%")
  (let ((dir (scratch-path "ws-tls")))
    (unwind-protect
         (progn
           (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                               :wait t :output nil :error nil)
           (unless (probe-file (format nil "~a/right.pem" dir))
             (check "tls write: fixture generated" nil t)
             (return-from test-tls-connection-write))
           (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                    (funcall (tls-sym "ENSURE-SSL-CTX"))
                    (format nil "~a/ca.pem" dir) nil)
           (let ((web-skeleton::*dns-resolve-blocking-fn*
                   (lambda (h) (declare (ignore h))
                     (values #(127 0 0 1) :inet))))
             (%call-with-tls-peer
              dir "right"
              (lambda (port)
                (check "tls write: peer came up" (not (null port)) t)
                (when port
                  (multiple-value-bind (ssl socket)
                      (funcall (tls-sym "TLS-CONNECT") "right.test" port)
                    (unwind-protect
                         (multiple-value-bind (write-fn release-fn)
                             (funcall (tls-sym "SSL-CONNECTION-WRITER") ssl)
                           (let* ((writes (list 0))
                                  (releases (list 0))
                                  (conn (web-skeleton::make-connection
                                         :fd (web-skeleton::socket-fd socket)
                                         :socket socket :state :out-write
                                         :outbound-p t
                                         :last-active (web-skeleton::monotonic-seconds)
                                         :write-fn
                                         (lambda (b st n)
                                           (incf (car writes))
                                           (funcall write-fn b st n))
                                         ;; Counted, so the assertion below
                                         ;; can observe the release running
                                         ;; rather than the slot being
                                         ;; cleared. CONNECTION-CLOSE nulls
                                         ;; the slot before calling it, so a
                                         ;; version that deleted only the
                                         ;; call would still look tidy.
                                         :close-fn
                                         (lambda ()
                                           (incf (car releases))
                                           (funcall release-fn))))
                                  ;; Padding rides in a header value, so the
                                  ;; request stays well-formed and the peer
                                  ;; still has to parse it.
                                  (pad (make-string 60000 :initial-element #\X))
                                  (req (sb-ext:string-to-octets
                                        (format nil "GET / HTTP/1.0~c~cX-Pad: ~a~c~c~c~c"
                                                #\Return #\Newline pad
                                                #\Return #\Newline
                                                #\Return #\Newline)
                                        :external-format :ascii)))
                             (check "tls write: payload exceeds the staging buffer"
                                    (> (length req)
                                       (* 3 (symbol-value
                                             (tls-sym "+SSL-WRITE-STAGE-SIZE+"))))
                                    t)
                             (web-skeleton::connection-queue-write conn req)
                             (check "tls write: the queue drains to :done"
                                    (handler-case
                                        (web-skeleton::connection-on-write conn)
                                      (error (e) (princ-to-string e)))
                                    :done)
                             (check "tls write: it took several staged passes"
                                    (> (car writes) 3) t)
                             ;; The peer parsed what arrived. Nothing about a
                             ;; byte count proves that.
                             (let ((lines nil))
                               (check "tls write: and the peer answered it"
                                      (handler-case
                                          (web-skeleton::stream-response-lines
                                           nil (lambda (l) (push l lines))
                                           :read-fn (funcall
                                                     (tls-sym "SSL-BYTE-READER")
                                                     ssl))
                                        (error (e) (princ-to-string e)))
                                      200))
                             ;; Release is the connection's job, once.
                             (web-skeleton::connection-close conn)
                             (check "tls write: close ran the release"
                                    (car releases) 1)
                             (check "tls write: and cleared the slot with it"
                                    (web-skeleton::connection-close-fn conn) nil)
                             (check "tls write: and a second close is safe"
                                    (handler-case
                                        (progn (web-skeleton::connection-close conn)
                                               :ok)
                                      (error (e) (princ-to-string e)))
                                    :ok)
                             (check "tls write: which did not release twice"
                                    (car releases) 1)))
                      (ignore-errors
                       (funcall (tls-sym "%SSL-FREE") ssl)))))))))
      (ignore-errors
       (sb-ext:run-program "/bin/rm" (list "-rf" dir) :wait t
                                                      :output nil :error nil)))))

(defun test-https-does-not-hold-the-worker ()
  "The headline criterion for HTTPS on the event loop: with one worker, a
   request relaying from an https:// upstream must not delay a concurrent
   request to a fast endpoint.

   The stall is a SIGSTOPped peer, and that choice is what makes this a
   test rather than a race. A frozen process completes the TCP connect —
   the kernel does that — and then answers nothing, so the handshake parks
   in :OUT-HANDSHAKE for as long as we like, deterministically. Timing the
   fast request against a peer that merely happens to be slow would be a
   measurement of the machine.

   A relay that held the worker for the whole exchange would leave /fast
   unanswered until the upstream finished. With one worker there is no
   other thread to rescue it: whether the fast
   request is served at all is the entire question."
  (format t "~%HTTPS relay does not hold the worker~%")
  (let ((dir (scratch-path "ws-tls"))
        (saved-dns web-skeleton::*dns-lookup-fn*))
    (unwind-protect
         (progn
           (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                               :wait t :output nil :error nil)
           (unless (probe-file (format nil "~a/right.pem" dir))
             (check "no-hold: fixture generated" nil t)
             (return-from test-https-does-not-hold-the-worker))
           (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                    (funcall (tls-sym "ENSURE-SSL-CTX"))
                    (format nil "~a/ca.pem" dir) nil)
           (setf web-skeleton::*dns-lookup-fn*
                 (lambda (conn epoll-fd fetch-req host port path)
                   (web-skeleton::initiate-http-fetch-to-address
                    conn epoll-fd fetch-req host port path #(127 0 0 1) :inet)))
           (%call-with-tls-peer
            dir "right"
            (lambda (peer-port)
              (check "no-hold: peer came up" (not (null peer-port)) t)
              (when peer-port
                (let ((peer *tls-peer-process*))
                  (with-test-server
                      (:handler
                       (lambda (req)
                         (if (search "/fast" (http-request-path req))
                             (make-text-response 200 "fast")
                             (http-fetch
                              :get (format nil "https://right.test:~d/" peer-port)
                              :then (lambda (status headers body)
                                      (declare (ignore status headers body))
                                      (make-text-response 200 "relayed"))))))
                    (let ((port *test-port*)
                          (relay-done nil))
                      ;; Frozen before anything connects, so the handshake
                      ;; cannot complete until we say so.
                      (sb-ext:process-kill peer 19)
                      (let ((relay (sb-thread:make-thread
                                    (lambda ()
                                      (let ((*test-port* port))
                                        (setf relay-done
                                              (attempt
                                               (nth-value
                                                0 (test-http-request :get "/relay"))))))
                                    :name "https-relay")))
                        (unwind-protect
                             (progn
                               ;; Let the relay reach the stalled handshake.
                               (sleep 0.5)
                               (check "no-hold: the relay is still in flight"
                                      relay-done nil)
                               (let* ((start (get-internal-real-time))
                                      (status (attempt
                                               (nth-value
                                                0 (test-http-request :get "/fast"))))
                                      (elapsed (/ (- (get-internal-real-time) start)
                                                  internal-time-units-per-second)))
                                 (check "no-hold: the fast request was answered"
                                        status 200)
                                 ;; Generous on purpose. The claim is "not
                                 ;; blocked behind a stalled TLS handshake",
                                 ;; not a latency budget; a worker that was
                                 ;; held would not answer at all until we
                                 ;; released the peer, seconds later.
                                 (check "no-hold: and answered promptly"
                                        (< elapsed 2) t)))
                          (ignore-errors (sb-ext:process-kill peer 18))
                          (ignore-errors
                           (sb-thread:join-thread relay :timeout 15))))
                      ;; And the relay still completes once the peer moves.
                      (check "no-hold: the stalled relay finished afterwards"
                             relay-done 200))))))))
      (setf web-skeleton::*dns-lookup-fn* saved-dns)
      (ignore-errors
       (sb-ext:run-program "/bin/rm" (list "-rf" dir) :wait t
                                                      :output nil :error nil)))))

(defun test-port-listening-p ()
  "%PORT-LISTENING-P answers for a socket that is listening, and stops
   answering once it is not.

   Hand-rolled /proc parsing behind a readiness check, which is the sort
   of fixture code that gets written once and then trusted forever. A
   version that always answered NIL would make %WAIT-FOR-LISTENER a ten-
   second sleep that still raced; one that always answered T would make
   it no check at all. Both are silent, and neither is visible in a TLS
   test that passes.

   The pair is what makes it non-vacuous: the same port is asked about
   twice, and each answer rules out the failure the other cannot see.

   A listener closes with no TIME_WAIT to wait out — that applies to
   connections, not to the listening socket — so the second question can
   be asked immediately."
  (format t "~%/proc listen-table readiness check~%")
  (let ((sock (make-instance 'sb-bsd-sockets:inet-socket
                             :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (setf (sb-bsd-sockets:sockopt-reuse-address sock) t)
           (sb-bsd-sockets:socket-bind sock #(127 0 0 1) 0)
           (sb-bsd-sockets:socket-listen sock 5)
           (multiple-value-bind (host port) (sb-bsd-sockets:socket-name sock)
             (declare (ignore host))
             (check "listen-table: sees a socket that is listening"
                    (%port-listening-p port) t)
             (sb-bsd-sockets:socket-close sock)
             (setf sock nil)
             (check "listen-table: and not one that has gone"
                    (%port-listening-p port) nil)))
      (when sock (ignore-errors (sb-bsd-sockets:socket-close sock))))))

(defun test-ssl-eintr-retry ()
  "EINTR is a retry, not a transport failure or a timeout, on every
   blocking classifier — and the loop that acts on it actually loops.

   An interrupted call moved no bytes and left the connection intact, so
   reporting it as an error fails a fetch that nothing is wrong with.

   The pair that matters is the one OpenSSL produces: its socket BIO
   counts EINTR as retryable, so an interrupted read or write arrives as
   WANT_READ or WANT_WRITE with errno EINTR — the same codes a blocking
   socket's timeout gets, told apart only by errno. SYSCALL with EINTR is
   asserted too, since the classifiers answer it the same way.
   TEST-HTTPS-STREAM-SURVIVES-COLLECTIONS provokes the real thing; these
   pin each classifier's answer, including the ones that test cannot
   steer a signal into.

   The count in the loop check is the assertion with teeth. A helper that
   called its thunk once and returned whatever it got would satisfy the
   value check and none of the purpose."
  (format t "~%SSL EINTR retry~%")
  (let ((classify (tls-sym "SSL-READ-EOF-OR-RAISE"))
        (blocking (tls-sym "SSL-BLOCKING-READ-EOF-OR-RAISE"))
        (wclass   (tls-sym "SSL-WRITE-RETRY-OR-RAISE"))
        (want     (tls-sym "BLOCKING-WANT-OR-RAISE"))
        (retrying (tls-sym "CALL-RETRYING-EINTR"))
        (syscall  (symbol-value (tls-sym "+SSL-ERROR-SYSCALL+")))
        (want-read  (symbol-value (tls-sym "+SSL-ERROR-WANT-READ+")))
        (want-write (symbol-value (tls-sym "+SSL-ERROR-WANT-WRITE+")))
        (eagain   (symbol-value (find-symbol "+EAGAIN+" :web-skeleton)))
        (eintr    (symbol-value (find-symbol "+EINTR+" :web-skeleton)))
        (econnreset 104))
    (flet ((timed-out-p (answer)
             (and (stringp answer) (search "timed out" answer) t)))
      ;; The WANT codes with EINTR, on each blocking classifier, and their
      ;; neighbours with EAGAIN, which must stay the timeout.
      (check "eintr: a blocking read's WANT_READ with EINTR is a retry"
             (attempt (funcall blocking nil -1 eintr want-read)) :retry)
      (check "eintr: a blocking read's WANT_WRITE with EINTR is a retry"
             (attempt (funcall blocking nil -1 eintr want-write)) :retry)
      (check "eintr: a blocking read's WANT_READ with EAGAIN is the timeout"
             (timed-out-p (attempt (funcall blocking nil -1 eagain want-read)))
             t)
      (check "eintr: a blocking write's WANT_WRITE with EINTR is a retry"
             (attempt (funcall wclass nil -1 eintr want-write)) :retry)
      (check "eintr: a blocking write's WANT_READ with EINTR is a retry"
             (attempt (funcall wclass nil -1 eintr want-read)) :retry)
      (check "eintr: a blocking write's WANT_WRITE with EAGAIN is the timeout"
             (timed-out-p (attempt (funcall wclass nil -1 eagain want-write)))
             t)
      (check "eintr: a handshake step interrupted is a retry"
             (attempt (funcall want "SSL_connect" eintr)) :retry)
      (check "eintr: a handshake step that waited out the timeout says so"
             (let ((answer (attempt (funcall want "SSL_connect" eagain))))
               (and (timed-out-p answer) (search "SSL_connect" answer) t))
             t))
    ;; Read side, and the blocking wrapper must pass it through rather
    ;; than convert it into the loud receive-timeout error — reporting a
    ;; blown 30-second deadline milliseconds into the budget is the
    ;; misdiagnosis BLOCKING-CONNECT's poll loop already exists to prevent.
    (check "eintr: SYSCALL with EINTR is a retry, not an error"
           (attempt (funcall classify nil -1 eintr syscall)) :retry)
    (check "eintr: the blocking wrapper passes a retry through"
           (attempt (funcall blocking nil -1 eintr syscall)) :retry)
    ;; Write side, plus the two neighbours it must not have swallowed.
    (check "eintr: SSL_write with EINTR is a retry"
           (attempt (funcall wclass nil -1 eintr syscall)) :retry)
    (check "eintr: SSL_write with EAGAIN is still the timeout"
           (and (search "timed out"
                        (attempt (funcall wclass nil -1 eagain syscall)))
                t)
           t)
    (check "eintr: SSL_write with ECONNRESET still raises"
           (stringp (attempt (funcall wclass nil -1 econnreset syscall))) t)
    ;; The send timeout as OpenSSL reports it on a blocking socket: WANT_WRITE.
    (check "SSL_write with WANT_WRITE is the send timeout"
           (let ((text (attempt (funcall wclass nil -1 0 want-write))))
             (and (stringp text) (search "timed out" text) t))
           t)
    ;; And the loop.
    (let ((calls 0))
      (check "eintr: the retry loop runs until the answer is not :retry"
             (funcall retrying
                      (lambda ()
                        (incf calls)
                        (if (< calls 3) :retry 7)))
             7)
      (check "eintr: and it called through three times to get there"
             calls 3))
    ;; The bound. A retry sequence that outruns *FETCH-TIMEOUT* fails as a
    ;; timeout, because SO_RCVTIMEO restarts per syscall and so bounds
    ;; each call rather than the sequence.
    ;;
    ;; The thunk gives up after fifty so this test cannot hang: with the
    ;; deadline removed the loop ends and returns 7, and the check below
    ;; fails on the value instead of spinning. A revert-check that hangs
    ;; is not a revert-check.
    (let ((calls 0)
          (web-skeleton::*fetch-timeout* 0))
      ;; Matched on the message, not merely on the fact of a raise: this
      ;; has to be the deadline arm and not some other error taking the
      ;; credit for it.
      ;;
      ;; STRINGP before SEARCH, and that guard is load-bearing. With the
      ;; deadline removed the loop returns 7, and SEARCH against a fixnum
      ;; raises a type error *outside* ATTEMPT — ending the run with no
      ;; failure list rather than reporting one.
      (let ((answer (attempt (funcall retrying
                                      (lambda ()
                                        (incf calls)
                                        (if (< calls 50) :retry 7))))))
        (check "eintr: a retry sequence past the deadline is a timeout"
               (and (stringp answer) (search "no progress" answer) t)
               t))
      (check "eintr: and it entered the loop rather than refusing outright"
             (plusp calls) t))))

(defun test-https-fetch-async-e2e ()
  "An https:// fetch through the event loop, end to end, on one worker.

   The test that wires every piece of the TLS transport at once: the
   seam, the handshake state, the byte source, the byte sink, the
   direction inversion and the errno discipline each have tests of their
   own, and only a real request drives them together. Here a handler
   calls HTTP-FETCH on an https:// URL, and the worker returns to the
   event loop between every step of it.

   DNS is overridden through *DNS-LOOKUP-FN*, the hook dns.lisp fills, and
   SETF globally rather than bound: the worker reading it lives in a
   thread WITH-TEST-SERVER spawned, and dynamic bindings do not cross
   MAKE-THREAD. Restored in the UNWIND-PROTECT.

   A name, not an address, because https:// to an IP literal is refused by
   design — a certificate has to be checked against something, and an
   address is not it. That refusal is the reason this test needs a
   resolver at all."
  (format t "~%HTTPS fetch through the event loop~%")
  (let ((dir (scratch-path "ws-tls"))
        (saved-dns web-skeleton::*dns-lookup-fn*))
    (unwind-protect
         (progn
           (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                               :wait t :output nil :error nil)
           (unless (probe-file (format nil "~a/right.pem" dir))
             (check "https async: fixture generated" nil t)
             (return-from test-https-fetch-async-e2e))
           (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                    (funcall (tls-sym "ENSURE-SSL-CTX"))
                    (format nil "~a/ca.pem" dir) nil)
           (setf web-skeleton::*dns-lookup-fn*
                 (lambda (conn epoll-fd fetch-req host port path)
                   (web-skeleton::initiate-http-fetch-to-address
                    conn epoll-fd fetch-req host port path #(127 0 0 1) :inet)))
           (%call-with-tls-peer
            dir "right"
            (lambda (port)
              (check "https async: peer came up" (not (null port)) t)
              (when port
                (let ((upstream :never))
                  (with-test-server
                      (:handler
                       (lambda (req)
                         (declare (ignore req))
                         (http-fetch
                          :get (format nil "https://right.test:~d/" port)
                          :then (lambda (status headers body)
                                  (declare (ignore headers))
                                  (setf upstream
                                        (list status
                                              (if (and body (plusp (length body)))
                                                  :present :empty)))
                                  (make-text-response 200 "relayed")))))
                    (multiple-value-bind (status headers body)
                        (test-http-request :get "/relay")
                      (declare (ignore headers))
                      (check "https async: the inbound request was answered"
                             status 200)
                      (check "https async: and answered from the relay"
                             body "relayed")))
                  ;; The upstream half, asserted separately: a 200 to the
                  ;; client proves the handler ran, not that TLS worked.
                  (check "https async: the upstream answered over TLS"
                         upstream (list 200 :present)))))))
      (setf web-skeleton::*dns-lookup-fn* saved-dns)
      (ignore-errors
       (sb-ext:run-program "/bin/rm" (list "-rf" dir) :wait t
                                                      :output nil :error nil)))))

(defun test-https-fetch-on-body-e2e ()
  "An :ON-BODY relay over https:// sees the chunk boundaries the upstream
   framed, not the ones TLS records happened to land on.

   The two layers have no reason to agree. OpenSSL emits records on its
   own schedule and hands back whatever a single SSL_read decrypted, so
   the byte runs arriving at the walk are cut differently over TLS than
   over plain TCP — split mid-chunk, or several chunks at once. The
   framing has to be reconstructed from the stream either way, and the
   app is promised the same chunks regardless of which transport it
   named.

   Asserted against *CHUNKED-CORPUS*, which is also what the plain-TCP
   test asserts and what this upstream is built from. That shared
   definition is the point: two literals can agree and later drift apart
   without either test noticing.

   This does *not* reach the :OK-EOF branch. s_server's close_notify
   arrives as its own wake-up, so the walk completes on :OK while the
   stream is still open, and removing the :OK-EOF arm leaves this test
   green. TEST-FETCH-OK-EOF-WALKS-THE-BYTES is where that branch is
   pinned. This one covers the boundaries."
  (format t "~%HTTPS fetch :on-body chunk boundaries~%")
  (let ((dir (scratch-path "ws-tls"))
        (saved-dns web-skeleton::*dns-lookup-fn*))
    (unwind-protect
         (progn
           (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                               :wait t :output nil :error nil)
           (unless (probe-file (format nil "~a/right.pem" dir))
             (check "https on-body: fixture generated" nil t)
             (return-from test-https-fetch-on-body-e2e))
           (with-open-file (out (format nil "~a/chunked.txt" dir)
                                :direction :output :if-exists :supersede
                                :element-type '(unsigned-byte 8))
             (write-sequence (sb-ext:string-to-octets (%chunked-corpus-response)
                                                      :external-format :ascii)
                             out))
           (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                    (funcall (tls-sym "ENSURE-SSL-CTX"))
                    (format nil "~a/ca.pem" dir) nil)
           ;; SETF globally, not bound: the worker that reads this lives in
           ;; a thread WITH-TEST-SERVER spawned, and dynamic bindings do not
           ;; cross MAKE-THREAD. Restored in the UNWIND-PROTECT.
           (setf web-skeleton::*dns-lookup-fn*
                 (lambda (conn epoll-fd fetch-req host port path)
                   (web-skeleton::initiate-http-fetch-to-address
                    conn epoll-fd fetch-req host port path #(127 0 0 1) :inet)))
           (%call-with-tls-peer
            dir "right"
            (lambda (port)
              (let ((chunks nil)
                    (final :never)
                    (fires 0))
                (check "https on-body: the peer is listening"
                       (%wait-for-listener port) t)
                (with-test-server
                    (:handler
                     (lambda (req)
                       (declare (ignore req))
                       (http-fetch
                        :get (format nil "https://right.test:~d/" port)
                        :on-body (lambda (conn chunk)
                                   (declare (ignore conn))
                                   (push (sb-ext:octets-to-string
                                          chunk :external-format :ascii)
                                         chunks))
                        :then (lambda (status headers body)
                                (declare (ignore headers))
                                (incf fires)
                                (setf final
                                      (list status (if body :present :nil)))
                                (make-text-response 200 "relayed")))))
                  (multiple-value-bind (status headers body)
                      (test-http-request :get "/relay")
                    (declare (ignore headers))
                    (check "https on-body: the relay answered" status 200)
                    (check "https on-body: and its own body came through"
                           body "relayed")))
                ;; The upstream half, asserted separately: a 200 to the
                ;; client proves the handler ran, not that TLS worked.
                (check "https on-body: the upstream answered over TLS"
                       (first final) 200)
                ;; The claim.
                (check "https on-body: chunk boundaries survive TLS framing"
                       (reverse chunks) *chunked-corpus*)
                (check "https on-body: :then got no body to re-deliver"
                       (second final) :nil)
                (check "https on-body: :then fires exactly once" fires 1)))
            :relay-file (format nil "~a/chunked.txt" dir)))
      (setf web-skeleton::*dns-lookup-fn* saved-dns)
      (ignore-errors
       (sb-ext:run-program "/bin/rm" (list "-rf" dir) :wait t
                                                      :output nil :error nil)))))

(defun test-https-on-body-relays-past-the-cap ()
  "An :ON-BODY fetch over TLS relays a chunked response five times
   *MAX-OUTBOUND-RESPONSE-SIZE*, with the read buffer held to the cap.

   The TLS half of TEST-HARNESS-FETCH-ON-BODY-RELAYS-PAST-THE-CAP-E2E,
   and it covers the reason HANDLE-OUTBOUND-READ re-issues a drain the
   cap cut short instead of waiting for readability. SSL_read hands back
   one record at a time from what OpenSSL has already decrypted, so a
   drain stopped by a full buffer can leave bytes there with nothing on
   the socket to wake the connection again."
  (format t "~%HTTPS: an :on-body relay carries more than the cap~%")
  (let ((dir (scratch-path "ws-tls"))
        (saved-dns web-skeleton::*dns-lookup-fn*)
        (saved-cap web-skeleton:*max-outbound-response-size*)
        (corpus (%relay-corpus 40 8192)))
    (unwind-protect
         (progn
           (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                               :wait t :output nil :error nil)
           (unless (probe-file (format nil "~a/right.pem" dir))
             (check "https relay past the cap: fixture generated" nil t)
             (return-from test-https-on-body-relays-past-the-cap))
           (with-open-file (out (format nil "~a/chunked.txt" dir)
                                :direction :output :if-exists :supersede
                                :element-type '(unsigned-byte 8))
             (write-sequence
              (sb-ext:string-to-octets
               (concatenate 'string
                            (%crlf-lines "HTTP/1.1 200 OK" "Transfer-Encoding: chunked" "")
                            (apply #'%crlf-lines
                                   (append (loop for c in corpus
                                                 append (list (format nil "~x" (length c))
                                                              c))
                                           (list "0" ""))))
               :external-format :ascii)
              out))
           (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                    (funcall (tls-sym "ENSURE-SSL-CTX"))
                    (format nil "~a/ca.pem" dir) nil)
           ;; SETF globally, not bound: the worker is another thread.
           (setf web-skeleton::*dns-lookup-fn*
                 (lambda (conn epoll-fd fetch-req host port path)
                   (web-skeleton::initiate-http-fetch-to-address
                    conn epoll-fd fetch-req host port path #(127 0 0 1) :inet))
                 web-skeleton:*max-outbound-response-size* (* 64 1024))
           (%call-with-tls-peer
            dir "right"
            (lambda (port)
              (let ((received (make-string-output-stream))
                    (peak 0)
                    (final :never))
                (check "https relay past the cap: the peer is listening"
                       (%wait-for-listener port) t)
                (with-test-server
                    (:handler
                     (lambda (req)
                       (declare (ignore req))
                       (http-fetch
                        :get (format nil "https://right.test:~d/" port)
                        :on-body (lambda (out chunk)
                                   (setf peak (max peak (length (web-skeleton::connection-read-buf
                                                                 out))))
                                   (write-string (sb-ext:octets-to-string
                                                  chunk :external-format :latin-1)
                                                 received)
                                   nil)
                        :then (lambda (status headers body)
                                (declare (ignore headers))
                                (setf final (list status body))
                                (make-text-response 200 "relayed")))))
                  (check "https relay past the cap: the client is answered 200"
                         (attempt (nth-value 0 (test-http-request :get "/relay")))
                         200))
                (check "https relay past the cap: every chunk, in order"
                       (string= (get-output-stream-string received)
                                (apply #'concatenate 'string corpus))
                       t)
                (check "https relay past the cap: :then got 200 and no body"
                       final (list 200 nil))
                (check "https relay past the cap: the buffer stayed within the cap"
                       (<= peak (* 64 1024)) t)))
            :relay-file (format nil "~a/chunked.txt" dir)))
      (setf web-skeleton::*dns-lookup-fn* saved-dns
            web-skeleton:*max-outbound-response-size* saved-cap)
      (ignore-errors
       (sb-ext:run-program "/bin/rm" (list "-rf" dir) :wait t
                                                      :output nil :error nil)))))

(defun %call-with-https-fixture (label fn)
  "Generate the certificate fixture, trust its CA on the shared context, and
   send every fetch to loopback for the length of FN, which gets the
   fixture's directory. LABEL names the check that fails if the fixture
   could not be generated.

   The DNS hook is set globally rather than bound: the worker that reads it
   is a thread WITH-TEST-SERVER spawned, and a binding would not reach it."
  (let ((dir (scratch-path "ws-tls"))
        (saved-dns web-skeleton::*dns-lookup-fn*))
    (unwind-protect
         (progn
           (sb-ext:run-program "/bin/sh" (list "-c" *tls-fixture-script* "sh" dir)
                               :wait t :output nil :error nil)
           (if (not (probe-file (format nil "~a/right.pem" dir)))
               (check (format nil "~a: fixture generated" label) nil t)
               (progn
                 (funcall (tls-sym "%SSL-CTX-LOAD-VERIFY-LOCATIONS")
                          (funcall (tls-sym "ENSURE-SSL-CTX"))
                          (format nil "~a/ca.pem" dir) nil)
                 (setf web-skeleton::*dns-lookup-fn*
                       (lambda (conn epoll-fd fetch-req host port path)
                         (web-skeleton::initiate-http-fetch-to-address
                          conn epoll-fd fetch-req host port path #(127 0 0 1) :inet)))
                 (funcall fn dir))))
      (setf web-skeleton::*dns-lookup-fn* saved-dns)
      (ignore-errors
       (sb-ext:run-program "/bin/rm" (list "-rf" dir) :wait t
                                                      :output nil :error nil)))))

(defun %call-with-held-tls-peer (dir leaf fn)
  "Run openssl s_server presenting LEAF, relaying its stdin, and keep that
   stdin open. FN gets the port, or NIL if the peer never listened, and the
   process. The response goes to (PROCESS-INPUT PROCESS) when FN chooses,
   and what the client sent comes back on (PROCESS-OUTPUT PROCESS), where
   s_server copies it. Both streams are Latin-1, a character a byte, so a
   body of any bytes crosses them as it is.

   Held open because a relay whose input runs out ends with close_notify.
   With the input still open, s_server sends what it has been given and
   waits, so the connection ends only the way a test ends it: by sending the
   rest, or by killing the process, whose socket then closes with no TLS
   alert at all."
  (let* ((port (%pick-free-port))
         (proc (sb-ext:run-program
                "openssl"
                (list "s_server" "-accept" (princ-to-string port)
                      "-cert" (format nil "~a/~a.pem" dir leaf)
                      "-key"  (format nil "~a/~a.key" dir leaf)
                      "-quiet" "-naccept" "1")
                :wait nil :input :stream :output :stream :error nil
                :external-format :latin-1
                :directory dir :search t)))
    (unwind-protect
         (funcall fn (and (%wait-for-listener port) port) proc)
      (ignore-errors (sb-ext:process-kill proc 9))
      (ignore-errors (sb-ext:process-wait proc))
      (ignore-errors (sb-ext:process-close proc)))))

(defun test-https-close-without-close-notify-ends-the-body ()
  "A peer that closes without close_notify ends a close-delimited body, on
   OpenSSL 3 as on 1.1.1.

   An HTTP/1.0-style response with no Content-Length ends when the
   connection does, and servers close without the TLS alert often enough.
   OpenSSL 1.1.1 reported that as SSL_ERROR_SYSCALL with errno 0, which the
   read classifier takes as the end of the body. OpenSSL 3 reports it as a
   fatal SSL_ERROR_SSL unless SSL_OP_IGNORE_UNEXPECTED_EOF is set, and until
   it was, every such response failed there.

   Every other fixture here ends with s_server's close_notify, which is how
   that went unseen. This peer is held open and then killed, so its socket
   closes with a FIN and no alert. s_server says when. Each pass of its loop
   writes out what it read from stdin before it reads the socket, and it
   copies what it reads there to stdout. Once the request line appears, the
   response that was waiting on stdin is with the kernel and the request is
   out of the socket, so the kill loses none of the body and leaves nothing
   unread to turn the close into a reset.

   Control: the peer was killed, not closed with an alert of its own."
  (format t "~%HTTPS: a close with no close_notify ends the body~%")
  (%call-with-https-fixture
   "https unexpected eof"
   (lambda (dir)
     (%call-with-held-tls-peer
      dir "right"
      (lambda (port peer)
        (check "https unexpected eof: the peer is listening" (not (null port)) t)
        (when port
          (let ((input (sb-ext:process-input peer))
                (final :never))
            ;; HTTP/1.0 and no Content-Length: the close is the framing.
            (format input "HTTP/1.0 200 OK~c~c~c~c~
                           a body that ends with its connection~%TAIL-MARKER~%"
                    #\Return #\Linefeed #\Return #\Linefeed)
            (finish-output input)
            (let ((killer
                    (sb-thread:make-thread
                     (lambda ()
                       (when (loop for line = (read-line (sb-ext:process-output peer)
                                                         nil nil)
                                   while line
                                   thereis (search "GET /" line))
                         (sb-ext:process-kill peer 9)
                         (sb-ext:process-wait peer)))
                     :name "peer killer")))
              (with-test-server
                  (:handler
                   (lambda (req)
                     (declare (ignore req))
                     (http-fetch
                      :get (format nil "https://right.test:~d/" port)
                      :then (lambda (status headers body)
                              (declare (ignore headers))
                              (setf final
                                    (list status
                                          (and body
                                               (search "TAIL-MARKER"
                                                       (sb-ext:octets-to-string
                                                        body :external-format :ascii))
                                               t)))
                              (make-text-response 200 "relayed")))))
                (test-http-request :get "/relay"))
              (sb-thread:join-thread killer :default nil :timeout 5))
            (check "https unexpected eof: the close ended the body, all of it"
                   final (list 200 t))
            (check "control: the peer was killed, with no alert of its own"
                   (sb-ext:process-status peer) :signaled))))))))

(defun test-https-a-dirty-error-queue-does-not-fail-a-read ()
  "A failed libcrypto call on a worker does not fail that worker's next TLS
   read.

   OpenSSL keeps one error queue per thread, and SSL_get_error reads it
   first: with anything on it, a read that only needs more bytes comes back
   SSL_ERROR_SSL. Left unemptied, any earlier failure on the worker — a
   certificate that did not verify, a token whose signature did not check
   out — would turn the next WANT_READ into a failed fetch, which is why
   every SSL call is preceded by ERR_clear_error.

   Arranged directly. A held-open peer sends the head and first chunk of a
   chunked response and waits. :ON-BODY takes the chunk on the worker's own
   thread and hands ECDSA-VERIFY-P256-LIBSSL a real public key — RFC 7515
   A.3's, the one TEST-ECDSA verifies against — with a signature of zeros.
   That is the forgery an attacker can send without credentials: it needs no
   secret, only the public key. OpenSSL refuses it with an EC error and
   records that on the thread's queue, and only then is the rest of the
   response sent. The drain that reads it ends in WANT_READ, and the fetch
   completes only if that is read as what it is.

   Zeros rather than a wrong-but-well-formed signature, because the refusal
   has to reach the queue: an r or s out of range is refused before any
   arithmetic and recorded. The digest is not what is being refused, so it
   is zeros too.

   Between chunks, and not before the fetch. OpenSSL's handshake empties the
   queue itself on every step, so a queue dirtied in the handler is clean
   again before the first read, and a test arranged that way passes without
   the clear.

   Control: the queue was dirty in the way that matters. Asked about an SSL
   that has done nothing, SSL_get_error has only the queue to go on, and
   answers SSL_ERROR_SSL only for an error from outside the system library.
   A system error reads as SSL_ERROR_SYSCALL, which the classifier settles
   from errno, and would leave this passing without the clear."
  (format t "~%HTTPS: a dirty error queue does not fail the next read~%")
  (%call-with-https-fixture
   "https error queue"
   (lambda (dir)
     (%call-with-held-tls-peer
      dir "right"
      (lambda (port peer)
        (check "https error queue: the peer is listening" (not (null port)) t)
        (when port
          (let ((input (sb-ext:process-input peer))
                (reads-as :never)
                (chunks nil)
                (final :never))
            (flet ((send (&rest lines)
                     (dolist (line lines)
                       (format input "~a~c~c" line #\Return #\Linefeed))
                     (finish-output input))
                   (zeros (n)
                     (make-array n :element-type '(unsigned-byte 8)
                                   :initial-element 0)))
              (send "HTTP/1.1 200 OK" "Transfer-Encoding: chunked" ""
                    "A" "FIRST-HALF")
              (with-test-server
                  (:handler
                   (lambda (req)
                     (declare (ignore req))
                     (http-fetch
                      :get (format nil "https://right.test:~d/" port)
                      :on-body
                      (lambda (conn chunk)
                        (declare (ignore conn))
                        (push (sb-ext:octets-to-string chunk :external-format :ascii)
                              chunks)
                        (when (eq reads-as :never)
                          (funcall (tls-sym "ECDSA-VERIFY-P256-LIBSSL")
                                   (zeros 32) (zeros 64)
                                   (base64url-decode
                                    "f83OJ3D2xF1Bg8vub9tLe1gHMzV76e8Tus9uPHvRVEU")
                                   (base64url-decode
                                    "x_FEzRu9m36HLN_tue659LNpXW6pCyStikYjKIWI5a0"))
                          (let ((idle (funcall (tls-sym "%SSL-NEW")
                                               (funcall (tls-sym "ENSURE-SSL-CTX")))))
                            (setf reads-as
                                  (funcall (tls-sym "%SSL-GET-ERROR") idle -1))
                            (funcall (tls-sym "%SSL-FREE") idle))
                          (send "B" "SECOND-HALF" "0" ""))
                        nil)
                      :then (lambda (status headers body)
                              (declare (ignore headers body))
                              (setf final status)
                              (make-text-response 200 "relayed")))))
                (test-http-request :get "/relay")))
            (check "control: the dirtied queue reads as SSL_ERROR_SSL (1)"
                   reads-as 1)
            (check "https error queue: the fetch on that worker completed"
                   final 200)
            (check "https error queue: with both halves of the body"
                   (reverse chunks) '("FIRST-HALF" "SECOND-HALF")))))))))

(defun %read-relayed-request (peer &key head-only)
  "Read the request a held TLS peer copies to its output: the head, then
   the body as the head frames it, by Content-Length or chunked to its
   terminator. Returns (values HEAD BODY), the head a string and the body
   bytes; BODY is NIL when HEAD-ONLY, or when the output ended first.

   Chunked is read as this framework writes it, a size line and its data
   for each chunk, then a zero chunk with no trailer."
  (let* ((out (sb-ext:process-output peer))
         (lines (loop for line = (read-line out nil nil)
                      do (unless line
                           (return-from %read-relayed-request (values nil nil)))
                      until (string= line (string #\Return))
                      collect (string-right-trim '(#\Return) line)))
         (head (format nil "~{~a~%~}" lines)))
    (flet ((header (name)
             (loop for line in lines
                   for colon = (position #\: line)
                   when (and colon (string-equal name line :end2 colon))
                     return (string-trim " " (subseq line (1+ colon)))))
           (read-bytes (n)
             ;; N characters, each one byte, or NIL if the output ends.
             (let ((s (make-string n)))
               (when (= (read-sequence s out) n)
                 (map '(simple-array (unsigned-byte 8) (*)) #'char-code s)))))
      (values
       head
       (unless head-only
         (let ((declared (header "content-length")))
           (if declared
               (read-bytes (parse-integer declared))
               (let ((runs '()))
                 (loop
                   (let* ((size-line (read-line out nil nil))
                          (size (and size-line
                                     (parse-integer size-line :radix 16 :junk-allowed t))))
                     (cond
                       ((null size) (return nil))
                       ((zerop size)
                        (read-line out nil nil)
                        (return (apply #'concatenate '(simple-array (unsigned-byte 8) (*))
                                       (nreverse runs))))
                       (t
                        (let ((run (read-bytes size)))
                          (unless run (return nil))
                          (push run runs)
                          (read-line out nil nil))))))))))))))

(defun test-https-streamed-request-body ()
  "A request body forwarded upstream over TLS as it arrives, end to end:
   FORWARD-BODY into an https:// fetch. A body declared by Content-Length
   reaches the peer with that length, and one sent chunked reaches it
   chunked, each whole and in order, and the client hears the peer's
   answer. A peer that answers before the body has all gone answers the
   client, and the rest of the body is refused.

   :OUT-SEND reads while it writes, and under TLS either one can be waiting
   on the other direction, a write on readability or a read on
   writability, which a plain socket never asks for. The peer is s_server
   in relay mode, held open: what the fetch sends comes out on its output,
   which the test reads to the end of the body before giving the answer to
   its input. The early peer answers at the head and then reads slowly, so
   the body is still arriving when its answer does."
  (format t "~%HTTPS: a request body forwarded upstream as it arrives~%")
  (%call-with-https-fixture
   "https upload"
   (lambda (dir)
     (let* ((body (%pseudo-random-bytes (* 1024 1024) 81))
            (expected (format nil "got:~d:~a" (length body) (sha256-hex body)))
            (lock (sb-thread:make-mutex :name "https-upload"))
            (aborts nil)
            (port-box (list nil)))
       (labels ((answer (peer status text)
                  (let ((input (sb-ext:process-input peer)))
                    (format input "HTTP/1.1 ~d X~c~cContent-Length: ~d~c~c~
                                   Connection: close~c~c~c~c~a"
                            status #\Return #\Linefeed (length text) #\Return #\Linefeed
                            #\Return #\Linefeed #\Return #\Linefeed text)
                    (finish-output input)))
                (aborts-for (path)
                  (sb-thread:with-mutex (lock)
                    (loop for (p . r) in aborts when (string= p path) collect r)))
                (exchange (path peer reader-fn &key chunk-size (bytes body))
                  ;; (values REPLY SEEN): the client's answer for BYTES sent
                  ;; to PATH, and what READER-FN made of the relayed request.
                  (let* ((reader (sb-thread:make-thread (lambda () (funcall reader-fn peer))
                                                        :name "relayed request reader"))
                         (reply (%exchange-or-why (%form-post-bytes path bytes
                                                                 :chunk-size chunk-size
                                                                 :headers '("Connection: close"))
                                               :seconds 30)))
                    (values reply
                            (handler-case (sb-thread:join-thread reader :timeout 20)
                              (error () nil))))))
         (with-test-server
             (:handler (lambda (req) (declare (ignore req)) (make-error-response 404))
              :body-handler
              (lambda (req)
                (let ((path (http-request-path req)))
                  (forward-body
                   (http-fetch :put (format nil "https://right.test:~d/up" (first port-box))
                               :body :stream
                               :content-length (and (string= path "/length")
                                                    (parse-integer
                                                     (get-header req "content-length")))
                               :then (lambda (status headers b)
                                       (declare (ignore headers))
                                       (if (eql status 200)
                                           (make-text-response
                                            200 (sb-ext:octets-to-string
                                                 b :external-format :latin-1))
                                           (make-error-response (or status 502)))))
                   :max-size nil
                   :on-abort (lambda (conn reason)
                               (declare (ignore conn))
                               (sb-thread:with-mutex (lock)
                                 (push (cons path reason) aborts)))))))
           ;; ---- forwarded whole, framed as it arrived ----
           (loop for (path chunk-size framing)
                   in '(("/length" nil "content-length: 1048576")
                        ("/chunked" 65521 "transfer-encoding: chunked"))
                 do (%call-with-held-tls-peer
                     dir "right"
                     (lambda (port peer)
                       (check (format nil "https upload ~a: the peer is listening" path)
                              (not (null port)) t)
                       (when port
                         (setf (first port-box) port)
                         (multiple-value-bind (reply seen)
                             (exchange path peer
                                       (lambda (peer)
                                         (multiple-value-bind (head got)
                                             (%read-relayed-request peer)
                                           (when got
                                             (answer peer 200 (format nil "got:~d:~a" (length got)
                                                                      (sha256-hex got))))
                                           (list head got)))
                                       :chunk-size chunk-size)
                           (check (format nil "https upload ~a: framed as it arrived" path)
                                  (and seen (search framing (first seen) :test #'char-equal) t)
                                  t)
                           (check (format nil "https upload ~a: the peer got it whole" path)
                                  (and seen (equalp (second seen) body)) t)
                           (check (format nil "https upload ~a: the client heard the peer" path)
                                  (and (search "HTTP/1.1 200" reply) (search expected reply) t)
                                  t))))))
           ;; ---- a peer that answers first ----
           ;; A body larger than the socket buffers on the way can take in
           ;; while the answer is on its way back, so it is still arriving
           ;; when the answer does.
           (%call-with-held-tls-peer
            dir "right"
            (lambda (port peer)
              (check "https upload early: the peer is listening" (not (null port)) t)
              (when port
                (setf (first port-box) port)
                (let ((reply (exchange "/early" peer
                                       (lambda (peer)
                                         (%read-relayed-request peer :head-only t)
                                         (answer peer 413 "refused")
                                         ;; Read on slowly to the end, so
                                         ;; the peer is never held writing
                                         ;; its output.
                                         (let ((buf (make-string 16384))
                                               (out (sb-ext:process-output peer)))
                                           (loop while (= (read-sequence buf out) (length buf))
                                                 do (sleep 0.005))))
                                       :bytes (%pseudo-random-bytes (* 16 1024 1024) 82))))
                  (check "https upload early: the peer's answer reached the client"
                         (and (search "HTTP/1.1 413" reply) t) t)
                  (check "https upload early: and the rest of the body was refused"
                         (loop repeat 100 until (aborts-for "/early") do (sleep 0.05)
                               finally (return (aborts-for "/early")))
                         '(:refused))))))
           (check "https upload: nothing aborted the bodies forwarded whole"
                  (list (aborts-for "/length") (aborts-for "/chunked"))
                  '(nil nil))))))))

(defun test-ssl-read-classification ()
  "Every branch of the SSL_read classifier, and the blocking wrapper's one
   difference from it.

   This code decides whether a truncated HTTPS response reaches an
   application as success. It has carried that decision since the TLS path
   was written and has never had a direct assertion on it — only the
   end-to-end tests that happen to route through it on the happy path,
   which exercise exactly one of its branches.

   Both optionals are supplied at every call, so SSL is never dereferenced
   and NIL is safe to pass. That is not a trick: it is the same shape a
   real caller uses, because a caller that had to branch on WANT_READ
   first has already sampled both.

   The ECONNRESET case is the MITM one. Provoking a real reset mid-body
   would need a peer that can be made to send RST rather than FIN at a
   chosen moment, which openssl s_server gives no way to arrange; the
   branch is asserted directly instead, and that is stated rather than
   implied."
  (format t "~%SSL_read classification~%")
  (let ((classify (tls-sym "SSL-READ-EOF-OR-RAISE"))
        (blocking (tls-sym "SSL-BLOCKING-READ-EOF-OR-RAISE"))
        (syscall  (symbol-value (tls-sym "+SSL-ERROR-SYSCALL+")))
        (zero-ret (symbol-value (tls-sym "+SSL-ERROR-ZERO-RETURN+")))
        (want-rd  (symbol-value (tls-sym "+SSL-ERROR-WANT-READ+")))
        (want-wr  (symbol-value (tls-sym "+SSL-ERROR-WANT-WRITE+")))
        (eagain   (symbol-value (find-symbol "+EAGAIN+" :web-skeleton)))
        (econnreset 104))
    ;; A clean close_notify is the only unambiguous end of stream.
    (check "classify: ZERO_RETURN is a clean end of stream"
           (attempt (funcall classify nil 0 0 zero-ret)) :eof)
    ;; errno 0 is end-of-stream without close_notify. Benign, and the
    ;; framing signal HTTP/1.0-style servers actually use.
    (check "classify: SYSCALL with errno 0 is end of stream"
           (attempt (funcall classify nil -1 0 syscall)) :eof)
    ;; Would-block, not "the receive timeout fired", which is true only
    ;; on a blocking socket.
    (check "classify: SYSCALL with EAGAIN is would-block, not an error"
           (attempt (funcall classify nil -1 eagain syscall)) :again)
    ;; The one that must never be quiet.
    (check "classify: SYSCALL with ECONNRESET raises"
           (stringp (attempt (funcall classify nil -1 econnreset syscall))) t)
    ;; ATTEMPT wraps the whole expression, not just the call. A revert
    ;; that answers :EOF here would make SEARCH raise a type error
    ;; *outside* a narrower wrapper, and the run would end instead of
    ;; reporting -- which is the failure mode this suite spent a round
    ;; removing.
    (check "classify: and the message names the transport failure"
           ;; Two ATTEMPTs, and both are needed. The inner one turns the
           ;; expected raise into its text so SEARCH has something to look
           ;; at; the outer one catches SEARCH itself when a revert answers
           ;; a keyword instead, so the check fails rather than ending the
           ;; run.
           (attempt (and (search "transport error"
                                 (attempt (funcall classify nil -1 econnreset syscall)))
                         t))
           t)
    ;; Continuable codes are the caller's, and arriving here means a caller
    ;; forgot. Loud, because silence would look like a transport failure.
    (check "classify: WANT_READ here is a caller bug, and says so"
           ;; Two ATTEMPTs, and both are needed. The inner one turns the
           ;; expected raise into its text so SEARCH has something to look
           ;; at; the outer one catches SEARCH itself when a revert answers
           ;; a keyword instead, so the check fails rather than ending the
           ;; run.
           (attempt (and (search "continuable"
                                 (attempt (funcall classify nil -1 0 want-rd)))
                         t))
           t)
    (check "classify: WANT_WRITE likewise"
           ;; Two ATTEMPTs, and both are needed. The inner one turns the
           ;; expected raise into its text so SEARCH has something to look
           ;; at; the outer one catches SEARCH itself when a revert answers
           ;; a keyword instead, so the check fails rather than ending the
           ;; run.
           (attempt (and (search "continuable"
                                 (attempt (funcall classify nil -1 0 want-wr)))
                         t))
           t)
    ;; The blocking wrapper differs in what a would-block means. OpenSSL
    ;; reports a blocking socket's receive-timeout expiry as WANT_READ (a
    ;; renegotiating read's send expiry as WANT_WRITE); some paths report
    ;; SYSCALL with EAGAIN. All of them are the timeout on that socket.
    ;; TEST-TLS-BLOCKING-READ-TIMEOUT-IS-REPORTED-AS-ONE provokes the
    ;; real one.
    (check "blocking: WANT_READ is the receive timeout, and raises"
           (attempt (and (search "timed out"
                                 (attempt (funcall blocking nil -1 0 want-rd)))
                         t))
           t)
    (check "blocking: WANT_WRITE too"
           (attempt (and (search "timed out"
                                 (attempt (funcall blocking nil -1 0 want-wr)))
                         t))
           t)
    (check "blocking: EAGAIN is the receive timeout, and raises"
           ;; Two ATTEMPTs, and both are needed. The inner one turns the
           ;; expected raise into its text so SEARCH has something to look
           ;; at; the outer one catches SEARCH itself when a revert answers
           ;; a keyword instead, so the check fails rather than ending the
           ;; run.
           (attempt (and (search "timed out"
                                 (attempt (funcall blocking nil -1 eagain syscall)))
                         t))
           t)
    (check "blocking: end of stream still passes through"
           (attempt (funcall blocking nil -1 0 syscall)) :eof)
    (check "blocking: and a transport failure is still loud"
           ;; Two ATTEMPTs, and both are needed. The inner one turns the
           ;; expected raise into its text so SEARCH has something to look
           ;; at; the outer one catches SEARCH itself when a revert answers
           ;; a keyword instead, so the check fails rather than ending the
           ;; run.
           (attempt (and (search "transport error"
                                 (attempt (funcall blocking nil -1 econnreset syscall)))
                         t))
           t)))

(defun test-tls-client-ssl ()
  "TLS-CLIENT-SSL applies SNI, and the SSL says so when asked.

   This exists because the function was extracted out of TLS-CONNECT so the
   blocking and non-blocking handshakes could share one copy, and nothing
   in this tree exercises TLS-CONNECT — there is no HTTPS integration test,
   which makes an extraction from it a change with no detector. The two
   settings it carries are exactly the two whose absence a successful
   handshake does not report, so a silent regression would surface as
   somebody's traffic being verified against the wrong certificate.

   The read-back is the assertion with teeth.
   SSL_set_tlsext_host_name answers 1 without that guaranteeing the name is
   what a handshake will send, so checking the return value proves nothing a
   wrong-offset or wrong-entry-point call would fail — the same trap the
   min-proto-version ctrl already has a GET twin for.

   No connection is needed: SSL_set_fd only attaches a descriptor to the
   BIO, and nothing here handshakes."
  (format t "~%TLS client SSL setup~%")
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                               :type :stream :protocol :tcp))
        (ssl nil))
    (unwind-protect
         (let ((host "example.invalid"))
           (setf ssl (funcall (tls-sym "TLS-CLIENT-SSL")
                              host
                              (sb-bsd-sockets:socket-file-descriptor socket)))
           (check "tls-client-ssl returns an SSL" (not (null ssl)) t)
           (check "tls-client-ssl: SNI reads back off the SSL"
                  (funcall (tls-sym "%SSL-GET-SERVERNAME")
                           ssl
                           (symbol-value (tls-sym "+TLSEXT-NAMETYPE-HOST-NAME+")))
                  host))
      (when ssl (ignore-errors (funcall (tls-sym "%SSL-FREE") ssl)))
      (ignore-errors (sb-bsd-sockets:socket-close socket)))))

(defun test-tls-registration ()
  (format t "~%TLS Registration~%")
  (check "tls-outbound-setup-fn set"
         (not (null (symbol-value (tls-sym "*TLS-OUTBOUND-SETUP-FN*")))) t)
  (check "https-stream-fn set"
         (not (null web-skeleton:*https-stream-fn*)) t))

(defun test-ssl-ctx-init ()
  ;; Smoke the shared-context init path for real. Registration checks
  ;; alone can't catch an FFI-level mistake — a binding that names the
  ;; wrong libssl entry point (SSL_ctrl for SSL_CTX_ctrl is the easy
  ;; mixup) or passes the wrong struct type loads cleanly and only
  ;; misbehaves when the call executes. ENSURE-SSL-CTX runs the whole
  ;; init sequence (OPENSSL_init_ssl, SSL_CTX_new, TLS 1.2 floor via
  ;; SSL_CTX_ctrl, CA paths, verify mode) with zero network, so it
  ;; belongs in the default suite whenever libssl is present.
  ;; Idempotent — the context is created once per process and cached,
  ;; so running it here just means the first later HTTPS fetch finds
  ;; it warm.
  ;;
  ;; The read-back check is the one with teeth. Empirically (OpenSSL
  ;; 3.5.4): the mixed-up SET returns 1 — success by every visible
  ;; measure — while the floor lands at a garbage offset, so only
  ;; reading min_proto_version back off the context distinguishes a
  ;; correct init from a lucky one.
  (format t "~%SSL context init~%")
  (check "ensure-ssl-ctx initializes shared context"
         (handler-case (and (funcall (tls-sym "ENSURE-SSL-CTX")) t)
           (error (e) (format nil "error: ~a" e)))
         t)
  (check "TLS 1.2 floor reads back off the context"
         (handler-case
             (funcall (tls-sym "%SSL-CTX-CTRL")
                      (funcall (tls-sym "ENSURE-SSL-CTX"))
                      (symbol-value
                       (tls-sym "+SSL-CTRL-GET-MIN-PROTO-VERSION+"))
                      0 (sb-sys:int-sap 0))
           (error (e) (format nil "error: ~a" e)))
         (symbol-value (tls-sym "+TLS1-2-VERSION+"))))

(defun test-ssl-ctx-a-saved-image-starts-without-it ()
  "A process started from a saved image does not take the SSL_CTX it was
   saved with for its own. FORGET-SSL-CTX is on SBCL's init hooks, which
   such a process runs as it starts; called here as it would call it, it
   leaves the process with no context, and the next use makes another,
   which an SSL is made on. Taken for its own instead, the context is an
   address in the process that saved the image, and SSL_new on it there
   faults. Not on the save hooks, which SBCL runs before it refuses a save
   with other threads running. What is on the save hooks only puts it at
   the head of the init hooks, ahead of a hook an application pushed after
   loading the framework, which SBCL would run first and which may make an
   HTTPS fetch: called here, on a list with such a hook ahead of it, it
   moves it to the head.

   The context let go of here is this process's, and freed: an SSL still
   made from it holds a reference of its own."
  (format t "~%SSL context: a saved image starts without it~%")
  (check "forgetting the context is on the init hooks, not the save hooks"
         (list (and (member (tls-sym "FORGET-SSL-CTX") sb-ext:*init-hooks*) t)
               (and (member (tls-sym "FORGET-SSL-CTX") sb-ext:*save-hooks*) t))
         '(t nil))
  (check "at the save, it is put ahead of a hook an application pushed later"
         (list (and (member (tls-sym "FORGET-SSL-CTX-FIRST") sb-ext:*save-hooks*) t)
               ;; Set and put back, not bound: SBCL makes it a global.
               (let ((saved sb-ext:*init-hooks*))
                 (unwind-protect
                      (progn
                        (setf sb-ext:*init-hooks*
                              (list 'an-application-hook
                                    (tls-sym "FORGET-SSL-CTX")))
                        (funcall (tls-sym "FORGET-SSL-CTX-FIRST"))
                        (copy-list sb-ext:*init-hooks*))
                   (setf sb-ext:*init-hooks* saved))))
         (list t (list (tls-sym "FORGET-SSL-CTX") 'an-application-hook)))
  (let ((old (funcall (tls-sym "ENSURE-SSL-CTX"))))
    (funcall (tls-sym "FORGET-SSL-CTX"))
    (check "the process is left with no context"
           (symbol-value (tls-sym "*SSL-CTX*"))
           nil)
    (check "the next use makes another, and an SSL is made on it"
           (handler-case
               (let ((ssl (funcall (tls-sym "%SSL-NEW")
                                   (funcall (tls-sym "ENSURE-SSL-CTX")))))
                 (prog1 (not (sb-sys:sap= (sb-alien:alien-sap ssl)
                                          (sb-sys:int-sap 0)))
                   (funcall (tls-sym "%SSL-FREE") ssl)))
             (error (e) (format nil "error: ~a" e)))
           t)
    (unless (eq old (symbol-value (tls-sym "*SSL-CTX*")))
      (funcall (tls-sym "%SSL-CTX-FREE") old))))
