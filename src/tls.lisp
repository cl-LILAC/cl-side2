;;;; Optional Linux/SBCL OpenSSL adapter. The protocol core has no FFI
;;;; dependency. No TLS state is allocated before a WSS connection is made.
(in-package #:cl-side2)

;; The Linux ABIs supported here use unsigned long for uintptr_t, including
;; 32-bit x86. Pin each Lisp buffer only for the duration of the C call.
(sb-alien:define-alien-type %ssl-pointer sb-alien:unsigned-long)
(declaim (notinline %tls-symbol))
(defun %tls-symbol (name)
  (sb-sys:foreign-symbol-sap name nil))

(defvar *openssl-loaded* nil)
(defvar *openssl-load-lock* (sb-thread:make-mutex :name "cl-side2 TLS initialization"))
(defvar *tls-sap-vars* nil)

(defun %reset-tls-cache ()
  "Clear cached OpenSSL foreign pointers before saving a Lisp image."
  (setf *openssl-loaded* nil)
  (dolist (var *tls-sap-vars*)
    (setf (symbol-value var) nil)))

(pushnew '%reset-tls-cache sb-ext:*save-hooks*)

;; A direct alien declaration fixes up the name at image load on 32-bit
;; SBCL, even with no WSS users. Resolve through SBCL's linkage table
;; after %LOAD-OPENSSL, cache each SAP for the running process, and clear
;; all cached pointers in SB-EXT:*SAVE-HOOKS* before dumping an image.
(macrolet ((define-tls-call ((symbol name) result &rest parameters)
             (let ((cache-var (intern (format nil "*TLS-SAP-~A*" name) (symbol-package name))))
               `(progn
                  (defvar ,cache-var nil)
                  (pushnew ',cache-var *tls-sap-vars*)
                  (defun ,name ,(mapcar #'first parameters)
                    (let ((sap (or ,cache-var (setf ,cache-var (%tls-symbol ,symbol)))))
                      (sb-alien:alien-funcall
                       (sb-alien:sap-alien
                        sap
                        (function ,result ,@(mapcar #'second parameters)))
                       ,@(mapcar #'first parameters))))))))
  (define-tls-call ("TLS_client_method" %tls-method) %ssl-pointer)
  (define-tls-call ("SSL_CTX_new" %tls-new-context) %ssl-pointer
    (method %ssl-pointer))
  (define-tls-call ("SSL_CTX_free" %tls-free-context) sb-alien:void
    (ctx %ssl-pointer))
  (define-tls-call ("SSL_CTX_set_verify" %tls-set-verify) sb-alien:void
    (ctx %ssl-pointer) (flags sb-alien:int) (callback %ssl-pointer))
  (define-tls-call ("SSL_CTX_load_verify_locations" %tls-set-roots) sb-alien:int
    (ctx %ssl-pointer) (file sb-alien:c-string) (dir %ssl-pointer))
  (define-tls-call ("SSL_CTX_set_default_verify_paths" %tls-default-roots) sb-alien:int
    (ctx %ssl-pointer))
  (define-tls-call ("SSL_CTX_ctrl" %tls-context-control) sb-alien:long
    (ctx %ssl-pointer) (cmd sb-alien:int) (value sb-alien:long) (data %ssl-pointer))
  (define-tls-call ("SSL_new" %tls-new) %ssl-pointer
    (ctx %ssl-pointer))
  (define-tls-call ("SSL_free" %tls-free) sb-alien:void
    (ssl %ssl-pointer))
  (define-tls-call ("SSL_set_fd" %tls-bind-fd) sb-alien:int
    (ssl %ssl-pointer) (fd sb-alien:int))
  (define-tls-call ("SSL_ctrl" %tls-sni) sb-alien:long
    (ssl %ssl-pointer) (cmd sb-alien:int) (kind sb-alien:long) (name sb-alien:c-string))
  (define-tls-call ("SSL_set_hostflags" %tls-host-flags) sb-alien:void
    (ssl %ssl-pointer) (flags sb-alien:unsigned-int))
  (define-tls-call ("SSL_set1_host" %tls-set-dns) sb-alien:int
    (ssl %ssl-pointer) (name sb-alien:c-string))
  (define-tls-call ("SSL_get0_param" %tls-parameters) %ssl-pointer
    (ssl %ssl-pointer))
  (define-tls-call ("X509_VERIFY_PARAM_set1_ip_asc" %tls-set-ip) sb-alien:int
    (param %ssl-pointer) (name sb-alien:c-string))
  (define-tls-call ("SSL_connect" %tls-connect) sb-alien:int
    (ssl %ssl-pointer))
  (define-tls-call ("SSL_get_verify_result" %tls-verify-result) sb-alien:long
    (ssl %ssl-pointer))
  (define-tls-call ("SSL_get0_peer_certificate" %tls-peer-certificate) %ssl-pointer
    (ssl %ssl-pointer))
  (define-tls-call ("SSL_get_error" %tls-status) sb-alien:int
    (ssl %ssl-pointer) (result sb-alien:int))
  (define-tls-call ("ERR_clear_error" %tls-reset-errors) sb-alien:void)
  (define-tls-call ("SSL_read" %tls-read) sb-alien:int
    (ssl %ssl-pointer) (data %ssl-pointer) (size sb-alien:int))
  (define-tls-call ("SSL_write" %tls-write) sb-alien:int
    (ssl %ssl-pointer) (data %ssl-pointer) (size sb-alien:int))
  (define-tls-call ("SSL_shutdown" %tls-shutdown) sb-alien:int
    (ssl %ssl-pointer)))

(defun %load-openssl ()
  (sb-thread:with-mutex (*openssl-load-lock*)
    (unless *openssl-loaded*
      (setf *openssl-loaded*
            (loop for name in '("libssl.so.4" "libssl.so.3")
                  when (ignore-errors (sb-alien:load-shared-object name) t)
                    return name))))
  (unless *openssl-loaded*
    (error 'side2-transport-error :kind :tls-unavailable
           :reason "WSS requires an OpenSSL 3 or 4 runtime")))

(defun %tls-error (reason)
  ;; No raw headers, certificate data, private file contents or request bytes.
  (error 'side2-transport-error :kind :tls :reason reason))

(defun %tls-identity (ssl host)
  (unless (and (plusp (length host)) (< (length host) 254)
               (not (char= #\. (char host 0)))
               (every (lambda (c) (and (< (char-code c) 128)
                                       (or (alphanumericp c) (find c ".-:")))) host))
    (%tls-error "invalid TLS server name"))
  ;; X509_CHECK_FLAG_NEVER_CHECK_SUBJECT | NO_PARTIAL_WILDCARDS.
  (%tls-host-flags ssl #x24)
  (unless (if (or (find #\: host) (every (lambda (c) (or (digit-char-p c) (char= c #\.))) host))
              (= 1 (%tls-set-ip (%tls-parameters ssl) host))
              ;; SSL_CTRL_SET_TLSEXT_HOSTNAME / TLSEXT_NAMETYPE_host_name.
              (and (= 1 (%tls-sni ssl 55 0 host)) (= 1 (%tls-set-dns ssl host))))
    (%tls-error "failed to configure server identity verification")))

(defun %ensure-writable-octets (buf &optional (len (length buf)))
  "Touch one byte per 4 KiB page of BUF before a foreign read(2)/SSL_read call.
On SBCL gencgc without soft card marks (e.g., 32-bit x86), promoted pages may be
mprotect(PROT_READ); kernel copy_to_user() then fails with EFAULT instead of
raising SIGSEGV for the GC write barrier."
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum len))
  (let ((n (min len (length buf))))
    (declare (type fixnum n))
    (when (> n 0)
      (loop for i of-type fixnum from 0 below n by 4096
            do (setf (aref buf i) 0))
      (setf (aref buf (the fixnum (1- n))) 0)))
  (values))

(defun open-verified-tls-io (fd host &key ca-file)
  "Wrap nonblocking FD with verified TLS 1.3 for HOST. CA-FILE, if provided,
replaces the system trust roots. Return read, write, release and readiness
functions suitable for OPEN-WS-STREAM. RELEASE frees TLS but never closes FD.
All operations are nonblocking. Only the first write drives the handshake."
  (%load-openssl)
  (let ((ctx 0) (ssl 0) (verified nil) (interest nil) (writing nil) (ready nil))
    (labels ((release ()
               (when (plusp ssl)
                 (when (and verified (not writing))
                   (%tls-reset-errors)
                   (%tls-shutdown ssl))
                 (%tls-free ssl)
                 (setf ssl 0))
               (when (plusp ctx)
                 (%tls-free-context ctx)
                 (setf ctx 0)))
             (would-block (rc)
               ;; SSL_get_error must run on the same thread as its operation,
               ;; with no intervening calls to OpenSSL.
               (case (%tls-status ssl rc)
                 (2 :read)
                 (3 :write)
                 (6 :eof)
                 (otherwise (%tls-error (if verified "TLS connection lost"
                                           "TLS handshake or server identity verification failed")))))
             (authenticate ()
               (when verified (return-from authenticate t))
               (%tls-reset-errors)
               (let ((rc (%tls-connect ssl)))
                 (cond
                   ((= rc 1)
                    (unless (and (zerop (%tls-verify-result ssl))
                                 (plusp (%tls-peer-certificate ssl)))
                      (%tls-error "server certificate verification failed"))
                    (setf interest nil verified t))
                   (t (setf interest (would-block rc))
                      (when (eq interest :eof)
                        (%tls-error "connection closed during TLS handshake"))
                      nil))))
             (read-input (buf)
               (when (or (not verified) writing)
                 (return-from read-input (values 0 :again)))
               (%tls-reset-errors)
               (let ((n (sb-sys:with-pinned-objects (buf)
                          (%ensure-writable-octets buf)
                          (%tls-read ssl (sb-sys:sap-int (sb-sys:vector-sap buf)) (length buf)))))
                 (setf interest nil)
                 (cond ((plusp n) (values n :ok))
                       (t (case (would-block n)
                            (:eof (values 0 :eof))
                            (:write (setf interest :write) (values 0 :again))
                            (otherwise (values 0 :again)))))))
             (write-output (buf start end)
               ;; Nothing in BUF (including an HTTP Authorization header)
               ;; may reach the network until verification succeeds.
               (unless (authenticate) (return-from write-output :again))
               (%tls-reset-errors)
               (let ((n (sb-sys:with-pinned-objects (buf)
                          (%tls-write ssl (+ (sb-sys:sap-int (sb-sys:vector-sap buf)) start)
                                      (min 16384 (- end start))))))
                 (cond ((plusp n) (setf interest nil writing nil) n)
                       (t (setf interest (would-block n) writing t)
                          (when (eq interest :eof)
                            (%tls-error "connection closed during TLS write"))
                          :again)))))
      (unwind-protect
           (progn
             (%tls-reset-errors)
             (setf ctx (%tls-new-context (%tls-method)))
             (unless (plusp ctx) (%tls-error "cannot initialize TLS context"))
             ;; SSL_CTRL_SET_MIN_PROTO_VERSION, TLS1_3_VERSION and
             ;; SSL_MODE_ACCEPT_MOVING_WRITE_BUFFER for relocating GC.
             (unless (and (= 1 (%tls-context-control ctx 123 #x0304 0))
                          (logbitp 1 (%tls-context-control ctx 33 2 0)))
               (%tls-error "TLS 1.3 unavailable"))
             (%tls-set-verify ctx 1 0)
             (unless (= 1 (if ca-file
                              (%tls-set-roots ctx (namestring ca-file) 0)
                              (%tls-default-roots ctx)))
               (%tls-error "cannot load TLS trust roots"))
             (setf ssl (%tls-new ctx))
             (unless (and (plusp ssl) (= 1 (%tls-bind-fd ssl fd)))
               (%tls-error "cannot bind TLS stream"))
             (%tls-identity ssl host)
             (setf ready t)
             (values #'read-input #'write-output #'release (lambda () interest)))
        (unless ready (release))))))
