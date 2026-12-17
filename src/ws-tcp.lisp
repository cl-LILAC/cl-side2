;;;; ws-tcp.lisp — Non-blocking AF_INET TCP + Happy-Eyeballs multi-endpoint racing + fail-closed TLS hook
;;;;
;;;; Guarantees:
;;;; - Non-blocking multi-endpoint Happy-Eyeballs staggered racing (e.g. LAN + Tailscale).
;;;; - Immediately closes all losing sockets cleanly when a winner connects.
;;;; - Ignores stale attempt/generation callbacks.
;;;; - TLS hook ready for Phase 3: if tls-p / wss:// is requested without a verified TLS wrapper,
;;;;   FAILS CLOSED immediately (never silently downgrades to cleartext!).

(in-package #:cl-side2)

(defstruct (ws-endpoint (:constructor make-ws-endpoint (&key (host "127.0.0.1")
                                                             (port 8782)
                                                             (path "/v1")
                                                             (tls-p nil)
                                                             (expected-pin nil))))
  (host "127.0.0.1" :type string)
  (port 8782 :type integer)
  (path "/v1" :type string)
  (tls-p nil)
  (expected-pin nil :type (or null string)))

(defun parse-ws-url (url)
  "Parse ws:// or wss:// URL into a WS-ENDPOINT struct."
  (let* ((s (string-trim '(#\Space #\Tab #\Return #\Newline) url))
         (tls-p nil)
         (default-port 8782)
         (rest (cond
                 ((and (>= (length s) 6) (string-equal s "wss://" :end1 6))
                  (setf tls-p t default-port 443)
                  (subseq s 6))
                 ((and (>= (length s) 5) (string-equal s "ws://" :end1 5))
                  (setf tls-p nil default-port 8782)
                  (subseq s 5))
                 (t s)))
         (slash (position #\/ rest))
         (hostport (if slash (subseq rest 0 slash) rest))
         (path (if slash (subseq rest slash) "/v1"))
         (colon (position #\: hostport :from-end t)))
    (multiple-value-bind (host port)
        (if (and colon (not (position #\] hostport :start colon)))
            (let ((p (ignore-errors (parse-integer hostport :start (1+ colon)))))
              (unless (and (integerp p) (<= 1 p 65535))
                (error 'side2-protocol-error :reason (format nil "invalid port in WS URL ~S" url)))
              (values (string-trim "[]" (subseq hostport 0 colon)) p))
            (values (string-trim "[]" hostport) default-port))
      (make-ws-endpoint :host host :port port :path path :tls-p tls-p))))

(defun parse-ws-urls (spec)
  "Parse a URL string (single or comma/whitespace-separated) or list of URL strings / WS-ENDPOINT structs
into a list of WS-ENDPOINT structs."
  (labels ((split-str (s)
             (let ((out nil)
                   (len (length s))
                   (start 0))
               (loop while (< start len) do
                 (let ((sep (position-if (lambda (c) (member c '(#\, #\Space #\Tab #\Return #\Newline)))
                                         s :start start)))
                   (let ((part (subseq s start (or sep len))))
                     (when (> (length part) 0)
                       (push (parse-ws-url part) out)))
                   (if sep
                       (setf start (1+ sep))
                       (return))))
               (nreverse out))))
    (cond
      ((null spec) nil)
      ((typep spec 'ws-endpoint) (list spec))
      ((stringp spec) (split-str spec))
      ((listp spec)
       (loop for item in spec
             nconc (parse-ws-urls item)))
      (t
       (error 'side2-transport-error :kind :config
              :reason (format nil "unsupported WS endpoint spec: ~S" spec))))))

(defstruct (%tcp-attempt (:constructor %make-tcp-attempt))
  (id 0 :type integer)
  (generation 0 :type integer)
  (endpoint nil)
  (socket nil)
  (started-ms 0 :type integer)
  (state :pending)) ; :pending | :connecting | :connected | :failed | :closed

(defclass ws-tcp-transport (ws-socket-transport)
  ((endpoints       :initarg :endpoints       :initform nil :accessor tcp-transport-endpoints)
   (stagger-ms      :initarg :stagger-ms      :initform 250 :accessor tcp-transport-stagger-ms)
   (connect-timeout-ms :initarg :connect-timeout-ms :initform 5000 :accessor tcp-transport-connect-timeout-ms)
   ;; TLS hook: (lambda (socket endpoint) -> (values read-fn write-fn close-fn))
   ;; MUST verify peer cert/pin. When NIL and an endpoint has tls-p=T, transport FAILS CLOSED!
   (tls-wrapper     :initarg :tls-wrapper     :initform nil :accessor tcp-transport-tls-wrapper)
   (attempts        :initarg :attempts        :initform nil :accessor %tcp-attempts)
   (next-attempt-id :initarg :next-attempt-id :initform 1   :accessor %tcp-next-attempt-id)
   (next-launch-idx :initarg :next-launch-idx :initform 0   :accessor %tcp-next-launch-idx)
   (next-launch-ms  :initarg :next-launch-ms  :initform 0   :accessor %tcp-next-launch-ms)
   (race-deadline   :initarg :race-deadline   :initform nil :accessor %tcp-race-deadline)
   (winner-endpoint :initarg :winner-endpoint :initform nil :accessor tcp-transport-winner-endpoint))
  (:default-initargs
   :subprotocol +ws-subprotocol-v2+
   :require-subprotocol t))

(defun make-ws-tcp-transport (&key url urls endpoints
                                   (subprotocol +ws-subprotocol-v2+)
                                   (require-subprotocol (string= subprotocol +ws-subprotocol-v2+))
                                   token
                                   extra-headers
                                   tls-wrapper
                                   (stagger-ms 250)
                                   (connect-timeout-ms 5000)
                                   (handshake-timeout-ms *default-handshake-timeout-ms*)
                                   (max-send-queue-bytes *default-max-send-queue-bytes*))
  "Construct an AF_INET WebSocket transport with Happy-Eyeballs multi-endpoint racing.
Supply :URL, :URLS, or :ENDPOINTS (list of WS-ENDPOINT).
If any endpoint uses TLS (wss:// or :tls-p t) and :TLS-WRAPPER is NIL, connect FAILS CLOSED."
  (let ((eps (append (parse-ws-urls url)
                     (parse-ws-urls urls)
                     (parse-ws-urls endpoints))))
    (when (null eps)
      (error 'side2-transport-error :kind :config :reason "ws-tcp-transport requires at least one endpoint"))
    (when (and (stringp subprotocol) (string= subprotocol +ws-subprotocol-v2+))
      (dolist (ep eps)
        (when (%path-has-query-token-p (ws-endpoint-path ep))
          (error 'side2-protocol-error
                 :host (ws-endpoint-host ep)
                 :reason "query-string token is forbidden on side2.v2; pass :token for Authorization: Bearer"))))
    (make-instance 'ws-tcp-transport
                   :endpoints eps
                   :subprotocol subprotocol
                   :require-subprotocol require-subprotocol
                   :token token
                   :extra-headers extra-headers
                   :tls-wrapper tls-wrapper
                   :stagger-ms stagger-ms
                   :connect-timeout-ms connect-timeout-ms
                   :handshake-timeout-ms handshake-timeout-ms
                   :max-send-queue-bytes max-send-queue-bytes)))

(defun %tcp-close-all-attempts (tr &optional except-attempt)
  "Close every racing socket except EXCEPT-ATTEMPT cleanly."
  (dolist (att (%tcp-attempts tr))
    (unless (eq att except-attempt)
      (when (%tcp-attempt-socket att)
        (%socket-safe-close (%tcp-attempt-socket att))
        (setf (%tcp-attempt-socket att) nil))
      (setf (%tcp-attempt-state att) :closed)))
  (setf (%tcp-attempts tr) nil))

(defmethod transport-fds ((tr ws-tcp-transport))
  (if (eq (%tr-state tr) :connecting)
      (loop for att in (%tcp-attempts tr)
            for sock = (%tcp-attempt-socket att)
            for fd = (and sock (ignore-errors (sb-bsd-sockets:socket-file-descriptor sock)))
            when fd collect fd)
      (call-next-method)))

(defmethod transport-fd ((tr ws-tcp-transport))
  (or (call-next-method)
      (first (transport-fds tr))))

(defun %resolve-ipv4-address (host)
  "Resolve dotted IPv4 literal or hostname to a 4-byte (unsigned-byte 8) vector."
  (let ((parts nil)
        (start 0)
        (len (length host)))
    ;; Fast path: dotted IPv4 literal (avoids DNS lookup altogether)
    (block parse-v4
      (loop
        (let* ((dot (position #\. host :start start))
               (end (or dot len))
               (num (ignore-errors (parse-integer host :start start :end end))))
          (unless (and (integerp num) (<= 0 num 255))
            (return-from parse-v4 nil))
          (push num parts)
          (if dot
              (setf start (1+ dot))
              (return))))
      (when (= (length parts) 4)
        (return-from %resolve-ipv4-address
          (make-array 4 :element-type '(unsigned-byte 8) :initial-contents (nreverse parts))))))
  (let ((ent (sb-bsd-sockets:get-host-by-name host)))
    (sb-bsd-sockets:host-ent-address ent)))

(defun %tcp-launch-attempt (tr endpoint now-ms)
  "Start a single non-blocking TCP connection attempt to ENDPOINT.
NEVER silently downgrades TLS endpoints to cleartext."
  (when (and (ws-endpoint-tls-p endpoint) (null (tcp-transport-tls-wrapper tr)))
    (error 'side2-transport-error
           :kind :tls-unavailable
           :host (ws-endpoint-host endpoint)
           :reason "TLS (wss://) requested without a verified TLS backend; refusing cleartext downgrade"))
  (let* ((gen (%tr-generation tr))
         (aid (%tcp-next-attempt-id tr))
         (att (%make-tcp-attempt :id aid :generation gen :endpoint endpoint :started-ms now-ms :state :connecting))
         (sock (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (incf (%tcp-next-attempt-id tr))
    (setf (sb-bsd-sockets:non-blocking-mode sock) t
          (%tcp-attempt-socket att) sock)
    (handler-case
        (let ((addr (%resolve-ipv4-address (ws-endpoint-host endpoint))))
          (sb-bsd-sockets:socket-connect sock addr (ws-endpoint-port endpoint))
          (setf (%tcp-attempt-state att) :connected))
      (sb-bsd-sockets:operation-in-progress ()
        (setf (%tcp-attempt-state att) :connecting))
      (error (e)
        (declare (ignore e))
        (%socket-safe-close sock)
        (setf (%tcp-attempt-socket att) nil
              (%tcp-attempt-state att) :failed)))
    (push att (%tcp-attempts tr))
    att))

(defun %tcp-promote-winner (tr att now-ms)
  "Promote winning attempt ATT to the active transport socket, closing all losers cleanly.
Rejects stale attempts whose generation does not match TR's current generation."
  (unless (= (%tcp-attempt-generation att) (%tr-generation tr))
    (%socket-safe-close (%tcp-attempt-socket att))
    (setf (%tcp-attempt-socket att) nil
          (%tcp-attempt-state att) :closed)
    (return-from %tcp-promote-winner nil))
  (let ((sock (%tcp-attempt-socket att))
        (ep (%tcp-attempt-endpoint att)))
    ;; Immediately close all losing attempts!
    (%tcp-close-all-attempts tr att)
    (setf (%tcp-attempt-socket att) nil
          (tcp-transport-winner-endpoint tr) ep
          (%tr-socket tr) sock
          (%tr-path tr) (ws-endpoint-path ep)
          (%tr-host-header tr) (ws-endpoint-host ep)
          (%tr-port-header tr) (ws-endpoint-port ep))
    ;; Fail-closed TLS wrapping before disclosing any token or HTTP Upgrade bytes!
    (when (ws-endpoint-tls-p ep)
      (let ((wrapper (tcp-transport-tls-wrapper tr)))
        (unless wrapper
          (%tr-reset-io-state tr)
          (setf (%tr-state tr) :failed)
          (error 'side2-transport-error
                 :kind :tls-unavailable
                 :host (ws-endpoint-host ep)
                 :reason "TLS (wss://) requested without a verified TLS backend; refusing cleartext downgrade"))
        (multiple-value-bind (rfn wfn cfn) (funcall wrapper sock ep)
          (setf (%tr-read-fn tr) rfn
                (%tr-write-fn tr) wfn
                (%tr-close-fn tr) cfn))))
    (%tr-begin-handshake tr now-ms)
    t))

(defmethod transport-connect ((tr ws-tcp-transport))
  (%tcp-close-all-attempts tr)
  (%tr-reset-io-state tr)
  (incf (%tr-generation tr))
  ;; Validate fail-closed TLS policy upfront if ALL endpoints require TLS and no wrapper is configured
  (when (and (every #'ws-endpoint-tls-p (tcp-transport-endpoints tr))
             (null (tcp-transport-tls-wrapper tr)))
    (setf (%tr-state tr) :failed)
    (error 'side2-transport-error
           :kind :tls-unavailable
           :host (ws-endpoint-host (first (tcp-transport-endpoints tr)))
           :reason "TLS (wss://) requested without a verified TLS backend; refusing cleartext downgrade"))
  (let ((now (monotonic-ms)))
    (setf (%tr-state tr) :connecting
          (%tcp-next-launch-idx tr) 0
          (%tcp-next-launch-ms tr) now
          (%tcp-race-deadline tr) (+ now (tcp-transport-connect-timeout-ms tr))
          (tcp-transport-winner-endpoint tr) nil)
    ;; Launch first endpoint immediately
    (let ((att (%tcp-launch-attempt tr (first (tcp-transport-endpoints tr)) now)))
      (setf (%tcp-next-launch-idx tr) 1
            (%tcp-next-launch-ms tr) (+ now (tcp-transport-stagger-ms tr)))
      (when (eq (%tcp-attempt-state att) :connected)
        (%tcp-promote-winner tr att now))))
  tr)

(defmethod transport-close ((tr ws-tcp-transport) &key (code 1000) (reason "client close"))
  (%tcp-close-all-attempts tr)
  (call-next-method tr :code code :reason reason))

(defmethod transport-next-deadline-ms ((tr ws-tcp-transport) now-ms)
  (if (eq (%tr-state tr) :connecting)
      (let ((deadlines nil))
        (when (%tcp-race-deadline tr)
          (push (%tcp-race-deadline tr) deadlines))
        (when (< (%tcp-next-launch-idx tr) (length (tcp-transport-endpoints tr)))
          (push (%tcp-next-launch-ms tr) deadlines))
        (when deadlines (reduce #'min deadlines)))
      (call-next-method)))

(defmethod transport-poll ((tr ws-tcp-transport) now-ms)
  (when (eq (%tr-state tr) :connecting)
    (handler-case
        (let ((eps (tcp-transport-endpoints tr)))
          ;; Launch next Happy-Eyeballs endpoint when stagger timer expires (or all current failed)
          (loop while (and (< (%tcp-next-launch-idx tr) (length eps))
                           (or (>= now-ms (%tcp-next-launch-ms tr))
                               (every (lambda (a) (member (%tcp-attempt-state a) '(:failed :closed)))
                                      (%tcp-attempts tr))))
                do (let ((att (%tcp-launch-attempt tr (nth (%tcp-next-launch-idx tr) eps) now-ms)))
                     (incf (%tcp-next-launch-idx tr))
                     (setf (%tcp-next-launch-ms tr) (+ now-ms (tcp-transport-stagger-ms tr)))
                     (when (eq (%tcp-attempt-state att) :connected)
                       (%tcp-promote-winner tr att now-ms)
                       (return))))
          ;; Probe any in-progress attempts for connect completion or SO_ERROR
          (when (eq (%tr-state tr) :connecting)
            (dolist (att (%tcp-attempts tr))
              (when (and (eq (%tcp-attempt-state att) :connecting)
                         (= (%tcp-attempt-generation att) (%tr-generation tr)))
                (let* ((sock (%tcp-attempt-socket att))
                       (so-err (and sock (ignore-errors (sb-bsd-sockets:sockopt-error sock)))))
                  (cond
                    ((and (integerp so-err) (/= so-err 0))
                     (%socket-safe-close sock)
                     (setf (%tcp-attempt-socket att) nil
                           (%tcp-attempt-state att) :failed))
                    ((and sock (ignore-errors (sb-bsd-sockets:socket-peername sock)))
                     (setf (%tcp-attempt-state att) :connected)
                     (%tcp-promote-winner tr att now-ms)
                     (return)))))))
          ;; Check if all endpoints failed or race timed out
          (when (eq (%tr-state tr) :connecting)
            (cond
              ((and (>= (%tcp-next-launch-idx tr) (length eps))
                    (every (lambda (a) (member (%tcp-attempt-state a) '(:failed :closed)))
                           (%tcp-attempts tr)))
               (%tcp-close-all-attempts tr)
               (setf (%tr-state tr) :failed)
               (return-from transport-poll
                 (list (list :error (make-condition 'side2-transport-error
                                                    :kind :connect
                                                    :reason "all TCP endpoints failed to connect")))))
              ((and (%tcp-race-deadline tr) (>= now-ms (%tcp-race-deadline tr)))
               (%tcp-close-all-attempts tr)
               (setf (%tr-state tr) :failed)
               (return-from transport-poll
                 (list (list :error (make-condition 'side2-transport-error
                                                    :kind :timeout
                                                    :reason "TCP Happy-Eyeballs connect timed out"))))))))
      (side2-error (e)
        (%tcp-close-all-attempts tr)
        (%tr-reset-io-state tr)
        (setf (%tr-state tr) :failed)
        (return-from transport-poll (list (list :error e))))))
  (call-next-method))
