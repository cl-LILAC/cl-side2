;;;; WebSocket state machine shared by native sockets and external I/O adapters.
;;;; No socket library or FFI is required by this module.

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
                (error 'side2-protocol-error :reason "invalid port in WS URL"))
              (values (string-trim "[]" (subseq hostport 0 colon)) p))
            (values (string-trim "[]" hostport) default-port))
      (when (or (zerop (length host)) (find #\@ host) (find #\? host)
                (some (lambda (c) (< (char-code c) 33)) host)
                (and (eq s rest) (search "://" s)))
        (error 'side2-protocol-error :reason "invalid WebSocket host or scheme"))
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
              :reason "unsupported WS endpoint spec")))))

(defun validate-ws-endpoints (endpoints &key authenticated)
  "Reject a mixed TLS/cleartext route or a URL credential before any dial."
  (when (and (some #'ws-endpoint-tls-p endpoints)
             (not (every #'ws-endpoint-tls-p endpoints)))
    (error 'side2-transport-error :kind :config
           :reason "all WebSocket alternatives must use the same encryption policy"))
  (dolist (ep endpoints)
    (when (%path-has-query-token-p (ws-endpoint-path ep))
      (error 'side2-protocol-error :reason "use an Authorization header instead of a URL credential"))
    (when (and authenticated (not (ws-endpoint-tls-p ep))
               (not (member (ws-endpoint-host ep) '("127.0.0.1" "::1" "localhost")
                            :test #'string-equal)))
      (error 'side2-transport-error :kind :config
             :reason "network credentials require WSS or a loopback tunnel"))
    (when (and (ws-endpoint-expected-pin ep) (not (ws-endpoint-tls-p ep)))
      (error 'side2-transport-error :kind :config :reason "a pinned endpoint requires WSS")))
  endpoints)

(defparameter *default-max-send-queue-bytes* (* 4 1024 1024))
(defparameter *default-handshake-timeout-ms* 5000)
(defparameter *default-ping-interval-ms* 20000)
(defparameter *default-pong-timeout-ms* 10000)

(defclass ws-stream-transport ()
  ((fd :initarg :fd :initform nil :accessor %tr-fd)
   (state                :initarg :state                :initform :disconnected :accessor %tr-state)
   (generation           :initarg :generation           :initform 0   :accessor %tr-generation)
   (subprotocol          :initarg :subprotocol          :initform +ws-subprotocol-v2+ :accessor %tr-requested-subprotocol)
   (negotiated-protocol  :initarg :negotiated-protocol  :initform nil :accessor %tr-negotiated-protocol)
   (require-subprotocol  :initarg :require-subprotocol  :initform t   :accessor %tr-require-subprotocol)
   (path                 :initarg :path                 :initform "/v2" :accessor %tr-path)
   (host-header          :initarg :host-header          :initform "localhost" :accessor %tr-host-header)
   (port-header          :initarg :port-header          :initform nil :accessor %tr-port-header)
   (token                :initarg :token                :initform nil :accessor %tr-token)
   (extra-headers        :initarg :extra-headers        :initform nil :accessor %tr-extra-headers)
   ;; Handshake state
   (expected-accept      :initarg :expected-accept      :initform nil :accessor %tr-expected-accept)
   (handshake-buf        :initarg :handshake-buf
                         :initform (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)
                         :accessor %tr-handshake-buf)
   (handshake-timeout-ms :initarg :handshake-timeout-ms :initform *default-handshake-timeout-ms* :accessor %tr-handshake-timeout-ms)
   (handshake-deadline   :initarg :handshake-deadline   :initform nil :accessor %tr-handshake-deadline)
   ;; Framing & I/O buffers
   (decoder              :initarg :decoder              :initform (make-ws-decoder) :accessor %tr-decoder)
   (rx-scratch           :initarg :rx-scratch
                         :initform (make-array 32768 :element-type '(unsigned-byte 8))
                         :accessor %tr-rx-scratch)
   ;; Bounded send queue: list of (octets . offset)
   (tx-queue             :initarg :tx-queue             :initform nil :accessor %tr-tx-queue)
   (tx-tail              :initform nil :accessor %tr-tx-tail)
   (tx-queued-bytes      :initarg :tx-queued-bytes      :initform 0   :accessor %tr-tx-queued-bytes)
   (max-send-queue-bytes :initarg :max-send-queue-bytes :initform *default-max-send-queue-bytes* :accessor %tr-max-send-queue-bytes)
   ;; Keepalive Ping/Pong timers (monotonic ms)
   (ping-interval-ms     :initarg :ping-interval-ms     :initform *default-ping-interval-ms* :accessor %tr-ping-interval-ms)
   (pong-timeout-ms      :initarg :pong-timeout-ms      :initform *default-pong-timeout-ms* :accessor %tr-pong-timeout-ms)
   (last-rx-ms           :initarg :last-rx-ms           :initform 0   :accessor %tr-last-rx-ms)
   (ping-sent-ms         :initarg :ping-sent-ms         :initform nil :accessor %tr-ping-sent-ms)
   ;; Optional custom raw I/O hooks (used by TLS wrapper in Phase 3 without changing framing logic)
   (read-fn              :initarg :read-fn              :initform nil :accessor %tr-read-fn)
   (write-fn             :initarg :write-fn             :initform nil :accessor %tr-write-fn)
   (interest-fn          :initarg :interest-fn         :initform nil :accessor %tr-interest-fn)
   (close-fn             :initarg :close-fn             :initform nil :accessor %tr-close-fn)))

(defmethod transport-state ((tr ws-stream-transport))
  (%tr-state tr))

(defmethod transport-generation ((tr ws-stream-transport))
  (%tr-generation tr))

(defmethod transport-subprotocol ((tr ws-stream-transport))
  (%tr-negotiated-protocol tr))

(defmethod transport-fd ((tr ws-stream-transport))
  (%tr-fd tr))

(defmethod %tr-raw-read ((tr ws-stream-transport) scratch)
  (funcall (%tr-read-fn tr) scratch))

(defmethod %tr-raw-write ((tr ws-stream-transport) octets start end)
  (funcall (%tr-write-fn tr) octets start end))

(defmethod %tr-reset-io-state ((tr ws-stream-transport))
  (when (%tr-close-fn tr)
    (ignore-errors (funcall (%tr-close-fn tr))))
  (setf (%tr-fd tr) nil
        (%tr-read-fn tr) nil
        (%tr-write-fn tr) nil
        (%tr-close-fn tr) nil
        (%tr-interest-fn tr) nil
        (%tr-expected-accept tr) nil
        (%tr-negotiated-protocol tr) nil
        (%tr-handshake-deadline tr) nil
        (%tr-tx-queue tr) nil
        (%tr-tx-tail tr) nil
        (%tr-tx-queued-bytes tr) 0
        (%tr-ping-sent-ms tr) nil)
  (setf (fill-pointer (%tr-handshake-buf tr)) 0)
  (ws-decoder-reset (%tr-decoder tr)))

(defun %tr-enqueue-bytes (tr octets &key allow-bypass-limit)
  "Append raw OCTETS to TR's bounded send queue."
  (let ((len (length octets)))
    (when (zerop len)
      (return-from %tr-enqueue-bytes t))
    (when (and (not allow-bypass-limit)
               (> (+ (%tr-tx-queued-bytes tr) len) (%tr-max-send-queue-bytes tr)))
      (error 'side2-backpressure-error
             :host (%tr-host-header tr)
             :reason (format nil "send queue full (~D + ~D > ~D bytes)"
                             (%tr-tx-queued-bytes tr) len (%tr-max-send-queue-bytes tr))))
    (incf (%tr-tx-queued-bytes tr) len)
    (let ((item (list (cons octets 0))))
      (if (%tr-tx-queue tr)
          ;; A preloaded :TX-QUEUE or a live class upgrade can lack a tail.
          (setf (cdr (or (%tr-tx-tail tr) (last (%tr-tx-queue tr)))) item)
          (setf (%tr-tx-queue tr) item))
      (setf (%tr-tx-tail tr) item))
    t))

(defun %tr-flush-tx (tr)
  "Drain queued outbound bytes non-blockingly until queue is empty or socket would block."
  (loop while (%tr-tx-queue tr) do
    (let* ((head (first (%tr-tx-queue tr)))
           (buf (car head))
           (off (cdr head))
           (len (length buf))
           (res (%tr-raw-write tr buf off len)))
      (cond
        ((eq res :again) (return nil))
        ((and (integerp res) (> res 0))
         (decf (%tr-tx-queued-bytes tr) res)
         (if (>= (+ off res) len)
             (progn
               (pop (%tr-tx-queue tr))
               (unless (%tr-tx-queue tr) (setf (%tr-tx-tail tr) nil)))
             (setf (cdr head) (+ off res))))
        (t (return nil)))))
  (null (%tr-tx-queue tr)))

(defun %tr-begin-handshake (tr now-ms)
  "Send RFC 6455 HTTP/1.1 Upgrade request and enter :HANDSHAKING state."
  (multiple-value-bind (req-bytes key expected)
      (ws-build-handshake-request :path (%tr-path tr)
                                  :host (%tr-host-header tr)
                                  :port (%tr-port-header tr)
                                  :subprotocol (%tr-requested-subprotocol tr)
                                  :token (%tr-token tr)
                                  :extra-headers (%tr-extra-headers tr))
    (declare (ignore key))
    (setf (%tr-expected-accept tr) expected
          (%tr-state tr) :handshaking
          (%tr-handshake-deadline tr) (+ now-ms (%tr-handshake-timeout-ms tr))
          (%tr-last-rx-ms tr) now-ms
          (%tr-ping-sent-ms tr) nil)
    (setf (fill-pointer (%tr-handshake-buf tr)) 0)
    (%tr-enqueue-bytes tr req-bytes :allow-bypass-limit t)
    (%tr-flush-tx tr)))

;;; ============================================================================
;;; Transport Generic Methods on ws-stream-transport
;;; ============================================================================

(defun open-ws-stream (fd read-fn write-fn close-fn
                       &key (host "localhost") port (path "/v2") token interest-fn
                         (subprotocol +ws-subprotocol-v2+) (require-subprotocol t)
                         (handshake-timeout-ms *default-handshake-timeout-ms*)
                         (ping-interval-ms *default-ping-interval-ms*))
  "Take ownership of an already connected FD and begin a WebSocket upgrade.
READ-FN fills an octet vector and returns count and :OK, :AGAIN or :EOF.
WRITE-FN takes octets, start and end and returns a positive count or :AGAIN.
CLOSE-FN takes no arguments. An optional INTEREST-FN returns :READ or :WRITE
to override readiness during TLS negotiation. Signal SIDE2-ERROR on failures.
Drive the returned transport with TRANSPORT-POLL until :OPEN or :ERROR."
  (let ((tr (make-instance 'ws-stream-transport
                           :fd fd :read-fn read-fn :write-fn write-fn :close-fn close-fn
                           :interest-fn interest-fn
                           :generation 1 :host-header host :port-header port :path path
                           :token token :subprotocol subprotocol
                           :require-subprotocol require-subprotocol
                           :handshake-timeout-ms handshake-timeout-ms
                           :ping-interval-ms ping-interval-ms)))
    (handler-case
        (progn (%tr-begin-handshake tr (monotonic-ms)) tr)
      (error (e) (%tr-reset-io-state tr) (error e)))))

(defmethod transport-wants-write-p ((tr ws-stream-transport))
  (case (and (%tr-interest-fn tr) (funcall (%tr-interest-fn tr)))
    (:read nil)
    (:write t)
    (otherwise (not (null (%tr-tx-queue tr))))))

(defmethod transport-next-deadline-ms ((tr ws-stream-transport) now-ms)
  (declare (ignore now-ms))
  ;; Write readiness is an I/O interest, not an expired timer. Keep this
  ;; idle path cons-free, including when a keepalive is outstanding.
  (case (%tr-state tr)
    (:handshaking (%tr-handshake-deadline tr))
    (:open
     (cond ((%tr-ping-sent-ms tr) (+ (%tr-ping-sent-ms tr) (%tr-pong-timeout-ms tr)))
           ((and (%tr-ping-interval-ms tr) (plusp (%tr-ping-interval-ms tr)))
            (+ (%tr-last-rx-ms tr) (%tr-ping-interval-ms tr)))))))

(defmethod transport-send-text ((tr ws-stream-transport) text)
  (unless (eq (%tr-state tr) :open)
    (error 'side2-disconnected :host (%tr-host-header tr) :reason "transport is not open"))
  ;; Always mask client-to-server frames (RFC 6455, including on AF_UNIX!)
  (let ((frame (ws-encode-frame +ws-opcode-text+ (string-to-utf8-octets text) :mask t :fin t)))
    (%tr-enqueue-bytes tr frame)
    (%tr-flush-tx tr)
    t))

(defmethod transport-send-binary ((tr ws-stream-transport) octets)
  (unless (eq (%tr-state tr) :open)
    (error 'side2-disconnected :host (%tr-host-header tr) :reason "transport is not open"))
  (let ((frame (ws-encode-frame +ws-opcode-binary+ octets :mask t :fin t)))
    (%tr-enqueue-bytes tr frame)
    (%tr-flush-tx tr)
    t))

(defmethod transport-close ((tr ws-stream-transport) &key (code 1000) (reason "client close"))
  (when (eq (%tr-state tr) :open)
    (ignore-errors
      (let ((frame (ws-encode-close-frame :code code :reason reason :mask t)))
        (%tr-enqueue-bytes tr frame :allow-bypass-limit t)
        (%tr-flush-tx tr))))
  (%tr-reset-io-state tr)
  (setf (%tr-state tr) :disconnected)
  tr)

(defun %tr-append-handshake-bytes (tr scratch count)
  (let* ((buf (%tr-handshake-buf tr))
         (old-len (length buf))
         (new-len (+ old-len count)))
    (when (> new-len (array-dimension buf 0))
      (adjust-array buf (max new-len (* 2 (max 256 (array-dimension buf 0))))))
    (setf (fill-pointer buf) new-len)
    (replace buf scratch :start1 old-len :start2 0 :end2 count)))

(defun %tr-consume-frames (tr bytes start end events)
  "Process controls in wire order and accumulate data in reverse order."
  (dolist (ev (ws-decoder-feed (%tr-decoder tr) bytes :start start :end end) events)
    (case (first ev)
      (:ping
       (%tr-enqueue-bytes tr (ws-encode-frame +ws-opcode-pong+ (second ev) :mask t))
       (%tr-flush-tx tr))
      (:pong (setf (%tr-ping-sent-ms tr) nil))
      (:close
       (ignore-errors
         (%tr-enqueue-bytes tr (ws-encode-close-frame :code (second ev) :reason "" :mask t)
                            :allow-bypass-limit t)
         (%tr-flush-tx tr))
       (%tr-reset-io-state tr)
       (setf (%tr-state tr) :disconnected)
       (return (cons ev events)))
      (otherwise (push ev events)))))

(defun %tr-poll-handshake-and-open (tr now-ms)
  "Drive non-blocking handshake completion, frame reading/writing, and keepalive Ping/Pong."
  (let ((events nil))
    (handler-case
        (progn
          ;; Expiry wins over a late handshake. Never release queued
          ;; credentials to a connection after its deadline.
          (when (and (eq (%tr-state tr) :handshaking)
                     (%tr-handshake-deadline tr)
                     (>= now-ms (%tr-handshake-deadline tr)))
            (error 'side2-transport-error
                   :kind :timeout
                   :host (%tr-host-header tr)
                   :reason "WebSocket handshake timed out"))
          (%tr-flush-tx tr)
          ;; Drain available inbound bytes
          (let ((scratch (%tr-rx-scratch tr)))
            (loop
              (multiple-value-bind (n status) (%tr-raw-read tr scratch)
                (cond
                  ((eq status :again) (return))
                  ((eq status :eof)
                   (%tr-reset-io-state tr)
                   (setf (%tr-state tr) :disconnected)
                   (push (list :close 1006 "EOF") events)
                   (return))
                  ((not (and (eq status :ok) (typep n 'fixnum) (<= 1 n (length scratch))))
                   (error 'side2-disconnected :host (%tr-host-header tr)
                          :reason "invalid WebSocket read result"))
                  (t
                   (setf (%tr-last-rx-ms tr) now-ms)
                   (cond
                     ((eq (%tr-state tr) :handshaking)
                      (%tr-append-handshake-bytes tr scratch n)
                      (multiple-value-bind (body-off proto)
                          (ws-parse-handshake-response
                           (%tr-handshake-buf tr)
                           (%tr-expected-accept tr)
                           :expected-subprotocol (%tr-requested-subprotocol tr)
                           :require-subprotocol (%tr-require-subprotocol tr))
                        (when body-off
                          (setf (%tr-state tr) :open
                                (%tr-negotiated-protocol tr) (or proto (%tr-requested-subprotocol tr))
                                (%tr-handshake-deadline tr) nil
                                (%tr-last-rx-ms tr) now-ms)
                          (push (list :open (%tr-negotiated-protocol tr)) events)
                          ;; Feed any bytes received right after HTTP headers into WS decoder
                          (let* ((hbuf (%tr-handshake-buf tr))
                                 (hlen (length hbuf)))
                            (when (> hlen body-off)
                              (setf events (%tr-consume-frames tr hbuf body-off hlen events)))
                            (setf (fill-pointer hbuf) 0))
                          (unless (eq (%tr-state tr) :open) (return)))))
                     ((eq (%tr-state tr) :open)
                      (setf events (%tr-consume-frames tr scratch 0 n events))
                      (unless (eq (%tr-state tr) :open) (return)))))))))
          ;; Keepalive Ping / Pong deadline checks when open
          (when (eq (%tr-state tr) :open)
            (cond
              ((and (%tr-ping-sent-ms tr)
                    (>= now-ms (+ (%tr-ping-sent-ms tr) (%tr-pong-timeout-ms tr))))
               (error 'side2-transport-error
                      :kind :timeout
                      :host (%tr-host-header tr)
                      :reason "WebSocket Pong timeout"))
              ((and (null (%tr-ping-sent-ms tr))
                    (%tr-ping-interval-ms tr)
                    (> (%tr-ping-interval-ms tr) 0)
                    (>= now-ms (+ (%tr-last-rx-ms tr) (%tr-ping-interval-ms tr))))
               (setf (%tr-ping-sent-ms tr) now-ms)
               (%tr-enqueue-bytes tr (ws-encode-frame +ws-opcode-ping+ nil :mask t) :allow-bypass-limit t)
               (%tr-flush-tx tr)))))
      (side2-error (e)
        (when (and (typep e 'side2-protocol-error) (eq (%tr-state tr) :open))
          (ignore-errors
            (%tr-enqueue-bytes tr (ws-encode-close-frame :code (side2-protocol-error-close-code e)
                                                         :reason (side2-error-reason e)
                                                         :mask t)
                               :allow-bypass-limit t)
            (%tr-flush-tx tr)))
        (%tr-reset-io-state tr)
        (setf (%tr-state tr) :failed)
        (push (list :error e) events)))
    (nreverse events)))

(defmethod transport-poll ((tr ws-stream-transport) now-ms)
  (if (member (%tr-state tr) '(:handshaking :open))
      (%tr-poll-handshake-and-open tr now-ms)
      nil))
