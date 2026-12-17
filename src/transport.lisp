;;;; transport.lisp — Shared non-blocking RFC 6455 socket transport base for cl-side2/transport
;;;;
;;;; Provides:
;;;; - ws-socket-transport base class (used by ws-unix-transport & ws-tcp-transport)
;;;; - Non-blocking partial read/write drain (sb-bsd-sockets)
;;;; - Bounded send queue with explicit side2-backpressure-error
;;;; - Automatic RFC 6455 handshake, client masking, keepalive Ping/Pong, and clean Close
;;;; - Monotonic next-deadline computation for poll/epoll/select event loops
;;;; - Image-dump safe: no sockets or FDs created at load time

(in-package #:cl-side2)

(defparameter *default-max-send-queue-bytes* (* 4 1024 1024))
(defparameter *default-handshake-timeout-ms* 5000)
(defparameter *default-ping-interval-ms* 20000)
(defparameter *default-pong-timeout-ms* 10000)

(defclass ws-socket-transport ()
  ((socket               :initarg :socket               :initform nil :accessor %tr-socket)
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
   (close-fn             :initarg :close-fn             :initform nil :accessor %tr-close-fn)))

(defmethod transport-state ((tr ws-socket-transport))
  (%tr-state tr))

(defmethod transport-generation ((tr ws-socket-transport))
  (%tr-generation tr))

(defmethod transport-subprotocol ((tr ws-socket-transport))
  (%tr-negotiated-protocol tr))

(defmethod transport-fd ((tr ws-socket-transport))
  (let ((sock (%tr-socket tr)))
    (when sock
      (ignore-errors (sb-bsd-sockets:socket-file-descriptor sock)))))

;;; ============================================================================
;;; Low-Level Non-Blocking Socket Helpers
;;; ============================================================================

(defun %socket-safe-close (sock)
  (when sock
    (ignore-errors (sb-bsd-sockets:socket-close sock))))

(defun %tr-reset-io-state (tr)
  (when (%tr-close-fn tr)
    (ignore-errors (funcall (%tr-close-fn tr))))
  (%socket-safe-close (%tr-socket tr))
  (setf (%tr-socket tr) nil
        (%tr-read-fn tr) nil
        (%tr-write-fn tr) nil
        (%tr-close-fn tr) nil
        (%tr-expected-accept tr) nil
        (%tr-negotiated-protocol tr) nil
        (%tr-handshake-deadline tr) nil
        (%tr-tx-queue tr) nil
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
    (setf (%tr-tx-queue tr) (nconc (%tr-tx-queue tr) (list (cons octets 0))))
    t))

(defun %tr-raw-write (tr octets start end)
  "Write OCTETS[START..END) non-blockingly. Returns bytes written (>=0), :AGAIN, or signals error."
  (let ((wfn (%tr-write-fn tr)))
    (when wfn
      (return-from %tr-raw-write (funcall wfn octets start end))))
  (let ((sock (%tr-socket tr)))
    (unless sock
      (error 'side2-disconnected :host (%tr-host-header tr) :reason "socket closed"))
    (let* ((chunk (if (and (= start 0) (= end (length octets)))
                      octets
                      (subseq octets start end)))
           (n (handler-case
                  (sb-bsd-sockets:socket-send sock chunk (length chunk))
                (sb-bsd-sockets:try-again-error () :again)
                (sb-bsd-sockets:interrupted-error () :again)
                (sb-bsd-sockets:socket-error (e)
                  (error 'side2-disconnected
                         :host (%tr-host-header tr)
                         :reason (format nil "socket write error: ~A" e))))))
      (cond
        ((eq n :again) :again)
        ((null n) :again)
        ((integerp n) n)
        (t :again)))))

;; A plain SB-UNIX:UNIX-READ call boxes the buffer address on each
;; nonblocking read. Pass it directly to read(2) while the vector is pinned.
(sb-alien:define-alien-routine ("read" %read-socket) sb-alien:long
  (fd sb-alien:int) (buffer sb-alien:unsigned-long) (size sb-alien:unsigned-long))

(defun %tr-raw-read (tr scratch)
  "Read non-blockingly into SCRATCH. Returns (values count status) where status is :OK, :AGAIN, or :EOF."
  (let ((rfn (%tr-read-fn tr)))
    (when rfn
      (return-from %tr-raw-read (funcall rfn scratch))))
  (let ((sock (%tr-socket tr)))
    (unless sock
      (return-from %tr-raw-read (values 0 :eof)))
    ;; The receive buffer already belongs to the transport. Read straight
    ;; into it, avoiding condition construction on every idle EAGAIN.
    (sb-sys:with-pinned-objects (scratch)
      (let ((n (%read-socket (sb-bsd-sockets:socket-file-descriptor sock)
                             (sb-sys:sap-int (sb-sys:vector-sap scratch)) (length scratch))))
        (cond ((zerop n) (values 0 :eof))
              ((plusp n) (values n :ok))
              (t (let ((errno (sb-alien:get-errno)))
                   (if (or (= errno sb-unix:eagain) (= errno sb-unix:eintr))
                       (values 0 :again)
                       (error 'side2-disconnected :host (%tr-host-header tr)
                              :reason (format nil "socket read failed (errno ~D)" errno))))))))))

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
             (pop (%tr-tx-queue tr))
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
;;; Transport Generic Methods on ws-socket-transport
;;; ============================================================================

(defmethod transport-next-deadline-ms ((tr ws-socket-transport) now-ms)
  (case (%tr-state tr)
    (:handshaking
     (%tr-handshake-deadline tr))
    (:open
     (let ((deadlines nil))
       (when (%tr-tx-queue tr)
         (push now-ms deadlines))
       (cond
         ((%tr-ping-sent-ms tr)
          (push (+ (%tr-ping-sent-ms tr) (%tr-pong-timeout-ms tr)) deadlines))
         ((and (%tr-ping-interval-ms tr) (> (%tr-ping-interval-ms tr) 0))
          (push (+ (%tr-last-rx-ms tr) (%tr-ping-interval-ms tr)) deadlines)))
       (when deadlines
         (reduce #'min deadlines))))
    (otherwise nil)))

(defmethod transport-send-text ((tr ws-socket-transport) text)
  (unless (eq (%tr-state tr) :open)
    (error 'side2-disconnected :host (%tr-host-header tr) :reason "transport is not open"))
  ;; Always mask client-to-server frames (RFC 6455, including on AF_UNIX!)
  (let ((frame (ws-encode-frame +ws-opcode-text+ (string-to-utf8-octets text) :mask t :fin t)))
    (%tr-enqueue-bytes tr frame)
    (%tr-flush-tx tr)
    t))

(defmethod transport-send-binary ((tr ws-socket-transport) octets)
  (unless (eq (%tr-state tr) :open)
    (error 'side2-disconnected :host (%tr-host-header tr) :reason "transport is not open"))
  (let ((frame (ws-encode-frame +ws-opcode-binary+ octets :mask t :fin t)))
    (%tr-enqueue-bytes tr frame)
    (%tr-flush-tx tr)
    t))

(defmethod transport-close ((tr ws-socket-transport) &key (code 1000) (reason "client close"))
  (when (and (%tr-socket tr) (eq (%tr-state tr) :open))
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

(defun %tr-poll-handshake-and-open (tr now-ms)
  "Drive non-blocking handshake completion, frame reading/writing, and keepalive Ping/Pong."
  (let ((events nil))
    (handler-case
        (progn
          ;; Flush pending outbound bytes first
          (%tr-flush-tx tr)
          ;; Check handshake timeout
          (when (and (eq (%tr-state tr) :handshaking)
                     (%tr-handshake-deadline tr)
                     (>= now-ms (%tr-handshake-deadline tr)))
            (error 'side2-transport-error
                   :kind :timeout
                   :host (%tr-host-header tr)
                   :reason "WebSocket handshake timed out"))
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
                  ((and (eq status :ok) (> n 0))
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
                              (dolist (ev (ws-decoder-feed (%tr-decoder tr) hbuf :start body-off :end hlen))
                                (case (first ev)
                                  (:ping
                                   (%tr-enqueue-bytes tr (ws-encode-frame +ws-opcode-pong+ (second ev) :mask t) :allow-bypass-limit t)
                                   (%tr-flush-tx tr))
                                  (:pong
                                   (setf (%tr-ping-sent-ms tr) nil))
                                  (:close
                                   (ignore-errors
                                     (%tr-enqueue-bytes tr (ws-encode-close-frame :code (second ev) :reason "" :mask t) :allow-bypass-limit t)
                                     (%tr-flush-tx tr))
                                   (%tr-reset-io-state tr)
                                   (setf (%tr-state tr) :disconnected)
                                   (push ev events))
                                  (otherwise (push ev events)))))
                            (setf (fill-pointer hbuf) 0))
                          (when (not (eq (%tr-state tr) :open))
                            (return)))))
                     ((eq (%tr-state tr) :open)
                      (dolist (ev (ws-decoder-feed (%tr-decoder tr) scratch :start 0 :end n))
                        (case (first ev)
                          (:ping
                           (%tr-enqueue-bytes tr (ws-encode-frame +ws-opcode-pong+ (second ev) :mask t) :allow-bypass-limit t)
                           (%tr-flush-tx tr))
                          (:pong
                           (setf (%tr-ping-sent-ms tr) nil))
                          (:close
                           (ignore-errors
                             (%tr-enqueue-bytes tr (ws-encode-close-frame :code (second ev) :reason "" :mask t) :allow-bypass-limit t)
                             (%tr-flush-tx tr))
                           (%tr-reset-io-state tr)
                           (setf (%tr-state tr) :disconnected)
                           (push ev events))
                          (otherwise (push ev events))))
                      (when (not (eq (%tr-state tr) :open))
                        (return)))))))))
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
        (when (and (typep e 'side2-protocol-error) (%tr-socket tr) (eq (%tr-state tr) :open))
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

(defmethod transport-poll ((tr ws-socket-transport) now-ms)
  (if (member (%tr-state tr) '(:handshaking :open))
      (%tr-poll-handshake-and-open tr now-ms)
      nil))
