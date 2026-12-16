;;;; ws-unix.lisp — Non-blocking AF_UNIX RFC 6455 WebSocket transport (side2.v2 local UDS)
;;;;
;;;; Connects via sb-bsd-sockets:local-socket (:type :stream), always masks client frames
;;;; per RFC 6455, and speaks side2.v2 (or side2.phone.v1 if configured).

(in-package #:cl-side2)

(defun default-side2-ws-unix-path ()
  "Return the standard local side2d WS-over-UDS socket path ($XDG_RUNTIME_DIR/side2/ws.sock)."
  (let ((xdg (sb-ext:posix-getenv "XDG_RUNTIME_DIR")))
    (if (and xdg (> (length xdg) 0))
        (format nil "~A/side2/ws.sock" (string-right-trim "/" xdg))
        (format nil "/tmp/side2-~D/ws.sock" (sb-unix:unix-getuid)))))

(defclass ws-unix-transport (ws-socket-transport)
  ((socket-path :initarg :socket-path :initform (default-side2-ws-unix-path) :accessor unix-transport-path))
  (:default-initargs
   :path "/v2"
   :host-header "localhost"
   :subprotocol +ws-subprotocol-v2+
   :require-subprotocol t))

(defun make-ws-unix-transport (&key (socket-path (default-side2-ws-unix-path))
                                    (path "/v2")
                                    (subprotocol +ws-subprotocol-v2+)
                                    (require-subprotocol (string= subprotocol +ws-subprotocol-v2+))
                                    token
                                    extra-headers
                                    (handshake-timeout-ms *default-handshake-timeout-ms*)
                                    (max-send-queue-bytes *default-max-send-queue-bytes*))
  "Construct an AF_UNIX RFC 6455 WebSocket transport (no socket opened until TRANSPORT-CONNECT)."
  (make-instance 'ws-unix-transport
                 :socket-path socket-path
                 :path path
                 :host-header "localhost"
                 :subprotocol subprotocol
                 :require-subprotocol require-subprotocol
                 :token token
                 :extra-headers extra-headers
                 :handshake-timeout-ms handshake-timeout-ms
                 :max-send-queue-bytes max-send-queue-bytes))

(defmethod transport-connect ((tr ws-unix-transport))
  (%tr-reset-io-state tr)
  (incf (%tr-generation tr))
  (let* ((sp (unix-transport-path tr))
         (sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (setf (sb-bsd-sockets:non-blocking-mode sock) t)
    (handler-case
        (progn
          (sb-bsd-sockets:socket-connect sock sp)
          (setf (%tr-socket tr) sock)
          (%tr-begin-handshake tr (monotonic-ms)))
      (sb-bsd-sockets:operation-in-progress ()
        ;; Non-blocking AF_UNIX connect in progress; will finish on next poll
        (setf (%tr-socket tr) sock
              (%tr-state tr) :connecting
              (%tr-handshake-deadline tr) (+ (monotonic-ms) (%tr-handshake-timeout-ms tr))))
      (error (e)
        (%socket-safe-close sock)
        (setf (%tr-state tr) :failed)
        (error 'side2-transport-error
               :kind :connect
               :host sp
               :reason (format nil "AF_UNIX connect failed (~A): ~A" sp e)))))
  tr)

(defmethod transport-poll ((tr ws-unix-transport) now-ms)
  (when (eq (%tr-state tr) :connecting)
    (let ((sock (%tr-socket tr)))
      (unless sock
        (setf (%tr-state tr) :failed)
        (return-from transport-poll
          (list (list :error (make-condition 'side2-transport-error
                                             :kind :connect
                                             :host (unix-transport-path tr)
                                             :reason "AF_UNIX socket vanished while connecting")))))
      (when (and (%tr-handshake-deadline tr) (>= now-ms (%tr-handshake-deadline tr)))
        (%tr-reset-io-state tr)
        (setf (%tr-state tr) :failed)
        (return-from transport-poll
          (list (list :error (make-condition 'side2-transport-error
                                             :kind :timeout
                                             :host (unix-transport-path tr)
                                             :reason "AF_UNIX connect timed out")))))
      (let ((so-err (ignore-errors (sb-bsd-sockets:sockopt-error sock))))
        (cond
          ((and (integerp so-err) (/= so-err 0))
           (%tr-reset-io-state tr)
           (setf (%tr-state tr) :failed)
           (return-from transport-poll
             (list (list :error (make-condition 'side2-transport-error
                                                :kind :connect
                                                :host (unix-transport-path tr)
                                                :reason (format nil "AF_UNIX connect error (errno ~D)" so-err))))))
          ((ignore-errors (sb-bsd-sockets:socket-peername sock))
           (%tr-begin-handshake tr now-ms))))))
  (call-next-method))
