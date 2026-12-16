;;;; mock-transport.lisp — Deterministic zero-socket mock transport for cl-side2/core
;;;;
;;;; Requires zero sockets, zero threads, and zero OS I/O. Ideal for unit tests,
;;;; golden fixture replay, and Glish/CADRLET/Generix offline tests.

(in-package #:cl-side2)

(defclass mock-transport ()
  ((state              :initarg :state              :initform :disconnected :accessor mock-state)
   (generation         :initarg :generation         :initform 0             :accessor mock-generation)
   (subprotocol        :initarg :subprotocol        :initform +ws-subprotocol-v2+ :accessor mock-subprotocol)
   (auto-open-p        :initarg :auto-open-p        :initform t             :accessor mock-auto-open-p)
   (max-send-bytes     :initarg :max-send-bytes     :initform (* 4 1024 1024) :accessor mock-max-send-bytes)
   (queued-send-bytes  :initarg :queued-send-bytes  :initform 0             :accessor mock-queued-send-bytes)
   (inbox              :initarg :inbox              :initform nil           :accessor mock-inbox)
   (sent               :initarg :sent               :initform nil           :accessor mock-sent)
   (next-deadline      :initarg :next-deadline      :initform nil           :accessor mock-next-deadline)))

(defun make-mock-transport (&key (subprotocol +ws-subprotocol-v2+)
                                 (auto-open-p t)
                                 (max-send-bytes (* 4 1024 1024)))
  (make-instance 'mock-transport
                 :subprotocol subprotocol
                 :auto-open-p auto-open-p
                 :max-send-bytes max-send-bytes))

(defmethod transport-state ((tr mock-transport))
  (mock-state tr))

(defmethod transport-generation ((tr mock-transport))
  (mock-generation tr))

(defmethod transport-subprotocol ((tr mock-transport))
  (mock-subprotocol tr))

(defmethod transport-fd ((tr mock-transport))
  nil)

(defmethod transport-next-deadline-ms ((tr mock-transport) now-ms)
  (declare (ignore now-ms))
  (mock-next-deadline tr))

(defun mock-transport-set-deadline (tr deadline-ms)
  (setf (mock-next-deadline tr) deadline-ms))

(defun mock-transport-inject-open (tr &optional (subprotocol (mock-subprotocol tr)))
  (setf (mock-state tr) :open
        (mock-subprotocol tr) subprotocol)
  (setf (mock-inbox tr) (nconc (mock-inbox tr) (list (list :open subprotocol))))
  tr)

(defun mock-transport-inject-text (tr text)
  (setf (mock-inbox tr) (nconc (mock-inbox tr) (list (list :text text))))
  tr)

(defun mock-transport-inject-binary (tr octets)
  (setf (mock-inbox tr) (nconc (mock-inbox tr) (list (list :binary octets))))
  tr)

(defun mock-transport-inject-close (tr &key (code 1000) (reason "closed"))
  (setf (mock-state tr) :disconnected)
  (setf (mock-inbox tr) (nconc (mock-inbox tr) (list (list :close code reason))))
  tr)

(defun mock-transport-inject-error (tr condition)
  (setf (mock-state tr) :failed)
  (setf (mock-inbox tr) (nconc (mock-inbox tr) (list (list :error condition))))
  tr)

(defmethod transport-connect ((tr mock-transport))
  (incf (mock-generation tr))
  (setf (mock-queued-send-bytes tr) 0)
  (if (mock-auto-open-p tr)
      (mock-transport-inject-open tr (mock-subprotocol tr))
      (setf (mock-state tr) :connecting))
  tr)

(defmethod transport-poll ((tr mock-transport) now-ms)
  (declare (ignore now-ms))
  (let ((evs (mock-inbox tr)))
    (setf (mock-inbox tr) nil)
    evs))

(defmethod transport-send-text ((tr mock-transport) text)
  (unless (eq (mock-state tr) :open)
    (error 'side2-disconnected :reason "mock-transport is not open"))
  (let ((bytes (length (string-to-utf8-octets text))))
    (when (> (+ (mock-queued-send-bytes tr) bytes) (mock-max-send-bytes tr))
      (error 'side2-backpressure-error
             :reason (format nil "mock send queue exceeded ~D bytes" (mock-max-send-bytes tr))))
    (incf (mock-queued-send-bytes tr) bytes)
    (setf (mock-sent tr) (nconc (mock-sent tr) (list (cons :text text)))))
  t)

(defmethod transport-send-binary ((tr mock-transport) octets)
  (unless (eq (mock-state tr) :open)
    (error 'side2-disconnected :reason "mock-transport is not open"))
  (let ((bytes (length octets)))
    (when (> (+ (mock-queued-send-bytes tr) bytes) (mock-max-send-bytes tr))
      (error 'side2-backpressure-error
             :reason (format nil "mock send queue exceeded ~D bytes" (mock-max-send-bytes tr))))
    (incf (mock-queued-send-bytes tr) bytes)
    (setf (mock-sent tr) (nconc (mock-sent tr) (list (cons :binary octets)))))
  t)

(defmethod transport-close ((tr mock-transport) &key (code 1000) (reason "close"))
  (declare (ignore code reason))
  (setf (mock-state tr) :disconnected
        (mock-queued-send-bytes tr) 0)
  tr)

(defun mock-transport-sent-messages (tr)
  "Return list of (:text . string) or (:binary . octets) sent through TR."
  (mock-sent tr))

(defun mock-transport-pop-sent (tr)
  "Pop and return the oldest sent message (cons kind payload), or NIL."
  (let ((item (pop (mock-sent tr))))
    (when item
      (let ((sz (if (eq (car item) :text)
                    (length (string-to-utf8-octets (cdr item)))
                    (length (cdr item)))))
        (setf (mock-queued-send-bytes tr) (max 0 (- (mock-queued-send-bytes tr) sz)))))
    item))

(defun mock-transport-clear-sent (tr)
  (setf (mock-sent tr) nil
        (mock-queued-send-bytes tr) 0)
  nil)
