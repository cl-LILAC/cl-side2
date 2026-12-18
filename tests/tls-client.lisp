;;;; Driven by tls-integration.py. All endpoints and keys belong to its fixture.
(require :asdf)
(asdf:load-asd (truename "cl-side2.asd"))
(asdf:load-system "cl-side2")
(in-package #:cl-side2)

(defun exercise-tls (url trust &optional (wrapper :openssl))
  (let* ((tr (make-ws-tcp-transport :url url :token "only-after-verification"
                                    :tls-ca-file trust :tls-wrapper wrapper :stagger-ms 5
                                    :handshake-timeout-ms 1600))
         (deadline (+ (monotonic-ms) 3000))
         (result nil))
    (unwind-protect
         (handler-case
             (progn
               (transport-connect tr)
               (loop until (or result (>= (monotonic-ms) deadline)) do
                 (dolist (event (transport-poll tr (monotonic-ms)))
                   (case (car event)
                     (:open (setf result :ok))
                     (:close (unless result (setf result :closed)))
                     (:error (error (second event)))))
                 (sleep 0.002))
               result)
           (side2-transport-error (e) (side2-transport-error-kind e)))
      (transport-close tr)
      (assert (null (transport-fd tr))))))

(destructuring-bind (port closed trust unknown) (uiop:command-line-arguments)
  (let* ((url (format nil "wss://localhost:~A/v2" port))
         (ip (format nil "wss://127.0.0.1:~A/v2" port))
         (fallback (format nil "wss://127.0.0.1:~A/v2,~A" closed url)))
    (assert (eq :tls (exercise-tls ip trust)))       ; correct CA, wrong IP
    (assert (eq :tls (exercise-tls url unknown)))    ; unknown issuer
    (assert (eq :ok (exercise-tls fallback trust))) ; alternate route, same policy
    (assert (eq :tls (exercise-tls url trust (lambda (sock ep)
                                              (declare (ignore sock ep))
                                              (values nil nil nil)))))
    (assert (eq :timeout (exercise-tls url trust)))))
