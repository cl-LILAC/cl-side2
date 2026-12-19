;;;; Native SBCL adapters for the shared WebSocket state machine.
(in-package #:cl-side2)

(defclass ws-socket-transport (ws-stream-transport)
  ((socket :initarg :socket :initform nil :accessor %tr-socket)))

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

(defmethod %tr-reset-io-state :after ((tr ws-socket-transport))
  (%socket-safe-close (%tr-socket tr))
  (setf (%tr-socket tr) nil))

(defmethod %tr-raw-write ((tr ws-socket-transport) octets start end)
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

(defmethod %tr-raw-read ((tr ws-socket-transport) scratch)
  "Read non-blockingly into SCRATCH. Returns (values count status) where status is :OK, :AGAIN, or :EOF."
  (let ((rfn (%tr-read-fn tr)))
    (when rfn
      (return-from %tr-raw-read (funcall rfn scratch))))
  (let ((sock (%tr-socket tr)))
    (unless sock
      (return-from %tr-raw-read (values 0 :eof)))
    ;; The receive buffer already belongs to the transport. Touch its pages
    ;; before read(2) so gencgc PROT_READ write barriers cannot trigger EFAULT.
    (sb-sys:with-pinned-objects (scratch)
      (%ensure-writable-octets scratch)
      (let ((n (%read-socket (sb-bsd-sockets:socket-file-descriptor sock)
                             (sb-sys:sap-int (sb-sys:vector-sap scratch)) (length scratch))))
        (cond ((zerop n) (values 0 :eof))
              ((plusp n) (values n :ok))
              (t (let ((errno (sb-alien:get-errno)))
                   (if (or (= errno sb-unix:eagain) (= errno sb-unix:eintr))
                       (values 0 :again)
                       (error 'side2-disconnected :host (%tr-host-header tr)
                              :reason (format nil "socket read failed (errno ~D)" errno))))))))))
