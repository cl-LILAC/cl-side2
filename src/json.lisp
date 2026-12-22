;;;; json.lisp — Pure Common Lisp fast JSON codec & lossless uint64 ID helpers
;;;;
;;;; Zero third-party dependencies. Identical behavior on 32-bit and 64-bit SBCL.

(in-package #:cl-side2)

;;; ============================================================================
;;; Conditions (base hierarchy declared here so json/ws/binary codecs can signal)
;;; ============================================================================

(define-condition side2-error (error)
  ((host   :initarg :host   :initform "" :reader side2-error-host)
   (reason :initarg :reason :initform "" :reader side2-error-reason))
  (:report (lambda (c s)
             (if (> (length (side2-error-host c)) 0)
                 (format s "side2 error (~A): ~A" (side2-error-host c) (side2-error-reason c))
                 (format s "side2 error: ~A" (side2-error-reason c))))))

(define-condition side2-protocol-error (side2-error)
  ((close-code :initarg :close-code :initform 1002 :reader side2-protocol-error-close-code))
  (:report (lambda (c s)
             (format s "side2 protocol error (code ~D): ~A"
                     (side2-protocol-error-close-code c)
                     (side2-error-reason c)))))

(define-condition side2-auth-error (side2-error) ())

(define-condition side2-transport-error (side2-error)
  ((kind :initarg :kind :initform :io :reader side2-transport-error-kind))
  (:report (lambda (c s)
             (format s "side2 transport error (~S~@[ ~A~]): ~A"
                     (side2-transport-error-kind c)
                     (and (> (length (side2-error-host c)) 0) (side2-error-host c))
                     (side2-error-reason c)))))

(define-condition side2-disconnected (side2-transport-error) ()
  (:default-initargs :kind :disconnected))

(define-condition side2-backpressure-error (side2-transport-error) ()
  (:default-initargs :kind :backpressure))

(define-condition side2-rpc-error (side2-error)
  ((code       :initarg :code       :initform "error"   :reader side2-rpc-error-code)
   (message    :initarg :message    :initform ""        :reader side2-rpc-error-message)
   (outcome    :initarg :outcome    :initform :failed   :reader side2-rpc-error-outcome)
   (request-id :initarg :request-id :initform nil       :reader side2-rpc-error-request-id)
   (method     :initarg :method     :initform ""        :reader side2-rpc-error-method))
  (:report (lambda (c s)
             (format s "side2 RPC error [~A] (~A, outcome=~S): ~A"
                     (side2-rpc-error-method c)
                     (side2-rpc-error-code c)
                     (side2-rpc-error-outcome c)
                     (side2-rpc-error-message c)))))

;;; ============================================================================
;;; JSON Object & Value Helpers
;;; ============================================================================

(defun jhash (&rest kvs)
  "Construct an EQUAL hash-table from alternating string keys and values."
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr
          do (setf (gethash k ht) v))
    ht))

(defun jget (obj key &optional default)
  "Look up KEY in hash-table OBJ, returning DEFAULT if missing or OBJ is not a hash-table."
  (if (hash-table-p obj)
      (multiple-value-bind (val found) (gethash key obj)
        (if found val default))
      default))

(defun jtruthy (val)
  "Return T when JSON value VAL is truthy (not NIL, :FALSE, or :NULL)."
  (and val (not (eq val :false)) (not (eq val :null)) t))

;;; ============================================================================
;;; Lossless Unsigned 64-bit ID Helpers (32-bit & 64-bit SBCL safe)
;;; ============================================================================

(defconstant +u64-max+ 18446744073709551615)

(defun parse-u64-id (val &key allow-nil)
  "Parse a uint64 ID losslessly from a decimal string or non-negative integer.
Returns exact CL integer in [0, 2^64-1]. Signals SIDE2-PROTOCOL-ERROR on invalid input."
  (cond
    ((and (or (null val) (eq val :null)) allow-nil)
     nil)
    ((integerp val)
     (if (and (>= val 0) (<= val +u64-max+))
         val
         (error 'side2-protocol-error
                :reason (format nil "uint64 ID out of range: ~S" val))))
    ((stringp val)
     (let ((len (length val)))
       (when (or (zerop len) (> len 20))
         (error 'side2-protocol-error
                :reason (format nil "invalid uint64 decimal string: ~S" val)))
       (let ((acc 0))
         (dotimes (i len)
           (let ((c (char val i)))
             (unless (and (char>= c #\0) (char<= c #\9))
               (error 'side2-protocol-error
                      :reason (format nil "non-digit in uint64 ID: ~S" val)))
             (setf acc (+ (* acc 10) (- (char-code c) (char-code #\0))))))
         (when (> acc +u64-max+)
           (error 'side2-protocol-error
                  :reason (format nil "uint64 decimal string overflow: ~S" val)))
         acc)))
    (t
     (error 'side2-protocol-error
            :reason (format nil "expected uint64 integer or decimal string, got ~S" val)))))

(defun format-u64-id (n)
  "Format non-negative uint64 N as an exact decimal string (for side2.v2 JSON)."
  (let ((v (parse-u64-id n)))
    (format nil "~D" v)))

(defun id-equal (a b)
  "Compare two protocol IDs (either string or integer) for exact equality."
  (cond
    ((eql a b) t)
    ((and (stringp a) (stringp b)) (string= a b))
    ((and (or (integerp a) (stringp a))
          (or (integerp b) (stringp b)))
     (handler-case
         (= (parse-u64-id a) (parse-u64-id b))
       (side2-protocol-error () nil)))
    (t nil)))

;;; ============================================================================
;;; Pure-CL JSON Parser (RFC 8259)
;;; ============================================================================

(defstruct (json-reader (:constructor %make-json-reader (str len max-depth)))
  (str "" :type string)
  (pos 0 :type fixnum)
  (len 0 :type fixnum)
  (depth 0 :type fixnum)
  (max-depth 64 :type fixnum))

(defun %json-fail (r fmt &rest args)
  (error 'side2-protocol-error
         :close-code 1007
         :reason (format nil "JSON parse error at offset ~D: ~?"
                         (json-reader-pos r) fmt args)))

(defun %json-skip-ws (r)
  (let ((s (json-reader-str r))
        (len (json-reader-len r))
        (i (json-reader-pos r)))
    (loop while (< i len)
          for c = (char s i)
          while (or (char= c #\Space)
                    (char= c #\Tab)
                    (char= c #\Newline)
                    (char= c #\Return))
          do (incf i))
    (setf (json-reader-pos r) i)))

(defun %json-hex4 (r)
  (let ((s (json-reader-str r))
        (pos (json-reader-pos r))
        (len (json-reader-len r)))
    (when (> (+ pos 4) len)
      (%json-fail r "truncated \\uXXXX escape"))
    (let ((val 0))
      (dotimes (i 4)
        (let ((d (digit-char-p (char s (+ pos i)) 16)))
          (unless d
            (%json-fail r "invalid hex digit in \\u escape"))
          (setf val (+ (* val 16) d))))
      (setf (json-reader-pos r) (+ pos 4))
      val)))

(defun %json-parse-string (r)
  (let ((s (json-reader-str r))
        (len (json-reader-len r)))
    (unless (and (< (json-reader-pos r) len)
                 (char= (char s (json-reader-pos r)) #\"))
      (%json-fail r "expected '\"'"))
    (incf (json-reader-pos r))
    ;; Most workspace keys and values contain no escapes. Return an owned
    ;; substring without constructing a string output stream for each field.
    ;; Escapes and malformed input still use the strict parser below.
    (loop with start = (json-reader-pos r)
          for i from start below len for ch = (char s i)
          do (cond ((char= ch #\")
                    (setf (json-reader-pos r) (1+ i))
                    (return-from %json-parse-string (subseq s start i)))
                   ((or (char= ch #\\) (< (char-code ch) #x20)) (return))))
    (with-output-to-string (out)
      (loop
        (when (>= (json-reader-pos r) len)
          (%json-fail r "unterminated string"))
        (let ((c (char s (json-reader-pos r))))
          (incf (json-reader-pos r))
          (cond
            ((char= c #\") (return))
            ((char= c #\\)
             (when (>= (json-reader-pos r) len)
               (%json-fail r "unterminated escape sequence"))
             (let ((e (char s (json-reader-pos r))))
               (incf (json-reader-pos r))
               (case e
                 (#\" (write-char #\" out))
                 (#\\ (write-char #\\ out))
                 (#\/ (write-char #\/ out))
                 (#\b (write-char #\Backspace out))
                 (#\f (write-char #\Page out))
                 (#\n (write-char #\Newline out))
                 (#\r (write-char #\Return out))
                 (#\t (write-char #\Tab out))
                 (#\u
                  (let ((u1 (%json-hex4 r)))
                    (cond
                      ((<= #xD800 u1 #xDBFF)
                       ;; High surrogate: must be followed by \uDC00..\uDFFF
                       (let ((pos (json-reader-pos r)))
                         (unless (and (<= (+ pos 2) len)
                                      (char= (char s pos) #\\)
                                      (char= (char s (+ pos 1)) #\u))
                           (%json-fail r "unpaired high UTF-16 surrogate"))
                         (incf (json-reader-pos r) 2)
                         (let ((u2 (%json-hex4 r)))
                           (unless (<= #xDC00 u2 #xDFFF)
                             (%json-fail r "invalid low UTF-16 surrogate"))
                           (let ((cp (+ #x10000
                                        (ash (- u1 #xD800) 10)
                                        (- u2 #xDC00))))
                             (write-char (code-char cp) out)))))
                      ((<= #xDC00 u1 #xDFFF)
                       (%json-fail r "unpaired low UTF-16 surrogate"))
                      (t
                       (write-char (code-char u1) out)))))
                 (otherwise
                  (%json-fail r "invalid escape \\~C" e)))))
            ((< (char-code c) #x20)
             (%json-fail r "unescaped control character U+~4,'0X in string" (char-code c)))
            (t
             (write-char c out))))))))

(defun %json-parse-number (r)
  (let* ((s (json-reader-str r))
         (len (json-reader-len r))
         (start (json-reader-pos r))
         (i start)
         (float-p nil))
    (when (and (< i len) (char= (char s i) #\-))
      (incf i))
    (when (>= i len)
      (%json-fail r "incomplete number"))
    (cond
      ((char= (char s i) #\0)
       (incf i)
       (when (and (< i len) (digit-char-p (char s i)))
         (%json-fail r "leading zero in number")))
      ((and (char>= (char s i) #\1) (char<= (char s i) #\9))
       (loop while (and (< i len) (digit-char-p (char s i)))
             do (incf i)))
      (t
       (%json-fail r "invalid number")))
    (when (and (< i len) (char= (char s i) #\.))
      (setf float-p t)
      (incf i)
      (unless (and (< i len) (digit-char-p (char s i)))
        (%json-fail r "missing digits after decimal point"))
      (loop while (and (< i len) (digit-char-p (char s i)))
            do (incf i)))
    (when (and (< i len) (or (char= (char s i) #\e) (char= (char s i) #\E)))
      (setf float-p t)
      (incf i)
      (when (and (< i len) (or (char= (char s i) #\+) (char= (char s i) #\-)))
        (incf i))
      (unless (and (< i len) (digit-char-p (char s i)))
        (%json-fail r "missing exponent digits"))
      (loop while (and (< i len) (digit-char-p (char s i)))
            do (incf i)))
    (setf (json-reader-pos r) i)
    (if float-p
        (let ((*read-default-float-format* 'double-float)
              (tok (subseq s start i)))
          (handler-case
              (read-from-string tok)
            (error () (%json-fail r "invalid float literal ~S" tok))))
        (parse-integer s :start start :end i))))

(declaim (ftype (function (json-reader) t) %json-parse-value))

(defun %json-parse-array (r)
  (let ((s (json-reader-str r))
        (len (json-reader-len r)))
    (incf (json-reader-pos r)) ; skip [
    (when (> (incf (json-reader-depth r)) (json-reader-max-depth r))
      (%json-fail r "maximum JSON nesting depth (~D) exceeded" (json-reader-max-depth r)))
    (unwind-protect
         (progn
           (%json-skip-ws r)
           (when (and (< (json-reader-pos r) len)
                      (char= (char s (json-reader-pos r)) #\]))
             (incf (json-reader-pos r))
             (return-from %json-parse-array (make-array 0)))
           (let ((items nil))
             (loop
               (push (%json-parse-value r) items)
               (%json-skip-ws r)
               (when (>= (json-reader-pos r) len)
                 (%json-fail r "unterminated array"))
               (let ((c (char s (json-reader-pos r))))
                 (cond
                   ((char= c #\,)
                    (incf (json-reader-pos r))
                    (%json-skip-ws r))
                   ((char= c #\])
                    (incf (json-reader-pos r))
                    (return (coerce (nreverse items) 'vector)))
                   (t
                    (%json-fail r "expected ',' or ']' in array, got ~C" c)))))))
      (decf (json-reader-depth r)))))

(defun %json-parse-object (r)
  (let ((s (json-reader-str r))
        (len (json-reader-len r)))
    (incf (json-reader-pos r)) ; skip {
    (when (> (incf (json-reader-depth r)) (json-reader-max-depth r))
      (%json-fail r "maximum JSON nesting depth (~D) exceeded" (json-reader-max-depth r)))
    (unwind-protect
         (let ((ht (make-hash-table :test #'equal)))
           (%json-skip-ws r)
           (when (and (< (json-reader-pos r) len)
                      (char= (char s (json-reader-pos r)) #\}))
             (incf (json-reader-pos r))
             (return-from %json-parse-object ht))
           (loop
             (%json-skip-ws r)
             (let ((key (%json-parse-string r)))
               (%json-skip-ws r)
               (unless (and (< (json-reader-pos r) len)
                            (char= (char s (json-reader-pos r)) #\:))
                 (%json-fail r "expected ':' after object key ~S" key))
               (incf (json-reader-pos r))
               (let ((val (%json-parse-value r)))
                 (setf (gethash key ht) val))
               (%json-skip-ws r)
               (when (>= (json-reader-pos r) len)
                 (%json-fail r "unterminated object"))
               (let ((c (char s (json-reader-pos r))))
                 (cond
                   ((char= c #\,)
                    (incf (json-reader-pos r)))
                   ((char= c #\})
                    (incf (json-reader-pos r))
                    (return ht))
                   (t
                    (%json-fail r "expected ',' or '}' in object, got ~C" c)))))))
      (decf (json-reader-depth r)))))

(defun %json-expect-literal (r lit result)
  (let* ((s (json-reader-str r))
         (pos (json-reader-pos r))
         (llen (length lit)))
    (when (and (<= (+ pos llen) (json-reader-len r))
               (string= s lit :start1 pos :end1 (+ pos llen)))
      (setf (json-reader-pos r) (+ pos llen))
      (return-from %json-expect-literal result))
    (%json-fail r "expected literal ~A" lit)))

(defun %json-parse-value (r)
  (%json-skip-ws r)
  (when (>= (json-reader-pos r) (json-reader-len r))
    (%json-fail r "unexpected end of input"))
  (let ((c (char (json-reader-str r) (json-reader-pos r))))
    (cond
      ((char= c #\") (%json-parse-string r))
      ((char= c #\{) (%json-parse-object r))
      ((char= c #\[) (%json-parse-array r))
      ((char= c #\t) (%json-expect-literal r "true" :true))
      ((char= c #\f) (%json-expect-literal r "false" :false))
      ((char= c #\n) (%json-expect-literal r "null" :null))
      ((or (char= c #\-) (digit-char-p c)) (%json-parse-number r))
      (t (%json-fail r "unexpected character ~S" c)))))

(defun json-parse (input &key (max-depth 64))
  "Parse RFC 8259 JSON from string INPUT (or UTF-8 octet vector).
Objects decode to EQUAL hash-tables, arrays to vectors, true/false/null to :TRUE/:FALSE/:NULL."
  (let* ((str (etypecase input
                (string input)
                ((array (unsigned-byte 8) (*))
                 (sb-ext:octets-to-string input :external-format :utf-8))))
         (r (%make-json-reader str (length str) max-depth))
         (val (%json-parse-value r)))
    (%json-skip-ws r)
    (when (< (json-reader-pos r) (json-reader-len r))
      (%json-fail r "trailing garbage after JSON value"))
    val))

;;; ============================================================================
;;; Pure-CL JSON Emitter
;;; ============================================================================

(defun %json-write-string (s out)
  (write-char #\" out)
  (loop for c across s
        for code = (char-code c) do
          (cond
            ((char= c #\") (write-string "\\\"" out))
            ((char= c #\\) (write-string "\\\\" out))
            ((char= c #\Backspace) (write-string "\\b" out))
            ((char= c #\Page) (write-string "\\f" out))
            ((char= c #\Newline) (write-string "\\n" out))
            ((char= c #\Return) (write-string "\\r" out))
            ((char= c #\Tab) (write-string "\\t" out))
            ((< code #x20)
             (format out "\\u~4,'0X" code))
            (t
             (write-char c out))))
  (write-char #\" out))

(defun %json-write (val out)
  (cond
    ((eq val :true)  (write-string "true" out))
    ((eq val t)      (write-string "true" out))
    ((eq val :false) (write-string "false" out))
    ((eq val :null)  (write-string "null" out))
    ((null val)      (write-string "null" out))
    ((stringp val)   (%json-write-string val out))
    ((integerp val)  (format out "~D" val))
    ((floatp val)
     (let ((*read-default-float-format* 'double-float))
       (format out "~F" (coerce val 'double-float))))
    ((hash-table-p val)
     (write-char #\{ out)
     (let ((first t))
       (maphash (lambda (k v)
                  (if first (setf first nil) (write-char #\, out))
                  (%json-write-string (if (stringp k) k (princ-to-string k)) out)
                  (write-char #\: out)
                  (%json-write v out))
                val))
     (write-char #\} out))
    ((vectorp val)
     (write-char #\[ out)
     (loop for i below (length val) do
       (when (> i 0) (write-char #\, out))
       (%json-write (aref val i) out))
     (write-char #\] out))
    ((consp val)
     (write-char #\[ out)
     (loop for el in val
           for i from 0 do
             (when (> i 0) (write-char #\, out))
             (%json-write el out))
     (write-char #\] out))
    ((keywordp val)
     (%json-write-string (string-downcase (symbol-name val)) out))
    (t
     (%json-write-string (princ-to-string val) out))))

(defun json-stringify (value)
  "Serialize VALUE to a compact RFC 8259 JSON string."
  (with-output-to-string (out)
    (%json-write value out)))
