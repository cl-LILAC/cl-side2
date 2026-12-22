;;;; ws-frame.lisp — Pure Common Lisp RFC 6455 WebSocket handshake, framing & UTF-8 validation
;;;;
;;;; Features:
;;;; - Pure-CL SHA-1 (32-bit/64-bit SBCL safe, unsigned-byte 32 arithmetic) & Base64
;;;; - Client HTTP/1.1 Upgrade request generator & strict Sec-WebSocket-Accept + subprotocol verifier
;;;; - Client-to-server masking ALWAYS applied (even on UDS per RFC 6455)
;;;; - Fragmented text/binary reassembly with interleaved Ping/Pong/Close control frames
;;;; - Bounded frame/message size checks BEFORE allocating payload buffers
;;;; - Strict RFC 3629 UTF-8 validation (rejects overlong, surrogates, >U+10FFFF, truncated)

(in-package #:cl-side2)

(defconstant +ws-opcode-cont+   #x0)
(defconstant +ws-opcode-text+   #x1)
(defconstant +ws-opcode-binary+ #x2)
(defconstant +ws-opcode-close+  #x8)
(defconstant +ws-opcode-ping+   #x9)
(defconstant +ws-opcode-pong+   #xA)

(defparameter +ws-subprotocol-v2+ "side2.v2")
(defparameter +ws-subprotocol-v1+ "side2.phone.v1")

(defparameter *ws-guid* "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")
(defparameter *ws-max-header-bytes* 16384)
(defparameter *ws-default-max-frame-bytes* (* 4 1024 1024))
(defparameter *ws-default-max-message-bytes* (* 4 1024 1024))

;;; ============================================================================
;;; Pure-CL SHA-1 (RFC 3174) — 32-bit & 64-bit safe
;;; ============================================================================

(declaim (inline %u32 %rol32))
(defun %u32 (x)
  (logand x #xFFFFFFFF))

(defun %rol32 (x n)
  (let ((v (logand x #xFFFFFFFF)))
    (logior (logand (ash v n) #xFFFFFFFF)
            (ash v (- n 32)))))

(defun sha1-octets (octets)
  "Compute 20-byte SHA-1 digest of (unsigned-byte 8) vector OCTETS."
  (let* ((len (length octets))
         (bit-len (* len 8))
         (rem (mod (+ len 9) 64))
         (pad-zeros (if (zerop rem) 0 (- 64 rem)))
         (total (+ len 1 pad-zeros 8))
         (msg (make-array total :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace msg octets)
    (setf (aref msg len) #x80)
    (dotimes (i 8)
      (setf (aref msg (+ len 1 pad-zeros i))
            (ldb (byte 8 (* 8 (- 7 i))) bit-len)))
    (let ((h0 #x67452301)
          (h1 #xEFCDAB89)
          (h2 #x98BADCFE)
          (h3 #x10325476)
          (h4 #xC3D2E1F0)
          (w (make-array 80 :element-type '(unsigned-byte 32) :initial-element 0)))
      (loop for off from 0 below total by 64 do
        (dotimes (i 16)
          (let ((b (+ off (* i 4))))
            (setf (aref w i)
                  (logior (ash (aref msg b) 24)
                          (ash (aref msg (+ b 1)) 16)
                          (ash (aref msg (+ b 2)) 8)
                          (aref msg (+ b 3))))))
        (loop for i from 16 below 80 do
          (setf (aref w i)
                (%rol32 (logxor (aref w (- i 3))
                                (aref w (- i 8))
                                (aref w (- i 14))
                                (aref w (- i 16)))
                        1)))
        (let ((a h0) (b h1) (c h2) (d h3) (e h4))
          (dotimes (i 80)
            (multiple-value-bind (f k)
                (cond
                  ((< i 20) (values (logior (logand b c) (logand (%u32 (lognot b)) d)) #x5A827999))
                  ((< i 40) (values (logxor b c d) #x6ED9EBA1))
                  ((< i 60) (values (logior (logand b c) (logand b d) (logand c d)) #x8F1BBCDC))
                  (t        (values (logxor b c d) #xCA62C1D6)))
              (let ((temp (%u32 (+ (%rol32 a 5) f e k (aref w i)))))
                (setf e d
                      d c
                      c (%rol32 b 30)
                      b a
                      a temp))))
          (setf h0 (%u32 (+ h0 a))
                h1 (%u32 (+ h1 b))
                h2 (%u32 (+ h2 c))
                h3 (%u32 (+ h3 d))
                h4 (%u32 (+ h4 e)))))
      (let ((out (make-array 20 :element-type '(unsigned-byte 8))))
        (loop for h in (list h0 h1 h2 h3 h4)
              for idx from 0 by 4 do
                (setf (aref out idx)       (ldb (byte 8 24) h)
                      (aref out (+ idx 1)) (ldb (byte 8 16) h)
                      (aref out (+ idx 2)) (ldb (byte 8 8) h)
                      (aref out (+ idx 3)) (ldb (byte 8 0) h)))
        out))))

;;; ============================================================================
;;; Pure-CL Base64
;;; ============================================================================

(defparameter *base64-alphabet*
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun base64-encode (octets)
  "Encode (unsigned-byte 8) vector OCTETS to a standard Base64 string."
  (let ((len (length octets)))
    (with-output-to-string (out)
      (loop for i from 0 below len by 3 do
        (let* ((b0 (aref octets i))
               (has1 (< (+ i 1) len))
               (has2 (< (+ i 2) len))
               (b1 (if has1 (aref octets (+ i 1)) 0))
               (b2 (if has2 (aref octets (+ i 2)) 0))
               (n (logior (ash b0 16) (ash b1 8) b2)))
          (write-char (char *base64-alphabet* (ldb (byte 6 18) n)) out)
          (write-char (char *base64-alphabet* (ldb (byte 6 12) n)) out)
          (write-char (if has1 (char *base64-alphabet* (ldb (byte 6 6) n)) #\=) out)
          (write-char (if has2 (char *base64-alphabet* (ldb (byte 6 0) n)) #\=) out))))))

(defun base64-decode (str)
  "Decode standard Base64 string STR into an (unsigned-byte 8) vector."
  (let* ((clean (remove-if (lambda (c) (member c '(#\Space #\Tab #\Return #\Newline))) str))
         (len (length clean)))
    (unless (zerop (mod len 4))
      (error 'side2-protocol-error :reason "invalid base64 length"))
    (let* ((pad (cond ((and (>= len 2) (char= (char clean (- len 2)) #\=)) 2)
                      ((and (>= len 1) (char= (char clean (- len 1)) #\=)) 1)
                      (t 0)))
           (out-len (- (* (/ len 4) 3) pad))
           (out (make-array out-len :element-type '(unsigned-byte 8)))
           (oi 0))
      (flet ((val (c)
               (if (char= c #\=)
                   0
                   (let ((p (position c *base64-alphabet*)))
                     (unless p
                       (error 'side2-protocol-error :reason (format nil "invalid base64 char ~S" c)))
                     p))))
        (loop for i from 0 below len by 4 do
          (let* ((v0 (val (char clean i)))
                 (v1 (val (char clean (+ i 1))))
                 (v2 (val (char clean (+ i 2))))
                 (v3 (val (char clean (+ i 3))))
                 (n (logior (ash v0 18) (ash v1 12) (ash v2 6) v3)))
            (when (< oi out-len)
              (setf (aref out oi) (ldb (byte 8 16) n))
              (incf oi))
            (when (< oi out-len)
              (setf (aref out oi) (ldb (byte 8 8) n))
              (incf oi))
            (when (< oi out-len)
              (setf (aref out oi) (ldb (byte 8 0) n))
              (incf oi)))))
      out)))

(defun ws-expected-accept (key-b64)
  "Compute RFC 6455 Sec-WebSocket-Accept for client key KEY-B64."
  (base64-encode
   (sha1-octets
    (sb-ext:string-to-octets
     (concatenate 'string key-b64 *ws-guid*)
     :external-format :utf-8))))

;;; ============================================================================
;;; Strict RFC 3629 UTF-8 Validation & Conversion
;;; ============================================================================

(declaim (inline %decode-utf8-codepoint))

(defun %decode-utf8-codepoint (buf pos end)
  "Decode one UTF-8 codepoint from BUF[POS..END) in-place with zero string allocation.
Returns (values codepoint next-pos). Signals SIDE2-PROTOCOL-ERROR on invalid UTF-8."
  (declare (type (array (unsigned-byte 8) (*)) buf)
           (type fixnum pos end))
  (let ((b0 (aref buf pos)))
    (declare (type (unsigned-byte 8) b0))
    (cond
      ((< b0 #x80)
       (values b0 (the fixnum (+ pos 1))))
      ((<= #xC2 b0 #xDF)
       (when (>= (+ pos 1) end)
         (error 'side2-protocol-error :close-code 1007 :reason "truncated 2-byte UTF-8"))
       (let ((b1 (aref buf (+ pos 1))))
         (unless (<= #x80 b1 #xBF)
           (error 'side2-protocol-error :close-code 1007 :reason "invalid 2-byte UTF-8"))
         (values (logior (ash (logand b0 #x1F) 6) (logand b1 #x3F))
                 (the fixnum (+ pos 2)))))
      ((<= #xE0 b0 #xEF)
       (when (>= (+ pos 2) end)
         (error 'side2-protocol-error :close-code 1007 :reason "truncated 3-byte UTF-8"))
       (let ((b1 (aref buf (+ pos 1)))
             (b2 (aref buf (+ pos 2))))
         (when (or (and (= b0 #xE0) (not (<= #xA0 b1 #xBF)))
                   (and (= b0 #xED) (not (<= #x80 b1 #x9F)))
                   (and (/= b0 #xE0) (/= b0 #xED) (not (<= #x80 b1 #xBF)))
                   (not (<= #x80 b2 #xBF)))
           (error 'side2-protocol-error :close-code 1007 :reason "invalid 3-byte UTF-8"))
         (values (logior (ash (logand b0 #x0F) 12)
                         (ash (logand b1 #x3F) 6)
                         (logand b2 #x3F))
                 (the fixnum (+ pos 3)))))
      ((<= #xF0 b0 #xF4)
       (when (>= (+ pos 3) end)
         (error 'side2-protocol-error :close-code 1007 :reason "truncated 4-byte UTF-8"))
       (let ((b1 (aref buf (+ pos 1)))
             (b2 (aref buf (+ pos 2)))
             (b3 (aref buf (+ pos 3))))
         (when (or (and (= b0 #xF0) (not (<= #x90 b1 #xBF)))
                   (and (= b0 #xF4) (not (<= #x80 b1 #x8F)))
                   (and (<= #xF1 b0 #xF3) (not (<= #x80 b1 #xBF)))
                   (not (<= #x80 b2 #xBF))
                   (not (<= #x80 b3 #xBF)))
           (error 'side2-protocol-error :close-code 1007 :reason "invalid 4-byte UTF-8"))
         (values (logior (ash (logand b0 #x07) 18)
                         (ash (logand b1 #x3F) 12)
                         (ash (logand b2 #x3F) 6)
                         (logand b3 #x3F))
                 (the fixnum (+ pos 4)))))
      (t
       (error 'side2-protocol-error :close-code 1007 :reason "invalid UTF-8 lead byte")))))

(defun %utf8-length (bytes start end)
  "Validate before allocating and return the exact character count."
  (declare (type (array (unsigned-byte 8) (*)) bytes) (type fixnum start end)
           (optimize (speed 3)))
  (loop with pos = start while (< pos end)
        do (setf pos (nth-value 1 (%decode-utf8-codepoint bytes pos end)))
        count t))

(defun utf8-valid-p (octets &key (start 0) (end (length octets)))
  "Return T iff OCTETS[START..END) is strictly valid UTF-8 (no overlongs, surrogates, >U+10FFFF, or truncation)."
  (and (<= 0 start end (length octets))
       (handler-case
           (progn
             (if (typep octets '(vector (unsigned-byte 8)))
                 (%utf8-length octets start end)
                 ;; A general vector may have non-byte elements outside the slice.
                 (let ((bytes (make-array (- end start) :element-type '(unsigned-byte 8))))
                   (replace bytes octets :start2 start :end2 end)
                   (%utf8-length bytes 0 (length bytes))))
             t)
         (side2-protocol-error () nil)
         (type-error () nil))))

(defun octets-to-utf8-string (octets &key (start 0) (end (length octets)))
  "Decode strictly valid UTF-8 OCTETS[START..END) to a string, or signal SIDE2-PROTOCOL-ERROR (1007)."
  (declare (type (array (unsigned-byte 8) (*)) octets) (optimize (speed 3)))
  ;; Large workspace messages used to grow successive scratch strings on
  ;; every poll. The validation pass lets us write straight to the result.
  (sb-kernel:with-array-data ((bytes octets) (from start) (to end) :force-inline t)
    (let* ((n (%utf8-length bytes from to))
           (text (make-string n)))
      (declare (type fixnum n))
      (if (= n (- to from))
          (dotimes (i n) (setf (schar text i) (code-char (aref bytes (+ from i)))))
          (let ((pos from))
            (dotimes (i n)
              (multiple-value-bind (code next) (%decode-utf8-codepoint bytes pos to)
                (setf (schar text i) (code-char code) pos next)))))
      text)))

(defun string-to-utf8-octets (str)
  "Encode string STR to an (unsigned-byte 8) UTF-8 vector."
  (sb-ext:string-to-octets str :external-format :utf-8))

;;; ============================================================================
;;; Entropy / Zero-Syscall Masking PRNG (lazy runtime seed; never read at dump time)
;;; ============================================================================

(defvar *ws-prng-state* nil
  "Lazy runtime-seeded 32-bit xorshift PRNG state for RFC 6455 masking.
Initialized to NIL at load/dump time and seeded once from /dev/urandom on first runtime use.")

(defun %ws-reset-prng-on-save ()
  (setf *ws-prng-state* nil))

#+sbcl
(pushnew '%ws-reset-prng-on-save sb-ext:*save-hooks*)

(defun %ws-seed-prng ()
  "Seed *WS-PRNG-STATE* once at runtime from /dev/urandom, with time fallback."
  (let ((seed 0))
    (ignore-errors
      (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8) :direction :input)
        (let ((b0 (read-byte in nil nil))
              (b1 (read-byte in nil nil))
              (b2 (read-byte in nil nil))
              (b3 (read-byte in nil nil)))
          (when (and b0 b1 b2 b3)
            (setf seed (logior (ash b0 24) (ash b1 16) (ash b2 8) b3))))))
    (when (zerop seed)
      (setf seed (logand (logxor (get-universal-time)
                                 (ash (get-internal-real-time) 7)
                                 #x9E3779B9)
                         #xFFFFFFFF)))
    (when (zerop seed)
      (setf seed #x6D2B79F5))
    (setf *ws-prng-state* seed)))

(defun %ws-next-u32 ()
  "Advance *WS-PRNG-STATE* via Marsaglia xorshift32 (zero file I/O after one-time seed)."
  (let ((x (or *ws-prng-state* (%ws-seed-prng))))
    (setf x (logand (logxor x (logand (ash x 13) #xFFFFFFFF)) #xFFFFFFFF))
    (setf x (logxor x (ash x -17)))
    (setf x (logand (logxor x (logand (ash x 5) #xFFFFFFFF)) #xFFFFFFFF))
    (when (zerop x)
      (setf x #x6D2B79F5))
    (setf *ws-prng-state* x)
    x))

(defun %ws-random-bytes (n)
  "Generate N pseudo-random octets using the zero-syscall runtime-seeded xorshift32 PRNG."
  (let ((buf (make-array n :element-type '(unsigned-byte 8)))
        (i 0))
    (loop while (< i n) do
      (let ((w (%ws-next-u32)))
        (when (< i n) (setf (aref buf i) (ldb (byte 8 24) w)) (incf i))
        (when (< i n) (setf (aref buf i) (ldb (byte 8 16) w)) (incf i))
        (when (< i n) (setf (aref buf i) (ldb (byte 8 8) w))  (incf i))
        (when (< i n) (setf (aref buf i) (ldb (byte 8 0) w))  (incf i))))
    buf))

(defun %ws-handshake-random-bytes (n)
  "Generate N random octets for WebSocket handshake nonces (/dev/urandom or re-mixed PRNG)."
  (let ((buf (make-array n :element-type '(unsigned-byte 8))))
    (or (ignore-errors
          (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8) :direction :input)
            (let ((got (read-sequence buf in)))
              (when (= got n) buf))))
        (let* ((st (or *ws-prng-state* (%ws-seed-prng)))
               (mix (logand (logxor st (get-universal-time) (ash (get-internal-real-time) 5))
                            #xFFFFFFFF)))
          (setf *ws-prng-state* (if (zerop mix) #x6D2B79F5 mix))
          (%ws-random-bytes n)))))

;;; ============================================================================
;;; RFC 6455 HTTP/1.1 Upgrade Handshake Generator & Verifier
;;; ============================================================================

(defun %path-has-query-token-p (path)
  "Return T if HTTP request PATH contains a query-string token= parameter."
  (let ((q (and (stringp path) (position #\? path))))
    (when q
      (let* ((qs (subseq path (1+ q)))
             (len (length qs))
             (pos 0))
        (loop while (< pos len) do
          (let* ((amp (position #\& qs :start pos))
                 (end (or amp len))
                 (eq-pos (position #\= qs :start pos :end end))
                 (key (subseq qs pos (or eq-pos end))))
            (when (string-equal key "token")
              (return-from %path-has-query-token-p t))
            (if amp
                (setf pos (1+ amp))
                (return nil))))))))

(defun ws-build-handshake-request (&key (path "/v2")
                                        (host "localhost")
                                        port
                                        (subprotocol +ws-subprotocol-v2+)
                                        token
                                        extra-headers
                                        key)
  "Build an RFC 6455 client HTTP/1.1 Upgrade request.
Returns (values request-octets key-b64 expected-accept).
Tokens must be carried in the Authorization header."
  (when (%path-has-query-token-p path)
    (error 'side2-protocol-error :reason "URL credentials are forbidden"))
  (flet ((invalid (s)
           (and s (or (not (stringp s))
                      (some (lambda (c) (or (< (char-code c) 32)
                                            (> (char-code c) 126))) s)))))
    (when (or (invalid path) (invalid host) (invalid token) (invalid key)
              (invalid subprotocol) (find #\Space path) (find #\Space host)
              (some (lambda (h) (or (invalid (car h)) (invalid (cdr h)))) extra-headers))
      (error 'side2-protocol-error :reason "invalid WebSocket handshake field")))
  (let* ((k (or key (base64-encode (%ws-handshake-random-bytes 16))))
         (expected (ws-expected-accept k))
         (host-hdr (if port (format nil "~A:~D" host port) host))
         (crlf (format nil "~C~C" #\Return #\Newline))
         (req (with-output-to-string (out)
                (format out "GET ~A HTTP/1.1~A" path crlf)
                (format out "Host: ~A~A" host-hdr crlf)
                (format out "Upgrade: websocket~A" crlf)
                (format out "Connection: Upgrade~A" crlf)
                (format out "Sec-WebSocket-Key: ~A~A" k crlf)
                (format out "Sec-WebSocket-Version: 13~A" crlf)
                (when (and (stringp subprotocol) (> (length subprotocol) 0))
                  (format out "Sec-WebSocket-Protocol: ~A~A" subprotocol crlf))
                (when (and (stringp token) (> (length token) 0))
                  (format out "Authorization: Bearer ~A~A" token crlf))
                (dolist (pair extra-headers)
                  (format out "~A: ~A~A" (car pair) (cdr pair) crlf))
                (write-string crlf out))))
    (values (sb-ext:string-to-octets req :external-format :latin-1)
            k
            expected)))

(defun %find-crlf-crlf (buf &optional (end (length buf)))
  (loop for i from 0 below (max 0 (- end 3))
        when (and (= (aref buf i) 13)
                  (= (aref buf (+ i 1)) 10)
                  (= (aref buf (+ i 2)) 13)
                  (= (aref buf (+ i 3)) 10))
          return (+ i 4)))

(defun %header-token-present-p (header-val token)
  (let ((len (length header-val))
        (start 0))
    (loop while (<= start len) do
      (let* ((comma (position #\, header-val :start start))
             (end (or comma len))
             (part (string-trim '(#\Space #\Tab) (subseq header-val start end))))
        (when (string-equal part token)
          (return-from %header-token-present-p t))
        (if comma
            (setf start (1+ comma))
            (return nil))))))

(defun ws-parse-handshake-response (octets expected-accept
                                    &key expected-subprotocol
                                         (require-subprotocol nil)
                                         (max-header-bytes *ws-max-header-bytes*))
  "Try to parse and strictly validate an RFC 6455 HTTP/1.1 Upgrade response in OCTETS.
Returns NIL if headers are not yet complete (no CRLFCRLF yet).
When complete and valid, returns (values body-offset negotiated-subprotocol headers-ht).
Signals SIDE2-AUTH-ERROR on 401/403 or SIDE2-PROTOCOL-ERROR on invalid/mismatched upgrade."
  (let ((hdr-end (%find-crlf-crlf octets)))
    (unless hdr-end
      (when (> (length octets) max-header-bytes)
        (error 'side2-protocol-error
               :reason (format nil "HTTP upgrade response headers exceed ~D bytes" max-header-bytes)))
      (return-from ws-parse-handshake-response nil))
    (when (> hdr-end max-header-bytes)
      (error 'side2-protocol-error
             :reason (format nil "HTTP upgrade response headers exceed ~D bytes" max-header-bytes)))
    (let* ((hdr-str (sb-ext:octets-to-string octets :external-format :latin-1 :start 0 :end (- hdr-end 4)))
           (lines nil)
           (pos 0)
           (len (length hdr-str)))
      (loop while (<= pos len) do
        (let* ((cr (position #\Return hdr-str :start pos))
               (end (or cr len)))
          (push (subseq hdr-str pos end) lines)
          (if (and cr (< (+ cr 1) len) (char= (char hdr-str (+ cr 1)) #\Newline))
              (setf pos (+ cr 2))
              (return))))
      (setf lines (nreverse lines))
      (when (null lines)
        (error 'side2-protocol-error :reason "empty HTTP response"))
      (let* ((status-line (first lines))
             (sp1 (position #\Space status-line))
             (sp2 (and sp1 (position #\Space status-line :start (1+ sp1))))
             (code-str (and sp1 (subseq status-line (1+ sp1) (or sp2 (length status-line)))))
             (status-code (and code-str (ignore-errors (parse-integer code-str)))))
        (unless (integerp status-code)
          (error 'side2-protocol-error :reason (format nil "malformed HTTP status line: ~S" status-line)))
        (when (or (= status-code 401) (= status-code 403))
          (error 'side2-auth-error :reason (format nil "HTTP ~D during WebSocket upgrade" status-code)))
        (unless (= status-code 101)
          (error 'side2-protocol-error
                 :reason (format nil "WebSocket upgrade rejected: ~A" status-line)))
        (let ((headers (make-hash-table :test #'equal)))
          (dolist (line (rest lines))
            (let ((colon (position #\: line)))
              (unless colon
                (error 'side2-protocol-error :reason (format nil "malformed HTTP header line: ~S" line)))
              (let ((k (string-downcase (string-trim '(#\Space #\Tab) (subseq line 0 colon))))
                    (v (string-trim '(#\Space #\Tab) (subseq line (1+ colon)))))
                (multiple-value-bind (existing found) (gethash k headers)
                  (if found
                      (setf (gethash k headers) (concatenate 'string existing ", " v))
                      (setf (gethash k headers) v))))))
          (let ((upgrade (gethash "upgrade" headers))
                (conn (gethash "connection" headers))
                (accept (gethash "sec-websocket-accept" headers))
                (proto (gethash "sec-websocket-protocol" headers)))
            (unless (and upgrade (string-equal upgrade "websocket"))
              (error 'side2-protocol-error :reason "missing or invalid Upgrade: websocket header"))
            (unless (and conn (%header-token-present-p conn "upgrade"))
              (error 'side2-protocol-error :reason "missing or invalid Connection: Upgrade header"))
            (unless (and accept (string= accept expected-accept))
              (error 'side2-protocol-error
                     :reason (format nil "Sec-WebSocket-Accept mismatch (got ~S, expected ~S)"
                                     accept expected-accept)))
            (when expected-subprotocol
              (cond
                ((and require-subprotocol (null proto))
                 (error 'side2-protocol-error
                        :reason (format nil "missing required Sec-WebSocket-Protocol: ~A" expected-subprotocol)))
                ((and proto (not (string= proto expected-subprotocol)))
                 (error 'side2-protocol-error
                        :reason (format nil "Sec-WebSocket-Protocol mismatch (got ~S, expected ~S)"
                                        proto expected-subprotocol)))))
            (values hdr-end proto headers)))))))

;;; ============================================================================
;;; RFC 6455 Frame Encoder (Client Masking ALWAYS Default T)
;;; ============================================================================

(defun ws-encode-frame (opcode payload-octets &key (mask t) (fin t) mask-key)
  "Encode a single RFC 6455 WebSocket frame.
Client frames MUST always be masked (MASK defaults to T, even on AF_UNIX sockets)."
  (let* ((payload (etypecase payload-octets
                    ((array (unsigned-byte 8) (*)) payload-octets)
                    (string (string-to-utf8-octets payload-octets))
                    (null (make-array 0 :element-type '(unsigned-byte 8)))
                    (vector (let* ((n (length payload-octets))
                                   (buf (make-array n :element-type '(unsigned-byte 8))))
                              (dotimes (i n buf)
                                (setf (aref buf i) (logand (aref payload-octets i) #xFF)))))))
         (plen (length payload))
         (is-control (logtest opcode #x08)))
    (when (and is-control (or (> plen 125) (not fin)))
      (error 'side2-protocol-error
             :reason "RFC 6455 control frames must be unfragmented and <= 125 bytes"))
    (let* ((hdr-len (+ 2
                       (cond ((< plen 126) 0)
                             ((< plen 65536) 2)
                             (t 8))
                       (if mask 4 0)))
           (out (make-array (+ hdr-len plen) :element-type '(unsigned-byte 8)))
           (pos 0))
      (setf (aref out 0) (logior (if fin #x80 0) (logand opcode #x0F)))
      (incf pos)
      (let ((mask-bit (if mask #x80 0)))
        (cond
          ((< plen 126)
           (setf (aref out pos) (logior mask-bit plen))
           (incf pos))
          ((< plen 65536)
           (setf (aref out pos) (logior mask-bit 126)
                 (aref out (+ pos 1)) (ldb (byte 8 8) plen)
                 (aref out (+ pos 2)) (ldb (byte 8 0) plen))
           (incf pos 3))
          (t
           (setf (aref out pos) (logior mask-bit 127))
           (incf pos)
           (dotimes (i 8)
             (setf (aref out (+ pos i)) (ldb (byte 8 (* 8 (- 7 i))) plen)))
           (incf pos 8))))
      (if mask
          (if mask-key
              (progn
                (unless (and (typep mask-key '(array (unsigned-byte 8) (*))) (= (length mask-key) 4))
                  (error 'side2-protocol-error :reason "mask-key must be 4 octets"))
                (let ((m0 (aref mask-key 0))
                      (m1 (aref mask-key 1))
                      (m2 (aref mask-key 2))
                      (m3 (aref mask-key 3)))
                  (setf (aref out pos)       m0
                        (aref out (+ pos 1)) m1
                        (aref out (+ pos 2)) m2
                        (aref out (+ pos 3)) m3)
                  (incf pos 4)
                  (dotimes (i plen)
                    (let ((m (case (logand i 3) (0 m0) (1 m1) (2 m2) (3 m3))))
                      (setf (aref out (+ pos i))
                            (logxor (aref payload i) m))))))
              (let* ((w (%ws-next-u32))
                     (m0 (ldb (byte 8 24) w))
                     (m1 (ldb (byte 8 16) w))
                     (m2 (ldb (byte 8 8) w))
                     (m3 (ldb (byte 8 0) w)))
                (setf (aref out pos)       m0
                      (aref out (+ pos 1)) m1
                      (aref out (+ pos 2)) m2
                      (aref out (+ pos 3)) m3)
                (incf pos 4)
                (dotimes (i plen)
                  (let ((m (case (logand i 3) (0 m0) (1 m1) (2 m2) (3 m3))))
                    (setf (aref out (+ pos i))
                          (logxor (aref payload i) m))))))
          (replace out payload :start1 pos))
      out)))

(defun ws-encode-close-frame (&key (code 1000) (reason "") (mask t))
  "Encode an RFC 6455 Close control frame with optional status CODE and UTF-8 REASON."
  (let* ((reason-bytes (if (and (stringp reason) (> (length reason) 0))
                           (string-to-utf8-octets reason)
                           (make-array 0 :element-type '(unsigned-byte 8))))
         (rlen (min 123 (length reason-bytes)))
         (payload (if code
                      (let ((buf (make-array (+ 2 rlen) :element-type '(unsigned-byte 8))))
                        (setf (aref buf 0) (ldb (byte 8 8) code)
                              (aref buf 1) (ldb (byte 8 0) code))
                        (replace buf reason-bytes :start1 2 :end2 rlen)
                        buf)
                      (make-array 0 :element-type '(unsigned-byte 8)))))
    (ws-encode-frame +ws-opcode-close+ payload :mask mask :fin t)))

;;; ============================================================================
;;; Stateful Incremental RFC 6455 Frame Decoder & Fragment Reassembler
;;; ============================================================================

(defstruct (ws-decoder (:constructor %make-ws-decoder))
  (buf (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  (max-frame-bytes *ws-default-max-frame-bytes* :type integer)
  (max-message-bytes *ws-default-max-message-bytes* :type integer)
  (expect-masked nil)
  (allow-masked t)
  (frag-opcode nil)
  (frag-chunks nil)
  (frag-bytes 0 :type integer))

(defun make-ws-decoder (&key (max-frame-bytes *ws-default-max-frame-bytes*)
                             (max-message-bytes *ws-default-max-message-bytes*)
                             (expect-masked nil)
                             (allow-masked t))
  "Create a stateful RFC 6455 frame decoder with bounded frame & message sizes."
  (%make-ws-decoder :max-frame-bytes max-frame-bytes
                    :max-message-bytes max-message-bytes
                    :expect-masked expect-masked
                    :allow-masked allow-masked))

(defun ws-decoder-reset (dec)
  "Reset all buffered input and fragmentation state on DEC."
  (setf (fill-pointer (ws-decoder-buf dec)) 0
        (ws-decoder-frag-opcode dec) nil
        (ws-decoder-frag-chunks dec) nil
        (ws-decoder-frag-bytes dec) 0)
  dec)

(defun %ws-decoder-append (dec octets start end)
  (let* ((buf (ws-decoder-buf dec))
         (old-len (length buf))
         (add (- end start))
         (new-len (+ old-len add)))
    (when (> new-len (array-dimension buf 0))
      (adjust-array buf (max new-len (* 2 (max 64 (array-dimension buf 0))))))
    (setf (fill-pointer buf) new-len)
    (replace buf octets :start1 old-len :start2 start :end2 end)))

(defun %ws-decoder-consume (dec n)
  (let* ((buf (ws-decoder-buf dec))
         (len (length buf))
         (rem (- len n)))
    (when (> rem 0)
      (replace buf buf :start1 0 :start2 n :end2 len))
    (setf (fill-pointer buf) rem)))

(defun %ws-valid-close-code-p (code)
  (and (>= code 1000)
       (<= code 4999)
       (not (member code '(1004 1005 1006 1015)))
       (not (<= 1016 code 2999))))

(defun ws-decoder-feed (dec octets &key (start 0) (end (length octets)))
  "Feed OCTETS[START..END) into DEC and return a list of decoded events in order:
  (:text STRING)
  (:binary OCTETS)
  (:ping OCTETS)
  (:pong OCTETS)
  (:close CODE REASON-STRING)
Validates frame bounds BEFORE allocating payload buffers, enforces RFC 6455 control frame
rules, handles fragmented text/binary messages with interleaved Ping/Pong/Close frames,
and strictly validates UTF-8 on text and close-reason payloads."
  (when (> end start)
    (%ws-decoder-append dec octets start end))
  (let ((events nil)
        (buf (ws-decoder-buf dec)))
    (loop
      (let ((len (length buf)))
        (when (< len 2) (return))
        (let* ((b0 (aref buf 0))
               (b1 (aref buf 1))
               (fin (logtest b0 #x80))
               (rsv (logand b0 #x70))
               (opcode (logand b0 #x0F))
               (masked (logtest b1 #x80))
               (plen (logand b1 #x7F))
               (pos 2))
          (unless (zerop rsv)
            (error 'side2-protocol-error
                   :close-code 1002
                   :reason (format nil "non-zero RSV bits #x~2,'0X" rsv)))
          (when (and (ws-decoder-expect-masked dec) (not masked))
            (error 'side2-protocol-error
                   :close-code 1002
                   :reason "expected masked frame"))
          (when (and masked (not (ws-decoder-allow-masked dec)))
            (error 'side2-protocol-error
                   :close-code 1002
                   :reason "unexpected masked frame from server"))
          (unless (member opcode (list +ws-opcode-cont+ +ws-opcode-text+ +ws-opcode-binary+
                                       +ws-opcode-close+ +ws-opcode-ping+ +ws-opcode-pong+))
            (error 'side2-protocol-error
                   :close-code 1002
                   :reason (format nil "unknown WebSocket opcode #x~X" opcode)))
          (cond
            ((= plen 126)
             (when (< len 4) (return))
             (setf plen (logior (ash (aref buf 2) 8) (aref buf 3))
                   pos 4))
            ((= plen 127)
             (when (< len 10) (return))
             (when (logtest (aref buf 2) #x80)
               (error 'side2-protocol-error
                      :close-code 1002
                      :reason "RFC 6455 64-bit length MSB must be 0"))
             (setf plen 0)
             (dotimes (i 8)
               (setf plen (logior (ash plen 8) (aref buf (+ 2 i)))))
             (setf pos 10)))
          ;; Validate control frame & size bounds BEFORE allocating payload!
          (let ((is-control (logtest opcode #x08)))
            (when is-control
              (unless fin
                (error 'side2-protocol-error
                       :close-code 1002
                       :reason "fragmented WebSocket control frame"))
              (when (> plen 125)
                (error 'side2-protocol-error
                       :close-code 1002
                       :reason (format nil "oversized WebSocket control frame (~D bytes)" plen))))
            (when (> plen (ws-decoder-max-frame-bytes dec))
              (error 'side2-protocol-error
                     :close-code 1009
                     :reason (format nil "WebSocket frame size ~D exceeds max ~D"
                                     plen (ws-decoder-max-frame-bytes dec))))
            (when (and (not is-control)
                       (> (+ (ws-decoder-frag-bytes dec) plen)
                          (ws-decoder-max-message-bytes dec)))
              (error 'side2-protocol-error
                     :close-code 1009
                     :reason (format nil "WebSocket message size ~D exceeds max ~D"
                                     (+ (ws-decoder-frag-bytes dec) plen)
                                     (ws-decoder-max-message-bytes dec))))
            (let ((need (+ pos (if masked 4 0) plen)))
              (when (< len need) (return))
              (let ((payload (make-array plen :element-type '(unsigned-byte 8))))
                (if masked
                    (let ((m0 (aref buf pos))
                          (m1 (aref buf (+ pos 1)))
                          (m2 (aref buf (+ pos 2)))
                          (m3 (aref buf (+ pos 3)))
                          (pstart (+ pos 4)))
                      (dotimes (i plen)
                        (let ((m (case (logand i 3) (0 m0) (1 m1) (2 m2) (3 m3))))
                          (setf (aref payload i) (logxor (aref buf (+ pstart i)) m)))))
                    (replace payload buf :start2 pos :end2 (+ pos plen)))
                (%ws-decoder-consume dec need)
                (cond
                  ;; Control frames may be interleaved between fragments!
                  ((= opcode +ws-opcode-ping+)
                   (push (list :ping payload) events))
                  ((= opcode +ws-opcode-pong+)
                   (push (list :pong payload) events))
                  ((= opcode +ws-opcode-close+)
                   (cond
                     ((= plen 0)
                      (push (list :close 1005 "") events))
                     ((= plen 1)
                      (error 'side2-protocol-error
                             :close-code 1002
                             :reason "1-byte Close frame payload is invalid"))
                     (t
                      (let ((code (logior (ash (aref payload 0) 8) (aref payload 1)))
                            (reason (octets-to-utf8-string payload :start 2 :end plen)))
                        (unless (%ws-valid-close-code-p code)
                          (error 'side2-protocol-error
                                 :close-code 1002
                                 :reason (format nil "invalid WebSocket Close code ~D" code)))
                        (push (list :close code reason) events)))))
                  ;; Data frames: text / binary
                  ((or (= opcode +ws-opcode-text+) (= opcode +ws-opcode-binary+))
                   (when (ws-decoder-frag-opcode dec)
                     (error 'side2-protocol-error
                            :close-code 1002
                            :reason "received new data frame while fragmented message is in progress"))
                   (if fin
                       (if (= opcode +ws-opcode-text+)
                           (push (list :text (octets-to-utf8-string payload)) events)
                           (push (list :binary payload) events))
                       (setf (ws-decoder-frag-opcode dec) opcode
                             (ws-decoder-frag-chunks dec) (list payload)
                             (ws-decoder-frag-bytes dec) plen)))
                  ;; Continuation frame
                  ((= opcode +ws-opcode-cont+)
                   (unless (ws-decoder-frag-opcode dec)
                     (error 'side2-protocol-error
                            :close-code 1002
                            :reason "unexpected continuation frame without initial fragment"))
                   (push payload (ws-decoder-frag-chunks dec))
                   (incf (ws-decoder-frag-bytes dec) plen)
                   (when fin
                     (let* ((op (ws-decoder-frag-opcode dec))
                            (total (ws-decoder-frag-bytes dec))
                            (chunks (nreverse (ws-decoder-frag-chunks dec)))
                            (full (make-array total :element-type '(unsigned-byte 8)))
                            (off 0))
                       (dolist (c chunks)
                         (replace full c :start1 off)
                         (incf off (length c)))
                       (setf (ws-decoder-frag-opcode dec) nil
                             (ws-decoder-frag-chunks dec) nil
                             (ws-decoder-frag-bytes dec) 0)
                       (if (= op +ws-opcode-text+)
                           (push (list :text (octets-to-utf8-string full)) events)
                           (push (list :binary full) events))))))))))))
    (nreverse events)))
