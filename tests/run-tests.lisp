;;;; tests/run-tests.lisp — Pure-CL test suite for cl-LILAC/cl-side2
;;;;
;;;; Run with:
;;;;   sbcl --noinform --non-interactive --load tests/run-tests.lisp

(require :asdf)
(require :sb-bsd-sockets)

;; Ensure cl-side2.asd compiles cleanly with ZERO style-warnings or warnings
(let* ((root (make-pathname :name nil :type nil
                            :defaults (merge-pathnames "../" *load-truename*)))
       (asd (merge-pathnames "cl-side2.asd" root))
       (warnings nil))
  (asdf:load-asd asd)
  (handler-bind ((warning (lambda (w)
                            (push w warnings))))
    (asdf:load-system "cl-side2" :force t))
  (when warnings
    (format *error-output* "~&FAIL: cl-side2 compiled with ~D warning(s):~%" (length warnings))
    (dolist (w (nreverse warnings))
      (format *error-output* "  ~A~%" w))
    (sb-ext:exit :code 1)))

(defpackage #:cl-side2.tests
  (:use #:cl #:cl-side2))

(in-package #:cl-side2.tests)

(defvar *pass-count* 0)
(defvar *fail-count* 0)
(defvar *current-test* "")

(defmacro deftest (name &body body)
  `(defun ,name ()
     (let ((*current-test* ,(string-downcase (symbol-name name))))
       (handler-case
           (progn
             ,@body
             (incf *pass-count*)
             (format t "  [PASS] ~A~%" *current-test*)
             t)
         (error (e)
           (incf *fail-count*)
           (format *error-output* "  [FAIL] ~A: ~A~%" *current-test* e)
           nil)))))

(defmacro check (expr &optional (msg nil))
  `(unless ,expr
     (error "Assertion failed: ~S~@[ (~A)~]" ',expr ,msg)))

(defmacro check-equal (expected actual &optional (msg nil))
  (let ((e (gensym)) (a (gensym)))
    `(let ((,e ,expected) (,a ,actual))
       (unless (equal ,e ,a)
         (error "Expected ~S, got ~S~@[ (~A)~]" ,e ,a ,msg)))))

(defmacro check-signals (cond-type &body body)
  `(handler-case
       (progn
         ,@body
         (error "Expected condition ~S to be signaled, but none occurred" ',cond-type))
     (,cond-type () t)))

;;; ============================================================================
;;; 1. JSON Codec & Lossless uint64 IDs
;;; ============================================================================

(deftest test-json-roundtrip-and-u64-ids
  (let* ((max-u64 18446744073709551615)
         (big-id  12345678901234567890)
         (obj (jhash "type" "welcome"
                     "id" (format-u64-id max-u64)
                     "session_id" (format-u64-id big-id)
                     "flag_t" :true
                     "flag_f" :false
                     "nothing" :null
                     "nested" (vector 1 -42 3.5d0 (format nil "hi~%\"\\world") (jhash "k" "v"))))
         (enc (json-stringify obj))
         (dec (json-parse enc)))
    (check-equal "welcome" (jget dec "type"))
    (check-equal "18446744073709551615" (jget dec "id"))
    (check-equal max-u64 (parse-u64-id (jget dec "id")))
    (check-equal big-id (parse-u64-id (jget dec "session_id")))
    (check (id-equal (jget dec "id") max-u64))
    (check (id-equal "0" 0))
    (check-equal :true (jget dec "flag_t"))
    (check-equal :false (jget dec "flag_f"))
    (check-equal :null (jget dec "nothing"))
    (check (jtruthy (jget dec "flag_t")))
    (check (not (jtruthy (jget dec "flag_f"))))
    (check (not (jtruthy (jget dec "nothing"))))
    (let ((arr (jget dec "nested")))
      (check-equal 5 (length arr))
      (check-equal -42 (aref arr 1))
      (check-equal (format nil "hi~%\"\\world") (aref arr 3))
      (check-equal "v" (jget (aref arr 4) "k"))))
  ;; UTF-16 surrogate pair decoding (U+1F680 rocket)
  (let ((rocket (json-parse "\"\\uD83D\\uDE80\"")))
    (check-equal 1 (length rocket))
    (check-equal #x1F680 (char-code (char rocket 0))))
  ;; Reject invalid uint64 values & malformed JSON
  (check-signals side2-protocol-error (parse-u64-id "18446744073709551616"))
  (check-signals side2-protocol-error (parse-u64-id "-1"))
  (check-signals side2-protocol-error (parse-u64-id "12abc"))
  (check-signals side2-protocol-error (json-parse "{\"a\":1} trailing"))
  (check-signals side2-protocol-error (json-parse "[[[[[1]]]]]" :max-depth 3)))

(deftest test-workspace-text-decoding
  ;; An unescaped value still belongs to the caller after the input is reused.
  (let* ((src (copy-seq "{\"simple\":\"λ\",\"escaped\":\"line\\n\\u0042\",\"signed\":-1024}"))
         (msg (json-parse src)))
    (fill src #\Space)
    (check-equal "λ" (jget msg "simple"))
    (check-equal (format nil "line~%B") (jget msg "escaped"))
    (check-equal -1024 (jget msg "signed")))
  (check-signals side2-protocol-error (json-parse (format nil "\"bad~Ctext\"" #\Nul)))
  (check-signals side2-protocol-error (json-parse "\"unterminated"))
  (check-signals side2-protocol-error (json-parse "\"bad\\q\""))
  (let* ((s (map 'string #'code-char '(0 127 128 2047 2048 55295 57344 65535 65536 1114111)))
         (bytes (string-to-utf8-octets s))
         (n (length bytes))
         (storage (make-array (+ 4 n) :element-type '(unsigned-byte 8) :initial-element 255))
         (slice (make-array (+ n 2) :element-type '(unsigned-byte 8) :displaced-to storage
                                    :displaced-index-offset 1 :fill-pointer (+ n 1))))
    (replace storage bytes :start1 2)
    (check (utf8-valid-p #(nil 65 66 999) :start 1 :end 3))
    (check (not (utf8-valid-p #(nil 65 66 999) :start 1)))
    (check (utf8-valid-p slice :start 1))
    (check (not (utf8-valid-p slice)))
    (check-equal s (octets-to-utf8-string slice :start 1))
    (check-equal "" (octets-to-utf8-string bytes :start n))
    (check-equal s (octets-to-utf8-string storage :start 2 :end (+ 2 n)))
    (loop for i from 1 below n do
      (let ((decoder (make-ws-decoder)))
        (check (null (ws-decoder-feed decoder (ws-encode-frame +ws-opcode-text+
                                                               (subseq bytes 0 i) :fin nil :mask nil))))
        (check-equal (list (list :text s))
                     (ws-decoder-feed decoder (ws-encode-frame +ws-opcode-cont+
                                                              (subseq bytes i) :mask nil))))))
  (dolist (bad '((128) (192 128) (194) (224 159 191) (237 160 128) (226 130)
                 (240 143 191 191) (244 144 128 128) (245 128 128 128) (240 144 128)))
    (let ((bytes (coerce bad '(vector (unsigned-byte 8)))))
      (check (not (utf8-valid-p bytes)))
      (handler-case (progn (octets-to-utf8-string bytes) (error "Bad UTF-8 was accepted"))
        (side2-protocol-error (e) (check-equal 1007 (side2-protocol-error-close-code e))))))
  ;; Leave room for headers and allocator granularity, but no growing scratch
  ;; strings alongside the returned four-byte character array.
  (let* ((input (make-string 36000 :initial-element #\a))
         (bytes (progn (setf (char input 17500) #\λ) (string-to-utf8-octets input))))
    (check-equal input (octets-to-utf8-string bytes))
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (i 32) (check (string= input (octets-to-utf8-string bytes))))
      (check (< (- (sb-ext:get-bytes-consed) before) (* 5 32 (length input)))))))

;;; ============================================================================
;;; 2. RFC 6455 WebSocket Handshake, Masking, Fragmentation, Control, UTF-8
;;; ============================================================================

(deftest test-ws-handshake-and-accept
  ;; Official RFC 6455 section 1.3 vector
  (check-equal "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="
               (ws-expected-accept "dGhlIHNhbXBsZSBub25jZQ=="))
  ;; Base64 roundtrip
  (let* ((raw (make-array 5 :element-type '(unsigned-byte 8) :initial-contents '(0 1 2 254 255)))
         (b64 (base64-encode raw))
         (back (base64-decode b64)))
    (check (equalp raw back)))
  ;; Request generation & strict response verification
  (multiple-value-bind (req-bytes key expected)
      (ws-build-handshake-request :path "/v2" :host "localhost" :subprotocol +ws-subprotocol-v2+ :token "tok123")
    (declare (ignore key))
    (let ((req-str (octets-to-utf8-string req-bytes)))
      (check (search "GET /v2 HTTP/1.1" req-str))
      (check (search "Sec-WebSocket-Protocol: side2.v2" req-str))
      (check (search "Authorization: Bearer tok123" req-str)))
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (good-resp (string-to-utf8-octets
                       (format nil "HTTP/1.1 101 Switching Protocols~AUpgrade: websocket~AConnection: Upgrade~ASec-WebSocket-Accept: ~A~ASec-WebSocket-Protocol: side2.v2~A~A"
                               crlf crlf crlf expected crlf crlf crlf))))
      (multiple-value-bind (body-off proto)
          (ws-parse-handshake-response good-resp expected
                                       :expected-subprotocol +ws-subprotocol-v2+
                                       :require-subprotocol t)
        (check-equal (length good-resp) body-off)
        (check-equal +ws-subprotocol-v2+ proto)))
    ;; 401 -> side2-auth-error
    (let ((unauth (string-to-utf8-octets (format nil "HTTP/1.1 401 Unauthorized~C~C~C~C" #\Return #\Newline #\Return #\Newline))))
      (check-signals side2-auth-error
        (ws-parse-handshake-response unauth expected :expected-subprotocol +ws-subprotocol-v2+ :require-subprotocol t)))
    ;; Missing required subprotocol -> side2-protocol-error
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (no-proto (string-to-utf8-octets
                      (format nil "HTTP/1.1 101 Switching Protocols~AUpgrade: websocket~AConnection: Upgrade~ASec-WebSocket-Accept: ~A~A~A"
                              crlf crlf crlf expected crlf crlf))))
      (check-signals side2-protocol-error
        (ws-parse-handshake-response no-proto expected :expected-subprotocol +ws-subprotocol-v2+ :require-subprotocol t)))
    ;; Wrong accept hash -> side2-protocol-error
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (bad-acc (string-to-utf8-octets
                     (format nil "HTTP/1.1 101 Switching Protocols~AUpgrade: websocket~AConnection: Upgrade~ASec-WebSocket-Accept: wrong==~ASec-WebSocket-Protocol: side2.v2~A~A"
                             crlf crlf crlf crlf crlf crlf))))
      (check-signals side2-protocol-error
        (ws-parse-handshake-response bad-acc expected :expected-subprotocol +ws-subprotocol-v2+ :require-subprotocol t)))))

(deftest test-ws-masking-fragmentation-control-and-bounds
  ;; Client frame MUST be masked by default
  (let ((frame (ws-encode-frame +ws-opcode-text+ (string-to-utf8-octets "hello"))))
    (check (logtest (aref frame 1) #x80) "MASK bit must be set on client frames")
    (let* ((dec (make-ws-decoder :expect-masked t))
           (evs (ws-decoder-feed dec frame)))
      (check-equal '((:text "hello")) evs)))
  ;; Fragmented text message with interleaved Ping and Pong!
  (let* ((dec (make-ws-decoder))
         (f1 (ws-encode-frame +ws-opcode-text+ (string-to-utf8-octets "hel") :mask nil :fin nil))
         (fp (ws-encode-frame +ws-opcode-ping+ (string-to-utf8-octets "p1") :mask nil :fin t))
         (f2 (ws-encode-frame +ws-opcode-cont+ (string-to-utf8-octets "lo ") :mask nil :fin nil))
         (fq (ws-encode-frame +ws-opcode-pong+ (string-to-utf8-octets "p2") :mask nil :fin t))
         (f3 (ws-encode-frame +ws-opcode-cont+ (string-to-utf8-octets "world") :mask nil :fin t))
         (fc (ws-encode-close-frame :code 1000 :reason "bye" :mask nil))
         (all (concatenate '(vector (unsigned-byte 8)) f1 fp f2 fq f3 fc))
         ;; Feed byte-by-byte to stress incremental buffering!
         (collected nil))
    (dotimes (i (length all))
      (let ((evs (ws-decoder-feed dec all :start i :end (1+ i))))
        (setf collected (nconc collected evs))))
    (check-equal 4 (length collected))
    (check-equal :ping (first (nth 0 collected)))
    (check-equal "p1" (octets-to-utf8-string (second (nth 0 collected))))
    (check-equal :pong (first (nth 1 collected)))
    (check-equal '(:text "hello world") (nth 2 collected))
    (check-equal '(:close 1000 "bye") (nth 3 collected)))
  ;; Fragmented binary message
  (let* ((dec (make-ws-decoder))
         (b1 (ws-encode-frame +ws-opcode-binary+ (make-array 2 :element-type '(unsigned-byte 8) :initial-contents '(1 2)) :mask nil :fin nil))
         (b2 (ws-encode-frame +ws-opcode-cont+   (make-array 2 :element-type '(unsigned-byte 8) :initial-contents '(3 4)) :mask nil :fin t))
         (evs (nconc (ws-decoder-feed dec b1) (ws-decoder-feed dec b2))))
    (check-equal 1 (length evs))
    (check-equal :binary (first (first evs)))
    (check (equalp #(1 2 3 4) (second (first evs)))))
  ;; Invalid UTF-8 rejected with close code 1007
  (let* ((dec (make-ws-decoder))
         ;; Overlong 2-byte NUL (#xC0 #x80) and UTF-16 surrogate (#xED #xA0 #x80)
         (bad1 (ws-encode-frame +ws-opcode-text+ (make-array 2 :element-type '(unsigned-byte 8) :initial-contents '(#xC0 #x80)) :mask nil))
         (bad2 (ws-encode-frame +ws-opcode-text+ (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(#xED #xA0 #x80)) :mask nil)))
    (handler-case
        (progn (ws-decoder-feed dec bad1) (error "should have failed"))
      (side2-protocol-error (e) (check-equal 1007 (side2-protocol-error-close-code e))))
    (ws-decoder-reset dec)
    (handler-case
        (progn (ws-decoder-feed dec bad2) (error "should have failed"))
      (side2-protocol-error (e) (check-equal 1007 (side2-protocol-error-close-code e)))))
  ;; Oversized frame rejected BEFORE allocation with close code 1009
  (let* ((dec (make-ws-decoder :max-frame-bytes 64))
         (huge-hdr (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(#x81 126 #x01 #x00)))) ; 256 bytes
    (handler-case
        (progn (ws-decoder-feed dec huge-hdr) (error "should have rejected oversized frame"))
      (side2-protocol-error (e) (check-equal 1009 (side2-protocol-error-close-code e))))))

;;; ============================================================================
;;; 3. Binary "S2F2" Terminal Grid Frame Decoder & Reuse
;;; ============================================================================

(deftest test-s2f2-binary-frame-snapshot-diff-and-bounds
  (let* ((big-sid 9007199254740993) ; > 2^53!
         (grid (make-side2-grid :cols 20 :rows 4 :session-id big-sid))
         (orig-cps (grid-codepoints grid))
         (snap-bytes (encode-s2f2-frame
                      :snapshot t :alt-screen nil :cursor-visible t :cursor-style 1
                      :cols 20 :rows 4 :cursor-x 5 :cursor-y 1
                      :session-id big-sid :generation 10
                      :dirty-rows
                      (list
                       (cons 0 (list (list :fg-tag 1 :fg-r 2 :attrs 1 :text "$ ")
                                     (list :fg-tag 2 :fg-r 255 :fg-g 128 :fg-b 0 :text "ls")))
                       (cons 1 (list (list :repeat 3 :bg-tag 1 :bg-r 4) ; 3 blank spaces!
                                     (list :text "OK")))))))
    (multiple-value-bind (g snap-p sid gen) (decode-s2f2-frame snap-bytes grid)
      (check (eq g grid))
      (check (eq orig-cps (grid-codepoints g)) "preallocated flat array must be reused without realloc")
      (check snap-p)
      (check-equal big-sid sid)
      (check-equal 10 gen)
      (check-equal 5 (grid-cursor-x g))
      (check-equal 1 (grid-cursor-y g))
      (check (grid-cursor-visible g))
      (check-equal 1 (grid-cursor-style g))
      (check (not (grid-alt-screen g)))
      (check-equal "$ ls" (grid-row-text g 0))
      (check-equal "   OK" (grid-row-text g 1))
      (check-equal "" (grid-row-text g 2))
      ;; Verify packed colors & attrs on cell (0,0) and (2,0)
      (check-equal (logior (ash 1 24) (ash 2 16)) (aref (grid-fg g) 0))
      (check-equal 1 (logand (aref (grid-style g) 0) #xFF))
      (check-equal (logior (ash 2 24) (ash 255 16) (ash 128 8) 0) (aref (grid-fg g) 2))
      ;; Blank repeat run at row 1 col 0..2 has bg_tag=1, bg_r=4
      (check-equal (logior (ash 1 24) (ash 4 16)) (aref (grid-bg g) (grid-cell-index g 0 1))))
    ;; Clear dirty bits and apply a 1-row dirty diff
    (grid-clear-dirty grid)
    (check (not (grid-row-dirty-p grid 0)))
    (let ((diff-bytes (encode-s2f2-frame
                       :snapshot nil :alt-screen t :cursor-visible nil :cursor-style 2
                       :cols 20 :rows 4 :cursor-x 2 :cursor-y 2
                       :session-id big-sid :generation 11
                       :dirty-rows
                       (list (cons 2 (list (list :text "diff-row")))))))
      (multiple-value-bind (g snap-p sid gen) (decode-s2f2-frame diff-bytes grid)
        (declare (ignore sid))
        (check (not snap-p))
        (check-equal 11 gen)
        (check (grid-alt-screen g))
        (check (not (grid-cursor-visible g)))
        (check (eq orig-cps (grid-codepoints g)) "diff must not reallocate arrays")
        (check (not (grid-row-dirty-p g 0)))
        (check (not (grid-row-dirty-p g 1)))
        (check (grid-row-dirty-p g 2))
        (check-equal "$ ls" (grid-row-text g 0))
        (check-equal "diff-row" (grid-row-text g 2))))
    ;; Corrupt headers must be rejected BEFORE mutating grid!
    (let ((bad-magic (copy-seq snap-bytes)))
      (setf (aref bad-magic 0) #x00)
      (check-signals side2-protocol-error (decode-s2f2-frame bad-magic grid)))
    (let ((bad-dims (copy-seq snap-bytes)))
      ;; cols = 5000 (> *max-grid-cols*)
      (setf (aref bad-dims 6) #x88 (aref bad-dims 7) #x13)
      (check-signals side2-protocol-error (decode-s2f2-frame bad-dims grid)))
    (let ((bad-row-y (encode-s2f2-frame
                      :snapshot nil :cols 10 :rows 2 :session-id 1 :generation 12
                      :dirty-rows (list (cons 5 (list (list :text "oob")))))))
      (check-signals side2-protocol-error (decode-s2f2-frame bad-row-y grid)))
    ;; Grid remained untouched by corrupt frame!
    (check-equal 11 (grid-generation grid))
    (check-equal "diff-row" (grid-row-text grid 2)))
  ;; Wide character run (wide=1 occupies 2 columns: codepoint + cp=0 continuation spacer)
  (let* ((wgrid (make-side2-grid :cols 10 :rows 2 :session-id 99))
         (wbytes (encode-s2f2-frame
                  :snapshot t :cols 10 :rows 2 :session-id 99 :generation 1
                  :dirty-rows (list (cons 0 (list (list :wide 1 :text (string (code-char #x4E2D)))
                                                  (list :text "A")))))))
    (decode-s2f2-frame wbytes wgrid)
    (check-equal #x4E2D (aref (grid-codepoints wgrid) 0))
    (check-equal 0 (aref (grid-codepoints wgrid) 1) "wide char must emit continuation spacer cell")
    (check-equal (char-code #\A) (aref (grid-codepoints wgrid) 2))
    (check-equal (concatenate 'string (string (code-char #x4E2D)) "A") (grid-row-text wgrid 0))))

;;; ============================================================================
;;; 4. Deterministic Reducer: side2.v2 + side2.phone.v1 + Lifecycle + Transcript + Correlation
;;; ============================================================================

(deftest test-v2-reducer-lifecycle-transcript-resync-and-correlation
  (let* ((tr (make-mock-transport :subprotocol +ws-subprotocol-v2+))
         (c (make-client :transport tr :protocol :v2))
         (events-seen nil))
    (client-on-event c (lambda (kind payload)
                         (declare (ignore payload))
                         (push kind events-seen)))
    (client-connect c)
    (client-poll c 1000)
    (check (client-connected-p c))
    (check-equal 1 (client-conn-generation c))

    ;; 1) Welcome snapshot with 64-bit decimal-string IDs
    (let ((welcome (json-stringify
                    (jhash "type" "welcome"
                           "protocol" 2
                           "peer_id" "steam-machine1"
                           "daemon_id" "777"
                           "boot_id" "boot-abc"
                           "epoch" "10"
                           "cursor" "100"
                           "active_space_id" "1"
                           "spaces" (vector (jhash "space_id" "1" "name" "lilac" "cwd" "/home/swatson/Repos/lilac"))
                           "tabs" (vector (jhash "tab_id" "10" "space_id" "1" "title" "claude"
                                                 "panes" (vector (jhash "kind" "terminal" "session_id" "9007199254740995"
                                                                        "pane_name" "phase2" "harness" "claude"))))
                           "terminals" (vector (jhash "session_id" "9007199254740995" "space_id" "1" "tab_id" "10"
                                                      "cols" 120 "rows" 40 "alive" :true "attention" :true "unread" :true
                                                      "agent" (jhash "harness" "claude" "state" "working")))
                           "questions" (vector (jhash "prompt_id" "5" "prompt_epoch" "9" "session_id" "9007199254740995"
                                                      "question" "Ship it?" "options" (vector "Yes" "No")))))))
      (mock-transport-inject-text tr welcome)
      (client-poll c 1010))
    (let* ((f (client-fleet c))
           (sid 9007199254740995)
           (s (fleet-find-session f sid)))
      (check s)
      (check-equal "steam-machine1" (session-peer-id s))
      (check-equal 777 (session-daemon-id s))
      (check-equal "boot-abc" (session-boot-id s))
      (check-equal :active (session-lifecycle s))
      (check-equal "claude" (session-harness s))
      (check-equal 1 (length (fleet-list-spaces f)))
      (check-equal 1 (length (fleet-list-tabs f :space-id 1)))
      (check-equal 1 (length (fleet-list-questions f)))

      ;; Pending questions are orthogonal to lifecycle and partial updates.
      (let* ((fleet (client-fleet (make-client)))
             (q (cl-side2::%upsert-session fleet (jhash "session_id" "7" "agent_state" "working"
                                                        "question_pending" :true) "peer")))
        (check (not (session-question-pending s)))
        (check (session-question-pending q))
        (check-equal "working" (session-state q))
        (cl-side2::%upsert-session fleet (jhash "session_id" "7" "unread" :false) "peer")
        (check (session-question-pending q))
        (cl-side2::%upsert-session fleet (jhash "session_id" "7" "question_pending" :false) "peer")
        (check (not (session-question-pending q)))
        (cl-side2::%upsert-session fleet (jhash "session_id" "7" "agent" (jhash "question_pending" :true)) "peer")
        (check (session-question-pending q))
        (cl-side2::%upsert-session fleet (jhash "session_id" "7") "peer" :lifecycle :exited)
        (check (not (session-question-pending q))))

      ;; 2) Transcript upsert revision ordering: rev 1 (running) -> rev 2 (complete), stale rev 1 IGNORED!
      (mock-transport-inject-text
       tr
       (json-stringify
        (jhash "type" "event" "event" "transcript.entries" "epoch" "10" "cursor" "101"
               "data" (jhash "session_id" (format-u64-id sid) "epoch" "1" "change_cursor" "40"
                             "entries" (vector
                                        (jhash "uid" "u-1" "display_pos" 1 "rev" 1 "role" "user" "status" "complete" "text" "Run tests")
                                        (jhash "uid" "u-2" "display_pos" 2 "rev" 1 "role" "tool" "status" "running" "tool_name" "bash" "text" "make test"))))))
      (mock-transport-inject-text
       tr
       (json-stringify
        (jhash "type" "event" "event" "transcript.entries" "epoch" "10" "cursor" "102"
               "data" (jhash "session_id" (format-u64-id sid) "epoch" "1" "change_cursor" "43"
                             "entries" (vector
                                        (jhash "uid" "u-2" "display_pos" 2 "rev" 2 "role" "tool" "status" "complete"
                                               "tool_name" "bash" "text" "make test -> PASS" "exit_code" 0))))))
      ;; Now inject a delayed/stale rev 1 for u-2 — MUST be ignored!
      (mock-transport-inject-text
       tr
       (json-stringify
        (jhash "type" "event" "event" "transcript.entries" "epoch" "10" "cursor" "103"
               "data" (jhash "session_id" (format-u64-id sid) "epoch" "1" "change_cursor" "44"
                             "entries" (vector
                                        (jhash "uid" "u-2" "display_pos" 2 "rev" 1 "role" "tool" "status" "running"
                                               "tool_name" "bash" "text" "STALE"))))))
      (client-poll c 1020)
      (let ((entries (session-transcript-list s)))
        (check-equal 2 (length entries))
        (check-equal "u-1" (chat-entry-uid (first entries)))
        (check-equal "u-2" (chat-entry-uid (second entries)))
        (check-equal 2 (chat-entry-rev (second entries)))
        (check-equal "complete" (chat-entry-status (second entries)))
        (check-equal "make test -> PASS" (chat-entry-text (second entries)))
        (check-equal 0 (chat-entry-exit-code (second entries)))
        (check-equal 44 (session-transcript-cursor s)))

      ;; 3) Lifecycle transitions: created -> exited -> detached -> removed (tombstone)
      (mock-transport-inject-text
       tr (json-stringify (jhash "type" "event" "event" "terminal.created" "epoch" "10" "cursor" "104"
                                 "data" (jhash "session_id" "42" "space_id" "1" "title" "build" "alive" :true))))
      (mock-transport-inject-text
       tr (json-stringify (jhash "type" "event" "event" "terminal.exited" "epoch" "10" "cursor" "105"
                                 "data" (jhash "session_id" "42" "exit_status" 0 "term_signal" 0))))
      (client-poll c 1030)
      (let ((s42 (fleet-find-session f 42)))
        (check s42)
        (check (not (session-alive s42)))
        (check-equal :exited (session-lifecycle s42)))
      (mock-transport-inject-text
       tr (json-stringify (jhash "type" "event" "event" "terminal.removed" "epoch" "10" "cursor" "106"
                                 "data" (jhash "session_id" "42"))))
      (client-poll c 1040)
      (check (null (fleet-find-session f 42)) "removed session must leave live sessions table")
      (let ((tomb (fleet-find-session f 42 :include-removed t)))
        (check tomb "removed session tombstone must be preserved")
        (check-equal :removed (session-lifecycle tomb)))

      ;; 4) Draft retention across disconnect & reconnect + NO silent write replay!
      (client-set-draft c sid "unsent command text")
      (let ((write-err nil)
            (read-err nil))
        (send-input c sid "rm -rf /tmp/x" :on-error (lambda (e) (setf write-err e)))
        (list-terminals c :on-error (lambda (e) (setf read-err e)))
        (check-equal 2 (client-pending-count c))
        ;; Verify wire format used decimal-string IDs in v2
        (let* ((sent-write (json-parse (cdr (mock-transport-pop-sent tr))))
               (sent-read  (json-parse (cdr (mock-transport-pop-sent tr)))))
          (check-equal "terminal.input" (jget sent-write "type"))
          (check-equal (format-u64-id sid) (jget sent-write "session_id"))
          (check-equal "terminal.list" (jget sent-read "type")))
        ;; Simulate abrupt disconnect while both requests are in-flight
        (mock-transport-inject-close tr :code 1006 :reason "drop")
        (client-poll c 1050)
        (check (not (client-connected-p c)))
        (check-equal 0 (client-pending-count c))
        (check (typep write-err 'side2-rpc-error))
        (check-equal :outcome-unknown (side2-rpc-error-outcome write-err)
                     "non-idempotent write must fail with :outcome-unknown on disconnect")
        (check (typep read-err 'side2-rpc-error))
        (check-equal :disconnected (side2-rpc-error-outcome read-err))
        ;; Reconnect: generation advances, NO requests silently replayed, draft preserved!
        (mock-transport-clear-sent tr)
        (client-connect c)
        (client-poll c 1100)
        (check-equal 2 (client-conn-generation c))
        (check-equal 0 (length (mock-transport-sent-messages tr))
                     "reconnect must NEVER silently replay writes!")
        (check-equal "unsent command text" (client-get-draft c sid)))

      ;; 5) Stale reply from older conn_generation is discarded!
      (let ((got-reply nil))
        (let ((rid (get-workspace c :on-success (lambda (r) (setf got-reply r)))))
          (mock-transport-pop-sent tr)
          ;; Inject reply stamped with old conn_generation=1 (current is 2)
          (mock-transport-inject-text
           tr (json-stringify (jhash "type" "response" "id" rid "request" "workspace.get"
                                     "conn_generation" 1 "ok" :true "result" (jhash))))
          (client-poll c 1110)
          (check (null got-reply) "reply from older conn_generation must be discarded")
          ;; Now inject reply for current generation
          (mock-transport-inject-text
           tr (json-stringify (jhash "type" "response" "id" rid "request" "workspace.get"
                                     "conn_generation" 2 "ok" :true "result" (jhash "workspace_rev" "99"))))
          (client-poll c 1120)
          (check got-reply)
          (check-equal 99 (fleet-workspace-rev f))))

      ;; 6) Epoch mismatch triggers forced resync!
      (check (not (client-needs-resync-p c)))
      (mock-transport-inject-text
       tr (json-stringify (jhash "type" "event" "event" "terminal.status" "epoch" "11" "cursor" "1"
                                 "data" (jhash "session_id" (format-u64-id sid) "unread" :false))))
      (client-poll c 1130)
      (check (client-needs-resync-p c))
      (check-equal :epoch-mismatch (client-resync-reason c))

      ;; 7) Exercise all remaining RPC helpers cleanly
      (mock-transport-clear-sent tr)
      (create-space c "proj" :cwd "/tmp" :template "shell")
      (rename-space c 1 "proj2")
      (delete-space c 1)
      (create-tab c 1 :template "claude" :title "work")
      (rename-tab c 10 "work2")
      (close-tab c 10)
      (attach-terminal c sid :sizing-policy "follow-active" :cols 100 :rows 30 :binary-frames-p t)
      (detach-terminal c sid)
      (send-key c sid "Enter" :mods "ctrl")
      (send-paste c sid "hello")
      (resize-terminal c sid 100 30)
      (rename-terminal c sid "my-pane")
      (close-terminal c sid)
      (clear-flags c sid)
      (read-scrollback c sid :start-row 0 :max-rows 100)
      (subscribe-transcript c sid :cursor 44 :epoch 1)
      (unsubscribe-transcript c sid)
      (answer-question c 5 9 :option-index 0)
      (send-resume c :epoch 10 :cursor 106)
      (check-equal 19 (length (mock-transport-sent-messages tr))))))

(deftest test-v1-phone-protocol-compatibility
  (let* ((tr (make-mock-transport :subprotocol +ws-subprotocol-v1+))
         (c (make-client :transport tr :protocol :v1)))
    (client-connect c)
    (client-poll c 100)
    (check-equal :v1 (client-protocol c))
    ;; Aggregator multi-host v1 welcome
    (mock-transport-inject-text
     tr (json-stringify
         (jhash "type" "welcome" "protocol" 1 "server" "switchyard" "host" "steam-machine1"
                "daemon_id" 7 "active_space_id" 1
                "hosts" (vector (jhash "host" "steam-machine1" "daemon_id" 7 "status" "online")
                                (jhash "host" "chungus2" "daemon_id" 8 "status" "online"))
                "spaces" (vector (jhash "host" "steam-machine1" "space_id" 1 "name" "main" "cwd" "/tmp"))
                "tabs" (vector (jhash "host" "steam-machine1" "tab_id" 2 "space_id" 1 "title" "shell"
                                      "panes" (vector (jhash "kind" "terminal" "session_id" 3))))
                "terminals" (vector (jhash "host" "steam-machine1" "session_id" 3 "cols" 80 "rows" 24
                                           "alive" :true "attention" :false "unread" :false
                                           "agent" (jhash "harness" "codex" "state" "idle")))
                "questions" (vector))))
    (client-poll c 110)
    (let ((f (client-fleet c)))
      (check-equal 2 (length (fleet-list-hosts f)))
      (check (fleet-find-session f 3 :peer-id "steam-machine1"))
      ;; v1 inbox.event question.opened + question.resolved + terminal.snapshot
      (mock-transport-inject-text
       tr (json-stringify
           (jhash "type" "inbox.event" "event" "question.opened" "host" "steam-machine1"
                  "question" (jhash "host" "steam-machine1" "prompt_id" 9 "prompt_epoch" 2
                                    "session_id" 3 "question" "Proceed?" "options" (vector "Go")))))
      (mock-transport-inject-text
       tr (json-stringify
           (jhash "type" "terminal.snapshot" "host" "steam-machine1" "session_id" 3
                  "generation" 5 "cols" 40 "rows" 10 "active_screen" 0
                  "cursor" (jhash "x" 2 "y" 0 "visible" :true "style" 1)
                  "lines" (vector (jhash "y" 0 "text" "$ ok" "runs" (vector (jhash "t" "$ " "fg" 2) (jhash "t" "ok")))))))
      (client-poll c 120)
      (check-equal 1 (length (fleet-list-questions f)))
      (let ((s (fleet-find-session f 3 :peer-id "steam-machine1")))
        (check-equal "$ ok" (grid-row-text (session-grid s) 0))
        (check-equal 5 (session-generation s)))
      (mock-transport-inject-text
       tr (json-stringify
           (jhash "type" "inbox.event" "event" "question.resolved" "host" "steam-machine1"
                  "prompt_id" 9 "prompt_epoch" 2 "status" "answered")))
      (client-poll c 130)
      (check-equal 0 (length (fleet-list-questions f)))
      ;; v1 requests emit numeric IDs
      (send-input c 3 "ls\r" :peer-id "steam-machine1")
      (let ((sent (json-parse (cdr (mock-transport-pop-sent tr)))))
        (check (integerp (jget sent "id")))
        (check-equal 3 (jget sent "session_id"))
        (check-equal "steam-machine1" (jget sent "host"))))))

(deftest test-reconnect-backoff-and-healthy-reset
  (let ((b (make-reconnect-backoff :base-ms 100 :max-ms 1000 :healthy-reset-ms 5000
                                   :jitter-fn (lambda (span) (declare (ignore span)) 0))))
    (check-equal 100 (backoff-next-delay-ms b))
    (check-equal 200 (backoff-next-delay-ms b))
    (check-equal 400 (backoff-next-delay-ms b))
    ;; Short-lived connection (< 5000ms) does NOT reset attempt counter
    (backoff-note-connected b 10000)
    (backoff-note-disconnected b 11000)
    (check-equal 800 (backoff-next-delay-ms b))
    ;; Healthy connection (>= 5000ms) resets backoff!
    (backoff-note-connected b 20000)
    (backoff-note-disconnected b 26000)
    (check-equal 100 (backoff-next-delay-ms b))))

;;; ============================================================================
;;; 5. Real AF_UNIX RFC 6455 Loopback Server End-to-End Test
;;; ============================================================================

(defun %sock-send-all (sock octets)
  (let ((pos 0)
        (len (length octets)))
    (loop while (< pos len) do
      (let ((n (sb-bsd-sockets:socket-send sock (subseq octets pos) (- len pos))))
        (when (and (integerp n) (> n 0))
          (incf pos n))))))

(defun %sock-read-until (sock pred &optional (max-bytes 65536))
  (let ((buf (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (scratch (make-array 4096 :element-type '(unsigned-byte 8))))
    (loop
      (multiple-value-bind (rb n)
          (sb-bsd-sockets:socket-receive sock scratch 4096 :element-type '(unsigned-byte 8))
        (when (or (null rb) (null n) (<= n 0))
          (return buf))
        (let ((old (length buf)))
          (when (> (+ old n) max-bytes)
            (error "mock server exceeded max read"))
          (adjust-array buf (+ old n) :fill-pointer (+ old n))
          (replace buf scratch :start1 old :end2 n))
        (when (funcall pred buf)
          (return buf))))))

(defun %extract-header-value (hdr-str name)
  (let ((pos 0)
        (len (length hdr-str)))
    (loop while (< pos len) do
      (let* ((nl (or (position #\Newline hdr-str :start pos) len))
             (line (string-trim '(#\Return #\Space) (subseq hdr-str pos nl)))
             (colon (position #\: line)))
        (when colon
          (let ((k (string-trim '(#\Space #\Tab) (subseq line 0 colon)))
                (v (string-trim '(#\Space #\Tab) (subseq line (1+ colon)))))
            (when (string-equal k name)
              (return-from %extract-header-value v))))
        (setf pos (1+ nl))))
    nil))

(defun %serve-one-ws-client (client-sock &key (subprotocol +ws-subprotocol-v2+)
                                               seen-masked-box seen-pong-box
                                               seen-auth-box seen-req-line-box)
  (unwind-protect
       (let* ((req-bytes (%sock-read-until client-sock
                                           (lambda (b)
                                             (let ((l (length b)))
                                               (and (>= l 4)
                                                    (search #(13 10 13 10) b))))))
              (req-str (sb-ext:octets-to-string req-bytes :external-format :latin-1))
              (first-cr (or (position #\Return req-str) (length req-str)))
              (req-line (subseq req-str 0 first-cr))
              (auth-hdr (%extract-header-value req-str "Authorization"))
              (key (%extract-header-value req-str "Sec-WebSocket-Key"))
              (accept (ws-expected-accept key))
              (crlf (format nil "~C~C" #\Return #\Newline))
              (resp (format nil "HTTP/1.1 101 Switching Protocols~AUpgrade: websocket~AConnection: Upgrade~ASec-WebSocket-Accept: ~A~ASec-WebSocket-Protocol: ~A~A~A"
                            crlf crlf crlf accept crlf subprotocol crlf crlf)))
         (when seen-req-line-box (setf (car seen-req-line-box) req-line))
         (when seen-auth-box (setf (car seen-auth-box) auth-hdr))
         (%sock-send-all client-sock (sb-ext:string-to-octets resp :external-format :latin-1))
         ;; 1) Send Welcome frame
         (let ((welcome (json-stringify
                         (jhash "type" "welcome" "protocol" 2 "peer_id" "uds-host" "daemon_id" "55"
                                "epoch" "1" "cursor" "10"
                                "spaces" (vector (jhash "space_id" "1" "name" "uds-space" "cwd" "/tmp"))
                                "tabs" (vector)
                                "terminals" (vector (jhash "session_id" "100" "space_id" "1" "cols" 20 "rows" 4 "alive" :true))))))
           (%sock-send-all client-sock (ws-encode-frame +ws-opcode-text+ (string-to-utf8-octets welcome) :mask nil)))
         ;; 2) Send fragmented terminal.created with interleaved Ping!
         (let* ((ev-str (json-stringify
                         (jhash "type" "event" "event" "terminal.created" "epoch" "1" "cursor" "11"
                                "data" (jhash "session_id" "101" "space_id" "1" "title" "frag-term" "alive" :true))))
                (ev-bytes (string-to-utf8-octets ev-str))
                (mid (truncate (length ev-bytes) 2)))
           (%sock-send-all client-sock (ws-encode-frame +ws-opcode-text+ (subseq ev-bytes 0 mid) :mask nil :fin nil))
           (%sock-send-all client-sock (ws-encode-frame +ws-opcode-ping+ (string-to-utf8-octets "hi-ping") :mask nil :fin t))
           (%sock-send-all client-sock (ws-encode-frame +ws-opcode-cont+ (subseq ev-bytes mid) :mask nil :fin t)))
         ;; 3) Send S2F2 binary terminal frame for session 100
         (let ((bin (encode-s2f2-frame :snapshot t :cols 20 :rows 4 :cursor-x 4 :cursor-y 0
                                       :session-id 100 :generation 7
                                       :dirty-rows (list (cons 0 (list (list :text "UDS-OK")))))))
           (%sock-send-all client-sock (ws-encode-frame +ws-opcode-binary+ bin :mask nil)))
         ;; 4) Read client's masked Pong + RPC request and reply!
         (let ((dec (make-ws-decoder :expect-masked t))
               (scratch (make-array 4096 :element-type '(unsigned-byte 8)))
               (got-rpc nil))
           (loop while (not got-rpc) do
             (multiple-value-bind (rb n)
                 (sb-bsd-sockets:socket-receive client-sock scratch 4096 :element-type '(unsigned-byte 8))
               (when (or (null rb) (null n) (<= n 0)) (return))
               (when (and seen-masked-box (>= n 2) (logtest (aref scratch 1) #x80))
                 (setf (car seen-masked-box) t))
               (dolist (ev (ws-decoder-feed dec scratch :start 0 :end n))
                 (case (first ev)
                   (:pong
                    (when (and seen-pong-box (string= "hi-ping" (octets-to-utf8-string (second ev))))
                      (setf (car seen-pong-box) t)))
                   (:text
                    (let* ((req (json-parse (second ev)))
                           (rid (jget req "id"))
                           (rtype (jget req "type")))
                      (when (string= rtype "terminal.list")
                        (let ((reply (json-stringify
                                      (jhash "type" "response" "id" rid "request" "terminal.list"
                                             "ok" :true
                                             "result" (jhash "terminals" (vector (jhash "session_id" "100" "alive" :true)
                                                                                 (jhash "session_id" "101" "alive" :true)))))))
                          (%sock-send-all client-sock (ws-encode-frame +ws-opcode-text+ (string-to-utf8-octets reply) :mask nil))
                          (setf got-rpc t)))))))))))
    (ignore-errors (sb-bsd-sockets:socket-close client-sock))))

(deftest test-ws-unix-transport-end-to-end
  (let* ((sock-path (format nil "/tmp/cl-side2-test-~D-~D.sock" (sb-unix:unix-getpid) (random 100000)))
         (server-sock (make-instance 'sb-bsd-sockets:local-socket :type :stream))
         (seen-masked (list nil))
         (seen-pong (list nil))
         (server-thread nil))
    (ignore-errors (delete-file sock-path))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind server-sock sock-path)
           (sb-bsd-sockets:socket-listen server-sock 4)
           (setf server-thread
                 (sb-thread:make-thread
                  (lambda ()
                    (let ((cs (sb-bsd-sockets:socket-accept server-sock)))
                      (%serve-one-ws-client cs :seen-masked-box seen-masked :seen-pong-box seen-pong)))
                  :name "cl-side2-test-uds-server"))
           (let* ((tr (make-ws-unix-transport :socket-path sock-path :subprotocol +ws-subprotocol-v2+))
                  (c (make-client :transport tr :protocol :v2))
                  (rpc-done nil))
             (client-connect c)
             (check (integerp (transport-fd tr)) "transport-fd must expose readiness FD")
             ;; Poll until welcome, fragmented created event, and S2F2 binary frame arrive
             (let ((deadline (+ (monotonic-ms) 3000))
                   (sent-rpc nil))
               (loop while (and (not rpc-done) (< (monotonic-ms) deadline)) do
                 (client-poll c (monotonic-ms))
                 (when (and (client-connected-p c)
                            (not sent-rpc)
                            (fleet-find-session (client-fleet c) 101))
                   (setf sent-rpc t)
                   (list-terminals c :on-success (lambda (r) (setf rpc-done r))))
                 (sleep 0.01)))
             (check rpc-done "RPC response over AF_UNIX must succeed")
             (check (car seen-masked) "client frames on AF_UNIX must be RFC 6455 masked")
             (check (car seen-pong) "client must auto-reply to interleaved Ping with matching Pong")
             (let ((s100 (fleet-find-session (client-fleet c) 100))
                   (s101 (fleet-find-session (client-fleet c) 101)))
               (check s100)
               (check s101)
               (check-equal "UDS-OK" (grid-row-text (session-grid s100) 0))
               (check-equal 7 (grid-generation (session-grid s100))))
             (client-disconnect c)
             (check (null (transport-fd tr)))))
      (when server-thread (ignore-errors (sb-thread:join-thread server-thread :timeout 2)))
      (ignore-errors (sb-bsd-sockets:socket-close server-sock))
      (ignore-errors (delete-file sock-path)))))

;;; ============================================================================
;;; 6. WS-TCP Happy-Eyeballs Racing & Fail-Closed TLS Hook Tests
;;; ============================================================================

(deftest test-ws-protected-endpoints
  (check-signals side2-transport-error
    (make-ws-tcp-transport :urls '("ws://127.0.0.1/v2" "wss://example.test/v2")))
  (check-signals side2-transport-error
    (transport-connect (make-ws-tcp-transport :url "ws://192.0.2.1:8786/v2" :token "fixture")))
  (check-signals side2-protocol-error
    (ws-build-handshake-request :path "/v1?token=fixture" :subprotocol +ws-subprotocol-v1+))
  (check-signals side2-protocol-error
    (ws-build-handshake-request :token (format nil "fixture~C~CX-Extra: invalid" #\Return #\Newline)))
  (handler-case
      (progn (parse-ws-url "wss://host.test:bad/v2?token=private-marker")
             (error "malformed URL accepted"))
    (side2-error (e) (check (not (search "private-marker" (princ-to-string e)))))))

(deftest test-ws-tcp-fail-closed-tls-and-happy-eyeballs
  ;; 1) Fail-closed TLS: wss:// without tls-wrapper MUST error, NEVER downgrade!
  (let ((tls-tr (make-ws-tcp-transport :url "wss://127.0.0.1:8782/v2" :tls-wrapper nil)))
    (handler-case
        (progn (transport-connect tls-tr)
               (error "wss:// without tls-wrapper must fail closed"))
      (side2-transport-error (e)
        (check-equal :tls-unavailable (side2-transport-error-kind e)))))
  ;; 2) Happy-Eyeballs race: first endpoint is closed port, second is live loopback WS server
  ;;    Verifies Authorization: Bearer <token> header emission and zero query-string tokens on v2!
  (let* ((closed-sock (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
         (live-sock   (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
         (seen-auth (list nil))
         (seen-req-line (list nil))
         (server-thread nil))
    (setf (sb-bsd-sockets:sockopt-reuse-address live-sock) t)
    (unwind-protect
         (progn
           ;; Grab an ephemeral closed port by binding then closing
           (sb-bsd-sockets:socket-bind closed-sock #(127 0 0 1) 0)
           (let ((dead-port (nth-value 1 (sb-bsd-sockets:socket-name closed-sock))))
             (sb-bsd-sockets:socket-close closed-sock)
             (setf closed-sock nil)
             ;; Bind and listen on live port
             (sb-bsd-sockets:socket-bind live-sock #(127 0 0 1) 0)
             (sb-bsd-sockets:socket-listen live-sock 4)
             (let ((live-port (nth-value 1 (sb-bsd-sockets:socket-name live-sock))))
               (setf server-thread
                     (sb-thread:make-thread
                      (lambda ()
                        (let ((cs (sb-bsd-sockets:socket-accept live-sock)))
                          (%serve-one-ws-client cs :subprotocol +ws-subprotocol-v2+
                                                :seen-auth-box seen-auth
                                                :seen-req-line-box seen-req-line)))
                      :name "cl-side2-test-tcp-server"))
               (let* ((tr (make-ws-tcp-transport
                           :url (format nil "ws://127.0.0.1:~D/v2,ws://127.0.0.1:~D/v2" dead-port live-port)
                           :token "scoped-v2-mesh-token"
                           :subprotocol +ws-subprotocol-v2+
                           :stagger-ms 40))
                      (c (make-client :transport tr :protocol :v2))
                      (rpc-done nil))
                 (client-connect c)
                 (let ((deadline (+ (monotonic-ms) 3000))
                       (sent nil))
                   (loop while (and (not rpc-done) (< (monotonic-ms) deadline)) do
                     (client-poll c (monotonic-ms))
                     (when (and (client-connected-p c) (not sent) (fleet-find-session (client-fleet c) 100))
                       (setf sent t)
                       (list-terminals c :on-success (lambda (r) (setf rpc-done r))))
                     (sleep 0.01)))
                 (check rpc-done "Happy-Eyeballs winner must complete handshake and RPC")
                 (check-equal live-port (ws-endpoint-port (tcp-transport-winner-endpoint tr)))
                 (check-equal "Bearer scoped-v2-mesh-token" (car seen-auth)
                              "ws-tcp must emit Authorization: Bearer on side2.v2 upgrade")
                 (check-equal "GET /v2 HTTP/1.1" (car seen-req-line)
                              "ws-tcp must NEVER put token in query string on side2.v2")
                 (client-disconnect c)))))
      (when server-thread (ignore-errors (sb-thread:join-thread server-thread :timeout 2)))
      (when closed-sock (ignore-errors (sb-bsd-sockets:socket-close closed-sock)))
      (ignore-errors (sb-bsd-sockets:socket-close live-sock))))
  ;; 3) Reject query-string tokens on side2.v2 (in both ws-build-handshake-request and make-ws-tcp-transport)
  (check-signals side2-protocol-error
    (ws-build-handshake-request :path "/v2?token=leak" :host "127.0.0.1" :subprotocol +ws-subprotocol-v2+))
  (check-signals side2-protocol-error
    (make-ws-tcp-transport :url "ws://127.0.0.1:8786/v2?token=leak" :subprotocol +ws-subprotocol-v2+))
  ;; 4) Multi-endpoint comma-separated URL parsing (LAN + Tailscale)
  (let ((eps (parse-ws-urls "ws://192.0.2.12:8786/v2, ws://198.51.100.22:8786/v2")))
    (check-equal 2 (length eps))
    (check-equal "192.0.2.12" (ws-endpoint-host (first eps)))
    (check-equal 8786 (ws-endpoint-port (first eps)))
    (check-equal "/v2" (ws-endpoint-path (first eps)))
    (check-equal "198.51.100.22" (ws-endpoint-host (second eps)))
    (check-equal "/v2" (ws-endpoint-path (second eps)))))

(deftest test-flat-shells-legacy-split-skip-and-shell-rpcs
  (let* ((tr (make-mock-transport :subprotocol +ws-subprotocol-v2+))
         (c (make-client :transport tr :protocol :v2)))
    (client-connect c)
    (client-poll c 100)
    ;; Welcome with flat "shells" tab AND legacy "panes" tab containing an is_split node
    (mock-transport-inject-text
     tr
     (json-stringify
      (jhash "type" "welcome"
             "protocol" 2
             "peer_id" "steam-machine1"
             "daemon_id" "12"
             "epoch" "3"
             "cursor" "50"
             "spaces" (vector (jhash "space_id" "1" "name" "mesh" "cwd" "/src"))
             "tabs" (vector
                     ;; Flat shells format with explicit active_shell_index + active_session_id
                     (jhash "tab_id" "10" "space_id" "1" "title" "dev"
                            "active_shell_index" 1
                            "active_session_id" "9007199254741002"
                            "shells" (vector
                                      (jhash "kind" "terminal" "session_id" "9007199254741001" "name" "build" "harness" "shell")
                                      (jhash "kind" "terminal" "session_id" "9007199254741002" "pane_name" "agent" "harness" "claude")))
                     ;; Legacy panes format with is_split internal node that MUST be skipped
                     (jhash "tab_id" "11" "space_id" "1" "title" "legacy"
                            "active_shell_index" 0
                            "panes" (vector
                                     (jhash "is_split" :true "vertical" :true "first" 1 "second" 2)
                                     (jhash "is_split" :false "kind" "terminal" "session_id" "201" "pane_name" "left")
                                     (jhash "kind" "terminal" "session_id" "202" "pane_name" "right"))))
             "terminals" (vector
                          (jhash "session_id" "9007199254741001" "space_id" "1" "tab_id" "10" "alive" :true)
                          (jhash "session_id" "9007199254741002" "space_id" "1" "tab_id" "10" "alive" :true)
                          (jhash "session_id" "201" "space_id" "1" "tab_id" "11" "alive" :true)
                          (jhash "session_id" "202" "space_id" "1" "tab_id" "11" "alive" :true))
             "questions" (vector))))
    (client-poll c 110)
    (let* ((f (client-fleet c))
           (tb10 (fleet-find-tab f 10))
           (tb11 (fleet-find-tab f 11)))
      (check tb10)
      (check-equal 2 (length (tab-shells tb10)))
      ;; tab-panes remains an exact compatibility alias for tab-shells
      (check (eq (tab-shells tb10) (tab-panes tb10)))
      (check-equal "build" (pane-name (first (tab-shells tb10))))
      (check-equal "agent" (pane-name (second (tab-shells tb10))))
      (check-equal 1 (tab-active-shell-index tb10))
      (check-equal 9007199254741002 (tab-active-session-id tb10))
      ;; Legacy split node skipped cleanly; active-session-id derived from active-shell-index=0
      (check tb11)
      (check-equal 2 (length (tab-shells tb11)) "is_split entry must be skipped")
      (check-equal 201 (pane-session-id (first (tab-shells tb11))))
      (check-equal 202 (pane-session-id (second (tab-shells tb11))))
      (check-equal 201 (tab-active-session-id tb11))
      ;; add-shell & select-shell RPC payloads in v2 (decimal string IDs)
      (mock-transport-clear-sent tr)
      (add-shell c 10 :name "logs" :cwd "/var/log" :command "tail -f" :cols 100 :rows 30 :host "steam-machine1")
      (let ((rid-sel (select-shell c 10 :session-id 9007199254741001 :index 0 :host "steam-machine1")))
        (let* ((m-add (json-parse (cdr (mock-transport-pop-sent tr))))
               (m-sel (json-parse (cdr (mock-transport-pop-sent tr)))))
          (check-equal "tab.add_shell" (jget m-add "type"))
          (check-equal "10" (jget m-add "tab_id"))
          (check-equal "logs" (jget m-add "name"))
          (check-equal "/var/log" (jget m-add "cwd"))
          (check-equal "tail -f" (jget m-add "command"))
          (check-equal 100 (jget m-add "cols"))
          (check-equal 30 (jget m-add "rows"))
          (check-equal "steam-machine1" (jget m-add "host"))
          (check-equal "tab.select_shell" (jget m-sel "type"))
          (check-equal "10" (jget m-sel "tab_id"))
          (check-equal "9007199254741001" (jget m-sel "session_id"))
          (check-equal 0 (jget m-sel "index"))
          (check-equal "steam-machine1" (jget m-sel "host")))
        ;; Response to tab.select_shell updates tab-active-session-id and tab-active-shell-index
        (mock-transport-inject-text
         tr (json-stringify (jhash "type" "response" "id" rid-sel "request" "tab.select_shell" "ok" :true
                                   "result" (jhash "tab_id" "10" "active_shell_index" 0
                                                   "active_session_id" "9007199254741001"))))
        (client-poll c 120)
        (check-equal 0 (tab-active-shell-index tb10))
        (check-equal 9007199254741001 (tab-active-session-id tb10)))
      ;; Non-idempotent add-shell reports :outcome-unknown on disconnect
      (let ((add-err nil))
        (add-shell c 10 :name "wip" :on-error (lambda (e) (setf add-err e)))
        (mock-transport-inject-close tr :code 1006 :reason "drop")
        (client-poll c 130)
        (check (typep add-err 'side2-rpc-error))
        (check-equal :outcome-unknown (side2-rpc-error-outcome add-err))))))

(deftest test-transcript-window
  (let ((c (make-client :protocol :v2 :transport (make-mock-transport))))
    (labels ((item (pos &optional (rev 1))
               (jhash "uid" (write-to-string pos) "display_pos" pos "rev" rev
                      "role" "tool" "markdown" "" "tool_result" "OK"))
             (feed (entries &rest args)
               (cl-side2::%reduce-transcript-entries
                c (apply #'jhash "peer_id" "test" "session_id" "1" "entries" entries args))))
      (let ((s (feed (coerce (loop for i below 1001 collect (item i)) 'vector)
                     "epoch" 1 "watermark_cursor" 1001)))
        (check-equal 600 (hash-table-count (session-transcript-entries s)))
        (check-equal 600 (length (session-transcript-changes s)))
        (check-equal 401 (length (session-transcript-removed-uids s)))
        (check-equal 401 (chat-entry-display-pos (first (session-transcript-list s))))
        (check-equal 1001 (session-transcript-cursor s))
        (check (session-transcript-truncated-p s))
        (feed (vector (item 0 10) (item 500 2) (item 500 3) (item 500 2))
              "epoch" 1 "meta" (jhash "first_display_pos" 402))
        (check-equal '("401") (session-transcript-removed-uids s))
        (check-equal 1 (length (session-transcript-changes s)))
        (check-equal 3 (chat-entry-rev (first (session-transcript-changes s))))
        (check-equal "OK" (chat-entry-text (first (session-transcript-changes s))))
        (feed (vector (item 500 1)))
        (check (null (session-transcript-changes s)))
        (feed (vector (item 3) (item 1) (item 2)) "epoch" 2)
        (check (session-transcript-reset-p s))
        (check (not (session-transcript-truncated-p s)))
        (feed (vector (item 4)) "epoch" 1)
        (check-equal '("1" "2" "3") (mapcar #'chat-entry-uid (session-transcript-list s)))
        (feed #() "epoch" 1 "reset" :true)
        (check (and (session-transcript-reset-p s) (null (session-transcript-list s))))
        (feed (vector (item 0)) "meta" (jhash "history_truncated" :true))
        (check (session-transcript-truncated-p s))
        (check-equal 1 (length (session-transcript-list s)))))))

(deftest test-stream-send-queue
  (let* ((received nil)
         (blocked nil)
         (tr (make-instance 'cl-side2::ws-stream-transport
                            :max-send-queue-bytes 3
                            :write-fn (lambda (bytes start end)
                                        (declare (ignore end))
                                        (if blocked :again
                                            (progn (push (aref bytes start) received) 1))))))
    (flet ((enqueue (bytes) (cl-side2::%tr-enqueue-bytes tr bytes)))
      (enqueue #(1 2))
      (enqueue #(3))
      (check-signals side2-backpressure-error (enqueue #(4)))
      (setf blocked t)
      (check (not (cl-side2::%tr-flush-tx tr)))
      (setf blocked nil)
      (check (cl-side2::%tr-flush-tx tr))
      (check (null (cl-side2::%tr-tx-tail tr)))
      (enqueue #(4))
      (check (cl-side2::%tr-flush-tx tr))
      (check-equal '(1 2 3 4) (reverse received))
      (enqueue #(5))
      (cl-side2::%tr-reset-io-state tr)
      (check (null (cl-side2::%tr-tx-tail tr)))
      (check (null (cl-side2::%tr-tx-queue tr)))
      (check (zerop (cl-side2::%tr-tx-queued-bytes tr))))))

(deftest test-backpressure-and-transcript-epoch-reset
  ;; Bounded send queue raises side2-backpressure-error
  (let* ((tr (make-mock-transport :max-send-bytes 32))
         (c (make-client :transport tr :protocol :v2)))
    (client-connect c)
    (client-poll c 10)
    (check-signals side2-backpressure-error
      (send-input c 1 (make-string 64 :initial-element #\x)))
    ;; Transcript epoch change resets prior epoch entries cleanly
    (mock-transport-inject-text
     tr (json-stringify (jhash "type" "welcome" "protocol" 2 "peer_id" "h" "epoch" "1" "cursor" "1"
                               "spaces" (vector) "tabs" (vector)
                               "terminals" (vector (jhash "session_id" "7" "alive" :true))
                               "questions" (vector))))
    (mock-transport-inject-text
     tr (json-stringify
         (jhash "type" "event" "event" "transcript.entries" "epoch" "1" "cursor" "2"
                "data" (jhash "session_id" "7" "epoch" "1" "change_cursor" "10"
                              "entries" (vector (jhash "uid" "old-1" "display_pos" 1 "rev" 1 "role" "user" "text" "old"))))))
    (client-poll c 20)
    (let ((s (fleet-find-session (client-fleet c) 7)))
      (check-equal 1 (length (session-transcript-list s)))
      (mock-transport-inject-text
       tr (json-stringify
           (jhash "type" "event" "event" "transcript.entries" "epoch" "1" "cursor" "3"
                  "data" (jhash "session_id" "7" "epoch" "2" "change_cursor" "1"
                                "entries" (vector (jhash "uid" "new-1" "display_pos" 1 "rev" 1 "role" "user" "text" "fresh"))))))
      (client-poll c 30)
      (let ((entries (session-transcript-list s)))
        (check-equal 1 (length entries))
        (check-equal "new-1" (chat-entry-uid (first entries)))
        (check-equal 2 (session-transcript-epoch s))))
    ;; replay_gap: true in resume event triggers forced resync
    (mock-transport-inject-text
     tr (json-stringify (jhash "type" "resume" "epoch" "1" "cursor" "3" "replay_gap" :true)))
    (client-poll c 40)
    (check (client-needs-resync-p c))
    (check-equal :replay-gap (client-resync-reason c))))

(deftest test-ws-prng-zero-syscall-masking ()
  ;; Reset PRNG state to simulate fresh runtime after image dump
  (setf cl-side2::*ws-prng-state* nil)
  (let* ((f1 (ws-encode-frame +ws-opcode-text+ "keystroke-a" :mask t :fin t))
         (st1 cl-side2::*ws-prng-state*)
         (f2 (ws-encode-frame +ws-opcode-text+ "keystroke-a" :mask t :fin t))
         (st2 cl-side2::*ws-prng-state*)
         (dec (make-ws-decoder :expect-masked t :allow-masked t)))
    (check (and (integerp st1) (> st1 0)))
    (check (and (integerp st2) (/= st1 st2)))
    ;; Masking keys in f1[2..5] and f2[2..5] differ and both decode cleanly
    (check (not (equalp (subseq f1 2 6) (subseq f2 2 6))))
    (let ((evs (ws-decoder-feed dec (concatenate '(vector (unsigned-byte 8)) f1 f2))))
      (check-equal 2 (length evs))
      (check-equal "keystroke-a" (second (first evs)))
      (check-equal "keystroke-a" (second (second evs))))
    ;; Verify 100 consecutive frames vary masks and allocate modestly (no file stream objects)
    (let ((payload (string-to-utf8-octets "x")))
      (dotimes (i 100)
        (let ((fr (ws-encode-frame +ws-opcode-text+ payload :mask t :fin t)))
          (check (= (length fr) 7)))))
    ;; Handshake still generates valid 16-byte base64 key + accept
    (multiple-value-bind (req key accept)
        (ws-build-handshake-request :path "/v2" :host "127.0.0.1" :port 8782)
      (check (> (length req) 40))
      (check-equal 24 (length key))
      (check-equal (ws-expected-accept key) accept))))

(deftest test-s2f2-zero-string-decode-and-utf8 ()
  ;; Verify in-place UTF-8 decode handles ASCII, 2/3/4-byte UTF-8, and wide chars
  ;; with zero heap allocation on steady-state reuse, while still rejecting bad UTF-8.
  (let* ((frame (encode-s2f2-frame
                 :snapshot nil
                 :cols 20 :rows 4 :cursor-x 5 :cursor-y 1
                 :session-id 9 :generation 2
                 :dirty-rows
                 (list
                  (cons 0 (list (list :fg-tag 2 :fg-r 120 :fg-g 200 :fg-b 255
                                      :bg-tag 1 :bg-r 16 :attrs 1 :text "hi café — 🚀")))
                  (cons 1 (list (list :fg-tag 0 :bg-tag 0 :repeat 4 :text "")
                                (list :fg-tag 1 :fg-r 10 :bg-tag 0 :text "ok"))))))
         (g (make-side2-grid :cols 20 :rows 4 :session-id 9)))
    ;; Warm up once
    (decode-s2f2-frame frame g)
    (check-equal "hi café — 🚀" (grid-row-text g 0))
    (check-equal "    ok" (grid-row-text g 1))
    ;; Measure consing over 100 steady-state decodes (must be zero bytes!)
    (let ((b0 (sb-ext:get-bytes-consed)))
      (dotimes (i 100)
        (decode-s2f2-frame frame g))
      (let ((consed (- (sb-ext:get-bytes-consed) b0)))
        (check (= consed 0) (format nil "expected 0 bytes consed for 100 S2F2 decodes, got ~D" consed))))
    ;; Corrupt a UTF-8 byte in the frame and confirm strict rejection
    (let ((bad (copy-seq frame)))
      (setf (aref bad (- (length bad) 1)) #xFF)
      (let ((signaled nil))
        (handler-case (decode-s2f2-frame bad g)
          (side2-protocol-error () (setf signaled t)))
        (check signaled "expected invalid UTF-8 in S2F2 to signal side2-protocol-error")))))

(deftest test-multihost-v2-non-clobbering-and-binary-routing ()
  (let* ((tr (make-mock-transport))
         (c (make-client :transport tr :protocol :v2)))
    (client-connect c)
    (mock-transport-inject-open tr +ws-subprotocol-v2+)
    ;; Welcome with two hosts: steam-machine1 (local) and chungus2 (remote)
    (mock-transport-inject-text
     tr (json-stringify
         (jhash "type" "welcome" "protocol" "side2.v2"
                "host" "steam-machine1" "epoch" "1" "cursor" "1"
                "hosts" (vector (jhash "host" "steam-machine1" "status" "connected")
                                (jhash "host" "chungus2" "status" "connected"))
                "spaces" (vector (jhash "space_id" "10" "name" "local-space"))
                "tabs" (vector (jhash "tab_id" "100" "space_id" "10" "title" "local-tab"))
                "terminals" (vector (jhash "session_id" "1" "title" "local-shell" "alive" :true)))))
    (client-poll c 10)
    (mock-transport-clear-sent tr)
    ;; Request workspace.get & terminal.list for chungus2 (response omits "host" -> uses pending peer-id!)
    (let ((ws-id (get-workspace c :peer-id "chungus2"))
          (tl-id (list-terminals c :peer-id "chungus2")))
      (mock-transport-inject-text
       tr (json-stringify
           (jhash "type" "response" "id" ws-id "request" "workspace.get" "ok" :true
                  "payload" (jhash "spaces" (vector (jhash "space_id" "20" "name" "gpu-space"))
                                   "tabs" (vector (jhash "tab_id" "200" "space_id" "20" "title" "gpu-tab"))))))
      (mock-transport-inject-text
       tr (json-stringify
           (jhash "type" "response" "id" tl-id "request" "terminal.list" "ok" :true
                  "payload" (jhash "terminals"
                                   (vector (jhash "session_id" "1" "title" "chungus-shell" "alive" :true)
                                           (jhash "session_id" "2" "title" "chungus-gpu" "alive" :true))))))
      (client-poll c 20))
    ;; Both hosts' spaces, tabs, and sessions coexist without clobbering!
    (let ((fleet (client-fleet c)))
      (check (fleet-find-space fleet 10 :peer-id "steam-machine1"))
      (check (fleet-find-space fleet 20 :peer-id "chungus2"))
      (check (fleet-find-tab fleet 100 :peer-id "steam-machine1"))
      (check (fleet-find-tab fleet 200 :peer-id "chungus2"))
      (let ((s-local (fleet-find-session fleet 1 :peer-id "steam-machine1"))
            (s-rem1  (fleet-find-session fleet 1 :peer-id "chungus2"))
            (s-rem2  (fleet-find-session fleet 2 :peer-id "chungus2")))
        (check s-local)
        (check s-rem1)
        (check s-rem2)
        (check-equal "local-shell" (session-title s-local))
        (check-equal "chungus-shell" (session-title s-rem1))
        ;; Refreshing chungus2 with only sid=1 prunes chungus2 sid=2, NEVER touches steam-machine1 sid=1!
        (let ((tl2 (list-terminals c :peer-id "chungus2")))
          (mock-transport-inject-text
           tr (json-stringify
               (jhash "type" "response" "id" tl2 "request" "terminal.list" "ok" :true
                      "payload" (jhash "terminals"
                                       (vector (jhash "session_id" "1" "title" "chungus-shell" "alive" :true))))))
          (client-poll c 30))
        (check (fleet-find-session fleet 1 :peer-id "steam-machine1"))
        (check (fleet-find-session fleet 1 :peer-id "chungus2"))
        (check (null (fleet-find-session fleet 2 :peer-id "chungus2")))
        ;; Refreshing local steam-machine1 NEVER clobbers chungus2 sid=1!
        (let ((tl3 (list-terminals c)))
          (mock-transport-inject-text
           tr (json-stringify
               (jhash "type" "response" "id" tl3 "request" "terminal.list" "ok" :true
                      "payload" (jhash "terminals"
                                       (vector (jhash "session_id" "1" "title" "local-shell" "alive" :true))))))
          (client-poll c 40))
        (check (fleet-find-session fleet 1 :peer-id "steam-machine1"))
        (check (fleet-find-session fleet 1 :peer-id "chungus2"))
        ;; Cross-host sid=1 S2F2 routing: attach to chungus2 sid=1
        (attach-terminal c 1 :peer-id "chungus2" :binary-frames-p t)
        (check-equal '("chungus2" . 1) (client-attached-session c))
        (let ((bin-chungus (encode-s2f2-frame
                            :snapshot t :cols 40 :rows 4 :session-id 1 :generation 5
                            :dirty-rows (list (cons 0 (list (list :text "FROM CHUNGUS2"))))))
              (bin-local   (encode-s2f2-frame
                            :snapshot t :cols 40 :rows 4 :session-id 1 :generation 6
                            :dirty-rows (list (cons 0 (list (list :text "FROM LOCAL")))))))
          (mock-transport-inject-binary tr bin-chungus)
          (client-poll c 50)
          (check-equal "FROM CHUNGUS2" (grid-row-text (session-grid s-rem1) 0))
          (check-equal "" (grid-row-text (session-grid s-local) 0))
          ;; Detach clears attached-session; attaching local sid=1 routes to steam-machine1
          (detach-terminal c 1 :peer-id "chungus2")
          (check (null (client-attached-session c)))
          (attach-terminal c 1 :peer-id "steam-machine1" :binary-frames-p t)
          (check-equal '("steam-machine1" . 1) (client-attached-session c))
          (mock-transport-inject-binary tr bin-local)
          (client-poll c 60)
          (check-equal "FROM LOCAL" (grid-row-text (session-grid s-local) 0))
          (check-equal "FROM CHUNGUS2" (grid-row-text (session-grid s-rem1) 0))
          ;; Disconnect clears attached-session
          (client-handle-disconnect c :reason "bye" :now-ms 70)
          (check (null (client-attached-session c))))))))

(deftest test-ws-ping-empty-and-generic-vector
  ;; Regression: #() is a simple-vector (element-type T), not (array (unsigned-byte 8) (*)).
  ;; Both NIL and #() must encode valid masked RFC 6455 Ping frames without signaling ETYPECASE.
  (dolist (payload (list nil #() #(65 66) "hi"))
    (let* ((frame (ws-encode-frame +ws-opcode-ping+ payload :mask t :fin t))
           (dec (make-ws-decoder :allow-masked t))
           (evs (ws-decoder-feed dec frame)))
      (check-equal 1 (length evs))
      (check-equal :ping (first (first evs)))
      (let ((got (second (first evs))))
        (cond
          ((or (null payload) (= (length payload) 0))
           (check-equal 0 (length got)))
          ((stringp payload)
           (check-equal "hi" (octets-to-utf8-string got)))
          (t
           (check-equal 2 (length got))
           (check-equal 65 (aref got 0))
           (check-equal 66 (aref got 1))))))))

;;; ============================================================================
;;; Runner
;;; ============================================================================

(deftest test-desktop-protocol
  (let* ((tr (make-mock-transport :auto-open-p t))
         (c (make-client :transport tr :single-peer-p t)))
    (client-connect c)
    (client-poll c)
    (flet ((sent () (json-parse (cdr (car (last (mock-transport-sent-messages tr)))))))
      (client-handle-text-message c (json-stringify
                                     (jhash "type" "welcome" "peer_id" "hub" "desktop" :true)))
      (check (client-desktop-p c))
      (answer-question c 51 2 :cancel t)
      (check-equal "prompt.answer" (jget (sent) "type"))
      (check-equal -1 (jget (sent) "option_index"))
      (check (plusp (length (jget (sent) "request_id"))))
      (select-tab c 123 456)
      (check-equal "456" (jget (sent) "tab_id"))
      (check-equal "123" (jget (sent) "space_id"))
      (update-tab c 456 17 (vector (jhash "origin" 0)) 0 :pinned :false)
      (check-equal "17" (jget (sent) "workspace_rev"))
      (check (not (jtruthy (jget (sent) "pinned"))))
      (review-request c :resolve :buffer-id 3 :proposal-id 8 :index 0 :accept nil)
      (check-equal "buffer.resolve" (jget (sent) "type"))
      (check-equal "8" (jget (sent) "proposal_id"))
      (let ((id (create-shell-tab c 5 :title "work" :argv '("tool" "two words"))))
        (check-equal "terminal.create" (jget (sent) "type"))
        (check-equal "two words" (aref (jget (sent) "argv") 1))
        (client-handle-text-message c (json-stringify
                                       (jhash "type" "response" "id" id "ok" :true
                                              "payload" (jhash "session_id" "99"))))
        (check-equal "tab.create" (jget (sent) "type"))
        (check-equal "99" (jget (sent) "session_id"))))
    (client-disconnect c)))

(deftest test-headless-review-negotiation
  (let* ((tr (make-mock-transport :auto-open-p t))
         (c (make-client :transport tr))
         (problem nil))
    (client-connect c)
    (client-poll c)
    (client-handle-message c (jhash "type" "welcome" "desktop" :true "buffer_review" :false))
    (check (client-desktop-p c))
    (check (not (client-buffer-review-p c)))
    (let ((count (length (mock-transport-sent-messages tr))))
      (check (not (review-request c :open :path "local"
                                  :on-error (lambda (err) (setf problem err)))))
      (check-equal "unsupported" (side2-rpc-error-code problem))
      (check (eq :not-sent (side2-rpc-error-outcome problem)))
      (check-equal count (length (mock-transport-sent-messages tr))))
    (check (review-request c :list))
    (client-handle-message c (jhash "type" "welcome" "desktop" :true))
    (check (client-buffer-review-p c))
    (check (review-request c :open :path "legacy"))
    (client-disconnect c)))

(deftest test-bound-fleet-projection
  (dolist (peer '(nil "peer"))
    (let* ((tr (make-mock-transport :auto-open-p t))
           (c (make-client :transport tr :single-peer-p t :target-peer peer))
           (fleet (client-fleet c)))
      (client-connect c)
      (client-poll c)
      (client-handle-text-message c (json-stringify
                                     (jhash "type" "welcome" "peer_id" "hub"
                                            "terminals" (vector (jhash "session_id" "42")))))
      (when peer (check (null (fleet-list-sessions fleet))))
      (dolist (host '("hub" "peer"))
        (client-handle-text-message
         c (json-stringify (jhash "type" "event" "event" "terminal.created" "host" host
                                  "payload" (jhash "session_id" "42")))))
      (check-equal 1 (length (fleet-list-sessions fleet)))
      (check-equal (or peer "hub") (session-peer-id (first (fleet-list-sessions fleet))))
      (send-input c 42 "x")
      (check-equal peer (jget (json-parse (cdr (first (mock-transport-sent-messages tr)))) "host"))
      (client-disconnect c))))

(deftest test-stream-readiness-and-deadlines
  ;; Simulate a socket that accepts a prefix before blocking. Receiving a
  ;; welcome and Ping in the final upgrade read must follow normal framing.
  (let ((sent (make-array 512 :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t))
        (budget 7) (incoming nil) (closed 0) (now (monotonic-ms)))
    (flet ((write-some (buf start end)
             (if (zerop budget) :again
                 (let ((n (min budget (- end start))))
                   (loop for i from start below (+ start n) do (vector-push-extend (aref buf i) sent))
                   (decf budget n)
                   n)))
           (read-some (buf)
             (if incoming
                 (let ((bytes (pop incoming)))
                   (replace buf bytes)
                   (values (length bytes) :ok))
                 (values 0 :again))))
      (let ((tr (open-ws-stream 42 #'read-some #'write-some (lambda () (incf closed))
                                :host "local" :path "/v2" :subprotocol +ws-subprotocol-v2+
                                :require-subprotocol t :ping-interval-ms 100)))
        (check (transport-wants-write-p tr))
        (check (> (transport-next-deadline-ms tr now) now))
        (setf budget 4096)
        (transport-poll tr now)
        (check (not (transport-wants-write-p tr)))
        (let* ((request (sb-ext:octets-to-string sent :external-format :latin-1))
               (key (%extract-header-value request "Sec-WebSocket-Key"))
               (crlf (format nil "~C~C" #\Return #\Newline))
               (header (format nil "HTTP/1.1 101 Switching Protocols~AUpgrade: websocket~AConnection: Upgrade~ASec-WebSocket-Accept: ~A~ASec-WebSocket-Protocol: side2.v2~A~A"
                               crlf crlf crlf (ws-expected-accept key) crlf crlf crlf)))
          (setf incoming (list (string-to-utf8-octets (subseq header 0 8))
                               (concatenate '(vector (unsigned-byte 8))
                                            (string-to-utf8-octets (subseq header 8))
                                            (ws-encode-frame +ws-opcode-text+ (string-to-utf8-octets "hello") :mask nil)
                                            (ws-encode-frame +ws-opcode-ping+ nil :mask nil)))
                (fill-pointer sent) 0 budget 0))
        (check-equal '((:open "side2.v2") (:text "hello")) (transport-poll tr now))
        (check (transport-wants-write-p tr))
        (check-equal (+ now 100) (transport-next-deadline-ms tr now))
        (setf budget 4096)
        (transport-poll tr (1+ now))
        (check (= (aref sent 0) #x8a))
        (check (not (transport-wants-write-p tr)))
        (transport-poll tr (+ now 100))
        (let ((due (transport-next-deadline-ms tr (+ now 100))))
          (check (> due (+ now 100)))
          (check (eq :error (caar (transport-poll tr due))))
          (check (eq :failed (transport-state tr))))
        (transport-close tr)
        (check (= closed 1))
        (check (null (transport-fd tr)))))))

(deftest test-stream-handshake-failure
  (let ((closed 0))
    (let ((tr (open-ws-stream 12 (lambda (buf) (declare (ignore buf)) (values 0 :again))
                              (lambda (&rest args) (declare (ignore args)) :again)
                              (lambda () (incf closed))
                              :host "local" :path "/v2" :handshake-timeout-ms 10)))
      (let ((due (transport-next-deadline-ms tr (monotonic-ms))))
        (check (null (transport-poll tr (1- due))))
        (check (eq :error (caar (transport-poll tr due))))
        (check (= closed 1))
        (check (not (transport-wants-write-p tr))))))
  ;; A disconnected multi-endpoint transport must not recurse through
  ;; the generic fallback that builds TRANSPORT-FDS from TRANSPORT-FD.
  (let ((tr (make-ws-tcp-transport :endpoints (list (make-ws-endpoint)))))
    (check (null (transport-fd tr)))
    (check (null (transport-fds tr)))))

(deftest test-daemon-streams-and-lifecycle
  (let* ((tr (make-mock-transport))
         (c (make-client :transport tr))
         (f (client-fleet c))
         (labels (vector (jhash "key" "role" "value" "dev"))))
    (client-connect c)
    (client-poll c)
    (client-handle-message
     c (jhash "type" "welcome" "protocol" "side2.v2" "peer_id" "a"
              "capabilities" #("stream_id") "workspace"
              (jhash "spaces" (vector (jhash "space_id" "1" "labels" labels))
                     "tabs" (vector (jhash "space_id" "1" "tab_id" "2" "labels" labels)))
              "terminals" (vector (jhash "session_id" "7" "alive" :true))))
    (check-equal '(("role" . "dev")) (space-labels (fleet-find-space f 1)))
    (check-equal '(("role" . "dev")) (tab-labels (fleet-find-tab f 2)))
    (labels ((attach (peer)
               (let ((id (attach-terminal c 7 :binary-frames-p t :peer-id peer)))
                 (check-equal id (jget (json-parse (cdr (car (last (mock-transport-sent-messages tr)))))
                                       "stream_id"))
                 (parse-u64-id id)))
             (deliver (tag text)
               (let* ((raw (encode-s2f2-frame :session-id 7 :cols 16 :rows 1
                                             :dirty-rows (list (cons 0 (list (list :text text))))))
                      (bytes (make-array (+ (length raw) 8) :element-type '(unsigned-byte 8))))
                 (replace bytes raw)
                 (setf (aref bytes 4) (logior 8 (aref bytes 4)))
                 (cl-side2::%put-le-u64 bytes (length raw) tag)
                 (client-handle-binary-frame c bytes)))
             (event (name)
               (client-handle-message c (jhash "type" "event" "event" name "host" "b"
                                               "payload" (jhash "session_id" "7" "alive" :true)))))
      (event "terminal.created")
      (let ((a (attach "a")) (b (attach "b")))
        (deliver b "remote")
        (deliver a "local")
        (check-equal "local" (grid-row-text (session-grid (fleet-find-session f 7 :peer-id "a")) 0))
        (check-equal "remote" (grid-row-text (session-grid (fleet-find-session f 7 :peer-id "b")) 0))
        (detach-terminal c 7 :peer-id "a")
        (check (null (deliver a "late")))
        (event "terminal.removed")
        (event "terminal.status")
        (event "terminal.detached")
        (event "transcript.entries")
        (check (null (deliver b "stale")))
        (check (null (fleet-find-session f 7 :peer-id "b")))
        (event "terminal.created")
        (check (null (deliver b "previous lifetime")))
        (check (session-alive (fleet-find-session f 7 :peer-id "b"))))))
  (let ((dir (sb-ext:posix-getenv "SIDE2_FIXTURES")))
    (when dir
      (with-open-file (in (format nil "~A/wide-glyph.s2f2" dir) :element-type '(unsigned-byte 8))
        (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
          (read-sequence bytes in)
          (let ((g (decode-s2f2-frame bytes)))
            (check-equal "é界A" (grid-row-text g 0))
            (check-equal "x界BC" (grid-row-text g 1))
            (check-equal 65 (aref (grid-codepoints g) 3))))))))

(deftest test-pending-request-upgrade
  ;; Exercise the same CLOS update hook as a live Workbench reload.
  (let* ((c (make-client))
         (table (cl-side2::client-pending-reqs c))
         (outcomes nil))
    (setf (gethash "71" table)
          (cl-side2::make-pending-request
           :id "71" :method "terminal.input" :non-idempotent-p t
           :on-error (lambda (e) (push (side2-rpc-error-outcome e) outcomes))))
    (update-instance-for-redefined-class c '(cl-side2::request-timeout-ms) nil nil)
    (check (plusp (client-next-deadline-ms c)))
    (client-expire-requests c most-positive-fixnum)
    (client-expire-requests c most-positive-fixnum)
    (check-equal '(:outcome-unknown) outcomes)
    (check-equal 0 (client-pending-count c))))

(deftest test-request-completion-and-timeouts
  (let* ((tr (make-mock-transport))
         (c (make-client :transport tr :request-timeout-ms 20000))
         (failures nil) (success 0) (notices 0)
         (on-failure (lambda (e)
                       (push (side2-rpc-error-outcome e) failures)
                       (error "throwing failure handler"))))
    (client-on-event c (lambda (kind value)
                         (declare (ignore value))
                         (case kind
                           (:callback-error (incf notices))
                           (:response (error "broken projection")))))
    ;; A failure has a single dispatch channel.
    (check (null (get-workspace c :on-error on-failure)))
    (check-signals side2-rpc-error (get-workspace c))
    (check-equal '(:not-sent) failures)
    (client-connect c)
    (client-poll c)
    (let ((id (get-workspace c :on-error on-failure
                             :on-success (lambda (r) (declare (ignore r)) (incf success)))))
      (send-input c 9 "once" :on-error on-failure)
      (check (integerp (client-next-deadline-ms c)))
      (client-expire-requests c (+ (monotonic-ms) 21000))
      (check (null (client-next-deadline-ms c)))
      (check-equal 0 (client-pending-count c))
      (check (and (= 3 (length failures)) (member :outcome-unknown failures)
                  (member :timeout failures)))
      (client-handle-message c (jhash "type" "response" "id" id "request" "workspace.get"
                                      "ok" :true "payload" (jhash "workspace_rev" "99")))
      (check-equal 0 (fleet-workspace-rev (client-fleet c)))
      (check-equal 0 success))
    (let* ((id (get-workspace c :on-error on-failure :on-success
                              (lambda (r) (declare (ignore r))
                                (incf success) (error "completion failed"))))
           (response (jhash "type" "response" "id" id "ok" :true
                            "payload" (jhash "workspace_rev" "7"))))
      (dotimes (i 2) (client-handle-message c response))
      (check-equal 7 (fleet-workspace-rev (client-fleet c)))
      (check-equal 1 success)
      (check-equal 5 notices))
    (let ((id (send-input c 9 "once" :on-error on-failure)))
      (client-handle-message c (jhash "type" "response" "id" id "ok" :false
                                      "error" (jhash "code" "outcome_unknown")))
      (check-equal :outcome-unknown (first failures)))
    (dotimes (i 3) (get-workspace c :on-error on-failure))
    (client-disconnect c)
    (client-handle-disconnect c)
    (check-equal 0 (client-pending-count c))
    (check-equal 3 (count :disconnected failures)))
  (let* ((tr (make-mock-transport :max-send-bytes 1))
         (c (make-client :transport tr)) (outcomes nil))
    (client-connect c)
    (client-poll c)
    (check (null (send-input c 1 "x" :on-error
                             (lambda (e) (push (side2-rpc-error-outcome e) outcomes)))))
    (check-equal '(:not-sent) outcomes)
    (check-equal 0 (client-pending-count c))
    (check-signals side2-backpressure-error (send-input c 1 "x"))))

(deftest test-resume-projects-ordered-events
  (labels ((change (seq name)
             (jhash "type" "event" "host" "owner" "epoch" "8" "cursor" seq
                    "event" "workspace.updated" "payload"
                    (jhash "workspace_rev" seq "spaces"
                           (vector (jhash "space_id" "2" "name" name)) "tabs" #())))
           (reply (c id events)
             (client-handle-message c (jhash "type" "response" "id" id "ok" :true
                                             "payload" (jhash "epoch" "8" "cursor" "9"
                                                              "events" events)))))
    (let* ((tr (make-mock-transport)) (updates nil)
           (c (make-client :transport tr))
           (fleet (client-fleet c))
           (welcome (jhash "type" "welcome" "peer_id" "owner" "epoch" "8" "cursor" "2"))
           (direct (make-client)) (finished nil)
           (events (vector (change "3" "old") (change "6" "new"))))
      (client-connect c)
      (client-poll c)
      (client-handle-message c welcome)
      (client-handle-message direct welcome)
      (client-on-event c (lambda (kind value)
                           (when (eq kind :workspace-updated)
                             (push (list (fleet-cursor value) (fleet-workspace-rev value)) updates))))
      (loop for event across events do (client-handle-message direct event))
      (reply c (send-resume c :on-success
                            (lambda (r) (declare (ignore r))
                              (setf finished (list (fleet-workspace-rev fleet) (fleet-cursor fleet)))))
             events)
      (check-equal '(6 9) finished)
      (check-equal '((2 6) (2 3)) updates)
      (check-equal (space-name (fleet-find-space (client-fleet direct) 2))
                   (space-name (fleet-find-space fleet 2)))
      (check (not (client-needs-resync-p c)))
      (client-handle-message c welcome)
      (reply c (send-resume c) (reverse events))
      (check (client-needs-resync-p c))
      (check-equal 2 (fleet-cursor fleet))
      (check-equal 2 (length updates))
      (client-handle-message c welcome)
      (let ((id (send-resume c)))
        (client-handle-message c (change "7" "live"))
        (reply c id events)
        (check (client-needs-resync-p c))
        (check-equal "live" (space-name (fleet-find-space fleet 2)))
        (check-equal 7 (fleet-cursor fleet)))
      (client-handle-message c welcome)
      (let ((bad (change "3" "wrong")))
        (setf (gethash "epoch" bad) "99")
        (reply c (send-resume c) (vector bad))
        (check (client-needs-resync-p c))
        (check-equal 2 (fleet-cursor fleet))))))

(deftest test-prompt-v2-model-parsing
  (let* ((tr (make-mock-transport :auto-open-p t))
         (c (make-client :transport tr :protocol :v2))
         (f (client-fleet c))
         (created-events nil))
    (client-on-event c (lambda (kind payload)
                         (when (eq kind :prompt-created)
                           (push payload created-events))))
    (client-connect c)
    (client-poll c 100)
    (client-handle-text-message
     c (json-stringify (jhash "type" "welcome" "protocol" 2 "peer_id" "hub"
                              "daemon_id" "123" "epoch" "5" "cursor" "10")))

    ;; 1) Legacy v1 prompt.created (omits schema_version, title, multi_select, allow_custom, custom_placeholder, questions)
    (client-handle-text-message
     c (json-stringify
        (jhash "type" "event" "event" "prompt.created" "epoch" "5" "cursor" "11"
               "payload" (jhash "daemon_id" "123" "session_id" "42"
                                "prompt_id" "1" "prompt_epoch" "10"
                                "question" "Deploy now?"
                                "options" (vector "Yes" "No")))))
    (let ((q1 (fleet-find-question f 1 10)))
      (check q1)
      (check-equal 1 (question-schema-version q1))
      (check-equal "" (question-title q1))
      (check-equal "Deploy now?" (question-text q1))
      (check-equal '("Yes" "No") (question-options q1))
      (check (not (question-multi-select-p q1)))
      (check (not (question-allow-custom-p q1)))
      (check-equal "" (question-custom-placeholder q1))
      (check-equal 1 (length (question-items q1)))
      (let ((item (first (question-items q1))))
        (check (typep item 'side2-prompt-question))
        (check-equal "" (prompt-question-id item))
        (check-equal "" (prompt-question-header item))
        (check-equal "Deploy now?" (prompt-question-text item))
        (check (not (prompt-question-multi-select-p item)))
        (check (not (prompt-question-allow-custom-p item)))
        (check-equal "" (prompt-question-custom-placeholder item))
        (check-equal 2 (length (prompt-question-options item)))
        (check (typep (first (prompt-question-options item)) 'side2-prompt-option))
        (check-equal "Yes" (prompt-option-label (first (prompt-question-options item))))
        (check-equal "" (prompt-option-description (first (prompt-question-options item))))
        (check (not (prompt-option-recommended-p (first (prompt-question-options item)))))
        (check-equal "No" (prompt-option-label (second (prompt-question-options item))))))

    ;; 2) Rich v2 single-question prompt.created with option metadata
    (client-handle-text-message
     c (json-stringify
        (jhash "type" "event" "event" "prompt.created" "epoch" "5" "cursor" "12"
               "payload"
               (jhash "daemon_id" "123" "session_id" "42"
                      "prompt_id" "7" "prompt_epoch" "19"
                      "question" "Which auth flow?"
                      "options" (vector "OAuth" "API Key")
                      "schema_version" 2
                      "title" "Authentication"
                      "multi_select" :false
                      "allow_custom" :true
                      "custom_placeholder" "Describe custom auth..."
                      "questions"
                      (vector
                       (jhash "id" "q1"
                              "header" "Auth"
                              "question" "Which auth flow?"
                              "options" (vector (jhash "label" "OAuth"
                                                       "description" "Standard PKCE flow"
                                                       "recommended" :true)
                                                (jhash "label" "API Key"
                                                       "description" ""
                                                       "recommended" :false))
                              "multi_select" :false
                              "allow_custom" :true
                              "custom_placeholder" "Describe custom auth..."))))))
    (let ((q2 (fleet-find-question f 7 19)))
      (check q2)
      (check-equal 2 (question-schema-version q2))
      (check-equal "Authentication" (question-title q2))
      (check-equal "Which auth flow?" (question-text q2))
      (check-equal '("OAuth" "API Key") (question-options q2))
      (check (not (question-multi-select-p q2)))
      (check (question-allow-custom-p q2))
      (check-equal "Describe custom auth..." (question-custom-placeholder q2))
      (check-equal 1 (length (question-items q2)))
      (let* ((pq (first (question-items q2)))
             (o1 (first (prompt-question-options pq)))
             (o2 (second (prompt-question-options pq))))
        (check-equal "q1" (prompt-question-id pq))
        (check-equal "Auth" (prompt-question-header pq))
        (check-equal "Which auth flow?" (prompt-question-text pq))
        (check (not (prompt-question-multi-select-p pq)))
        (check (prompt-question-allow-custom-p pq))
        (check-equal "Describe custom auth..." (prompt-question-custom-placeholder pq))
        (check-equal "OAuth" (prompt-option-label o1))
        (check-equal "Standard PKCE flow" (prompt-option-description o1))
        (check (prompt-option-recommended-p o1))
        (check-equal "API Key" (prompt-option-label o2))
        (check-equal "" (prompt-option-description o2))
        (check (not (prompt-option-recommended-p o2)))))

    ;; 3) Rich v2 batched multi-question (3 items) via prompt.list response
    ;;    Tests mixed option forms (objects + plain strings), explicit allow_custom: false,
    ;;    omitted allow_custom (defaults to T in v2), and top-level options fallback.
    (let ((rid (list-prompts c)))
      (client-handle-text-message
       c (json-stringify
          (jhash "type" "response" "id" rid "request" "prompt.list" "ok" :true
                 "payload"
                 (jhash "prompts"
                        (vector
                         ;; Legacy v1 prompt in prompt.list
                         (jhash "prompt_id" "2" "prompt_epoch" "3" "session_id" "42"
                                "question" "Legacy list item?"
                                "options" (vector "OK" "Cancel"))
                         ;; Rich v2 3-question batch
                         (jhash "daemon_id" "123" "session_id" "42"
                                "prompt_id" "9" "prompt_epoch" "21"
                                "schema_version" 2
                                "title" "Project Setup"
                                "questions"
                                (vector
                                 (jhash "id" "q-lang" "header" "Language"
                                        "question" "Pick primary language"
                                        "options" (vector (jhash "label" "Common Lisp"
                                                                 "description" "SBCL native"
                                                                 "recommended" :true)
                                                          (jhash "label" "Rust"
                                                                 "description" "Cargo workspace"
                                                                 "recommended" :false))
                                        "multi_select" :false
                                        "allow_custom" :false)
                                 (jhash "id" "q-feat" "header" "Features"
                                        "question" "Select features"
                                        "options" (vector "TLS" "Metrics" "Docs")
                                        "multi_select" :true
                                        "custom_placeholder" "Extra feature...")
                                 (jhash "id" "q-notes" "header" "Notes"
                                        "question" "Any deployment notes?"
                                        "options" (vector)
                                        "multi_select" :false
                                        "allow_custom" :true
                                        "custom_placeholder" "Multi-line notes")))))))))
      (let ((ql (fleet-find-question f 2 3))
            (qb (fleet-find-question f 9 21)))
        (check ql)
        (check-equal 1 (question-schema-version ql))
        (check-equal '("OK" "Cancel") (question-options ql))
        (check-equal 1 (length (question-items ql)))
        (check (not (question-allow-custom-p ql)))
        (check qb)
        (check-equal 2 (question-schema-version qb))
        (check-equal "Project Setup" (question-title qb))
        (check-equal "Pick primary language" (question-text qb))
        (check-equal '("Common Lisp" "Rust") (question-options qb)
                     "question-options must fall back to first item option labels")
        (check-equal 3 (length (question-items qb)))
        (destructuring-bind (i1 i2 i3) (question-items qb)
          (check-equal "q-lang" (prompt-question-id i1))
          (check-equal "Language" (prompt-question-header i1))
          (check (not (prompt-question-multi-select-p i1)))
          (check (not (prompt-question-allow-custom-p i1)))
          (check (prompt-option-recommended-p (first (prompt-question-options i1))))
          (check-equal "q-feat" (prompt-question-id i2))
          (check-equal "Features" (prompt-question-header i2))
          (check (prompt-question-multi-select-p i2))
          (check (prompt-question-allow-custom-p i2)
                 "omitted allow_custom in v2 must default to T")
          (check-equal "Extra feature..." (prompt-question-custom-placeholder i2))
          (check-equal '("TLS" "Metrics" "Docs")
                       (mapcar #'prompt-option-label (prompt-question-options i2)))
          (check-equal "q-notes" (prompt-question-id i3))
          (check-equal "Notes" (prompt-question-header i3))
          (check (null (prompt-question-options i3)))
          (check (prompt-question-allow-custom-p i3))
          (check-equal "Multi-line notes" (prompt-question-custom-placeholder i3))))

    ;; 4) v2 payload omitting questions array still synthesizes 1 item with allow_custom defaulting to T
    (client-handle-text-message
     c (json-stringify
        (jhash "type" "event" "event" "prompt.created" "epoch" "5" "cursor" "13"
               "payload" (jhash "prompt_id" "12" "prompt_epoch" "1" "session_id" "42"
                                "schema_version" 2
                                "question" "Short v2?"
                                "options" (vector "A" "B")))))
    (let ((qs (fleet-find-question f 12 1)))
      (check qs)
      (check-equal 2 (question-schema-version qs))
      (check (question-allow-custom-p qs))
      (check-equal 1 (length (question-items qs)))
      (check (prompt-question-allow-custom-p (first (question-items qs)))))
    (check-equal 3 (length created-events))
    (client-disconnect c)))

(deftest test-answer-question-v2-encoding-and-roundtrip
  (let* ((tr (make-mock-transport :auto-open-p t))
         (c (make-client :transport tr :protocol :v2)))
    (client-connect c)
    (client-poll c 100)
    (flet ((pop-sent-json ()
             (let ((raw (cdr (mock-transport-pop-sent tr))))
               (values (json-parse raw) raw))))
      ;; (a) Legacy :option-index
      (answer-question c 7 19 :option-index 0 :request-id "req-opt")
      (multiple-value-bind (msg raw) (pop-sent-json)
        (declare (ignore raw))
        (check-equal "prompt.answer" (jget msg "type"))
        (check-equal "7" (jget msg "prompt_id"))
        (check-equal "19" (jget msg "prompt_epoch"))
        (check-equal 0 (jget msg "option_index"))
        (check-equal "req-opt" (jget msg "request_id"))
        (check (null (jget msg "cancel")))
        (check (null (jget msg "selected_indices")))
        (check (null (jget msg "custom_text")))
        (check (null (jget msg "answers"))))

      ;; (b) :cancel t -> option_index: -1, cancel: true, request_id
      (answer-question c 7 19 :cancel t :request-id "req-cancel")
      (multiple-value-bind (msg raw) (pop-sent-json)
        (declare (ignore raw))
        (check-equal "prompt.answer" (jget msg "type"))
        (check-equal -1 (jget msg "option_index"))
        (check-equal :true (jget msg "cancel"))
        (check-equal "req-cancel" (jget msg "request_id")))

      ;; (c) :selected-indices as list and as vector -> JSON array [0,2]
      (answer-question c 7 19 :selected-indices '(0 2) :request-id "req-sel")
      (multiple-value-bind (msg raw) (pop-sent-json)
        (check (search "\"selected_indices\":[0,2]" raw)
               "selected_indices must serialize as JSON integer array")
        (check-equal "prompt.answer" (jget msg "type"))
        (check (null (jget msg "option_index")))
        (check (null (jget msg "cancel")))
        (check (equalp #(0 2) (jget msg "selected_indices"))))

      (answer-question c 7 19 :selected-indices #(1 3))
      (multiple-value-bind (msg raw) (pop-sent-json)
        (declare (ignore raw))
        (check (equalp #(1 3) (jget msg "selected_indices")))
        (check (plusp (length (jget msg "request_id")))))

      ;; (d) :custom-text with multiline newlines -> JSON escape & roundtrip
      (let ((multiline (format nil "line1~%line2~%\"quoted\"\\tail")))
        (answer-question c 7 19 :custom-text multiline :request-id "req-txt")
        (multiple-value-bind (msg raw) (pop-sent-json)
          (check (search "\\n" raw) "newlines must be JSON-escaped")
          (check-equal multiline (jget msg "custom_text"))
          (check (null (jget msg "option_index")))
          (check (null (jget msg "cancel")))))

      ;; (e) :answers batch list mixing plists and hash-tables with multiline text & integer arrays
      (let ((batch-note (format nil "first line~%second line")))
        (answer-question
         c 9 21
         :answers (list (list :id "q-lang" :question-index 0 :option-index 0)
                        (list :id "q-feat" :question-index 1 :selected-indices '(0 2))
                        (jhash "id" "q-notes" "question_index" 2 "custom_text" batch-note))
         :request-id "req-batch")
        (multiple-value-bind (msg raw) (pop-sent-json)
          (check (search "[0,2]" raw))
          (check (search "first line\\nsecond line" raw))
          (check-equal "prompt.answer" (jget msg "type"))
          (check-equal "9" (jget msg "prompt_id"))
          (check-equal "21" (jget msg "prompt_epoch"))
          (check (null (jget msg "option_index")))
          (let ((ans (jget msg "answers")))
            (check (vectorp ans))
            (check-equal 3 (length ans))
            (check-equal "q-lang" (jget (aref ans 0) "id"))
            (check-equal 0 (jget (aref ans 0) "question_index"))
            (check-equal 0 (jget (aref ans 0) "option_index"))
            (check-equal "q-feat" (jget (aref ans 1) "id"))
            (check-equal 1 (jget (aref ans 1) "question_index"))
            (check (equalp #(0 2) (jget (aref ans 1) "selected_indices")))
            (check-equal "q-notes" (jget (aref ans 2) "id"))
            (check-equal 2 (jget (aref ans 2) "question_index"))
            (check-equal batch-note (jget (aref ans 2) "custom_text")))))

      ;; (f) Validation errors for missing/invalid answer modes
      (check-signals error (answer-question c 7 19))
      (check-signals error (answer-question c 7 19 :custom-text ""))
      (check-signals error (answer-question c 7 19 :option-index -1))
      (check-signals error (answer-question c 7 19 :selected-indices #()))
      (check-signals error (answer-question c 7 19 :selected-indices '(-1)))
      (check-signals error (answer-question c 7 19 :selected-indices "01"))
      (check-signals error (answer-question c 7 19 :answers '()))
      (check-signals error (answer-question c 7 19 :answers (list nil))))
    (client-disconnect c))

  ;; (g) v1 protocol compatibility preserved
  (let* ((tr1 (make-mock-transport :auto-open-p t :subprotocol +ws-subprotocol-v1+))
         (c1 (make-client :transport tr1 :protocol :v1)))
    (client-connect c1)
    (client-poll c1 100)
    (answer-question c1 5 2 :option-index 1 :text "yes")
    (let ((msg (json-parse (cdr (mock-transport-pop-sent tr1)))))
      (check-equal "question.answer" (jget msg "type"))
      (check-equal 5 (jget msg "prompt_id"))
      (check-equal 2 (jget msg "prompt_epoch"))
      (check-equal 1 (jget msg "option_index"))
      (check-equal "yes" (jget msg "text")))
    (client-disconnect c1)))

;;; ============================================================================
;;; Session identity and activity timestamps
;;; ============================================================================

(deftest test-agent-session-identity
  (let* ((tr (make-mock-transport :auto-open-p t :subprotocol +ws-subprotocol-v2+))
         (c (make-client :transport tr :protocol :v2))
         (fleet (client-fleet c)))
    (client-connect c)
    (client-poll c 100)
    (unwind-protect
         (progn
           (client-handle-text-message
            c (json-stringify
               (jhash "type" "welcome" "protocol" "side2.v2" "peer_id" "hub"
                      "daemon_id" "1" "epoch" "10" "cursor" "5"
                      "terminals" (vector (jhash "session_id" "7" "harness" "codex"
                                                 "external_session_id" "thread-a")
                                          (jhash "session_id" "8" "harness" "shell")))))
           (let ((s (fleet-find-session fleet 7 :peer-id "hub")))
             (check-equal "thread-a" (session-external-id s))
             (check-equal "" (session-external-id (fleet-find-session fleet 8 :peer-id "hub")))
             (flet ((update (&rest attrs)
                      (cl-side2::%upsert-session fleet (apply #'jhash "session_id" "7" attrs) "hub")))
               (update "unread" :true)
               (check-equal "thread-a" (session-external-id s))
               (update "harness" "claude")
               (check-equal "" (session-external-id s))
               (update "agent" (jhash "harness" "agy" "external_session_id" "conversation-b"))
               (check-equal "conversation-b" (session-external-id s))
               (update "external_session_id" "")
               (check-equal "" (session-external-id s))
               (update "agent_harness" "claude" "agent_external_session_id" "chat-c")
               (check-equal "claude" (session-harness s))
               (check-equal "chat-c" (session-external-id s))
               (update "harness" "nanocoder" "agent_state" "working")
               (update "unread" :true)
               (check-equal "nanocoder" (session-harness s))
               (check-equal "" (session-external-id s))
               (update "harness" "" "agent_state" "unknown")
               (check-equal "shell" (session-harness s))
               (update "agent" (jhash "harness" "claude" "external_session_id" "new"))
               (update "agent" (jhash "harness" ""))
               (check-equal "shell" (session-harness s))
               (check-equal "" (session-external-id s)))))
      (client-disconnect c))))

(deftest test-session-activity-timestamps
  ;; Exported accessors carry real function docstrings and default to NIL
  (check (stringp (documentation 'session-created-at-ms 'function)))
  (check (plusp (length (documentation 'session-created-at-ms 'function))))
  (check (stringp (documentation 'session-last-activity-ms 'function)))
  (check (plusp (length (documentation 'session-last-activity-ms 'function))))
  (let ((fresh (make-instance 'side2-session :session-id 1)))
    (check (null (session-created-at-ms fresh)))
    (check (null (session-last-activity-ms fresh))))

  ;; Welcome snapshot with both populated timestamps and an older peer omitting them
  (let* ((tr (make-mock-transport :auto-open-p t :subprotocol +ws-subprotocol-v2+))
         (c (make-client :transport tr :protocol :v2))
         (fleet (client-fleet c)))
    (client-connect c)
    (client-poll c 100)
    (client-handle-text-message
     c
     (json-stringify
      (jhash "type" "welcome"
             "protocol" "side2.v2"
             "peer_id" "workstation"
             "daemon_id" "1"
             "epoch" "10"
             "cursor" "5"
             "terminals"
             (vector
              (jhash "session_id" "101" "cols" 80 "rows" 24 "alive" :true
                     "created_at_ms" 1700000001000
                     "last_activity_ms" 1700000002500)
              (jhash "session_id" "102" "peer_id" "legacy-peer"
                     "cols" 80 "rows" 24 "alive" :true)))))
    (let ((s101 (fleet-find-session fleet 101 :peer-id "workstation"))
          (s102 (fleet-find-session fleet 102 :peer-id "legacy-peer")))
      (check s101)
      (check-equal 1700000001000 (session-created-at-ms s101))
      (check-equal 1700000002500 (session-last-activity-ms s101))
      ;; Older peer omitting timestamp fields leaves them NIL
      (check s102)
      (check (null (session-created-at-ms s102)))
      (check (null (session-last-activity-ms s102))))

    ;; terminal.status delta advances last_activity_ms without changing created_at_ms
    (client-handle-text-message
     c
     (json-stringify
      (jhash "type" "event" "event" "terminal.status"
             "epoch" "10" "cursor" "6" "host" "workstation"
             "payload" (jhash "session_id" "101"
                              "agent_state" "working"
                              "created_at_ms" 1700000001000
                              "last_activity_ms" 1700000009000))))
    (let ((s101 (fleet-find-session fleet 101 :peer-id "workstation")))
      (check-equal 1700000001000 (session-created-at-ms s101))
      (check-equal 1700000009000 (session-last-activity-ms s101)))

    ;; Partial terminal.status omitting timestamps preserves existing non-NIL values
    (client-handle-text-message
     c
     (json-stringify
      (jhash "type" "event" "event" "terminal.status"
             "epoch" "10" "cursor" "7" "host" "workstation"
             "payload" (jhash "session_id" "101" "unread" :true))))
    (let ((s101 (fleet-find-session fleet 101 :peer-id "workstation")))
      (check (session-unread s101))
      (check-equal 1700000001000 (session-created-at-ms s101))
      (check-equal 1700000009000 (session-last-activity-ms s101)))

    ;; Out-of-order / stale or invalid (:null, 0, negative) timestamps never regress or clobber
    (client-handle-text-message
     c
     (json-stringify
      (jhash "type" "event" "event" "terminal.status"
             "epoch" "10" "cursor" "8" "host" "workstation"
             "payload" (jhash "session_id" "101"
                              "created_at_ms" :null
                              "last_activity_ms" 1700000003000))))
    (client-handle-text-message
     c
     (json-stringify
      (jhash "type" "event" "event" "terminal.status"
             "epoch" "10" "cursor" "9" "host" "workstation"
             "payload" (jhash "session_id" "101"
                              "created_at_ms" 0
                              "last_activity_ms" -5))))
    (let ((s101 (fleet-find-session fleet 101 :peer-id "workstation")))
      (check-equal 1700000001000 (session-created-at-ms s101))
      (check-equal 1700000009000 (session-last-activity-ms s101)))

    ;; terminal.created initializes timestamps (including string-encoded epoch ms)
    (client-handle-text-message
     c
     (json-stringify
      (jhash "type" "event" "event" "terminal.created"
             "epoch" "10" "cursor" "10" "host" "workstation"
             "payload" (jhash "session_id" "103"
                              "created_at_ms" "1700000010000"
                              "last_activity_ms" "1700000010000"))))
    (let ((s103 (fleet-find-session fleet 103 :peer-id "workstation")))
      (check s103)
      (check-equal 1700000010000 (session-created-at-ms s103))
      (check-equal 1700000010000 (session-last-activity-ms s103)))

    ;; terminal.list response updates timestamps and preserves NIL for older peers
    (let ((req-id (list-terminals c :peer-id "workstation")))
      (mock-transport-pop-sent tr)
      (client-handle-text-message
       c
       (json-stringify
        (jhash "type" "response" "id" req-id "ok" :true
               "payload"
               (jhash "host" "workstation"
                      "terminals"
                      (vector
                       (jhash "session_id" "101" "alive" :true
                              "created_at_ms" 1700000001000
                              "last_activity_ms" 1700000015000)
                       (jhash "session_id" "103" "alive" :true)
                       (jhash "session_id" "104" "alive" :true)))))))
    (let ((s101 (fleet-find-session fleet 101 :peer-id "workstation"))
          (s103 (fleet-find-session fleet 103 :peer-id "workstation"))
          (s104 (fleet-find-session fleet 104 :peer-id "workstation")))
      (check-equal 1700000015000 (session-last-activity-ms s101))
      ;; s103 omitted timestamps in partial/older list -> preserves previous values
      (check-equal 1700000010000 (session-created-at-ms s103))
      (check-equal 1700000010000 (session-last-activity-ms s103))
      ;; New session s104 without timestamps stays NIL
      (check (null (session-created-at-ms s104)))
      (check (null (session-last-activity-ms s104))))

    ;; terminal.exited and terminal.removed carry last_activity_ms onto session & tombstone
    (client-handle-text-message
     c
     (json-stringify
      (jhash "type" "event" "event" "terminal.exited"
             "epoch" "10" "cursor" "11" "host" "workstation"
             "payload" (jhash "session_id" "101" "exit_status" 0
                              "created_at_ms" 1700000001000
                              "last_activity_ms" 1700000020000))))
    (let ((s101 (fleet-find-session fleet 101 :peer-id "workstation")))
      (check-equal :exited (session-lifecycle s101))
      (check-equal 1700000020000 (session-last-activity-ms s101)))
    (client-handle-text-message
     c
     (json-stringify
      (jhash "type" "event" "event" "terminal.removed"
             "epoch" "10" "cursor" "12" "host" "workstation"
             "payload" (jhash "session_id" "101" "exit_status" 0
                              "created_at_ms" 1700000001000
                              "last_activity_ms" 1700000025000))))
    (let ((tomb (fleet-find-session fleet 101 :peer-id "workstation" :include-removed t)))
      (check tomb)
      (check-equal :removed (session-lifecycle tomb))
      (check-equal 1700000001000 (session-created-at-ms tomb))
      (check-equal 1700000025000 (session-last-activity-ms tomb)))

    ;; resume replay applies timestamped delta events
    (let ((rid (send-resume c)))
      (mock-transport-pop-sent tr)
      (client-handle-text-message
       c
       (json-stringify
        (jhash "type" "response" "id" rid "ok" :true
               "payload"
               (jhash "resync_required" :false
                      "epoch" "10"
                      "cursor" "13"
                      "events"
                      (vector
                       (jhash "type" "event" "event" "terminal.status"
                              "epoch" "10" "cursor" "13" "host" "workstation"
                              "payload" (jhash "session_id" "103"
                                               "created_at_ms" 1700000010000
                                               "last_activity_ms" 1700000030000))))))))
    (let ((s103 (fleet-find-session fleet 103 :peer-id "workstation")))
      (check-equal 1700000010000 (session-created-at-ms s103))
      (check-equal 1700000030000 (session-last-activity-ms s103)))
    (client-disconnect c)))

(defun run-all-tests ()
  (setf *pass-count* 0 *fail-count* 0)
  (format t "~&=== cl-side2 Pure-CL Test Suite ===~%")
  (test-daemon-streams-and-lifecycle)
  (test-desktop-protocol)
  (test-pending-request-upgrade)
  (test-request-completion-and-timeouts)
  (test-resume-projects-ordered-events)
  (test-headless-review-negotiation)
  (test-bound-fleet-projection)
  (test-json-roundtrip-and-u64-ids)
  (test-workspace-text-decoding)
  (test-ws-handshake-and-accept)
  (test-ws-masking-fragmentation-control-and-bounds)
  (test-ws-prng-zero-syscall-masking)
  (test-ws-ping-empty-and-generic-vector)
  (test-s2f2-binary-frame-snapshot-diff-and-bounds)
  (test-s2f2-zero-string-decode-and-utf8)
  (test-v2-reducer-lifecycle-transcript-resync-and-correlation)
  (test-multihost-v2-non-clobbering-and-binary-routing)
  (test-v1-phone-protocol-compatibility)
  (test-prompt-v2-model-parsing)
  (test-answer-question-v2-encoding-and-roundtrip)
  (test-agent-session-identity)
  (test-session-activity-timestamps)
  (test-reconnect-backoff-and-healthy-reset)
  (test-transcript-window)
  (test-stream-send-queue)
  (test-backpressure-and-transcript-epoch-reset)
  (test-flat-shells-legacy-split-skip-and-shell-rpcs)
  (test-stream-readiness-and-deadlines)
  (test-stream-handshake-failure)
  (test-ws-unix-transport-end-to-end)
  (test-ws-protected-endpoints)
  (test-ws-tcp-fail-closed-tls-and-happy-eyeballs)
  (format t "~&~%Summary: ~D passed, ~D failed~%" *pass-count* *fail-count*)
  (when (> *fail-count* 0)
    (sb-ext:exit :code 1)))

(run-all-tests)
