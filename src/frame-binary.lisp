;;;; frame-binary.lisp — side2.v2 "S2F2" binary terminal grid frame codec & preallocated side2-grid
;;;;
;;;; Wire layout ("S2F2", little-endian):
;;;;   Header (32 bytes):
;;;;     [0..3]   magic[4]        = "S2F2" (#x53 #x32 #x46 #x32)
;;;;     [4]      u8 flags        (bit0=snapshot, bit1=alt_screen, bit2=cursor_visible, bit3=trailing u64 stream ID)
;;;;     [5]      u8 cursor_style
;;;;     [6..7]   u16 cols
;;;;     [8..9]   u16 rows
;;;;     [10..11] u16 cursor_x
;;;;     [12..13] u16 cursor_y
;;;;     [14..15] u16 dirty_row_count
;;;;     [16..23] u64 session_id
;;;;     [24..31] u64 generation
;;;;   Followed by dirty_row_count rows:
;;;;     u16 row_y
;;;;     u16 run_count
;;;;     Followed by run_count runs:
;;;;       u8 fg_tag, fg_r_or_idx, fg_g, fg_b
;;;;       u8 bg_tag, bg_r_or_idx, bg_g, bg_b
;;;;       u8 attrs, underline, wide, reserved
;;;;       u16 repeat_or_len
;;;;       u16 text_bytes
;;;;       u8[text_bytes] UTF-8 bytes (when text_bytes == 0: repeat_or_len spaces of this style)

(in-package #:cl-side2)

(defconstant +s2f2-flag-snapshot+       #x01)
(defconstant +s2f2-flag-alt-screen+     #x02)
(defconstant +s2f2-flag-cursor-visible+ #x04)

(defparameter *max-grid-cols* 1000)
(defparameter *max-grid-rows* 1000)
(defparameter *max-grid-cells* 500000)
(defparameter *max-runs-per-row* 2048)

;;; ============================================================================
;;; Preallocated Flat Typed-Array Terminal Grid (Zero Steady-State GC Churn)
;;; ============================================================================

(defclass side2-grid ()
  ((cols           :initarg :cols           :initform 0   :accessor grid-cols)
   (rows           :initarg :rows           :initform 0   :accessor grid-rows)
   (capacity       :initarg :capacity       :initform 0   :accessor grid-capacity)
   (cursor-x       :initarg :cursor-x       :initform 0   :accessor grid-cursor-x)
   (cursor-y       :initarg :cursor-y       :initform 0   :accessor grid-cursor-y)
   (cursor-visible :initarg :cursor-visible :initform t   :accessor grid-cursor-visible)
   (cursor-style   :initarg :cursor-style   :initform 0   :accessor grid-cursor-style)
   (alt-screen     :initarg :alt-screen     :initform nil :accessor grid-alt-screen)
   (generation     :initarg :generation     :initform 0   :accessor grid-generation)
   (session-id     :initarg :session-id     :initform 0   :accessor grid-session-id)
   (codepoints     :initarg :codepoints
                   :initform (make-array 0 :element-type '(unsigned-byte 32) :initial-element 32)
                   :accessor grid-codepoints)
   (fg             :initarg :fg
                   :initform (make-array 0 :element-type '(unsigned-byte 32) :initial-element 0)
                   :accessor grid-fg)
   (bg             :initarg :bg
                   :initform (make-array 0 :element-type '(unsigned-byte 32) :initial-element 0)
                   :accessor grid-bg)
   (style          :initarg :style
                   :initform (make-array 0 :element-type '(unsigned-byte 32) :initial-element 0)
                   :accessor grid-style)
   (dirty-rows     :initarg :dirty-rows
                   :initform (make-array 0 :element-type 'bit :initial-element 0)
                   :accessor grid-dirty-rows)))

(defun make-side2-grid (&key (cols 0) (rows 0) (session-id 0))
  "Create a SIDE2-GRID with preallocated flat typed arrays when COLS,ROWS > 0."
  (let ((g (make-instance 'side2-grid :session-id session-id)))
    (when (and (> cols 0) (> rows 0))
      (grid-ensure-size g cols rows))
    g))

(defun grid-ensure-size (grid cols rows)
  "Ensure GRID has flat cell storage for COLS x ROWS, reusing existing arrays when capacity suffices."
  (when (or (< cols 1) (> cols *max-grid-cols*)
            (< rows 1) (> rows *max-grid-rows*)
            (> (* cols rows) *max-grid-cells*))
    (error 'side2-protocol-error
           :reason (format nil "grid dimensions ~Dx~D exceed safe bounds" cols rows)))
  (let ((need (* cols rows))
        (resized (or (/= cols (grid-cols grid))
                     (/= rows (grid-rows grid)))))
    (when (> need (grid-capacity grid))
      (setf (grid-codepoints grid) (make-array need :element-type '(unsigned-byte 32) :initial-element 32)
            (grid-fg grid)         (make-array need :element-type '(unsigned-byte 32) :initial-element 0)
            (grid-bg grid)         (make-array need :element-type '(unsigned-byte 32) :initial-element 0)
            (grid-style grid)      (make-array need :element-type '(unsigned-byte 32) :initial-element 0)
            (grid-capacity grid)   need))
    (when (> rows (length (grid-dirty-rows grid)))
      (setf (grid-dirty-rows grid) (make-array rows :element-type 'bit :initial-element 0)))
    (setf (grid-cols grid) cols
          (grid-rows grid) rows)
    (when resized
      (grid-clear grid :mark-dirty t))
    grid))

(defun grid-clear-row (grid y)
  "Fill row Y of GRID with spaces (codepoint 32) and default style/colors."
  (let* ((cols (grid-cols grid))
         (start (* y cols))
         (end (+ start cols))
         (cps (grid-codepoints grid))
         (fg (grid-fg grid))
         (bg (grid-bg grid))
         (st (grid-style grid)))
    (declare (type (simple-array (unsigned-byte 32) (*)) cps fg bg st))
    (loop for i from start below end do
      (setf (aref cps i) 32
            (aref fg i) 0
            (aref bg i) 0
            (aref st i) 0))))

(defun grid-clear (grid &key (mark-dirty t))
  "Clear all active cells of GRID to spaces and default attributes without reallocating."
  (let* ((n (* (grid-cols grid) (grid-rows grid)))
         (cps (grid-codepoints grid))
         (fg (grid-fg grid))
         (bg (grid-bg grid))
         (st (grid-style grid))
         (dirty (grid-dirty-rows grid))
         (rows (grid-rows grid))
         (bit-val (if mark-dirty 1 0)))
    (declare (type (simple-array (unsigned-byte 32) (*)) cps fg bg st)
             (type simple-bit-vector dirty))
    (dotimes (i n)
      (setf (aref cps i) 32
            (aref fg i) 0
            (aref bg i) 0
            (aref st i) 0))
    (dotimes (r rows)
      (setf (sbit dirty r) bit-val)))
  grid)

(defun grid-mark-row-dirty (grid y)
  (when (and (>= y 0) (< y (grid-rows grid)))
    (setf (sbit (grid-dirty-rows grid) y) 1)))

(defun grid-row-dirty-p (grid y)
  (and (>= y 0) (< y (grid-rows grid)) (= (sbit (grid-dirty-rows grid) y) 1)))

(defun grid-clear-dirty (grid)
  (let ((dirty (grid-dirty-rows grid)))
    (declare (type simple-bit-vector dirty))
    (dotimes (i (length dirty))
      (setf (sbit dirty i) 0)))
  grid)

(defun grid-cell-index (grid x y)
  (+ (* y (grid-cols grid)) x))

(defun grid-row-text (grid y &key (trim-trailing t))
  "Extract row Y of GRID as a plain string (skipping wide-char continuation cells with cp=0)."
  (when (or (< y 0) (>= y (grid-rows grid)))
    (return-from grid-row-text ""))
  (let* ((cols (grid-cols grid))
         (start (* y cols))
         (cps (grid-codepoints grid))
         (s (with-output-to-string (out)
              (dotimes (x cols)
                (let ((cp (aref cps (+ start x))))
                  (when (> cp 0)
                    (write-char (code-char cp) out)))))))
    (if trim-trailing
        (string-right-trim '(#\Space) s)
        s)))

;;; ============================================================================
;;; Little-Endian Integer Helpers (32-bit & 64-bit Safe)
;;; ============================================================================

(declaim (inline %le-u16 %le-u64 %pack4))

(defun %le-u16 (buf off)
  (logior (aref buf off)
          (ash (aref buf (+ off 1)) 8)))

(defun %le-u64 (buf off)
  (let ((v 0))
    (dotimes (i 8)
      (setf v (logior v (ash (aref buf (+ off i)) (* i 8)))))
    v))

(defun %pack4 (a b c d)
  (logior (ash (logand a #xFF) 24)
          (ash (logand b #xFF) 16)
          (ash (logand c #xFF) 8)
          (logand d #xFF)))

(defun %put-le-u16 (buf off v)
  (setf (aref buf off) (ldb (byte 8 0) v)
        (aref buf (+ off 1)) (ldb (byte 8 8) v)))

(defun %put-le-u64 (buf off v)
  (dotimes (i 8)
    (setf (aref buf (+ off i)) (ldb (byte 8 (* i 8)) v))))

;;; ============================================================================
;;; UTF-8 Single Codepoint Decoder (for S2F2 runs, zero string allocation!)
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
         (error 'side2-protocol-error :close-code 1007 :reason "truncated 2-byte UTF-8 in S2F2"))
       (let ((b1 (aref buf (+ pos 1))))
         (unless (<= #x80 b1 #xBF)
           (error 'side2-protocol-error :close-code 1007 :reason "invalid 2-byte UTF-8 in S2F2"))
         (values (logior (ash (logand b0 #x1F) 6) (logand b1 #x3F))
                 (the fixnum (+ pos 2)))))
      ((<= #xE0 b0 #xEF)
       (when (>= (+ pos 2) end)
         (error 'side2-protocol-error :close-code 1007 :reason "truncated 3-byte UTF-8 in S2F2"))
       (let ((b1 (aref buf (+ pos 1)))
             (b2 (aref buf (+ pos 2))))
         (when (or (and (= b0 #xE0) (not (<= #xA0 b1 #xBF)))
                   (and (= b0 #xED) (not (<= #x80 b1 #x9F)))
                   (and (/= b0 #xE0) (/= b0 #xED) (not (<= #x80 b1 #xBF)))
                   (not (<= #x80 b2 #xBF)))
           (error 'side2-protocol-error :close-code 1007 :reason "invalid 3-byte UTF-8 in S2F2"))
         (values (logior (ash (logand b0 #x0F) 12)
                         (ash (logand b1 #x3F) 6)
                         (logand b2 #x3F))
                 (the fixnum (+ pos 3)))))
      ((<= #xF0 b0 #xF4)
       (when (>= (+ pos 3) end)
         (error 'side2-protocol-error :close-code 1007 :reason "truncated 4-byte UTF-8 in S2F2"))
       (let ((b1 (aref buf (+ pos 1)))
             (b2 (aref buf (+ pos 2)))
             (b3 (aref buf (+ pos 3))))
         (when (or (and (= b0 #xF0) (not (<= #x90 b1 #xBF)))
                   (and (= b0 #xF4) (not (<= #x80 b1 #x8F)))
                   (and (<= #xF1 b0 #xF3) (not (<= #x80 b1 #xBF)))
                   (not (<= #x80 b2 #xBF))
                   (not (<= #x80 b3 #xBF)))
           (error 'side2-protocol-error :close-code 1007 :reason "invalid 4-byte UTF-8 in S2F2"))
         (values (logior (ash (logand b0 #x07) 18)
                         (ash (logand b1 #x3F) 12)
                         (ash (logand b2 #x3F) 6)
                         (logand b3 #x3F))
                 (the fixnum (+ pos 4)))))
      (t
       (error 'side2-protocol-error :close-code 1007 :reason "invalid UTF-8 lead byte in S2F2")))))

;;; ============================================================================
;;; S2F2 Binary Frame Decoder (Validate-Before-Allocate!)
;;; ============================================================================

(defun %validate-s2f2-body (octets start end cols rows dirty-row-count)
  "Validate all row and run headers/lengths in OCTETS[START..END) BEFORE allocating or mutating grid."
  (let ((pos start))
    (dotimes (r dirty-row-count)
      (when (> (+ pos 4) end)
        (error 'side2-protocol-error :reason "S2F2 truncated row header"))
      (let ((row-y (%le-u16 octets pos))
            (run-count (%le-u16 octets (+ pos 2))))
        (incf pos 4)
        (when (>= row-y rows)
          (error 'side2-protocol-error
                 :reason (format nil "S2F2 row_y ~D out of bounds (rows=~D)" row-y rows)))
        (when (> run-count (max *max-runs-per-row* (* 2 cols)))
          (error 'side2-protocol-error
                 :reason (format nil "S2F2 run_count ~D exceeds bound" run-count)))
        (dotimes (k run-count)
          (when (> (+ pos 16) end)
            (error 'side2-protocol-error :reason "S2F2 truncated run header"))
          (let ((repeat-or-len (%le-u16 octets (+ pos 12)))
                (text-bytes (%le-u16 octets (+ pos 14))))
            (incf pos 16)
            (when (and (zerop text-bytes) (> repeat-or-len cols))
              (error 'side2-protocol-error
                     :reason (format nil "S2F2 blank repeat ~D exceeds cols ~D" repeat-or-len cols)))
            (when (> (+ pos text-bytes) end)
              (error 'side2-protocol-error
                     :reason (format nil "S2F2 run text_bytes ~D exceeds frame length" text-bytes)))
            (when (> text-bytes 0)
              (unless (utf8-valid-p octets :start pos :end (+ pos text-bytes))
                (error 'side2-protocol-error
                       :close-code 1007
                       :reason "S2F2 run contains invalid UTF-8")))
            (incf pos text-bytes)))))
    pos))

(defun decode-s2f2-frame (octets &optional grid)
  "Decode an S2F2 binary WebSocket terminal frame into GRID (creating one if NIL).
Validates header and all row/run bounds BEFORE allocating or mutating GRID.
Returns (values grid snapshot-p session-id generation)."
  (let ((len (length octets)))
    (when (< len 32)
      (error 'side2-protocol-error
             :reason (format nil "S2F2 frame too short (~D bytes, need >= 32)" len)))
    (unless (and (= (aref octets 0) #x53) ; S
                 (= (aref octets 1) #x32) ; 2
                 (= (aref octets 2) #x46) ; F
                 (= (aref octets 3) #x32)) ; 2
      (error 'side2-protocol-error :reason "invalid S2F2 magic bytes"))
    (let* ((flags (aref octets 4))
           (snapshot-p (logtest flags +s2f2-flag-snapshot+))
           (alt-screen-p (logtest flags +s2f2-flag-alt-screen+))
           (cursor-vis-p (logtest flags +s2f2-flag-cursor-visible+))
           (cursor-style (aref octets 5))
           (cols (%le-u16 octets 6))
           (rows (%le-u16 octets 8))
           (cursor-x (%le-u16 octets 10))
           (cursor-y (%le-u16 octets 12))
           (dirty-row-count (%le-u16 octets 14))
           (session-id (%le-u64 octets 16))
           (generation (%le-u64 octets 24)))
      (when (logbitp 3 flags)
        (when (< len 40)
          (error 'side2-protocol-error :reason "S2F2 stream ID missing"))
        (decf len 8))
      ;; Validate header bounds BEFORE allocating anything!
      (when (or (< cols 1) (> cols *max-grid-cols*)
                (< rows 1) (> rows *max-grid-rows*)
                (> (* cols rows) *max-grid-cells*))
        (error 'side2-protocol-error
               :reason (format nil "S2F2 dimensions ~Dx~D out of bounds" cols rows)))
      (when (> dirty-row-count rows)
        (error 'side2-protocol-error
               :reason (format nil "S2F2 dirty_row_count ~D exceeds rows ~D" dirty-row-count rows)))
      ;; Validate full body BEFORE allocating or mutating GRID
      (%validate-s2f2-body octets 32 len cols rows dirty-row-count)
      ;; Now safe to allocate/reuse grid and apply
      (let ((g (or grid (make-side2-grid :cols cols :rows rows :session-id session-id))))
        (grid-ensure-size g cols rows)
        (when snapshot-p
          (grid-clear g :mark-dirty t))
        (setf (grid-cursor-x g) cursor-x
              (grid-cursor-y g) cursor-y
              (grid-cursor-visible g) cursor-vis-p
              (grid-cursor-style g) cursor-style
              (grid-alt-screen g) alt-screen-p
              (grid-session-id g) session-id
              (grid-generation g) generation)
        (let ((cps (grid-codepoints g))
              (fg-arr (grid-fg g))
              (bg-arr (grid-bg g))
              (st-arr (grid-style g))
              (pos 32))
          (declare (type (simple-array (unsigned-byte 32) (*)) cps fg-arr bg-arr st-arr))
          (dotimes (r dirty-row-count)
            (let* ((row-y (%le-u16 octets pos))
                   (run-count (%le-u16 octets (+ pos 2)))
                   (row-base (* row-y cols))
                   (col 0))
              (incf pos 4)
              (grid-clear-row g row-y)
              (grid-mark-row-dirty g row-y)
              (dotimes (k run-count)
                (let* ((fg-packed (%pack4 (aref octets pos)
                                          (aref octets (+ pos 1))
                                          (aref octets (+ pos 2))
                                          (aref octets (+ pos 3))))
                       (bg-packed (%pack4 (aref octets (+ pos 4))
                                          (aref octets (+ pos 5))
                                          (aref octets (+ pos 6))
                                          (aref octets (+ pos 7))))
                       (attrs (aref octets (+ pos 8)))
                       (underline (aref octets (+ pos 9)))
                       (wide (aref octets (+ pos 10)))
                       (reserved (aref octets (+ pos 11)))
                       (st-packed (logior attrs
                                          (ash underline 8)
                                          (ash wide 16)
                                          (ash reserved 24)))
                       (repeat-or-len (%le-u16 octets (+ pos 12)))
                       (text-bytes (%le-u16 octets (+ pos 14))))
                  (incf pos 16)
                  (if (zerop text-bytes)
                      ;; Repeat spaces of this style
                      (dotimes (n repeat-or-len)
                        (when (< col cols)
                          (let ((idx (+ row-base col)))
                            (setf (aref cps idx) (if (= wide 2) 0 32)
                                  (aref fg-arr idx) fg-packed
                                  (aref bg-arr idx) bg-packed
                                  (aref st-arr idx) st-packed)
                            (incf col))))
                      ;; Decode UTF-8 codepoints directly into flat cell arrays
                      (let ((text-end (+ pos text-bytes))
                            (tpos pos))
                        (loop while (< tpos text-end) do
                          (multiple-value-bind (cp next-pos)
                              (%decode-utf8-codepoint octets tpos text-end)
                            (setf tpos next-pos)
                            ;; A scalar-only grid cannot draw combining marks,
                            ;; but they must not displace subsequent cells.
                            (when (and (< col cols)
                                       (not (or (<= #x300 cp #x36f) (<= #x1ab0 cp #x1aff)
                                                (<= #x1dc0 cp #x1dff) (<= #x20d0 cp #x20ff)
                                                (<= #xfe00 cp #xfe0f) (<= #xfe20 cp #xfe2f)
                                                (<= #xe0100 cp #xe01ef))))
                              (let ((idx (+ row-base col)))
                                (setf (aref cps idx) cp
                                      (aref fg-arr idx) fg-packed
                                      (aref bg-arr idx) bg-packed
                                      (aref st-arr idx) st-packed)
                                (incf col)
                                ;; Only older senders omit the explicit wide=2 run.
                                (when (and (= wide 1) (< col cols)
                                           (not (and (< (1+ k) run-count)
                                                     (= 2 (aref octets (+ text-end 10))))))
                                  (let ((idx2 (+ row-base col)))
                                    (setf (aref cps idx2) 0
                                          (aref fg-arr idx2) fg-packed
                                          (aref bg-arr idx2) bg-packed
                                          (aref st-arr idx2) (logior (logand st-packed #xff00ffff) #x20000))
                                    (incf col)))))))
                        (setf pos text-end))))))))
        (values g snapshot-p session-id generation)))))

;;; ============================================================================
;;; S2F2 Binary Frame Encoder (for tests, fixtures, and mock servers)
;;; ============================================================================

(defun encode-s2f2-frame (&key (snapshot t)
                               (alt-screen nil)
                               (cursor-visible t)
                               (cursor-style 0)
                               (cols 80)
                               (rows 24)
                               (cursor-x 0)
                               (cursor-y 0)
                               (session-id 1)
                               (generation 1)
                               dirty-rows)
  "Encode an S2F2 binary frame.
DIRTY-ROWS is a list of (ROW-Y . RUNS) where each run is a plist:
  (:fg-tag 0 :fg-r 0 :fg-g 0 :fg-b 0 :bg-tag 0 :bg-r 0 :bg-g 0 :bg-b 0
   :attrs 0 :underline 0 :wide 0 :reserved 0 :repeat 0 :text \"...\")."
  (let* ((flags (logior (if snapshot +s2f2-flag-snapshot+ 0)
                        (if alt-screen +s2f2-flag-alt-screen+ 0)
                        (if cursor-visible +s2f2-flag-cursor-visible+ 0)))
         (chunks nil)
         (hdr (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref hdr 0) #x53
          (aref hdr 1) #x32
          (aref hdr 2) #x46
          (aref hdr 3) #x32
          (aref hdr 4) flags
          (aref hdr 5) (logand cursor-style #xFF))
    (%put-le-u16 hdr 6 cols)
    (%put-le-u16 hdr 8 rows)
    (%put-le-u16 hdr 10 cursor-x)
    (%put-le-u16 hdr 12 cursor-y)
    (%put-le-u16 hdr 14 (length dirty-rows))
    (%put-le-u64 hdr 16 session-id)
    (%put-le-u64 hdr 24 generation)
    (push hdr chunks)
    (dolist (row-spec dirty-rows)
      (let* ((row-y (car row-spec))
             (runs (cdr row-spec))
             (rhdr (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
        (%put-le-u16 rhdr 0 row-y)
        (%put-le-u16 rhdr 2 (length runs))
        (push rhdr chunks)
        (dolist (run runs)
          (let* ((text (getf run :text))
                 (tbytes (if (and (stringp text) (> (length text) 0))
                             (string-to-utf8-octets text)
                             (make-array 0 :element-type '(unsigned-byte 8))))
                 (tb-len (length tbytes))
                 (rep (or (getf run :repeat) (if (zerop tb-len) 0 (length text))))
                 (rbuf (make-array (+ 16 tb-len) :element-type '(unsigned-byte 8) :initial-element 0)))
            (setf (aref rbuf 0) (or (getf run :fg-tag) 0)
                  (aref rbuf 1) (or (getf run :fg-r) 0)
                  (aref rbuf 2) (or (getf run :fg-g) 0)
                  (aref rbuf 3) (or (getf run :fg-b) 0)
                  (aref rbuf 4) (or (getf run :bg-tag) 0)
                  (aref rbuf 5) (or (getf run :bg-r) 0)
                  (aref rbuf 6) (or (getf run :bg-g) 0)
                  (aref rbuf 7) (or (getf run :bg-b) 0)
                  (aref rbuf 8) (or (getf run :attrs) 0)
                  (aref rbuf 9) (or (getf run :underline) 0)
                  (aref rbuf 10) (or (getf run :wide) 0)
                  (aref rbuf 11) (or (getf run :reserved) 0))
            (%put-le-u16 rbuf 12 rep)
            (%put-le-u16 rbuf 14 tb-len)
            (when (> tb-len 0)
              (replace rbuf tbytes :start1 16))
            (push rbuf chunks)))))
    (let* ((ordered (nreverse chunks))
           (total (reduce #'+ ordered :key #'length))
           (out (make-array total :element-type '(unsigned-byte 8)))
           (off 0))
      (dolist (c ordered)
        (replace out c :start1 off)
        (incf off (length c)))
      out)))

;;; ============================================================================
;;; JSON Terminal Frame Application (for side2.phone.v1 & JSON side2.v2 frames)
;;; ============================================================================

(defun %parse-json-color (val)
  "Encode a v1/v2 JSON fg/bg color (NIL, palette index 0-255, or \"#rrggbb\") into packed u32."
  (cond
    ((or (null val) (eq val :null)) 0)
    ((integerp val) (%pack4 1 (logand val #xFF) 0 0))
    ((and (stringp val) (= (length val) 7) (char= (char val 0) #\#))
     (let ((r (ignore-errors (parse-integer val :start 1 :end 3 :radix 16)))
           (g (ignore-errors (parse-integer val :start 3 :end 5 :radix 16)))
           (b (ignore-errors (parse-integer val :start 5 :end 7 :radix 16))))
       (if (and r g b)
           (%pack4 2 r g b)
           0)))
    (t 0)))

(defun apply-json-terminal-frame (grid msg &key is-snapshot)
  "Apply a JSON terminal.snapshot / terminal.diff / terminal.frame object MSG onto SIDE2-GRID."
  (let* ((cols (or (jget msg "cols") (grid-cols grid)))
         (rows (or (jget msg "rows") (grid-rows grid)))
         (cur (jget msg "cursor"))
         (lines (jget msg "lines"))
         (gen (jget msg "generation"))
         (sid (jget msg "session_id"))
         (active-scr (jget msg "active_screen")))
    (when (and (integerp cols) (integerp rows) (> cols 0) (> rows 0))
      (grid-ensure-size grid cols rows)
      (when is-snapshot
        (grid-clear grid :mark-dirty t)))
    (when gen
      (setf (grid-generation grid) (parse-u64-id gen)))
    (when sid
      (setf (grid-session-id grid) (parse-u64-id sid)))
    (when (integerp active-scr)
      (setf (grid-alt-screen grid) (/= active-scr 0)))
    (when (hash-table-p cur)
      (when (integerp (jget cur "x")) (setf (grid-cursor-x grid) (jget cur "x")))
      (when (integerp (jget cur "y")) (setf (grid-cursor-y grid) (jget cur "y")))
      (multiple-value-bind (vis found) (gethash "visible" cur)
        (when found (setf (grid-cursor-visible grid) (jtruthy vis))))
      (when (integerp (jget cur "style")) (setf (grid-cursor-style grid) (jget cur "style"))))
    (when (and (vectorp lines) (> (grid-cols grid) 0) (> (grid-rows grid) 0))
      (let ((gcols (grid-cols grid))
            (grows (grid-rows grid))
            (cps (grid-codepoints grid))
            (fg-arr (grid-fg grid))
            (bg-arr (grid-bg grid))
            (st-arr (grid-style grid)))
        (loop for line across lines do
          (when (hash-table-p line)
            (let ((y (jget line "y" -1))
                  (runs (jget line "runs"))
                  (txt (jget line "text")))
              (when (and (integerp y) (>= y 0) (< y grows))
                (grid-clear-row grid y)
                (grid-mark-row-dirty grid y)
                (let ((base (* y gcols))
                      (col 0))
                  (cond
                    ((and (vectorp runs) (> (length runs) 0))
                     (loop for run across runs do
                       (when (hash-table-p run)
                         (let ((rt (or (jget run "t") ""))
                               (fg (%parse-json-color (jget run "fg")))
                               (bg (%parse-json-color (jget run "bg")))
                               (st (logior (logand (or (jget run "a") 0) #xFF)
                                           (ash (logand (or (jget run "u") 0) #xFF) 8))))
                           (when (stringp rt)
                             (loop for ch across rt do
                               (when (< col gcols)
                                 (let ((idx (+ base col)))
                                   (setf (aref cps idx) (char-code ch)
                                         (aref fg-arr idx) fg
                                         (aref bg-arr idx) bg
                                         (aref st-arr idx) st)
                                   (incf col)))))))))
                    ((and (stringp txt) (> (length txt) 0))
                     (loop for ch across txt do
                       (when (< col gcols)
                         (let ((idx (+ base col)))
                           (setf (aref cps idx) (char-code ch)
                                 (aref fg-arr idx) 0
                                 (aref bg-arr idx) 0
                                 (aref st-arr idx) 0)
                           (incf col)))))))))))))
    grid))
