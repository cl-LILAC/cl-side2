;;;; client.lisp — Deterministic reducer & client for BOTH side2.v2 and side2.phone.v1
;;;;
;;;; Guarantees:
;;;; - Supports both side2.v2 and side2.phone.v1 envelopes cleanly.
;;;; - Request correlation matches exact string/integer IDs, discards late replies from
;;;;   older conn-generation, and fails all in-flight requests on disconnect (marking
;;;;   non-idempotent writes :outcome-unknown — NEVER silently replaying writes!).
;;;; - Transcript upsert reducer enforces (uid, display-pos, rev) monotonic revision ordering
;;;;   and epoch/cursor tracking so late running->complete updates revise earlier entries
;;;;   without older revisions ever overwriting newer ones.
;;;; - Per-session draft retention keyed by stable (peer-id . session-id) survives reconnects.

(in-package #:cl-side2)

;;; ============================================================================
;;; Pending Request Record & Client Class
;;; ============================================================================

(defstruct (pending-request (:constructor make-pending-request))
  (id nil)
  (method "" :type string)
  (peer-id nil)
  (conn-generation 0 :type integer)
  (non-idempotent-p nil)
  (on-success nil)
  (on-error nil)
  (context nil))

;; Preserve the layout of records already owned by a running Workbench.
;; New requests carry their own deadline. A live reload can upgrade the
;; original records in place in the pending table without resending them.
(defstruct (timed-request (:include pending-request))
  (deadline-ms 0 :type integer))

(defclass side2-client ()
  ((fleet            :initarg :fleet            :initform (make-instance 'side2-fleet) :accessor client-fleet)
   (transport        :initarg :transport        :initform nil  :accessor client-transport)
   (single-peer-p    :initarg :single-peer-p :initform nil :reader single-peer-p)
   (target-peer      :initarg :target-peer :initform nil :reader client-target-peer
                     :documentation "Peer bound to this client, or NIL for the hub.")
   (desktop-p        :initform nil :accessor client-desktop-p
                     :documentation "Whether the daemon advertises local desktop operations.")
   (buffer-review-p  :initform t :accessor client-buffer-review-p
                     :documentation "Whether the daemon offers legacy buffer review. Older desktops omit the flag.")
   (protocol         :initarg :protocol         :initform :v2  :accessor client-protocol) ; :v2 or :v1
   (connected-p      :initarg :connected-p      :initform nil  :accessor client-connected-p)
   (conn-generation  :initarg :conn-generation  :initform 0    :accessor client-conn-generation)
   (next-req-id      :initarg :next-req-id      :initform 1    :accessor client-next-req-id)
   (request-timeout-ms :initarg :request-timeout-ms :initform 30000 :reader client-request-timeout-ms)
   (pending-reqs     :initarg :pending-reqs     :initform (make-hash-table :test #'equal) :accessor client-pending-reqs)
   (drafts           :initarg :drafts           :initform (make-hash-table :test #'equal) :accessor client-drafts)
   (managed-streams-p :initform nil :accessor managed-streams-p)
   (stream-ids-p :initform nil :accessor client-stream-ids-p)
   (streams :initform (make-hash-table) :reader client-streams)
   (attached-session :initarg :attached-session :initform nil  :accessor client-attached-session)
   (needs-resync-p   :initarg :needs-resync-p   :initform nil  :accessor client-needs-resync-p)
   (resync-reason    :initarg :resync-reason    :initform nil  :accessor client-resync-reason)
   (event-hook       :initarg :event-hook       :initform nil  :accessor client-event-hook)
   (backoff          :initarg :backoff          :initform (make-reconnect-backoff) :accessor client-backoff)))

(defmethod update-instance-for-redefined-class :after
    ((client side2-client) added removed previous &rest initargs)
  (declare (ignore removed previous initargs))
  (when (member 'request-timeout-ms added)
    (let ((table (client-pending-reqs client))
          (due (+ (monotonic-ms) (client-request-timeout-ms client))))
      (maphash
       (lambda (key req)
         (unless (timed-request-p req)
           (setf (gethash key table)
                 (make-timed-request
                  :id (pending-request-id req) :method (pending-request-method req)
                  :peer-id (pending-request-peer-id req)
                  :conn-generation (pending-request-conn-generation req)
                  :non-idempotent-p (pending-request-non-idempotent-p req)
                  :on-success (pending-request-on-success req)
                  :on-error (pending-request-on-error req)
                  :context (pending-request-context req) :deadline-ms due))))
       table))))

(defun make-client (&key transport (protocol :v2) event-hook backoff target-peer single-peer-p
                         (request-timeout-ms 30000))
  "Create a SIDE2-CLIENT with an explicit runtime TRANSPORT (or NIL for pure reducer use)."
  (check-type request-timeout-ms (integer 1 *))
  (make-instance 'side2-client
                 :request-timeout-ms request-timeout-ms
                 :transport transport
                 :single-peer-p (or single-peer-p target-peer)
                 :target-peer target-peer
                 :protocol protocol
                 :event-hook event-hook
                 :backoff (or backoff (make-reconnect-backoff))))

(defun client-on-event (client fn)
  "Register callback FN of (event-keyword payload) on CLIENT."
  (setf (client-event-hook client) fn))

(defun %emit-client-event (client kind payload)
  (let ((hook (client-event-hook client)))
    (when hook
      (handler-case (funcall hook kind payload)
        (error (condition)
          ;; A UI projection error cannot unwind a transport poll or re-enter
          ;; a request completion. Don't log arbitrary callback data.
          (unless (eq kind :callback-error)
            (%emit-client-event client :callback-error (list kind condition))))))))

(defun %complete-callback (client function value)
  (when function
    (handler-case (funcall function value)
      (error (condition)
        (%emit-client-event client :callback-error (list :completion condition))))))

(defun client-pending-count (client)
  (hash-table-count (client-pending-reqs client)))

;;; ============================================================================
;;; Per-Session Draft Retention (keyed by stable (peer-id . session-id))
;;; ============================================================================

(defun %draft-key (client session-id peer-id)
  (%entity-key (%fleet-resolve-peer (client-fleet client) peer-id) session-id))

(defun client-get-draft (client session-id &key peer-id)
  "Return the saved draft text for (PEER-ID, SESSION-ID), or \"\" if none."
  (or (gethash (%draft-key client session-id peer-id) (client-drafts client)) ""))

(defun client-set-draft (client session-id text &key peer-id)
  "Persist draft TEXT for (PEER-ID, SESSION-ID) across reconnects and workspace refreshes."
  (let ((k (%draft-key client session-id peer-id)))
    (if (and (stringp text) (> (length text) 0))
        (setf (gethash k (client-drafts client)) text)
        (remhash k (client-drafts client))))
  text)

(defun client-clear-draft (client session-id &key peer-id)
  (remhash (%draft-key client session-id peer-id) (client-drafts client))
  nil)

;;; ============================================================================
;;; Protocol ID Encoding & Normalization
;;; ============================================================================

(defun %req-id-key (id)
  "Normalize string or integer request ID to canonical string key for hash lookup."
  (cond
    ((stringp id) id)
    ((integerp id) (format nil "~D" id))
    (t (princ-to-string id))))

(defun %encode-wire-id (client id)
  "Encode uint64 ID as decimal string in side2.v2, or integer in side2.phone.v1."
  (let ((v (parse-u64-id id)))
    (if (eq (client-protocol client) :v2)
        (format nil "~D" v)
        v)))

(defun %jget-u64 (obj key &optional default)
  (let ((v (jget obj key :%missing)))
    (if (or (eq v :%missing) (null v) (eq v :null))
        default
        (parse-u64-id v))))

(defun %jget-timestamp-ms (obj key)
  "Parse optional positive Unix epoch millisecond timestamp KEY from JSON hash-table OBJ.
Returns (VALUES ms present-p); absent, :NULL, non-positive, or malformed values return (VALUES NIL NIL)."
  (when (hash-table-p obj)
    (multiple-value-bind (val found) (gethash key obj)
      (when (and found (not (null val)) (not (eq val :null)))
        (let ((parsed (cond
                        ((integerp val) val)
                        ((and (stringp val) (plusp (length val))
                              (every #'digit-char-p val))
                         (parse-integer val))
                        (t nil))))
          (when (and (integerp parsed) (plusp parsed))
            (return-from %jget-timestamp-ms (values parsed t)))))))
  (values nil nil))

(defun %apply-session-timestamps (session obj)
  "Apply optional created_at_ms / last_activity_ms fields from OBJ onto SESSION.
Absent fields leave existing slot values untouched; last-activity-ms advances monotonically."
  (multiple-value-bind (ts found) (%jget-timestamp-ms obj "created_at_ms")
    (when found
      (setf (session-created-at-ms session) ts)))
  (multiple-value-bind (ts found) (%jget-timestamp-ms obj "last_activity_ms")
    (when found
      (let ((cur (session-last-activity-ms session)))
        (when (or (null cur) (>= ts cur))
          (setf (session-last-activity-ms session) ts)))))
  session)

(defun %non-empty-string (s)
  (and (stringp s) (> (length s) 0) s))

(defun %ht-to-alist (ht)
  (when (hash-table-p ht)
    (let ((out nil))
      (maphash (lambda (k v) (push (cons k v) out)) ht)
      (sort out #'string< :key #'car))))

;;; ============================================================================
;;; Canonical Object Reducers (Spaces, Tabs, Panes, Sessions, Questions, Hosts)
;;; ============================================================================

(defun %parse-pane-obj (obj)
  (make-instance 'side2-pane
                 :kind (or (jget obj "kind") "terminal")
                 :session-id (%jget-u64 obj "session_id" nil)
                 :buffer-id (%jget-u64 obj "buffer_id" nil)
                 :pane-name (or (jget obj "pane_name") (jget obj "name") "")
                 :harness (or (jget obj "harness") (jget (jget obj "keep") "harness") "")
                 :cwd (or (jget obj "cwd") (jget (jget obj "keep") "cwd") "")))

(defun %upsert-host (fleet obj &optional default-peer-id)
  (let* ((pid (or (jget obj "peer_id")
                  (jget obj "host")
                  (jget obj "id")
                  default-peer-id
                  "local"))
         (existing (gethash pid (fleet-hosts fleet)))
         (h (or existing (make-instance 'side2-host :peer-id pid))))
    (when (jget obj "daemon_id")
      (setf (host-daemon-id h) (%jget-u64 obj "daemon_id" (host-daemon-id h))))
    (when (stringp (jget obj "boot_id"))
      (setf (host-boot-id h) (jget obj "boot_id")))
    (when (stringp (jget obj "label"))
      (setf (host-label h) (jget obj "label")))
    (when (and (zerop (length (host-label h))) (stringp (jget obj "host")))
      (setf (host-label h) (jget obj "host")))
    (let ((state (or (jget obj "state") (jget obj "status"))))
      (when (stringp state) (setf (host-status h) state)))
    (when (jget obj "epoch")
      (setf (host-epoch h) (%jget-u64 obj "epoch" (host-epoch h))))
    (when (jget obj "cursor")
      (setf (host-cursor h) (%jget-u64 obj "cursor" (host-cursor h))))
    (let ((sp (jget obj "sizing_policies")))
      (when (vectorp sp)
        (setf (host-sizing-policies h) (coerce sp 'list))))
    (let ((caps (jget obj "capabilities")))
      (when (vectorp caps)
        (setf (host-capabilities h) (coerce caps 'list))))
    (setf (gethash pid (fleet-hosts fleet)) h)
    h))

(defun %label-pairs (labels)
  (if (hash-table-p labels)
      (%ht-to-alist labels)
      (loop for pair across labels
            when (and (hash-table-p pair) (stringp (jget pair "key"))
                      (stringp (jget pair "value")))
              collect (cons (jget pair "key") (jget pair "value")))))

(defun %upsert-space (fleet obj default-peer &optional default-daemon-id)
  (let* ((pid (or (%non-empty-string (jget obj "peer_id"))
                  (%non-empty-string (jget obj "host"))
                  default-peer))
         (sid (%jget-u64 obj "space_id" 0))
         (did (%jget-u64 obj "daemon_id" (or default-daemon-id 0)))
         (k (%entity-key pid sid))
         (existing (gethash k (fleet-spaces fleet)))
         (sp (or existing (make-instance 'side2-space :peer-id pid :space-id sid :daemon-id did)))
         (torder (jget obj "tab_order")))
    (when (stringp (jget obj "name"))
      (setf (space-name sp) (jget obj "name")))
    (when (stringp (jget obj "cwd"))
      (setf (space-cwd sp) (jget obj "cwd")))
    (when (jget obj "active_tab_id")
      (setf (space-active-tab-id sp) (%jget-u64 obj "active_tab_id" nil)))
    (when (vectorp torder)
      (setf (space-tab-order sp)
            (loop for tid across torder collect (parse-u64-id tid))))
    (when (or (hash-table-p (jget obj "labels")) (vectorp (jget obj "labels")))
      (setf (space-labels sp) (%label-pairs (jget obj "labels"))))
    (setf (gethash k (fleet-spaces fleet)) sp)
    sp))

(defun %upsert-tab (fleet obj default-peer &optional default-daemon-id)
  (let* ((pid (or (%non-empty-string (jget obj "peer_id"))
                  (%non-empty-string (jget obj "host"))
                  default-peer))
         (tid (%jget-u64 obj "tab_id" 0))
         (did (%jget-u64 obj "daemon_id" (or default-daemon-id 0)))
         (k (%entity-key pid tid))
         (existing (gethash k (fleet-tabs fleet)))
         (tb (or existing (make-instance 'side2-tab :peer-id pid :tab-id tid :daemon-id did)))
         (shells-raw (jget obj "shells"))
         (panes-raw (jget obj "panes"))
         (shells-vec (cond
                       ((vectorp shells-raw) shells-raw)
                       ((vectorp panes-raw) panes-raw)
                       (t nil)))
         (has-active-idx nil)
         (has-active-sid nil))
    (when (jget obj "space_id")
      (setf (tab-space-id tb) (%jget-u64 obj "space_id" 0)))
    (when (stringp (jget obj "title"))
      (setf (tab-title tb) (jget obj "title")))
    (multiple-value-bind (p found) (gethash "pinned" obj)
      (when found (setf (tab-pinned tb) (jtruthy p))))
    (when (or (hash-table-p (jget obj "labels")) (vectorp (jget obj "labels")))
      (setf (tab-labels tb) (%label-pairs (jget obj "labels"))))
    (when (vectorp shells-vec)
      (setf (tab-shells tb)
            (loop for p across shells-vec
                  when (and (hash-table-p p)
                            (not (jtruthy (jget p "is_split"))))
                    collect (%parse-pane-obj p))))
    (multiple-value-bind (aidx found) (gethash "active_shell_index" obj)
      (when (and found (integerp aidx) (>= aidx 0))
        (setf (tab-active-shell-index tb) aidx
              has-active-idx t)))
    (multiple-value-bind (asid found) (gethash "active_session_id" obj)
      (when found
        (setf has-active-sid t
              (tab-active-session-id tb)
              (if (or (null asid) (eq asid :null))
                  nil
                  (parse-u64-id asid)))))
    ;; Reconcile active-shell-index <-> active-session-id when only one is provided
    (let ((shells (tab-shells tb)))
      (cond
        ((and has-active-sid (not has-active-idx) (tab-active-session-id tb) shells)
         (let ((pos (position (tab-active-session-id tb) shells :key #'pane-session-id :test #'eql)))
           (when pos (setf (tab-active-shell-index tb) pos))))
        ((and (not has-active-sid) shells)
         (let* ((idx (tab-active-shell-index tb))
                (pane (and (integerp idx) (<= 0 idx) (< idx (length shells)) (nth idx shells))))
           (when (and pane (pane-session-id pane))
             (setf (tab-active-session-id tb) (pane-session-id pane)))))))
    (setf (gethash k (fleet-tabs fleet)) tb)
    tb))

(defun %upsert-session (fleet obj default-peer &key default-daemon-id default-boot-id lifecycle)
  (let* ((pid (or (%non-empty-string (jget obj "peer_id"))
                  (%non-empty-string (jget obj "host"))
                  default-peer))
         (sid (%jget-u64 obj "session_id" 0))
         (k (%entity-key pid sid))
         (existing (gethash k (fleet-sessions fleet)))
         (tombstone (gethash k (fleet-tombstones fleet)))
         (s (or existing
                (make-instance 'side2-session
                               :peer-id pid
                               :daemon-id (%jget-u64 obj "daemon_id" (or default-daemon-id 0))
                               :boot-id (or (jget obj "boot_id") default-boot-id "")
                               :session-id sid)))
         (ag (jget obj "agent")))
    (when (and tombstone (not (member lifecycle '(:active :removed))))
      (return-from %upsert-session nil))
    (when (jget obj "daemon_id")
      (setf (session-daemon-id s) (%jget-u64 obj "daemon_id" (session-daemon-id s))))
    (when (stringp (jget obj "boot_id"))
      (setf (session-boot-id s) (jget obj "boot_id")))
    (when (jget obj "space_id")
      (setf (session-space-id s) (%jget-u64 obj "space_id" nil)))
    (when (jget obj "tab_id")
      (setf (session-tab-id s) (%jget-u64 obj "tab_id" nil)))
    (when (stringp (jget obj "pane_name"))
      (setf (session-pane-name s) (jget obj "pane_name")))
    (when (stringp (jget obj "tab_title"))
      (setf (session-tab-title s) (jget obj "tab_title")))
    (when (stringp (jget obj "title"))
      (setf (session-title s) (jget obj "title")))
    (when (integerp (jget obj "cols"))
      (setf (session-cols s) (jget obj "cols")))
    (when (integerp (jget obj "rows"))
      (setf (session-rows s) (jget obj "rows")))
    (when (jget obj "generation")
      (setf (session-generation s) (%jget-u64 obj "generation" (session-generation s))))
    (multiple-value-bind (v found) (gethash "alive" obj)
      (when found (setf (session-alive s) (jtruthy v))))
    (when (integerp (jget obj "exit_status"))
      (setf (session-exit-status s) (jget obj "exit_status")))
    (when (integerp (jget obj "term_signal"))
      (setf (session-term-signal s) (jget obj "term_signal")))
    (multiple-value-bind (v found) (gethash "attention" obj)
      (when found (setf (session-attention s) (jtruthy v))))
    (multiple-value-bind (v found) (gethash "unread" obj)
      (when found (setf (session-unread s) (jtruthy v))))
    (%apply-session-timestamps s obj)
    (let ((h (or (and (hash-table-p ag) (jget ag "harness"))
                 (jget obj "harness") (jget obj "agent_harness")))
          (external (or (and (hash-table-p ag) (jget ag "external_session_id"))
                        (jget obj "external_session_id") (jget obj "agent_external_session_id"))))
      ;; A flags-only update carries no identity. Never inherit an ID across
      ;; harness changes, and honor explicit clearing by the daemon.
      ;; An explicit empty harness means the foreground agent returned to
      ;; the shell. Omission means the status patch has no identity update.
      (when (stringp h)
        (let ((name (if (zerop (length h)) "shell" h)))
          (unless (equal name (session-harness s)) (setf (session-external-id s) ""))
          (setf (session-harness s) name)))
      (when external
        (setf (session-external-id s) (if (stringp external) external ""))))
    (when (hash-table-p ag)
      (when (stringp (jget ag "state"))  (setf (session-state s) (jget ag "state")))
      (when (stringp (jget ag "detail")) (setf (session-detail s) (jget ag "detail"))))
    (let ((state (or (jget obj "agent_state") (jget obj "state"))))
      (when (stringp state) (setf (session-state s) state)))
    (when (stringp (jget obj "detail"))
      (setf (session-detail s) (jget obj "detail")))
    ;; A question can coexist with work. Partial status and unread updates
    ;; often arrive independently and must not clear a pending question.
    (when (hash-table-p ag)
      (multiple-value-bind (v found) (gethash "question_pending" ag)
        (when found (setf (session-question-pending s) (jtruthy v)))))
    (multiple-value-bind (v found) (gethash "question_pending" obj)
      (when found (setf (session-question-pending s) (jtruthy v))))
    (when (or (not (session-alive s)) (member lifecycle '(:removed :exited))
              (equal "exited" (session-state s)))
      (setf (session-question-pending s) nil))
    (cond
      ((eq lifecycle :removed)
       (setf (session-alive s) nil
             (session-lifecycle s) :removed
             (session-state s) "exited")
       (remhash k (fleet-sessions fleet))
       (setf (gethash k (fleet-tombstones fleet)) s))
      ((eq lifecycle :exited)
       (setf (session-alive s) nil
             (session-lifecycle s) :exited
             (session-state s) "exited")
       (remhash k (fleet-tombstones fleet))
       (setf (gethash k (fleet-sessions fleet)) s))
      ((eq lifecycle :detached)
       (setf (session-lifecycle s) :detached)
       (remhash k (fleet-tombstones fleet))
       (setf (gethash k (fleet-sessions fleet)) s))
      ((eq lifecycle :active)
       (setf (session-lifecycle s) (if (session-alive s) :active :exited))
       (remhash k (fleet-tombstones fleet))
       (setf (gethash k (fleet-sessions fleet)) s))
      (t
       (unless (session-alive s)
         (setf (session-state s) "exited")
         (when (eq (session-lifecycle s) :active)
           (setf (session-lifecycle s) :exited)))
       (remhash k (fleet-tombstones fleet))
       (setf (gethash k (fleet-sessions fleet)) s)))
    s))

(defun %jget-bool (obj key default)
  "Look up boolean KEY in JSON hash-table OBJ, returning DEFAULT when absent or :NULL."
  (if (hash-table-p obj)
      (multiple-value-bind (val found) (gethash key obj)
        (if (and found (not (eq val :null)))
            (jtruthy val)
            default))
      default))

(defun %jget-present-p (obj key)
  "Return T when KEY is present in JSON hash-table OBJ with a non-:NULL value."
  (when (hash-table-p obj)
    (multiple-value-bind (val found) (gethash key obj)
      (and found (not (eq val :null))))))

(defun %parse-prompt-option (item)
  "Parse one prompt option (either a hash-table object or a plain label string)."
  (cond
    ((hash-table-p item)
     (let ((lbl (or (let ((v (jget item "label"))) (and (stringp v) v))
                    (let ((v (jget item "text"))) (and (stringp v) v))
                    ""))
           (desc (let ((v (jget item "description"))) (if (stringp v) v "")))
           (rec (%jget-bool item "recommended" nil)))
       (make-instance 'side2-prompt-option
                      :label lbl
                      :description desc
                      :recommended-p rec)))
    ((stringp item)
     (make-instance 'side2-prompt-option :label item))
    (t
     (make-instance 'side2-prompt-option :label (princ-to-string item)))))

(defun %parse-prompt-options (opts-raw)
  "Parse a JSON vector/list of prompt options into a list of SIDE2-PROMPT-OPTION."
  (cond
    ((and (vectorp opts-raw) (not (stringp opts-raw)))
     (loop for opt across opts-raw
           unless (or (null opt) (eq opt :null))
             collect (%parse-prompt-option opt)))
    ((listp opts-raw)
     (loop for opt in opts-raw
           unless (or (null opt) (eq opt :null))
             collect (%parse-prompt-option opt)))
    (t nil)))

(defun %parse-prompt-question (qobj &key (default-allow-custom t))
  "Parse one Prompt V2 question object hash-table into a SIDE2-PROMPT-QUESTION."
  (let* ((raw-id (jget qobj "id"))
         (qid (cond
                ((stringp raw-id) raw-id)
                ((integerp raw-id) (format nil "~D" raw-id))
                (t "")))
         (hdr (let ((v (jget qobj "header"))) (if (stringp v) v "")))
         (txt (let ((v (or (jget qobj "question") (jget qobj "text"))))
                (if (stringp v) v "")))
         (opts (%parse-prompt-options (jget qobj "options")))
         (multi (%jget-bool qobj "multi_select" nil))
         (allow-custom (%jget-bool qobj "allow_custom" default-allow-custom))
         (placeholder (let ((v (jget qobj "custom_placeholder"))) (if (stringp v) v ""))))
    (make-instance 'side2-prompt-question
                   :id qid
                   :header hdr
                   :text txt
                   :options opts
                   :multi-select-p multi
                   :allow-custom-p allow-custom
                   :custom-placeholder placeholder)))

(defun %extract-option-labels (opts-raw)
  "Extract flat list of option label strings from a JSON options array."
  (when (and (vectorp opts-raw) (not (stringp opts-raw)))
    (loop for opt across opts-raw
          unless (or (null opt) (eq opt :null))
            collect (cond
                      ((stringp opt) opt)
                      ((hash-table-p opt)
                       (or (let ((v (jget opt "label"))) (and (stringp v) v))
                           (let ((v (jget opt "text"))) (and (stringp v) v))
                           ""))
                      (t (princ-to-string opt))))))

(defun %upsert-question (fleet obj default-peer &optional default-daemon-id)
  (let* ((pid (or (%non-empty-string (jget obj "peer_id"))
                  (%non-empty-string (jget obj "host"))
                  default-peer))
         (qid (%jget-u64 obj "prompt_id" 0))
         (qep (%jget-u64 obj "prompt_epoch" 0))
         (did (%jget-u64 obj "daemon_id" (or default-daemon-id 0)))
         (sid (%jget-u64 obj "session_id" 0))
         (raw-sv (jget obj "schema_version"))
         (schema-version (cond
                           ((and (integerp raw-sv) (>= raw-sv 1)) raw-sv)
                           ((and (stringp raw-sv) (plusp (length raw-sv)))
                            (or (ignore-errors (parse-u64-id raw-sv)) 1))
                           (t 1)))
         (default-allow-custom (>= schema-version 2))
         (title (let ((v (jget obj "title"))) (if (stringp v) v "")))
         (top-text (let ((v (or (jget obj "question") (jget obj "text"))))
                     (if (stringp v) v "")))
         (top-opts-raw (jget obj "options"))
         (top-opts-labels (%extract-option-labels top-opts-raw))
         (qs-raw (jget obj "questions"))
         (has-qs (and (vectorp qs-raw) (not (stringp qs-raw)) (plusp (length qs-raw))))
         (items (if has-qs
                    (loop for item across qs-raw
                          when (hash-table-p item)
                            collect (%parse-prompt-question item
                                                            :default-allow-custom default-allow-custom))
                    nil))
         (top-multi (if (%jget-present-p obj "multi_select")
                        (%jget-bool obj "multi_select" nil)
                        (if items (prompt-question-multi-select-p (first items)) nil)))
         (top-allow-custom (if (%jget-present-p obj "allow_custom")
                               (%jget-bool obj "allow_custom" default-allow-custom)
                               (if items
                                   (prompt-question-allow-custom-p (first items))
                                   default-allow-custom)))
         (top-placeholder (if (stringp (jget obj "custom_placeholder"))
                              (jget obj "custom_placeholder")
                              (if items (prompt-question-custom-placeholder (first items)) "")))
         (final-items (if items
                          items
                          (list (make-instance 'side2-prompt-question
                                               :id ""
                                               :header ""
                                               :text top-text
                                               :options (%parse-prompt-options top-opts-raw)
                                               :multi-select-p top-multi
                                               :allow-custom-p top-allow-custom
                                               :custom-placeholder top-placeholder))))
         (q-text (if (plusp (length top-text))
                     top-text
                     (prompt-question-text (first final-items))))
         (q-options (if top-opts-labels
                        top-opts-labels
                        (mapcar #'prompt-option-label
                                (prompt-question-options (first final-items)))))
         (q (make-instance 'side2-question
                           :peer-id pid
                           :daemon-id did
                           :prompt-id qid
                           :prompt-epoch qep
                           :session-id sid
                           :text q-text
                           :options q-options
                           :status (or (jget obj "status") "pending")
                           :schema-version schema-version
                           :title title
                           :multi-select-p top-multi
                           :allow-custom-p top-allow-custom
                           :custom-placeholder top-placeholder
                           :questions final-items)))
    (setf (gethash (%question-key pid qid qep) (fleet-questions fleet)) q)
    q))

(defun %remove-question (fleet peer-id prompt-id &optional prompt-epoch)
  (let ((pid (or peer-id (fleet-default-peer-id fleet)))
        (qid (parse-u64-id prompt-id))
        (qep (when prompt-epoch (parse-u64-id prompt-epoch))))
    (if qep
        (remhash (%question-key pid qid qep) (fleet-questions fleet))
        (let ((to-del nil))
          (maphash (lambda (k v)
                     (when (and (= (question-prompt-id v) qid)
                                (or (string= pid "") (string= (question-peer-id v) pid)))
                       (push k to-del)))
                   (fleet-questions fleet))
          (dolist (k to-del)
            (remhash k (fleet-questions fleet)))))))

(defun %replace-workspace-for-peer (fleet msg peer-id &optional daemon-id (clear-all-p nil))
  (let* ((src (if (hash-table-p (jget msg "workspace")) (jget msg "workspace") msg))
         (spaces (jget src "spaces"))
         (tabs (jget src "tabs"))
         (rev (or (jget src "workspace_rev") (jget msg "workspace_rev")))
         (active-sp (or (jget src "active_space_id") (jget msg "active_space_id"))))
    (when rev
      (setf (fleet-workspace-rev fleet) (parse-u64-id rev)))
    (when active-sp
      (setf (fleet-active-space-id fleet) (parse-u64-id active-sp)))
    (when (vectorp spaces)
      ;; Remove old spaces belonging to this peer (or all if clear-all-p / fleet snapshot)
      (let ((drop nil))
        (maphash (lambda (k v)
                   (when (or clear-all-p (null peer-id) (string= peer-id "") (string= (space-peer-id v) peer-id))
                     (push k drop)))
                 (fleet-spaces fleet))
        (dolist (k drop) (remhash k (fleet-spaces fleet))))
      (loop for sp across spaces
            when (hash-table-p sp)
              do (%upsert-space fleet sp peer-id daemon-id)))
    (when (vectorp tabs)
      (let ((drop nil))
        (maphash (lambda (k v)
                   (when (or clear-all-p (null peer-id) (string= peer-id "") (string= (tab-peer-id v) peer-id))
                     (push k drop)))
                 (fleet-tabs fleet))
        (dolist (k drop) (remhash k (fleet-tabs fleet))))
      (loop for tb across tabs
            when (hash-table-p tb)
              do (let ((tab (%upsert-tab fleet tb peer-id daemon-id)))
                   ;; Propagate tab/shell association onto matching sessions
                   (dolist (pane (tab-shells tab))
                     (when (pane-session-id pane)
                       (let ((s (fleet-find-session fleet (pane-session-id pane)
                                                    :peer-id (tab-peer-id tab))))
                         (when s
                           (setf (session-space-id s) (tab-space-id tab)
                                 (session-tab-id s) (tab-id tab)
                                 (session-tab-title s) (tab-title tab))
                           (when (> (length (pane-name pane)) 0)
                             (setf (session-pane-name s) (pane-name pane))))))))))))

;;; ============================================================================
;;; Transcript Upsert Reducer (epoch, change-cursor, uid, display-pos, rev)
;;; ============================================================================

(defconstant +transcript-window-entries+ 600)

(defun %insert-transcript-uid (s entry)
  (let* ((table (session-transcript-entries s))
         (cell (list (chat-entry-uid entry)))
         (tail (%transcript-tail s)))
    (cond
      ((null tail) (setf (%transcript-order s) cell (%transcript-tail s) cell))
      ((%transcript-entry-before-p (gethash (car tail) table) entry)
       (setf (cdr tail) cell (%transcript-tail s) cell))
      ;; Late arrivals (e.g. a revised tool during resume) can precede the tail.
      (t (setf (%transcript-order s)
               (merge 'list (%transcript-order s) cell #'%transcript-entry-before-p
                      :key (lambda (uid) (gethash uid table)))
               (%transcript-tail s) (last (%transcript-order s)))))))

(defun %trim-transcript (s)
  (let ((table (session-transcript-entries s)))
    (loop for uid = (first (%transcript-order s))
          for pos = (and uid (chat-entry-display-pos (gethash uid table)))
          while (and uid (or (< pos (session-transcript-first-display-pos s))
                             (> (hash-table-count table) +transcript-window-entries+)))
          do (pop (%transcript-order s))
             (remhash uid table)
             (push uid (session-transcript-removed-uids s))
             (setf (session-transcript-truncated-p s) t)
             ;; Legacy streams may omit display positions or reuse a position.
             (when (and (%transcript-order s)
                        (< pos (chat-entry-display-pos
                                (gethash (first (%transcript-order s)) table))))
               (setf (session-transcript-first-display-pos s)
                     (max (1+ pos) (session-transcript-first-display-pos s)))))
    (unless (%transcript-order s) (setf (%transcript-tail s) nil))))

(defun %upsert-transcript-entry (s item)
  (let* ((key (jget item "uid"))
         (uid (cond ((stringp key) key) ((integerp key) (format nil "~D" key))))
         (table (session-transcript-entries s))
         (prev (and uid (gethash uid table)))
         (rev (or (%jget-u64 item "rev") (%jget-u64 item "entry_rev") 1))
         (pos (if prev (chat-entry-display-pos prev) (%jget-u64 item "display_pos" 0)))
         (cursor (or (%jget-u64 item "change_cursor") (%jget-u64 item "cursor")
                     (session-transcript-cursor s))))
    (when (and (plusp (length uid)) (>= pos (session-transcript-first-display-pos s))
               (or (null prev) (> rev (chat-entry-rev prev))))
      (let* ((result (jget item "tool_result"))
             (entry (make-instance
                     'side2-chat-entry :uid uid :display-pos pos :rev rev
                     :epoch (or (session-transcript-epoch s) 0) :cursor cursor
                     :role (or (jget item "role") "")
                     :kind (or (jget item "tool_category") (jget item "kind") "")
                     :status (or (jget item "status") "complete")
                     :text (if (and (stringp result) (plusp (length result))) result
                               (or (jget item "markdown") (jget item "text") ""))
                     :detail (or (jget item "tool_summary") (jget item "detail") "")
                     :tool-name (or (jget item "tool_name") "")
                     :exit-code (let ((ec (jget item "exit_code"))) (when (integerp ec) ec))
                     :attachments (let ((att (jget item "images")))
                                    (when (vectorp att) (coerce att 'list)))
                     :raw item)))
        (setf (gethash uid table) entry
              (session-transcript-cursor s) (max cursor (session-transcript-cursor s)))
        (unless prev (%insert-transcript-uid s entry))
        (%trim-transcript s)
        entry))))

(defun %reduce-transcript-entries (client msg)
  "Apply one bounded window and expose only the changes for this synchronous event."
  (let* ((fleet (client-fleet client))
         (pid (or (jget msg "peer_id") (jget msg "host") (fleet-default-peer-id fleet)))
         (sid (%jget-u64 msg "session_id" 0))
         (s (or (fleet-find-session fleet sid :peer-id pid)
                (%upsert-session fleet (jhash "peer_id" pid "session_id" sid) pid)))
         (epoch (%jget-u64 msg "epoch"))
         (old-epoch (and s (session-transcript-epoch s)))
         (reset (or (jtruthy (jget msg "reset")) (jtruthy (jget msg "resync_required"))))
         (meta (jget msg "meta"))
         (floor (and (hash-table-p meta)
                     (or (%jget-u64 meta "first_display_pos") (%jget-u64 meta "dropped_entries"))))
         (entries (jget msg "entries"))
         (changed nil))
    (unless s (return-from %reduce-transcript-entries nil))
    (when (and epoch old-epoch (< epoch old-epoch) (not reset))
      (return-from %reduce-transcript-entries s))
    (setf (session-transcript-reset-p s) (or reset (and epoch old-epoch (/= epoch old-epoch)))
          (session-transcript-removed-uids s) nil
          (session-transcript-changes s) nil)
    (when (session-transcript-reset-p s)
      (clrhash (session-transcript-entries s))
      (setf (%transcript-order s) nil (%transcript-tail s) nil
            (session-transcript-cursor s) 0
            (session-transcript-first-display-pos s) 0
            (session-transcript-truncated-p s) nil))
    (%ensure-transcript-order s)
    (when epoch (setf (session-transcript-epoch s) epoch))
    (when floor
      (setf (session-transcript-first-display-pos s)
            (max floor (session-transcript-first-display-pos s))))
    (when (or (plusp (session-transcript-first-display-pos s))
              (and (hash-table-p meta) (jtruthy (jget meta "history_truncated"))))
      (setf (session-transcript-truncated-p s) t))
    (%trim-transcript s)
    (setf (session-transcript-cursor s)
          (max (session-transcript-cursor s)
               (or (%jget-u64 msg "change_cursor") (%jget-u64 msg "watermark_cursor")
                   (%jget-u64 msg "cursor") 0)))
    (when (vectorp entries)
      (loop for item across entries when (hash-table-p item)
            do (let ((entry (%upsert-transcript-entry s item)))
                 (when entry (push entry changed)))))
    ;; Coalesce repeated revisions and exclude entries evicted in this very batch.
    (setf (session-transcript-changes s)
          (sort (delete-if-not (lambda (e)
                                 (eq e (gethash (chat-entry-uid e) (session-transcript-entries s))))
                               changed)
                #'%transcript-entry-before-p)
          (session-transcript-removed-uids s) (nreverse (session-transcript-removed-uids s)))
    (%emit-client-event client :transcript-entries s)
    s))

;;; ============================================================================
;;; Epoch / Cursor Continuity & Forced Resync Check
;;; ============================================================================

(defun %require-resync (client reason)
  (setf (client-needs-resync-p client) t (client-resync-reason client) reason)
  (%emit-client-event client :resync-required reason)
  nil)

(defun %update-continuity (client msg &key (commit t))
  "Check epoch & cursor continuity on incoming events/resume messages.
Triggers NEEDS-RESYNC-P on epoch mismatch or explicit replay_gap/resync."
  (let* ((fleet (client-fleet client))
         (raw-epoch (jget msg "epoch"))
         (raw-cursor (jget msg "cursor"))
         (incoming-epoch (when (or (integerp raw-epoch) (stringp raw-epoch))
                           (parse-u64-id raw-epoch)))
         ;; Note: terminal.snapshot/diff uses "cursor" for {x,y,visible,style}; only parse scalar cursors!
         (incoming-cursor (when (or (integerp raw-cursor) (stringp raw-cursor))
                            (parse-u64-id raw-cursor)))
         (replay-gap (or (jtruthy (jget msg "replay_gap"))
                         (jtruthy (jget msg "resync_required"))
                         (jtruthy (jget msg "resync")))))
    (cond
      (replay-gap (%require-resync client :replay-gap))
      ((and incoming-epoch (plusp (fleet-epoch fleet))
            (/= incoming-epoch (fleet-epoch fleet)))
       (%require-resync client :epoch-mismatch))
      ((not commit) t)
      (t
       (when incoming-epoch
         (setf (fleet-epoch fleet) incoming-epoch))
       (when (and incoming-cursor (> incoming-cursor (fleet-cursor fleet)))
         (setf (fleet-cursor fleet) incoming-cursor))
       t))))

;;; ============================================================================
;;; Welcome, Event, Response & Binary Frame Reducers
;;; ============================================================================

(defun %reduce-welcome (client msg)
  (let* ((fleet (client-fleet client))
         (proto (jget msg "protocol"))
         (default-peer (or (client-target-peer client) (jget msg "peer_id") (jget msg "host") "local"))
         (default-did (%jget-u64 msg "daemon_id" 0))
         (default-boot (or (jget msg "boot_id") "")))
    (cond
      ((or (eql proto 2) (and (stringp proto) (string= proto +ws-subprotocol-v2+)))
       (setf (client-protocol client) :v2))
      ((or (eql proto 1) (and (stringp proto) (string= proto +ws-subprotocol-v1+)))
       (setf (client-protocol client) :v1)))
    (clrhash (client-streams client))
    (setf (client-attached-session client) nil
          (managed-streams-p client) nil
          (client-stream-ids-p client)
          (and (not (single-peer-p client))
               (vectorp (jget msg "capabilities"))
               (find "stream_id" (jget msg "capabilities") :test #'equal))
          (client-desktop-p client) (jtruthy (jget msg "desktop"))
          (client-buffer-review-p client) (jtruthy (jget msg "buffer_review" :true)))
    (setf (fleet-default-peer-id fleet) default-peer
          (fleet-conn-generation fleet) (client-conn-generation client)
          (client-needs-resync-p client) nil
          (client-resync-reason client) nil)
    (when (jget msg "epoch")
      (setf (fleet-epoch fleet) (%jget-u64 msg "epoch" 0)))
    (when (jget msg "cursor")
      (setf (fleet-cursor fleet) (%jget-u64 msg "cursor" 0)))
    ;; Reset live tables for fresh welcome snapshot (preserving drafts!)
    (clrhash (fleet-hosts fleet))
    (clrhash (fleet-spaces fleet))
    (clrhash (fleet-tabs fleet))
    (clrhash (fleet-sessions fleet))
    (clrhash (fleet-tombstones fleet))
    (clrhash (fleet-questions fleet))
    ;; Hosts
    (let ((hosts (jget msg "hosts")))
      (if (and (vectorp hosts) (> (length hosts) 0))
          (loop for h across hosts
                when (hash-table-p h)
                  do (%upsert-host fleet h default-peer))
          (%upsert-host fleet msg default-peer)))
    ;; Workspace (spaces & tabs)
    (unless (client-target-peer client)
      (%replace-workspace-for-peer fleet msg default-peer default-did t))
    ;; Terminals / Sessions
    (let ((terms (unless (client-target-peer client) (jget msg "terminals"))))
      (when (vectorp terms)
        (loop for tm across terms
              when (hash-table-p tm)
                do (%upsert-session fleet tm default-peer
                                    :default-daemon-id default-did
                                    :default-boot-id default-boot))))
    ;; Questions / Prompts
    (let ((qs (unless (client-target-peer client)
                (or (jget msg "questions") (jget msg "prompts")))))
      (when (vectorp qs)
        (loop for q across qs
              when (hash-table-p q)
                do (%upsert-question fleet q default-peer default-did))))
    (%emit-client-event client :welcome fleet)
    fleet))

(defun %forget-attachment (client route)
  (let ((streams (client-streams client)))
    (maphash (lambda (tag old)
               (when (equal route old) (remhash tag streams))) streams))
  (when (equal route (client-attached-session client))
    (setf (client-attached-session client) nil)))

(defun %reduce-event-payload (client ev-name data envelope)
  (let* ((fleet (client-fleet client))
         (default-peer (or (jget data "peer_id")
                           (jget data "host")
                           (jget envelope "peer_id")
                           (jget envelope "host")
                           (fleet-default-peer-id fleet))))
    ;; A dedicated fleet connection must never project the hub's same-numbered
    ;; session or workspace into its peer. Binary frames belong to this connection.
    (when (and (single-peer-p client)
               (not (equal (fleet-default-peer-id fleet) default-peer))
               (not (equal ev-name "fleet.updated")))
      (return-from %reduce-event-payload nil))
    (cond
      ((string= ev-name "workspace.updated")
       (%replace-workspace-for-peer fleet data default-peer)
       (%emit-client-event client :workspace-updated fleet))

      ((string= ev-name "terminal.created")
       (let ((s (%upsert-session fleet data default-peer :lifecycle :active)))
         (%emit-client-event client :terminal-created s)))

      ((or (string= ev-name "terminal.status") (string= ev-name "terminal.summary"))
       (let ((s (%upsert-session fleet data default-peer)))
         (when s (%emit-client-event client :terminal-status s))))

      ((string= ev-name "terminal.exited")
       (let ((s (%upsert-session fleet data default-peer :lifecycle :exited)))
         (when s (%emit-client-event client :terminal-exited s))))

      ((string= ev-name "terminal.detached")
       (let ((s (%upsert-session fleet data default-peer :lifecycle :detached)))
         (when s (%emit-client-event client :terminal-detached s))))

      ((string= ev-name "terminal.removed")
       (let ((s (%upsert-session fleet data default-peer :lifecycle :removed)))
         (%forget-attachment client (%entity-key (session-peer-id s) (session-id s)))
         (%emit-client-event client :terminal-removed s)))

      ((or (string= ev-name "terminal.frame")
           (string= ev-name "terminal.snapshot")
           (string= ev-name "terminal.diff"))
       (let* ((sid (%jget-u64 data "session_id" 0))
              (s (or (fleet-find-session fleet sid :peer-id default-peer)
                     (%upsert-session fleet (jhash "peer_id" default-peer "session_id" sid) default-peer)))
              (snap (or (string= ev-name "terminal.snapshot")
                        (jtruthy (jget data "snapshot")))))
         (unless s (return-from %reduce-event-payload nil))
         (apply-json-terminal-frame (session-grid s) data :is-snapshot snap)
         (%apply-session-timestamps s data)
         (setf (session-cols s) (grid-cols (session-grid s))
               (session-rows s) (grid-rows (session-grid s))
               (session-generation s) (grid-generation (session-grid s)))
         (%emit-client-event client :terminal-frame s)))

      ((string= ev-name "transcript.entries")
       (unless (jget data "host") (setf (gethash "host" data) default-peer))
       (%reduce-transcript-entries client data))

      ((or (string= ev-name "prompt.created") (string= ev-name "question.opened"))
       (let* ((qobj (or (and (hash-table-p (jget data "question")) (jget data "question"))
                        (and (hash-table-p (jget data "prompt")) (jget data "prompt"))
                        data))
              (q (%upsert-question fleet qobj default-peer)))
         (%emit-client-event client :prompt-created q)))

      ((or (string= ev-name "prompt.resolved") (string= ev-name "question.resolved"))
       (let ((pid (jget data "prompt_id"))
             (pep (jget data "prompt_epoch")))
         (when pid
           (%remove-question fleet default-peer pid pep))
         (%emit-client-event client :prompt-resolved data)))

      ((string= ev-name "fleet.updated")
       (let ((hosts (jget data "hosts")))
         (if (vectorp hosts)
             (loop for h across hosts
                   when (hash-table-p h)
                     do (%upsert-host fleet h default-peer))
             (when (or (jget data "peer_id") (jget data "host") (jget data "id"))
               (%upsert-host fleet data default-peer))))
       (%emit-client-event client :fleet-updated fleet))

      ((or (string= ev-name "resume") (string= ev-name "resync.required"))
       (%update-continuity client data))

      (t
       (%emit-client-event client :unknown-event (cons ev-name data))))))

(defun %apply-resume (client result &optional context)
  "Validate the entire reply, then apply its events in wire order. Filtered
sequences may skip cursor values. A competing live update requires a snapshot."
  (let* ((fleet (client-fleet client))
         (before (fleet-cursor fleet))
         (requested-epoch (first context))
         (last (or (second context) before)))
    (handler-case
        (progn
          (unless (hash-table-p result) (error "Missing resume payload"))
          (unless (%update-continuity client result :commit nil)
            (return-from %apply-resume nil))
          (let ((epoch (%jget-u64 result "epoch"))
                (end (%jget-u64 result "cursor"))
                (events (jget result "events")))
            (unless (and epoch end (>= end last)
                         (or (not requested-epoch) (= requested-epoch epoch))
                         (or (not context) (= (third context) before))
                         (>= end before) (vectorp events) (not (stringp events)))
              (return-from %apply-resume (%require-resync client :invalid-replay)))
            (loop for event across events
                  for seq = (and (hash-table-p event) (%jget-u64 event "cursor"))
                  do (unless (and seq (< last seq) (<= seq end)
                                  (equal "event" (jget event "type"))
                                  (%non-empty-string (jget event "event"))
                                  (= epoch (%jget-u64 event "epoch"))
                                  (hash-table-p (jget event "payload"))
                                  (not (equal "resync.required" (jget event "event")))
                                  (%update-continuity client event :commit nil))
                       (return-from %apply-resume (%require-resync client :invalid-replay)))
                     (setf last seq))
            (loop for event across events
                  do (%reduce-event-payload client (jget event "event")
                                            (jget event "payload") event))
            (%update-continuity client result)))
      (error () (%require-resync client :invalid-replay)))))

(defun %fail-request (client req code message outcome)
  (let* ((id (pending-request-id req))
         (method (pending-request-method req))
         (condition (make-condition 'side2-rpc-error :code code :message message
                                    :outcome outcome :request-id id :method method)))
    (when (string= method "terminal.attach")
      ;; A failed older attach cannot retire a replacement stream.
      (let ((route (if (client-stream-ids-p client)
                       (gethash (parse-u64-id id) (client-streams client))
                       (pending-request-context req))))
        (when route (%forget-attachment client route))))
    (%complete-callback client (pending-request-on-error req) condition)
    (%emit-client-event client :rpc-error condition)
    condition))

(defun %write-request-p (method non-idempotent-p)
  (or non-idempotent-p
      (member method '("space.rename" "tab.rename" "tab.select_shell" "tab.update"
                       "terminal.resize" "terminal.rename" "terminal.clear_flags"
                       "terminal.signal") :test #'equal)))

(defun %interrupt-request (client req reason outcome)
  (if (%write-request-p (pending-request-method req) (pending-request-non-idempotent-p req))
      (%fail-request client req "outcome_unknown" reason :outcome-unknown)
      (%fail-request client req (if (eq outcome :timeout) "timeout" "disconnected")
                     reason outcome)))

(defun client-next-deadline-ms (client)
  "Return the earliest absolute request deadline or NIL if no requests are pending."
  (when (plusp (client-pending-count client))
    (loop for req being the hash-values in (client-pending-reqs client)
          minimize (timed-request-deadline-ms req))))

(defun client-expire-requests (client &optional (now-ms (monotonic-ms)))
  "Expire RPCs independently of transport progress. Call from manual event loops."
  (let ((table (client-pending-reqs client)) (expired nil))
    (maphash (lambda (key request)
               (when (>= now-ms (timed-request-deadline-ms request))
                 (push request expired)
                 (remhash key table)))
             table)
    (dolist (request (nreverse expired))
      (%interrupt-request client request "request deadline elapsed" :timeout))))

(defun %apply-response (client pending req-name res)
    ;; Apply state updates for well-known successful RPC responses
    (let* ((fleet (client-fleet client))
           (default-peer (fleet-default-peer-id fleet))
           (explicit-peer (or (and (hash-table-p res)
                                   (or (%non-empty-string (jget res "peer_id"))
                                       (%non-empty-string (jget res "host"))))
                              (and pending (%non-empty-string (pending-request-peer-id pending)))))
           (resp-peer (or explicit-peer default-peer)))
      (cond
        ((or (string= req-name "workspace.get"))
         (when (hash-table-p res)
           (%replace-workspace-for-peer fleet res resp-peer)))
        ((string= req-name "agent.list")
         (when (and (hash-table-p res) (vectorp (jget res "agents")))
           (loop for item across (jget res "agents")
                 do (%upsert-session fleet item resp-peer))))
        ((string= req-name "transcript.subscribe")
         (when (and (hash-table-p res) (jget res "session_id"))
           (unless (jget res "host") (setf (gethash "host" res) resp-peer))
           (%reduce-transcript-entries client res)))
        ((or (string= req-name "terminal.list") (string= req-name "inbox.list")
             (string= req-name "prompt.list"))
         (when (hash-table-p res)
           (let ((terms (jget res "terminals"))
                 (qs (or (jget res "questions") (jget res "prompts")))
                 (prune-peer (cond
                               (explicit-peer explicit-peer)
                               ((member req-name '("terminal.list" "prompt.list") :test #'string=) resp-peer)
                               (t nil))))
             (when (vectorp terms)
               (let ((seen (make-hash-table :test #'equal)))
                 (loop for tm across terms
                       when (hash-table-p tm) do
                         (let ((s (%upsert-session fleet tm resp-peer :lifecycle :active)))
                           (setf (gethash (%entity-key (session-peer-id s) (session-id s)) seen) t)))
                 (let ((drop nil))
                   (maphash (lambda (k v)
                              (when (and (not (gethash k seen))
                                         (or (null prune-peer)
                                             (string= prune-peer "")
                                             (string= (session-peer-id v) prune-peer)))
                                (push k drop)))
                            (fleet-sessions fleet))
                   (dolist (k drop)
                     (%forget-attachment client k)
                     (let ((s (gethash k (fleet-sessions fleet))))
                       (setf (session-lifecycle s) :removed
                             (session-alive s) nil
                             (gethash k (fleet-tombstones fleet)) s))
                     (remhash k (fleet-sessions fleet))))))
             (when (vectorp qs)
               (let ((drop-q nil))
                 (maphash (lambda (k v)
                            (when (or (null prune-peer)
                                      (string= prune-peer "")
                                      (string= (question-peer-id v) prune-peer))
                              (push k drop-q)))
                          (fleet-questions fleet))
                 (dolist (k drop-q) (remhash k (fleet-questions fleet))))
               (loop for q across qs
                     when (hash-table-p q)
                       do (%upsert-question fleet q resp-peer))))))
        ((string= req-name "terminal.scrollback")
         (when (and (hash-table-p res) pending (pending-request-context pending))
           (let* ((ctx (pending-request-context pending))
                  (peer (car ctx))
                  (sid (if (consp (cdr ctx)) (cadr ctx) (cdr ctx)))
                  (req-start (if (consp (cdr ctx)) (or (cddr ctx) 0) 0))
                  (s (fleet-find-session fleet sid :peer-id peer)))
             (when s
               (let* ((lines (or (jget res "lines") (jget res "rows")))
                      (n (if (vectorp lines) (length lines) 0))
                      (rows (make-array n :initial-element ""))
                      (raw-total (jget res "total"))
                      (raw-start (jget res "start_row"))
                      (total (or (and raw-total (ignore-errors (parse-u64-id raw-total))) 0))
                      (start-row (or (and raw-start (ignore-errors (parse-u64-id raw-start)))
                                     req-start)))
                 (when (vectorp lines)
                   (dotimes (i n)
                     (let ((ln (aref lines i)))
                       (setf (aref rows i)
                             (if (hash-table-p ln) (or (jget ln "text") "") (princ-to-string ln))))))
                 (setf (session-scrollback-total s) total
                       (session-scrollback-start s) start-row
                       (session-scrollback-rows s) rows))))))
        ((string= req-name "tab.select_shell")
         (when (hash-table-p res)
           (let* ((tid-raw (jget res "tab_id"))
                  (tid (when tid-raw (parse-u64-id tid-raw)))
                  (tab (when tid (fleet-find-tab fleet tid :peer-id resp-peer))))
             (when tab
               (when (integerp (jget res "active_shell_index"))
                 (setf (tab-active-shell-index tab) (jget res "active_shell_index")))
               (when (jget res "active_session_id")
                 (setf (tab-active-session-id tab) (%jget-u64 res "active_session_id" (tab-active-session-id tab))))
               (when (jget res "session_id")
                 (setf (tab-active-session-id tab) (%jget-u64 res "session_id" (tab-active-session-id tab))))))))
        ((or (string= req-name "terminal.attach") (string= req-name "terminal.create"))
         (when (and (hash-table-p res) (jget res "session_id"))
           (let ((s (fleet-find-session fleet (%jget-u64 res "session_id" 0) :peer-id resp-peer)))
             (when s
               (%apply-session-timestamps s res)))))
        ((string= req-name "resume")
         (%apply-resume client res (pending-request-context pending))))))

(defun %reduce-response (client msg)
  (let* ((raw-id (jget msg "id"))
         (key (when raw-id (%req-id-key raw-id)))
         (pending (when key (gethash key (client-pending-reqs client))))
         (ok (jtruthy (jget msg "ok")))
         (req-name (and pending (pending-request-method pending)))
         (res (or (jget msg "payload") (jget msg "result")))
         (err (jget msg "error"))
         (msg-gen (jget msg "conn_generation")))
    ;; Discard stale replies explicitly stamped with an older conn_generation
    (when (and (integerp msg-gen) (/= msg-gen (client-conn-generation client)))
      (return-from %reduce-response nil))
    ;; No response may mutate the model without a live matching request.
    (unless pending (return-from %reduce-response nil))
    (remhash key (client-pending-reqs client))
    (when (/= (pending-request-conn-generation pending) (client-conn-generation client))
      (return-from %reduce-response
        (%interrupt-request client pending "connection replaced" :disconnected)))
    (when (>= (monotonic-ms) (timed-request-deadline-ms pending))
      (return-from %reduce-response
        (%interrupt-request client pending "request deadline elapsed" :timeout)))
    (unless ok
      (let ((code (or (and (hash-table-p err) (jget err "code")) "error"))
            (message (or (and (hash-table-p err) (jget err "message")) "request failed")))
        (return-from %reduce-response
          (%fail-request client pending code message
                         (if (equal code "outcome_unknown") :outcome-unknown :failed)))))
    (handler-case
        (%apply-response client pending req-name res)
      (error ()
        (%require-resync client :invalid-response)
        (return-from %reduce-response
          (%fail-request client pending "invalid_response" "cannot project successful response"
                         (if (%write-request-p req-name (pending-request-non-idempotent-p pending))
                             :committed :failed)))))
    (when (and (string= req-name "resume") (client-needs-resync-p client))
      (return-from %reduce-response
        (%fail-request client pending "resync_required" "fresh snapshots required" :failed)))
    (%complete-callback client (pending-request-on-success pending) res)
    (%emit-client-event client :response (list req-name raw-id res))
    res))

(defun event-payload (msg)
  "Return the fields of a decoded side2 event, including unwrapped v1 events."
  (if (and (hash-table-p msg) (equal (jget msg "type") "event"))
      (or (and (hash-table-p (jget msg "payload")) (jget msg "payload"))
          (and (hash-table-p (jget msg "data")) (jget msg "data"))
          msg)
      msg))

(defun %handle-message (client msg)
  "Reduce a previously decoded message without another JSON round trip."
  (let ((mtype (and (hash-table-p msg) (jget msg "type"))))
    (unless (stringp mtype)
      (return-from %handle-message nil))
    (cond
      ((string= mtype "welcome")
       (%reduce-welcome client msg))
      ((string= mtype "response")
       (%reduce-response client msg))
      ;; side2.v2 envelope: {"type": "event", "event": "...", "epoch": ..., "cursor": ..., "payload": {...}}
      ((string= mtype "event")
       ;; Transcript watermarks belong to a file, not the daemon event log.
       (let ((ev (jget msg "event")))
         (cond
           ((equal ev "transcript.entries")
            (%reduce-event-payload client ev (event-payload msg) msg))
           ((equal ev "resync.required") (%require-resync client :replay-gap))
           ((%update-continuity client msg :commit nil)
            (%reduce-event-payload client (or ev "") (event-payload msg) msg)
            (%update-continuity client msg)))))
      ;; side2.v2 resume response/push
      ((string= mtype "resume") (%apply-resume client msg))
      ((string= mtype "resync.required") (%require-resync client :replay-gap))
      ;; side2.phone.v1 inbox.event envelope
      ((string= mtype "inbox.event")
       (let ((ev (or (jget msg "event") "")))
         (%reduce-event-payload client ev msg msg)))
      ;; Direct event types (v1 or unwrapped v2)
      ((member mtype '("workspace.updated" "terminal.created" "terminal.exited"
                       "terminal.detached" "terminal.removed" "terminal.status"
                       "terminal.summary" "terminal.frame" "terminal.snapshot"
                       "terminal.diff" "transcript.entries" "prompt.created"
                       "prompt.resolved" "fleet.updated" "resync.required")
               :test #'string=)
       (if (string= mtype "transcript.entries")
           (%reduce-event-payload client mtype msg msg)
           (when (%update-continuity client msg :commit nil)
             (%reduce-event-payload client mtype msg msg)
             (%update-continuity client msg))))
      (t
       (%emit-client-event client :unknown-message msg)))))

(defun client-handle-message (client msg)
  "Reduce a decoded message. A bad event must not discard the rest of the poll."
  (handler-case (%handle-message client msg)
    (error () (%require-resync client :invalid-event))))

(defun client-handle-text-message (client json-text)
  "Deterministically reduce one UTF-8 JSON text message (supporting BOTH side2.v2 and side2.phone.v1)."
  (client-handle-message client (json-parse json-text)))

(defun client-handle-binary-frame (client octets)
  "Apply a binary frame only to the attachment that requested it."
  (when (< (length octets) 32)
    (error 'side2-protocol-error :reason "binary frame shorter than header"))
  (let* ((sid (%le-u64 octets 16))
         (fleet (client-fleet client))
         (tagged (logbitp 3 (aref octets 4)))
         (route (if tagged
                    (and (>= (length octets) 40)
                         (gethash (%le-u64 octets (- (length octets) 8))
                                  (client-streams client)))
                    (unless (client-stream-ids-p client)
                      (client-attached-session client))))
         (peer (cond ((and route (= sid (cdr route))) (car route))
                     ;; Legacy servers can send local frames before the first attach.
                     ((and (not tagged) (not (client-stream-ids-p client))
                           (not (managed-streams-p client)))
                      (fleet-default-peer-id fleet))))
         (s (and peer (or (fleet-find-session fleet sid :peer-id peer)
                          (%upsert-session fleet (jhash "session_id" sid) peer)))))
    (unless s (return-from client-handle-binary-frame nil))
    (multiple-value-bind (grid snap-p frame-sid gen)
        (decode-s2f2-frame octets (session-grid s))
      (declare (ignore frame-sid))
      (setf (session-cols s) (grid-cols grid)
            (session-rows s) (grid-rows grid)
            (session-generation s) gen)
      (%emit-client-event client :terminal-frame (list s snap-p))
      (values s grid snap-p))))

(defun client-handle-disconnect (client &key (reason "disconnected") now-ms)
  "Handle transport disconnect cleanly:
1. Mark disconnected and update backoff.
2. Fail ALL in-flight requests cleanly (non-idempotent writes get :outcome-unknown, reads get :disconnected).
3. NEVER silently replay any request!
4. Retain drafts and fleet continuity metadata for explicit resume on next connect."
  (clrhash (client-streams client))
  (setf (client-connected-p client) nil
        (client-attached-session client) nil)
  (when now-ms
    (backoff-note-disconnected (client-backoff client) now-ms))
  (let ((in-flight nil))
    (maphash (lambda (k req) (declare (ignore k)) (push req in-flight))
             (client-pending-reqs client))
    (clrhash (client-pending-reqs client))
    (dolist (req (nreverse in-flight))
      (%interrupt-request client req reason :disconnected)))
  (%emit-client-event client :disconnected reason)
  client)

;;; ============================================================================
;;; Transport-Driven Connection Lifecycle
;;; ============================================================================

(defun client-connect (client)
  "Initiate connection on CLIENT's transport and advance conn-generation."
  (let ((tr (client-transport client)))
    (unless tr
      (error 'side2-transport-error :kind :no-transport :reason "no transport attached to client"))
    (when (plusp (client-pending-count client))
      (client-handle-disconnect client :reason "connection replaced"))
    (transport-connect tr)
    (setf (client-conn-generation client) (transport-generation tr)
          (fleet-conn-generation (client-fleet client)) (transport-generation tr))
    client))

(defun client-disconnect (client &key (code 1000) (reason "client close") (now-ms (monotonic-ms)))
  "Close CLIENT's transport and fail any in-flight requests cleanly."
  (let ((tr (client-transport client)))
    (unwind-protect
         (when tr (transport-close tr :code code :reason reason))
      (client-handle-disconnect client :reason reason :now-ms now-ms)))
  client)

(defun client-poll (client &optional (now-ms (monotonic-ms)) binary-consumer)
  "Poll and reduce transport events. BINARY-CONSUMER can consume a frame
directly by returning true, avoiding a second decoded copy in the Lisp grid."
  (let ((tr (client-transport client)))
    (client-expire-requests client now-ms)
    (unless tr (return-from client-poll nil))
    (let ((events (handler-case (transport-poll tr now-ms)
                    (error (condition)
                      (client-handle-disconnect client :reason "transport poll failed" :now-ms now-ms)
                      (error condition)))))
      (dolist (ev events)
        (case (first ev)
          (:open
           (let ((proto (second ev)))
             (setf (client-connected-p client) t
                   (client-conn-generation client) (transport-generation tr)
                   (fleet-conn-generation (client-fleet client)) (transport-generation tr))
             (cond
               ((and (stringp proto) (string= proto +ws-subprotocol-v2+))
                (setf (client-protocol client) :v2))
               ((and (stringp proto) (string= proto +ws-subprotocol-v1+))
                (setf (client-protocol client) :v1)))
             (backoff-note-connected (client-backoff client) now-ms)
             (%emit-client-event client :open proto)))
          (:text
           (handler-case (client-handle-text-message client (second ev))
             (side2-protocol-error () (%require-resync client :invalid-event))))
          (:binary
           (handler-case
               (unless (and binary-consumer (funcall binary-consumer (second ev)))
                 (client-handle-binary-frame client (second ev)))
             (error () (%require-resync client :invalid-frame))))
          (:close
           (client-handle-disconnect client
                                     :reason (format nil "closed (~D ~A)" (second ev) (third ev))
                                     :now-ms now-ms))
          (:error
           (client-handle-disconnect client
                                     :reason (princ-to-string (second ev))
                                     :now-ms now-ms))))
      events)))

;;; ============================================================================
;;; Request Emission & High-Level RPC Helpers
;;; ============================================================================

(defun client-send-request (client method fields
                            &key non-idempotent-p on-success on-error context peer-id
                              (timeout-ms (client-request-timeout-ms client)))
  "Send a correlated JSON request over CLIENT's transport.
Returns the request ID (decimal string in :v2, integer in :v1).
If disconnected, fails immediately with :not-sent (never queues mutations across disconnects)."
  (check-type timeout-ms (integer 1 *))
  (let ((tr (client-transport client)))
    (unless (and tr (client-connected-p client))
      (let ((err (make-condition 'side2-rpc-error
                                 :code "not_sent"
                                 :message "client is not connected"
                                 :outcome :not-sent
                                 :method method)))
        (if on-error
            (progn (%complete-callback client on-error err)
                   (return-from client-send-request nil))
            (error err))))
    (let* ((peer-id (or peer-id (client-target-peer client)))
           (num-id (client-next-req-id client))
           (wire-id (if (eq (client-protocol client) :v2)
                        (format nil "~D" num-id)
                        num-id))
           (key (%req-id-key wire-id))
           (field-host (loop for (k v) on fields by #'cddr
                             when (and (stringp k)
                                       (or (string= k "host") (string= k "peer_id"))
                                       (%non-empty-string v))
                               return v))
           (req-peer (or (%non-empty-string peer-id) field-host))
           (ht (jhash "type" method "id" wire-id))
           (req-context context))
      (incf (client-next-req-id client))
      (when (and (stringp peer-id) (> (length peer-id) 0))
        (setf (gethash "host" ht) peer-id))
      (loop for (k v) on fields by #'cddr
            when (not (null v))
              do (setf (gethash k ht) v))
      (when (and (string= method "terminal.attach") (client-stream-ids-p client)
                 (jtruthy (jget ht "binary_frames")))
        (setf (gethash "stream_id" ht) wire-id))
      (when (and (string= method "terminal.attach") (null req-context))
        (let ((raw-sid (jget ht "session_id")))
          (when raw-sid
            (setf req-context
                  (cons (or req-peer (fleet-default-peer-id (client-fleet client)))
                        (parse-u64-id raw-sid))))))
      (setf (gethash key (client-pending-reqs client))
            (make-timed-request :id wire-id
                                :method method
                                :deadline-ms (+ (monotonic-ms) timeout-ms)
                                :peer-id req-peer
                                :conn-generation (client-conn-generation client)
                                :non-idempotent-p non-idempotent-p
                                :on-success on-success
                                :on-error on-error
                                :context req-context))
      (let ((sending nil))
        (handler-case
            (let ((text (json-stringify ht)))
              (setf sending t)
              (transport-send-text tr text))
          (error (condition)
            (unless (remhash key (client-pending-reqs client))
              (return-from client-send-request nil))
            ;; Queue rejection precedes the write. Other send failures can
            ;; occur after a partial write, so retries are unsafe.
            (let* ((ambiguous (and sending (%write-request-p method non-idempotent-p)
                                   (not (typep condition 'side2-backpressure-error))))
                   (failure (if (and (not ambiguous) (not on-error))
                                condition
                                (make-condition 'side2-rpc-error
                                      :code (if ambiguous "outcome_unknown" "not_sent")
                                      :message (if ambiguous "write outcome unknown" "request not sent")
                                      :outcome (if ambiguous :outcome-unknown :not-sent)
                                      :request-id wire-id :method method))))
              (if on-error
                  (progn (%complete-callback client on-error failure)
                         (return-from client-send-request nil))
                  (error failure))))))
      (when (and (jget ht "session_id")
                 (member method '("terminal.attach" "terminal.detach") :test #'equal))
        (let ((route (%entity-key (or req-peer (fleet-default-peer-id (client-fleet client)))
                                  (jget ht "session_id"))))
          (%forget-attachment client route)
          (setf (managed-streams-p client) t)
          (when (string= method "terminal.attach")
            (setf (client-attached-session client) route)
            (when (jget ht "stream_id")
              (setf (gethash num-id (client-streams client)) route)))))
      wire-id)))

(defun client-clear-local-flags (client session-id &key peer-id)
  "Clear local unread & attention flags on session immediately."
  (let ((s (fleet-find-session (client-fleet client) session-id :peer-id peer-id)))
    (when s
      (setf (session-attention s) nil
            (session-unread s) nil))
    s))

(defun list-terminals (client &key peer-id on-success on-error)
  (client-send-request client
                       (if (eq (client-protocol client) :v2) "terminal.list" "inbox.list")
                       nil
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun get-workspace (client &key peer-id on-success on-error)
  (client-send-request client "workspace.get" nil
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun create-space (client name &key cwd template peer-id on-success on-error)
  (client-send-request client "space.create"
                       (list "name" name "cwd" cwd "template" template)
                       :non-idempotent-p t
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun rename-space (client space-id new-name &key peer-id on-success on-error)
  (client-send-request client "space.rename"
                       (list "space_id" (%encode-wire-id client space-id) "name" new-name)
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun delete-space (client space-id &key peer-id on-success on-error)
  (client-send-request client "space.delete"
                       (list "space_id" (%encode-wire-id client space-id))
                       :non-idempotent-p t
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun create-tab (client space-id &key (template "shell") cwd title nodes session-id peer-id on-success on-error)
  (client-send-request client "tab.create"
                       (list "space_id" (%encode-wire-id client space-id)
                             "template" template
                             "cwd" cwd
                             "nodes" nodes
                             "title" (or title (when (eq (client-protocol client) :v2) "shell"))
                             "session_id" (when session-id (%encode-wire-id client session-id)))
                       :non-idempotent-p t
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun rename-tab (client tab-id new-title &key peer-id on-success on-error)
  (client-send-request client "tab.rename"
                       (list "tab_id" (%encode-wire-id client tab-id) "title" new-title)
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun close-tab (client tab-id &key peer-id on-success on-error)
  (client-send-request client "tab.close"
                       (list "tab_id" (%encode-wire-id client tab-id))
                       :non-idempotent-p t
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun add-shell (client tab-id &key name cwd command argv cols rows host peer-id on-success on-error)
  "Add a new shell inside existing TAB-ID via tab.add_shell."
  (client-send-request client "tab.add_shell"
                       (list "tab_id" (%encode-wire-id client tab-id)
                             "name" name
                             "cwd" cwd
                             "command" command
                             "argv" (when argv (coerce argv 'vector))
                             "cols" cols
                             "rows" rows)
                       :non-idempotent-p t
                       :peer-id (or host peer-id)
                       :on-success on-success :on-error on-error))

(defun select-shell (client tab-id &key session-id index host peer-id on-success on-error)
  "Select the active shell inside TAB-ID via tab.select_shell (by SESSION-ID and/or INDEX)."
  (client-send-request client "tab.select_shell"
                       (list "tab_id" (%encode-wire-id client tab-id)
                             "session_id" (when session-id (%encode-wire-id client session-id))
                             "index" index)
                       :peer-id (or host peer-id)
                       :on-success on-success :on-error on-error))

(defun attach-terminal (client session-id &key (sizing-policy "desktop-primary")
                                               cols rows binary-frames-p
                                               peer-id on-success on-error)
  (let ((fields (list "session_id" (%encode-wire-id client session-id)
                      "sizing_policy" sizing-policy
                      "cols" cols
                      "rows" rows)))
    (when (and binary-frames-p (eq (client-protocol client) :v2))
      (setf fields (append fields (list "binary_frames" :true))))
    (client-send-request client "terminal.attach" fields
                         :peer-id peer-id :on-success on-success :on-error on-error)))

(defun detach-terminal (client session-id &key peer-id on-success on-error)
  (client-send-request client "terminal.detach"
                       (list "session_id" (%encode-wire-id client session-id))
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun send-input (client session-id text &key peer-id on-success on-error)
  (client-send-request client "terminal.input"
                       (list "session_id" (%encode-wire-id client session-id) "text" text)
                       :non-idempotent-p t
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun encode-ghostty-mods (mods)
  "Encode MODS (nil, integer bitmask, string like \"ctrl+shift\", or sequence of names)
into Ghostty GHOSTTY_MODS_* bitmask (SHIFT=1 CTRL=2 ALT=4 SUPER=8)."
  (cond
    ((null mods) 0)
    ((integerp mods) (logand mods #xFFFF))
    ((stringp mods)
     (let ((bits 0)
           (n (length mods))
           (start 0))
       (flet ((add-tok (raw)
                (let ((tok (string-downcase (string-trim '(#\Space #\Tab #\Return #\Newline) raw))))
                  (cond
                    ((string= tok "shift") (setf bits (logior bits 1)))
                    ((or (string= tok "ctrl") (string= tok "control")) (setf bits (logior bits 2)))
                    ((or (string= tok "alt") (string= tok "meta") (string= tok "option")) (setf bits (logior bits 4)))
                    ((or (string= tok "super") (string= tok "cmd")) (setf bits (logior bits 8)))))))
         (loop while (<= start n) do
           (let ((sep (position-if (lambda (c) (or (char= c #\+) (char= c #\,))) mods :start start)))
             (add-tok (subseq mods start (or sep n)))
             (if sep (setf start (1+ sep)) (return)))))
       bits))
    ((or (listp mods) (vectorp mods))
     (let ((bits 0))
       (map nil (lambda (item) (setf bits (logior bits (encode-ghostty-mods item)))) mods)
       bits))
    (t 0)))

(defun encode-ghostty-key (key &optional (mods 0))
  "Translate KEY (integer GhosttyKey or named string like \"Backspace\", \"Left\", \"Enter\", \"a\")
plus MODS into (VALUES ghostty-key-int utf8-string) matching side2d Ghostty VT enums."
  (let* ((mod-bits (encode-ghostty-mods mods))
         (shift-p (not (zerop (logand mod-bits 1)))))
    (cond
      ((integerp key) (values key ""))
      ((not (stringp key)) (values 0 ""))
      (t
       (let ((low (string-downcase key)))
         (cond
           ((or (string= low "enter") (string= low "return")) (values 58 ""))
           ((or (string= low "escape") (string= low "esc")) (values 120 ""))
           ((string= low "tab") (values 64 ""))
           ((string= low "backspace") (values 53 ""))
           ((or (string= low "delete") (string= low "del")) (values 68 ""))
           ((string= low "insert") (values 72 ""))
           ((string= low "space") (values 63 " "))
           ((or (string= low "up") (string= low "arrowup")) (values 78 ""))
           ((or (string= low "down") (string= low "arrowdown")) (values 75 ""))
           ((or (string= low "left") (string= low "arrowleft")) (values 76 ""))
           ((or (string= low "right") (string= low "arrowright")) (values 77 ""))
           ((string= low "home") (values 71 ""))
           ((string= low "end") (values 69 ""))
           ((or (string= low "pageup") (string= low "page_up")) (values 74 ""))
           ((or (string= low "pagedown") (string= low "page_down")) (values 73 ""))
           ((and (>= (length low) 2) (<= (length low) 3) (char= (char low 0) #\f)
                 (every #'digit-char-p (subseq low 1)))
            (let ((fn (parse-integer low :start 1)))
              (if (and (>= fn 1) (<= fn 12))
                  (values (+ 121 (1- fn)) "")
                  (values 0 ""))))
           ((= (length key) 1)
            (let* ((ch (char key 0))
                   (code (char-code ch)))
              (cond
                ((alpha-char-p ch)
                 (let* ((lc (char-downcase ch))
                        (uc (char-upcase ch))
                        (kcode (+ 20 (- (char-code lc) (char-code #\a)))))
                   (values kcode (string (if (or shift-p (upper-case-p ch)) uc lc)))))
                ((char= ch #\0) (values 6 "0"))
                ((and (char>= ch #\1) (char<= ch #\9))
                 (values (+ 7 (- code (char-code #\1))) (string ch)))
                ((and (>= code #x20) (< code #x7f))
                 (values 0 (string ch)))
                (t (values 0 "")))))
           (t (values 0 ""))))))))

(defun send-key (client session-id key &key mods (action 1) utf8 peer-id on-success on-error)
  (let ((fields
          (if (eq (client-protocol client) :v2)
              (let ((mod-bits (encode-ghostty-mods mods)))
                (multiple-value-bind (kcode kutf8) (encode-ghostty-key key mod-bits)
                  (list "session_id" (%encode-wire-id client session-id)
                        "key" kcode
                        "action" action
                        "mods" mod-bits
                        "utf8" (or utf8 kutf8))))
              (let ((base (list "session_id" (%encode-wire-id client session-id)
                                "key" key)))
                (if mods (append base (list "mods" mods)) base)))))
    (client-send-request client "terminal.key" fields
                         :non-idempotent-p t
                         :peer-id peer-id :on-success on-success :on-error on-error)))

(defun send-paste (client session-id text &key peer-id on-success on-error)
  (client-send-request client "terminal.paste"
                       (list "session_id" (%encode-wire-id client session-id) "text" text)
                       :non-idempotent-p t
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun resize-terminal (client session-id cols rows &key cell-width cell-height peer-id on-success on-error)
  (client-send-request client "terminal.resize"
                       (list "session_id" (%encode-wire-id client session-id)
                             "cols" cols "rows" rows "cell_w_px" cell-width "cell_h_px" cell-height)
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun rename-terminal (client session-id new-name &key peer-id on-success on-error)
  (client-send-request client "terminal.rename"
                       (list "session_id" (%encode-wire-id client session-id) "name" new-name)
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun create-terminal (client &key cwd argv (cols 80) (rows 24) peer-id on-success on-error)
  "Start a terminal with ARGV preserved as individual arguments."
  (client-send-request client "terminal.create"
                       (list "cwd" cwd "argv" (when argv (coerce argv 'vector))
                             "cols" cols "rows" rows)
                       :non-idempotent-p t :peer-id peer-id :on-success on-success :on-error on-error))

(defun close-terminal (client session-id &key signal peer-id on-success on-error)
  (client-send-request client "terminal.close"
                       (list "session_id" (%encode-wire-id client session-id) "signal" signal)
                       :non-idempotent-p t
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun clear-flags (client session-id &key peer-id on-success on-error)
  (client-clear-local-flags client session-id :peer-id peer-id)
  (client-send-request client "terminal.clear_flags"
                       (list "session_id" (%encode-wire-id client session-id))
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun read-scrollback (client session-id &key (start-row 0) (max-rows 240) peer-id on-success on-error)
  (let ((resolved-peer (%fleet-resolve-peer (client-fleet client) peer-id))
        (sr (max 0 start-row)))
    (client-send-request client "terminal.scrollback"
                         (list "session_id" (%encode-wire-id client session-id)
                               "start_row" sr
                               "max_rows" (max 1 (min 512 max-rows)))
                         :context (cons resolved-peer (cons (parse-u64-id session-id) sr))
                         :peer-id peer-id :on-success on-success :on-error on-error)))

(defun subscribe-transcript (client session-id &key cursor epoch limit peer-id on-success on-error)
  (client-send-request client "transcript.subscribe"
                       (list "session_id" (%encode-wire-id client session-id)
                             "cursor" (when cursor (%encode-wire-id client cursor))
                             "epoch" (when epoch (%encode-wire-id client epoch))
                             "limit" limit)
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun unsubscribe-transcript (client session-id &key peer-id on-success on-error)
  (client-send-request client "transcript.unsubscribe"
                       (list "session_id" (%encode-wire-id client session-id))
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun list-prompts (client &key peer-id on-success on-error)
  "Refresh outstanding questions for one daemon, including preexisting prompts."
  (client-send-request client (if (eq (client-protocol client) :v2) "prompt.list" "inbox.list")
                       nil :peer-id peer-id :on-success on-success :on-error on-error))

(defun %encode-selected-indices (indices)
  "Validate and encode INDICES (a list or vector of non-negative integers) as a Lisp vector, or NIL."
  (when indices
    (unless (and (or (listp indices) (vectorp indices))
                 (not (stringp indices)))
      (error "selected-indices must be a list or vector of non-negative integers, got ~S" indices))
    (let ((vec (coerce indices 'vector)))
      (dotimes (i (length vec))
        (let ((el (aref vec i)))
          (unless (typep el '(integer 0 *))
            (error "selected-indices element must be a non-negative integer, got ~S" el))))
      vec)))

(defun %encode-prompt-answer-item (item)
  "Encode one Prompt V2 batch answer item (plist or hash-table) into a JSON-ready hash-table."
  (let ((ht (make-hash-table :test #'equal)))
    (flet ((item-get (str-key kw-key)
             (cond
               ((hash-table-p item)
                (multiple-value-bind (v found) (gethash str-key item)
                  (if found
                      (values v t)
                      (gethash kw-key item))))
               ((and (consp item) (evenp (length item)))
                (let ((v (getf item kw-key :%missing)))
                  (if (eq v :%missing)
                      (values nil nil)
                      (values v t))))
               (t
                (error "Prompt answer item must be a non-empty plist or hash-table, got ~S" item)))))
      (multiple-value-bind (id found) (item-get "id" :id)
        (when (and found (not (null id)) (not (eq id :null)))
          (cond
            ((stringp id) (setf (gethash "id" ht) id))
            ((integerp id) (setf (gethash "id" ht) (format nil "~D" id)))
            (t (error "Prompt answer :id must be a string or integer, got ~S" id)))))
      (multiple-value-bind (qidx found) (item-get "question_index" :question-index)
        (when (and found (not (null qidx)) (not (eq qidx :null)))
          (unless (typep qidx '(integer 0 *))
            (error "Prompt answer :question-index must be a non-negative integer, got ~S" qidx))
          (setf (gethash "question_index" ht) qidx)))
      (multiple-value-bind (oidx found) (item-get "option_index" :option-index)
        (when (and found (not (null oidx)) (not (eq oidx :null)))
          (unless (typep oidx '(integer 0 *))
            (error "Prompt answer :option-index must be a non-negative integer, got ~S" oidx))
          (setf (gethash "option_index" ht) oidx)))
      (multiple-value-bind (sels found) (item-get "selected_indices" :selected-indices)
        (when (and found (not (null sels)) (not (eq sels :null)))
          (let ((vec (%encode-selected-indices sels)))
            (when vec
              (setf (gethash "selected_indices" ht) vec)))))
      (multiple-value-bind (ctext found) (item-get "custom_text" :custom-text)
        (when (and found (not (null ctext)) (not (eq ctext :null)))
          (unless (stringp ctext)
            (error "Prompt answer :custom-text must be a string, got ~S" ctext))
          (setf (gethash "custom_text" ht) ctext)))
      (when (zerop (hash-table-count ht))
        (error "Prompt answer item must specify at least one answer field, got ~S" item))
      ht)))

(defun answer-question (client prompt-id prompt-epoch
                        &key option-index selected-indices custom-text answers text cancel
                          request-id peer-id on-success on-error)
  "Submit an answer or cancellation for a pending prompt.
Supports legacy v1 options/text/cancel as well as Prompt V2 single-select
(:OPTION-INDEX), multi-select (:SELECTED-INDICES), multiline free-form text
(:CUSTOM-TEXT), batched multi-question (:ANSWERS), and cancellation (:CANCEL).
Reuse REQUEST-ID when retrying the same answer."
  (let ((v2 (eq (client-protocol client) :v2)))
    (if v2
        (let* ((sel-vec (%encode-selected-indices selected-indices))
               (ans-vec (when answers
                          (unless (and (or (listp answers) (vectorp answers))
                                       (not (stringp answers)))
                            (error "answers must be a list or vector of answer items, got ~S" answers))
                          (map 'vector #'%encode-prompt-answer-item answers)))
               (has-option (when option-index
                             (unless (typep option-index '(integer 0 *))
                               (error "option-index must be a non-negative integer, got ~S" option-index))
                             t))
               (has-selected (and sel-vec (plusp (length sel-vec))))
               (has-custom (when custom-text
                             (unless (stringp custom-text)
                               (error "custom-text must be a string, got ~S" custom-text))
                             (plusp (length custom-text))))
               (has-answers (and ans-vec (plusp (length ans-vec))))
               (has-v2-answer (or has-selected has-custom has-answers)))
          (unless (or cancel has-option has-selected has-custom has-answers)
            (error "A v2 prompt requires :option-index, :selected-indices, non-empty :custom-text, :answers, or :cancel."))
          (unless (%non-empty-string request-id)
            (setf request-id (format nil "cl-~36R-~36R-~36R" (get-universal-time)
                                     (client-next-req-id client) (random (ash 1 64)))))
          (client-send-request client "prompt.answer"
                               (list "prompt_id" (%encode-wire-id client prompt-id)
                                     "prompt_epoch" (%encode-wire-id client prompt-epoch)
                                     "cancel" (when cancel :true)
                                     "option_index" (cond
                                                      (has-option option-index)
                                                      ((and cancel (not has-v2-answer)) -1)
                                                      (t nil))
                                     "selected_indices" (when has-selected sel-vec)
                                     "custom_text" (when (stringp custom-text) custom-text)
                                     "answers" (when has-answers ans-vec)
                                     "request_id" request-id)
                               :non-idempotent-p t
                               :peer-id peer-id :on-success on-success :on-error on-error))
        (client-send-request client "question.answer"
                             (list "prompt_id" (%encode-wire-id client prompt-id)
                                   "prompt_epoch" (%encode-wire-id client prompt-epoch)
                                   "option_index" option-index
                                   "text" (or text custom-text)
                                   "cancel" (when cancel :true)
                                   "request_id" request-id)
                             :non-idempotent-p t
                             :peer-id peer-id :on-success on-success :on-error on-error))))

(defun send-resume (client &key epoch cursor peer-id on-success on-error)
  (let* ((fleet (client-fleet client))
         (ep (or epoch (fleet-epoch fleet)))
         (cur (or cursor (fleet-cursor fleet))))
    (client-send-request client "resume"
                         (list "epoch" (%encode-wire-id client ep)
                               "cursor" (%encode-wire-id client cur))
                         :context (list (parse-u64-id ep) (parse-u64-id cur) (fleet-cursor fleet))
                         :peer-id peer-id :on-success on-success :on-error on-error)))

(defun find-transcript (client session-id &key peer-id on-success on-error)
  "Find a transcript file on a phone.v1 bridge."
  (client-send-request client "transcript.find" (list "session_id" (%encode-wire-id client session-id))
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun tail-transcript (client path offset &key (max-bytes 131072) peer-id on-success on-error)
  "Read a bounded transcript chunk on a phone.v1 bridge."
  (client-send-request client "transcript.tail"
                       (list "path" path "offset" offset "max_bytes" max-bytes)
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun create-shell-tab (client space-id &key (template "shell") cwd title argv peer-id
                                            on-success on-error)
  "Create a populated tab. The v1 bridge starts the shell itself. In v2
create the terminal first and close it only on a definite tab failure."
  (if (eq :v1 (client-protocol client))
      (create-tab client space-id :template template :cwd cwd :title title :peer-id peer-id
                  :on-success on-success :on-error on-error)
      (create-terminal
       client :cwd cwd :argv (or argv (unless (equal template "shell") (list template)))
       :peer-id peer-id :on-error on-error
       :on-success
       (lambda (result)
         (let ((sid (%jget-u64 result "session_id")))
           (create-tab
            client space-id :session-id sid :cwd cwd :title title :template template
            :peer-id peer-id :on-success on-success
            :on-error (lambda (err)
                        (when (and (typep err 'side2-rpc-error)
                                   (eq :failed (side2-rpc-error-outcome err)))
                          (close-terminal client sid :peer-id peer-id))
                        (when on-error (funcall on-error err)))))))))
