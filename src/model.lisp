;;;; model.lisp — Canonical CLOS domain model, explicit identity keys, transport contract & backoff
;;;;
;;;; Never key state or mutations on mutable display labels.
;;;; Always preserve explicit peer-id, daemon-id, boot-id, epoch, cursor, and conn-generation.

(in-package #:cl-side2)

;;; ============================================================================
;;; Canonical CLOS Model Classes
;;; ============================================================================

(defclass side2-host ()
  ((peer-id          :initarg :peer-id          :initform ""        :accessor host-peer-id)
   (daemon-id        :initarg :daemon-id        :initform 0         :accessor host-daemon-id)
   (boot-id          :initarg :boot-id          :initform ""        :accessor host-boot-id)
   (label            :initarg :label            :initform ""        :accessor host-label)
   (status           :initarg :status           :initform "online"  :accessor host-status)
   (protocol-version :initarg :protocol-version :initform nil       :accessor host-protocol-version)
   (epoch            :initarg :epoch            :initform 0         :accessor host-epoch)
   (cursor           :initarg :cursor           :initform 0         :accessor host-cursor)
   (sizing-policies  :initarg :sizing-policies  :initform nil       :accessor host-sizing-policies)
   (capabilities     :initarg :capabilities     :initform nil       :accessor host-capabilities)))

(defmethod print-object ((h side2-host) stream)
  (print-unreadable-object (h stream :type t)
    (format stream "~A (daemon=~D status=~A)"
            (host-peer-id h) (host-daemon-id h) (host-status h))))

(defclass side2-space ()
  ((peer-id       :initarg :peer-id       :initform ""  :accessor space-peer-id)
   (daemon-id     :initarg :daemon-id     :initform 0   :accessor space-daemon-id)
   (space-id      :initarg :space-id      :initform 0   :accessor space-id)
   (name          :initarg :name          :initform ""  :accessor space-name)
   (cwd           :initarg :cwd           :initform ""  :accessor space-cwd)
   (active-tab-id :initarg :active-tab-id :initform nil :accessor space-active-tab-id)
   (tab-order     :initarg :tab-order     :initform nil :accessor space-tab-order)
   (labels        :initarg :labels        :initform nil :accessor space-labels)))

(defmethod print-object ((sp side2-space) stream)
  (print-unreadable-object (sp stream :type t)
    (format stream "#~D ~A@~A" (space-id sp) (space-name sp) (space-peer-id sp))))

(defclass side2-pane ()
  ((kind       :initarg :kind       :initform "terminal" :accessor pane-kind)
   (session-id :initarg :session-id :initform nil        :accessor pane-session-id)
   (buffer-id  :initarg :buffer-id  :initform nil        :accessor pane-buffer-id)
   (pane-name  :initarg :pane-name  :initform ""         :accessor pane-name)
   (harness    :initarg :harness    :initform ""         :accessor pane-harness)
   (cwd        :initarg :cwd        :initform ""         :accessor pane-cwd)))

(defmethod print-object ((p side2-pane) stream)
  (print-unreadable-object (p stream :type t)
    (format stream "~A~@[ sid=~D~]~@[ ~A~]"
            (pane-kind p) (pane-session-id p)
            (and (> (length (pane-name p)) 0) (pane-name p)))))

(defclass side2-tab ()
  ((peer-id            :initarg :peer-id            :initform ""  :accessor tab-peer-id)
   (daemon-id          :initarg :daemon-id          :initform 0   :accessor tab-daemon-id)
   (tab-id             :initarg :tab-id             :initform 0   :accessor tab-id)
   (space-id           :initarg :space-id           :initform 0   :accessor tab-space-id)
   (title              :initarg :title              :initform ""  :accessor tab-title)
   (pinned             :initarg :pinned             :initform nil :accessor tab-pinned)
   (labels             :initarg :labels             :initform nil :accessor tab-labels)
   (panes              :initarg :shells :initarg :panes :initform nil :accessor tab-shells :accessor tab-panes)
   (active-shell-index :initarg :active-shell-index :initform 0   :accessor tab-active-shell-index)
   (active-session-id  :initarg :active-session-id  :initform nil :accessor tab-active-session-id)))

(defmethod print-object ((tb side2-tab) stream)
  (print-unreadable-object (tb stream :type t)
    (format stream "#~D ~A (space=#~D)" (tab-id tb) (tab-title tb) (tab-space-id tb))))

(defclass side2-chat-entry ()
  ((uid         :initarg :uid         :initform ""       :accessor chat-entry-uid)
   (display-pos :initarg :display-pos :initform 0        :accessor chat-entry-display-pos)
   (rev         :initarg :rev         :initform 0        :accessor chat-entry-rev)
   (epoch       :initarg :epoch       :initform 0        :accessor chat-entry-epoch)
   (cursor      :initarg :cursor      :initform 0        :accessor chat-entry-cursor)
   (role        :initarg :role        :initform ""       :accessor chat-entry-role)
   (kind        :initarg :kind        :initform ""       :accessor chat-entry-kind)
   (status      :initarg :status      :initform "complete" :accessor chat-entry-status)
   (text        :initarg :text        :initform ""       :accessor chat-entry-text)
   (detail      :initarg :detail      :initform ""       :accessor chat-entry-detail)
   (tool-name   :initarg :tool-name   :initform ""       :accessor chat-entry-tool-name)
   (exit-code   :initarg :exit-code   :initform nil      :accessor chat-entry-exit-code)
   (attachments :initarg :attachments :initform nil      :accessor chat-entry-attachments)
   (raw         :initarg :raw         :initform nil      :accessor chat-entry-raw)))

(defmethod print-object ((e side2-chat-entry) stream)
  (print-unreadable-object (e stream :type t)
    (format stream "~A pos=~D rev=~D ~A:~A"
            (chat-entry-uid e) (chat-entry-display-pos e) (chat-entry-rev e)
            (chat-entry-role e) (chat-entry-status e))))

(defgeneric session-created-at-ms (session)
  (:documentation "Return the Unix epoch creation timestamp in milliseconds for SESSION, or NIL if unknown."))

(defgeneric (setf session-created-at-ms) (value session)
  (:documentation "Set the Unix epoch creation timestamp in milliseconds for SESSION (or NIL if unknown)."))

(defgeneric session-last-activity-ms (session)
  (:documentation "Return the Unix epoch timestamp in milliseconds of the last recorded activity for SESSION, or NIL if unknown."))

(defgeneric (setf session-last-activity-ms) (value session)
  (:documentation "Set the Unix epoch timestamp in milliseconds of the last recorded activity for SESSION (or NIL if unknown)."))

(defgeneric session-external-id (session)
  (:documentation "Return the agent's external session ID, or the empty string if unknown. IDs are local to a harness."))

(defgeneric (setf session-external-id) (value session)
  (:documentation "Record the agent's external session ID on SESSION. An empty string clears it."))

(defclass side2-session ()
  ((peer-id           :initarg :peer-id           :initform ""      :accessor session-peer-id)
   (daemon-id         :initarg :daemon-id         :initform 0       :accessor session-daemon-id)
   (boot-id           :initarg :boot-id           :initform ""      :accessor session-boot-id)
   (session-id        :initarg :session-id        :initform 0       :accessor session-id)
   (space-id          :initarg :space-id          :initform nil     :accessor session-space-id)
   (tab-id            :initarg :tab-id            :initform nil     :accessor session-tab-id)
   (pane-name         :initarg :pane-name         :initform ""      :accessor session-pane-name)
   (tab-title         :initarg :tab-title         :initform ""      :accessor session-tab-title)
   (title             :initarg :title             :initform ""      :accessor session-title)
   (harness           :initarg :harness           :initform "shell" :accessor session-harness)
   (external-id       :initarg :external-id       :initform ""      :accessor session-external-id)
   (state             :initarg :state             :initform "idle"  :accessor session-state)
   (detail            :initarg :detail            :initform ""      :accessor session-detail)
   (question-pending  :initarg :question-pending :initform nil     :accessor session-question-pending)
   (alive             :initarg :alive             :initform t       :accessor session-alive)
   (lifecycle         :initarg :lifecycle         :initform :active :accessor session-lifecycle)
   (exit-status       :initarg :exit-status       :initform -1      :accessor session-exit-status)
   (term-signal       :initarg :term-signal       :initform 0       :accessor session-term-signal)
   (attention         :initarg :attention         :initform nil     :accessor session-attention)
   (unread            :initarg :unread            :initform nil     :accessor session-unread)
   (created-at-ms     :initarg :created-at-ms     :initform nil     :accessor session-created-at-ms
                      :documentation "Unix epoch creation timestamp in milliseconds, or NIL when unknown.")
   (last-activity-ms  :initarg :last-activity-ms  :initform nil     :accessor session-last-activity-ms
                      :documentation "Unix epoch timestamp in milliseconds of the last activity, or NIL when unknown.")
   (cols              :initarg :cols              :initform 80      :accessor session-cols)
   (rows              :initarg :rows              :initform 24      :accessor session-rows)
   (generation        :initarg :generation        :initform 0       :accessor session-generation)
   (grid              :initarg :grid              :initform (make-side2-grid) :accessor session-grid)
   (scrollback-total  :initarg :scrollback-total  :initform 0       :accessor session-scrollback-total)
   (scrollback-start  :initarg :scrollback-start  :initform 0       :accessor session-scrollback-start)
   (scrollback-rows   :initarg :scrollback-rows   :initform nil     :accessor session-scrollback-rows)
   (transcript-epoch  :initarg :transcript-epoch  :initform nil     :accessor session-transcript-epoch)
   (transcript-cursor :initarg :transcript-cursor :initform 0       :accessor session-transcript-cursor)
   ;; The list holds UIDs, so revising an existing tool never moves it.
   (transcript-order  :initform nil :accessor %transcript-order)
   (transcript-tail   :initform nil :accessor %transcript-tail)
   (transcript-floor  :initform 0 :accessor session-transcript-first-display-pos)
   (transcript-cut    :initform nil :accessor session-transcript-truncated-p)
   (transcript-changes :initform nil :accessor session-transcript-changes)
   (transcript-removed :initform nil :accessor session-transcript-removed-uids)
   (transcript-reset  :initform nil :accessor session-transcript-reset-p)
   (transcript-entries :initarg :transcript-entries
                       :initform (make-hash-table :test #'equal)
                       :accessor session-transcript-entries)))

(defun session-display-name (s)
  "Human display label for session S (never used as an identity key)."
  (cond
    ((> (length (session-pane-name s)) 0) (session-pane-name s))
    ((> (length (session-tab-title s)) 0) (session-tab-title s))
    ((> (length (session-title s)) 0)     (session-title s))
    (t (format nil "term-~D" (session-id s)))))

(defun %transcript-entry-before-p (a b)
  (let ((pa (chat-entry-display-pos a)) (pb (chat-entry-display-pos b)))
    (if (= pa pb)
        (string< (chat-entry-uid a) (chat-entry-uid b))
        (< pa pb))))

(defun %ensure-transcript-order (s)
  ;; Also handles pre-existing live sessions and caller-supplied initial tables.
  (let ((table (session-transcript-entries s)))
    (when (and (null (%transcript-order s)) (plusp (hash-table-count table)))
      (setf (%transcript-order s)
            (sort (loop for uid being the hash-keys of table collect uid)
                  #'%transcript-entry-before-p :key (lambda (id) (gethash id table)))
            (%transcript-tail s) (last (%transcript-order s))))))

(defun session-transcript-list (s)
  "Return a fresh ordered list of the retained entries. For one :TRANSCRIPT-ENTRIES
callback use SESSION-TRANSCRIPT-CHANGES, -REMOVED-UIDS and -RESET-P instead."
  (%ensure-transcript-order s)
  (let ((table (session-transcript-entries s)))
    (loop for uid in (%transcript-order s) collect (gethash uid table))))

(defmethod print-object ((s side2-session) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "#~D ~A@~A (~A ~A)"
            (session-id s) (session-harness s) (session-peer-id s)
            (session-lifecycle s) (session-state s))))

(defclass side2-prompt-option ()
  ((label         :initarg :label         :initform ""  :accessor prompt-option-label
                  :documentation "Primary display label for this prompt option.")
   (description   :initarg :description   :initform ""  :accessor prompt-option-description
                  :documentation "Optional explanatory description for this option.")
   (recommended-p :initarg :recommended-p :initform nil :accessor prompt-option-recommended-p
                  :documentation "Non-NIL when this option is marked as recommended."))
  (:documentation "A single selectable option within a SIDE2 Prompt V2 question."))

(defmethod print-object ((opt side2-prompt-option) stream)
  (print-unreadable-object (opt stream :type t)
    (format stream "~S~@[ (recommended)~]"
            (prompt-option-label opt)
            (prompt-option-recommended-p opt))))

(defclass side2-prompt-question ()
  ((id                 :initarg :id                 :initform ""  :accessor prompt-question-id
                       :documentation "Stable question identifier within a batched prompt.")
   (header             :initarg :header             :initform ""  :accessor prompt-question-header
                       :documentation "Short section/tab header for this question.")
   (text               :initarg :text               :initform ""  :accessor prompt-question-text
                       :documentation "Full prompt question text.")
   (options            :initarg :options            :initform nil :accessor prompt-question-options
                       :documentation "List of SIDE2-PROMPT-OPTION instances for this question.")
   (multi-select-p     :initarg :multi-select-p     :initform nil :accessor prompt-question-multi-select-p
                       :documentation "Non-NIL when multiple options may be selected.")
   (allow-custom-p     :initarg :allow-custom-p     :initform t   :accessor prompt-question-allow-custom-p
                       :documentation "Non-NIL when free-form custom text replies are allowed.")
   (custom-placeholder :initarg :custom-placeholder :initform ""  :accessor prompt-question-custom-placeholder
                       :documentation "Optional placeholder string for the custom text input."))
  (:documentation "One question item inside a SIDE2 prompt (single or batched Prompt V2)."))

(defmethod print-object ((pq side2-prompt-question) stream)
  (print-unreadable-object (pq stream :type t)
    (format stream "~@[~A ~]~S (~D options)"
            (and (> (length (prompt-question-id pq)) 0) (prompt-question-id pq))
            (prompt-question-text pq)
            (length (prompt-question-options pq)))))

(defclass side2-question ()
  ((peer-id            :initarg :peer-id            :initform ""        :accessor question-peer-id)
   (daemon-id          :initarg :daemon-id          :initform 0         :accessor question-daemon-id)
   (prompt-id          :initarg :prompt-id          :initform 0         :accessor question-prompt-id)
   (prompt-epoch       :initarg :prompt-epoch       :initform 0         :accessor question-prompt-epoch)
   (session-id         :initarg :session-id         :initform 0         :accessor question-session-id)
   (text               :initarg :text               :initform ""        :accessor question-text)
   (options            :initarg :options            :initform nil       :accessor question-options)
   (status             :initarg :status             :initform "pending" :accessor question-status)
   (schema-version     :initarg :schema-version     :initform 1         :accessor question-schema-version
                       :documentation "Prompt wire schema version (1 for legacy, 2 for Prompt V2).")
   (title              :initarg :title              :initform ""        :accessor question-title
                       :documentation "Optional title for the prompt.")
   (multi-select-p     :initarg :multi-select-p     :initform nil       :accessor question-multi-select-p
                       :documentation "Non-NIL when multiple options may be selected.")
   (allow-custom-p     :initarg :allow-custom-p     :initform nil       :accessor question-allow-custom-p
                       :documentation "Non-NIL when free-form custom text replies are accepted.")
   (custom-placeholder :initarg :custom-placeholder :initform ""        :accessor question-custom-placeholder
                       :documentation "Optional placeholder string for custom text input.")
   (questions          :initarg :questions :initarg :items :initform nil :accessor question-items
                       :documentation "Ordered list of SIDE2-PROMPT-QUESTION items in this prompt."))
  (:documentation "An outstanding user prompt/question from a SIDE2 session."))

(defmethod print-object ((q side2-question) stream)
  (print-unreadable-object (q stream :type t)
    (format stream "#~D/e~D@~A sid=~D"
            (question-prompt-id q) (question-prompt-epoch q)
            (question-peer-id q) (question-session-id q))))

(defclass side2-fleet ()
  ((hosts           :initarg :hosts           :initform (make-hash-table :test #'equal) :accessor fleet-hosts)
   (spaces          :initarg :spaces          :initform (make-hash-table :test #'equal) :accessor fleet-spaces)
   (tabs            :initarg :tabs            :initform (make-hash-table :test #'equal) :accessor fleet-tabs)
   (sessions        :initarg :sessions        :initform (make-hash-table :test #'equal) :accessor fleet-sessions)
   (tombstones      :initarg :tombstones      :initform (make-hash-table :test #'equal) :accessor fleet-tombstones)
   (questions       :initarg :questions       :initform (make-hash-table :test #'equal) :accessor fleet-questions)
   (active-space-id :initarg :active-space-id :initform nil :accessor fleet-active-space-id)
   (default-peer-id :initarg :default-peer-id :initform ""  :accessor fleet-default-peer-id)
   (workspace-rev   :initarg :workspace-rev   :initform 0   :accessor fleet-workspace-rev)
   (epoch           :initarg :epoch           :initform 0   :accessor fleet-epoch)
   (cursor          :initarg :cursor          :initform 0   :accessor fleet-cursor)
   (conn-generation :initarg :conn-generation :initform 0   :accessor fleet-conn-generation)))

;;; ============================================================================
;;; Fleet Key & Lookup Helpers (Always keyed on stable peer-id + numeric IDs)
;;; ============================================================================

(defun %fleet-resolve-peer (fleet peer-id)
  (if (and (stringp peer-id) (> (length peer-id) 0))
      peer-id
      (fleet-default-peer-id fleet)))

(defun %entity-key (peer-id id)
  (cons (or peer-id "") (parse-u64-id id)))

(defun %question-key (peer-id prompt-id prompt-epoch)
  (list (or peer-id "") (parse-u64-id prompt-id) (parse-u64-id prompt-epoch)))

(defun fleet-find-host (fleet peer-id)
  (gethash (%fleet-resolve-peer fleet peer-id) (fleet-hosts fleet)))

(defun fleet-find-space (fleet space-id &key peer-id)
  (gethash (%entity-key (%fleet-resolve-peer fleet peer-id) space-id) (fleet-spaces fleet)))

(defun fleet-find-tab (fleet tab-id &key peer-id)
  (gethash (%entity-key (%fleet-resolve-peer fleet peer-id) tab-id) (fleet-tabs fleet)))

(defun fleet-find-session (fleet session-id &key peer-id include-removed)
  (let ((k (%entity-key (%fleet-resolve-peer fleet peer-id) session-id)))
    (or (gethash k (fleet-sessions fleet))
        (and include-removed (gethash k (fleet-tombstones fleet))))))

(defun fleet-find-question (fleet prompt-id prompt-epoch &key peer-id)
  (gethash (%question-key (%fleet-resolve-peer fleet peer-id) prompt-id prompt-epoch)
           (fleet-questions fleet)))

(defun fleet-list-hosts (fleet)
  (let ((out nil))
    (maphash (lambda (k v) (declare (ignore k)) (push v out)) (fleet-hosts fleet))
    (sort out #'string< :key #'host-peer-id)))

(defun fleet-list-spaces (fleet &key peer-id)
  (let ((out nil))
    (maphash (lambda (k v)
               (declare (ignore k))
               (when (or (null peer-id) (string= (space-peer-id v) peer-id))
                 (push v out)))
             (fleet-spaces fleet))
    (sort out (lambda (a b)
                (if (string= (space-peer-id a) (space-peer-id b))
                    (< (space-id a) (space-id b))
                    (string< (space-peer-id a) (space-peer-id b)))))))

(defun fleet-list-tabs (fleet &key peer-id space-id)
  (let ((out nil)
        (sp-id (when space-id (parse-u64-id space-id))))
    (maphash (lambda (k v)
               (declare (ignore k))
               (when (and (or (null peer-id) (string= (tab-peer-id v) peer-id))
                          (or (null sp-id) (= (tab-space-id v) sp-id)))
                 (push v out)))
             (fleet-tabs fleet))
    (sort out (lambda (a b)
                (if (string= (tab-peer-id a) (tab-peer-id b))
                    (< (tab-id a) (tab-id b))
                    (string< (tab-peer-id a) (tab-peer-id b)))))))

(defun fleet-list-sessions (fleet &key peer-id space-id include-removed)
  (let ((out nil)
        (sp-id (when space-id (parse-u64-id space-id))))
    (flet ((collect-from (ht)
             (maphash (lambda (k v)
                        (declare (ignore k))
                        (when (and (or (null peer-id) (string= (session-peer-id v) peer-id))
                                   (or (null sp-id) (eql (session-space-id v) sp-id)))
                          (push v out)))
                      ht)))
      (collect-from (fleet-sessions fleet))
      (when include-removed
        (collect-from (fleet-tombstones fleet))))
    (sort out (lambda (a b)
                (if (string= (session-peer-id a) (session-peer-id b))
                    (< (session-id a) (session-id b))
                    (string< (session-peer-id a) (session-peer-id b)))))))

(defun fleet-list-questions (fleet &key peer-id)
  (let ((out nil))
    (maphash (lambda (k v)
               (declare (ignore k))
               (when (or (null peer-id) (string= (question-peer-id v) peer-id))
                 (push v out)))
             (fleet-questions fleet))
    (sort out (lambda (a b)
                (if (string= (question-peer-id a) (question-peer-id b))
                    (< (question-prompt-id a) (question-prompt-id b))
                    (string< (question-peer-id a) (question-peer-id b)))))))

;;; ============================================================================
;;; Explicit Transport Contract (Generic Functions)
;;; ============================================================================

(defgeneric transport-connect (transport)
  (:documentation "Begin connecting TRANSPORT (non-blocking for socket transports). Increments generation."))

(defgeneric transport-fd (transport)
  (:documentation "Return primary integer readiness FD for poll/epoll/select, or NIL if none."))

(defgeneric transport-fds (transport)
  (:documentation "Return list of active integer readiness FDs (e.g. during multi-endpoint racing)."))

(defmethod transport-fds (transport)
  (let ((fd (transport-fd transport)))
    (if fd (list fd) nil)))

(defgeneric transport-wants-write-p (transport)
  (:documentation "Whether to wait for writable readiness in addition to reads."))

(defmethod transport-wants-write-p (transport)
  (declare (ignore transport))
  nil)

(defgeneric transport-next-deadline-ms (transport now-ms)
  (:documentation "Return monotonic deadline in ms when TRANSPORT next needs polling, or NIL."))

(defgeneric transport-poll (transport now-ms)
  (:documentation "Drive non-blocking I/O, handshake, keepalive ping/pong, and return event list:
  (:open SUBPROTOCOL) | (:text STRING) | (:binary OCTETS) | (:close CODE REASON) | (:error COND)."))

(defgeneric transport-send-text (transport text)
  (:documentation "Enqueue a UTF-8 WebSocket text message. Signals SIDE2-BACKPRESSURE-ERROR or SIDE2-DISCONNECTED."))

(defgeneric transport-send-binary (transport octets)
  (:documentation "Enqueue a WebSocket binary message. Signals SIDE2-BACKPRESSURE-ERROR or SIDE2-DISCONNECTED."))

(defgeneric transport-close (transport &key code reason)
  (:documentation "Initiate clean WebSocket close and release underlying FDs."))

(defgeneric transport-state (transport)
  (:documentation "Current state keyword: :disconnected :connecting :handshaking :open :closing :failed."))

(defgeneric transport-generation (transport)
  (:documentation "Monotonic connection generation integer (incremented on every connect attempt)."))

(defgeneric transport-subprotocol (transport)
  (:documentation "Negotiated WebSocket subprotocol string (e.g. \"side2.v2\" or \"side2.phone.v1\"), or NIL."))

;;; ============================================================================
;;; Monotonic Clock & Jittered Reconnect Backoff (32-bit/64-bit Safe)
;;; ============================================================================

(defun monotonic-ms ()
  "Pure-CL monotonic milliseconds (uses exact integer arithmetic, safe on 32-bit SBCL)."
  (truncate (* (get-internal-real-time) 1000) internal-time-units-per-second))

(defstruct (reconnect-backoff (:constructor %make-reconnect-backoff))
  (base-ms 250 :type integer)
  (max-ms 30000 :type integer)
  (healthy-reset-ms 10000 :type integer)
  (jitter-ratio 0.25d0 :type double-float)
  (attempt 0 :type integer)
  (connected-at-ms nil :type (or null integer))
  (jitter-fn nil)) ; optional (lambda (span-ms) -> integer in [-span, +span]) for deterministic tests

(defun make-reconnect-backoff (&key (base-ms 250)
                                    (max-ms 30000)
                                    (healthy-reset-ms 10000)
                                    (jitter-ratio 0.25d0)
                                    jitter-fn)
  "Create a jittered exponential reconnect backoff tracker that resets after a healthy session."
  (%make-reconnect-backoff :base-ms base-ms
                           :max-ms max-ms
                           :healthy-reset-ms healthy-reset-ms
                           :jitter-ratio (coerce jitter-ratio 'double-float)
                           :jitter-fn jitter-fn))

(defun backoff-reset (b)
  (setf (reconnect-backoff-attempt b) 0
        (reconnect-backoff-connected-at-ms b) nil)
  b)

(defun backoff-note-connected (b now-ms)
  "Record when a connection became open/healthy."
  (setf (reconnect-backoff-connected-at-ms b) now-ms)
  b)

(defun backoff-note-disconnected (b now-ms)
  "Record disconnect at NOW-MS. Resets attempt count if session stayed healthy >= healthy-reset-ms."
  (let ((since (reconnect-backoff-connected-at-ms b)))
    (when (and since (>= (- now-ms since) (reconnect-backoff-healthy-reset-ms b)))
      (setf (reconnect-backoff-attempt b) 0)))
  (setf (reconnect-backoff-connected-at-ms b) nil)
  b)

(defun backoff-next-delay-ms (b)
  "Compute next jittered reconnect delay in ms and increment attempt counter."
  (let* ((att (reconnect-backoff-attempt b))
         (shift (min att 20))
         (raw (min (reconnect-backoff-max-ms b)
                   (* (reconnect-backoff-base-ms b) (ash 1 shift))))
         (span (max 0 (truncate (* raw (reconnect-backoff-jitter-ratio b)))))
         (jitter (cond
                   ((zerop span) 0)
                   ((reconnect-backoff-jitter-fn b)
                    (funcall (reconnect-backoff-jitter-fn b) span))
                   (t (- (random (1+ (* 2 span))) span)))))
    (incf (reconnect-backoff-attempt b))
    (max 1 (min (reconnect-backoff-max-ms b) (+ raw jitter)))))
