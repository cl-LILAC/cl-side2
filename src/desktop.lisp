;;;; Additional side2.v2 operations used by interactive clients.
(in-package #:cl-side2)

(defun select-space (client space-id &key peer-id on-success on-error)
  "Select SPACE-ID on the owning daemon."
  (client-send-request client "space.select" (list "space_id" (%encode-wire-id client space-id))
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun select-tab (client space-id tab-id &key peer-id on-success on-error)
  "Select TAB-ID in SPACE-ID."
  (client-send-request client "tab.select"
                       (list "space_id" (%encode-wire-id client space-id)
                             "tab_id" (%encode-wire-id client tab-id))
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun update-tab (client tab-id revision nodes active &key title pinned peer-id on-success on-error)
  "Replace a flat tab at REVISION. Existing shells are identified by their original index."
  (client-send-request client "tab.update"
                       (list "tab_id" (%encode-wire-id client tab-id)
                             "workspace_rev" (%encode-wire-id client revision)
                             "nodes" nodes "active_leaf" active "title" title "pinned" pinned)
                       :peer-id peer-id :on-success on-success :on-error on-error))

(defun review-request (client operation &key buffer-id path proposal-id index accept
                                         peer-id on-success on-error)
  "Read a buffer or resolve a pending hunk using the desktop review protocol."
  (let ((method (ecase operation
                  (:list "buffer.list") (:open "buffer.open") (:get "buffer.get")
                  (:proposals "buffer.proposals") (:highlights "buffer.highlights")
                  (:diagnostics "buffer.diagnostics") (:annotations "buffer.annotations")
                  (:resolve "buffer.resolve"))))
    ;; A headless daemon still answers buffer.list with an empty array.
    ;; Avoid sending paths or stale review actions after a daemon upgrade.
    (when (and (client-connected-p client) (not (eq operation :list))
               (not (client-buffer-review-p client)))
      (let ((err (make-condition 'side2-rpc-error
                                 :code "unsupported"
                                 :message "This daemon has no editor. Open the file in a local editor."
                                 :outcome :not-sent :method method)))
        (if on-error
            (progn (%complete-callback client on-error err)
                   (return-from review-request nil))
            (error err))))
    (client-send-request client method
                         (list "buffer_id" (when buffer-id (%encode-wire-id client buffer-id))
                               "path" path "proposal_id" (when proposal-id (%encode-wire-id client proposal-id))
                               "index" index "accept" (when (eq operation :resolve)
                                                        (if accept :true :false)))
                         :non-idempotent-p (eq operation :resolve)
                         :peer-id peer-id :on-success on-success :on-error on-error)))

(defun fleet-request (client operation &key id ssh label (auto-connect t) on-success on-error)
  "Query the local fleet or maintain a named peer."
  (client-send-request client (ecase operation
                                (:list "fleet.status") (:upsert "fleet.peer.upsert")
                                (:remove "fleet.peer.remove") (:reconnect "fleet.peer.reconnect"))
                       (list "peer_id" id "ssh" ssh "label" label
                             "auto_connect" (when (eq operation :upsert)
                                              (if auto-connect :true :false)))
                       :non-idempotent-p (not (eq operation :list))
                       :on-success on-success :on-error on-error))

(defun fetch-image (client path &key cwd max-bytes peer-id on-success on-error)
  "Fetch a bounded image. The success callback receives a decoded byte vector and metadata."
  (client-send-request client "image.fetch"
                       (list "path" path "cwd" cwd "max_bytes" max-bytes)
                       :peer-id peer-id :on-error on-error
                       :on-success (lambda (reply)
                                     (when on-success
                                       (funcall on-success
                                                (base64-decode (jget reply "data_base64"))
                                                reply)))))

(defun list-agents (client &key peer-id on-success on-error)
  "Fetch the daemon's current agent states."
  (client-send-request client "agent.list" nil :peer-id peer-id
                       :on-success on-success :on-error on-error))
