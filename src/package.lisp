;;;; package.lisp — Package definitions for cl-side2

(defpackage #:cl-side2
  (:use #:cl)
  (:nicknames #:side2)
  (:export
   ;; Conditions
   #:side2-error
   #:side2-error-host
   #:side2-error-reason
   #:side2-protocol-error
   #:side2-protocol-error-close-code
   #:side2-auth-error
   #:side2-transport-error
   #:side2-transport-error-kind
   #:side2-disconnected
   #:side2-backpressure-error
   #:side2-rpc-error
   #:side2-rpc-error-code
   #:side2-rpc-error-message
   #:side2-rpc-error-outcome
   #:side2-rpc-error-request-id
   #:side2-rpc-error-method

   ;; JSON codec & lossless uint64 IDs
   #:json-parse
   #:json-stringify
   #:jhash
   #:jget
   #:jtruthy
   #:parse-u64-id
   #:format-u64-id
   #:id-equal

   ;; RFC 6455 WebSocket codec
   #:+ws-opcode-cont+
   #:+ws-opcode-text+
   #:+ws-opcode-binary+
   #:+ws-opcode-close+
   #:+ws-opcode-ping+
   #:+ws-opcode-pong+
   #:+ws-subprotocol-v2+
   #:+ws-subprotocol-v1+
   #:sha1-octets
   #:base64-encode
   #:base64-decode
   #:ws-expected-accept
   #:utf8-valid-p
   #:octets-to-utf8-string
   #:string-to-utf8-octets
   #:ws-build-handshake-request
   #:ws-parse-handshake-response
   #:ws-encode-frame
   #:ws-encode-close-frame
   #:ws-decoder
   #:make-ws-decoder
   #:ws-decoder-reset
   #:ws-decoder-feed

   ;; Binary "S2F2" terminal grid frame codec & grid
   #:+s2f2-flag-snapshot+
   #:+s2f2-flag-alt-screen+
   #:+s2f2-flag-cursor-visible+
   #:*max-grid-cols*
   #:*max-grid-rows*
   #:*max-grid-cells*
   #:side2-grid
   #:make-side2-grid
   #:grid-cols
   #:grid-rows
   #:grid-capacity
   #:grid-cursor-x
   #:grid-cursor-y
   #:grid-cursor-visible
   #:grid-cursor-style
   #:grid-alt-screen
   #:grid-generation
   #:grid-session-id
   #:grid-codepoints
   #:grid-fg
   #:grid-bg
   #:grid-style
   #:grid-dirty-rows
   #:grid-ensure-size
   #:grid-clear
   #:grid-mark-row-dirty
   #:grid-row-dirty-p
   #:grid-clear-dirty
   #:grid-cell-index
   #:grid-row-text
   #:decode-s2f2-frame
   #:encode-s2f2-frame
   #:apply-json-terminal-frame

   ;; Canonical CLOS Model
   #:side2-fleet
   #:fleet-hosts
   #:fleet-spaces
   #:fleet-tabs
   #:fleet-sessions
   #:fleet-tombstones
   #:fleet-questions
   #:fleet-active-space-id
   #:fleet-default-peer-id
   #:fleet-workspace-rev
   #:fleet-epoch
   #:fleet-cursor
   #:fleet-conn-generation
   #:fleet-list-hosts
   #:fleet-list-spaces
   #:fleet-list-tabs
   #:fleet-list-sessions
   #:fleet-list-questions
   #:fleet-find-host
   #:fleet-find-space
   #:fleet-find-tab
   #:fleet-find-session
   #:fleet-find-question

   #:side2-host
   #:host-peer-id
   #:host-daemon-id
   #:host-boot-id
   #:host-label
   #:host-status
   #:host-protocol-version
   #:host-epoch
   #:host-cursor
   #:host-sizing-policies
   #:host-capabilities

   #:side2-space
   #:space-peer-id
   #:space-daemon-id
   #:space-id
   #:space-name
   #:space-cwd
   #:space-active-tab-id
   #:space-tab-order
   #:space-labels

   #:side2-tab
   #:tab-peer-id
   #:tab-daemon-id
   #:tab-id
   #:tab-space-id
   #:tab-title
   #:tab-pinned
   #:tab-labels
   #:tab-shells
   #:tab-panes
   #:tab-active-shell-index
   #:tab-active-session-id

   #:side2-pane
   #:pane-kind
   #:pane-session-id
   #:pane-buffer-id
   #:pane-name
   #:pane-harness
   #:pane-cwd

   #:side2-session
   #:session-peer-id
   #:session-daemon-id
   #:session-boot-id
   #:session-id
   #:session-space-id
   #:session-tab-id
   #:session-pane-name
   #:session-tab-title
   #:session-title
   #:session-harness
   #:session-external-id
   #:session-state
   #:session-detail
   #:session-question-pending
   #:session-alive
   #:session-lifecycle
   #:session-exit-status
   #:session-term-signal
   #:session-attention
   #:session-unread
   #:session-created-at-ms
   #:session-last-activity-ms
   #:session-cols
   #:session-rows
   #:session-generation
   #:session-grid
   #:session-scrollback-total
   #:session-scrollback-start
   #:session-scrollback-rows
   #:session-transcript-epoch
   #:session-transcript-cursor
   #:session-transcript-entries
   #:session-transcript-list
   #:session-transcript-first-display-pos
   #:session-transcript-truncated-p
   #:session-transcript-changes
   #:session-transcript-removed-uids
   #:session-transcript-reset-p
   #:session-display-name

   #:side2-prompt-option
   #:prompt-option-label
   #:prompt-option-description
   #:prompt-option-recommended-p

   #:side2-prompt-question
   #:prompt-question-id
   #:prompt-question-header
   #:prompt-question-text
   #:prompt-question-options
   #:prompt-question-multi-select-p
   #:prompt-question-allow-custom-p
   #:prompt-question-custom-placeholder

   #:side2-question
   #:question-peer-id
   #:question-daemon-id
   #:question-prompt-id
   #:question-prompt-epoch
   #:question-session-id
   #:question-text
   #:question-options
   #:question-status
   #:question-schema-version
   #:question-title
   #:question-multi-select-p
   #:question-allow-custom-p
   #:question-custom-placeholder
   #:question-items

   #:side2-chat-entry
   #:chat-entry-uid
   #:chat-entry-display-pos
   #:chat-entry-rev
   #:chat-entry-epoch
   #:chat-entry-cursor
   #:chat-entry-role
   #:chat-entry-kind
   #:chat-entry-status
   #:chat-entry-text
   #:chat-entry-detail
   #:chat-entry-tool-name
   #:chat-entry-exit-code
   #:chat-entry-attachments
   #:chat-entry-raw

   ;; Explicit Transport Protocol
   #:transport-connect
   #:transport-fd
   #:open-ws-stream
   #:open-verified-tls-io
   #:validate-ws-endpoints
   #:transport-wants-write-p
   #:transport-fds
   #:transport-next-deadline-ms
   #:transport-poll
   #:transport-send-text
   #:transport-send-binary
   #:transport-close
   #:transport-state
   #:transport-generation
   #:transport-subprotocol

   ;; Reconnect backoff helper
   #:reconnect-backoff
   #:make-reconnect-backoff
   #:backoff-next-delay-ms
   #:backoff-note-connected
   #:backoff-note-disconnected
   #:backoff-reset
   #:backoff-attempt

   ;; Client & Deterministic Reducer
   #:side2-client
   #:make-client
   #:client-fleet
   #:client-transport
   #:client-protocol
   #:client-connected-p
   #:client-conn-generation
   #:client-needs-resync-p
   #:client-resync-reason
   #:client-pending-count
   #:client-expire-requests
   #:client-next-deadline-ms
   #:client-request-timeout-ms
   #:client-attached-session
   #:client-connect
   #:client-disconnect
   #:client-poll
   #:client-handle-message #:client-handle-text-message #:event-payload
   #:client-handle-binary-frame
   #:client-handle-disconnect
   #:client-send-request
   #:client-get-draft
   #:client-set-draft
   #:client-clear-draft
   #:client-clear-local-flags
   #:client-on-event

   ;; High-level RPC Helpers
   #:list-terminals
   #:get-workspace
   #:select-space
   #:select-tab
   #:update-tab
   #:review-request
   #:fleet-request
   #:fetch-image
   #:client-backoff #:client-next-req-id
   #:client-target-peer
   #:client-desktop-p
   #:client-buffer-review-p
   #:create-space
   #:rename-space
   #:delete-space
   #:create-shell-tab
   #:create-tab
   #:rename-tab
   #:close-tab
   #:add-shell
   #:select-shell
   #:attach-terminal
   #:detach-terminal
   #:send-input
   #:send-key
   #:encode-ghostty-mods
   #:encode-ghostty-key
   #:send-paste
   #:resize-terminal
   #:rename-terminal
   #:close-terminal
   #:clear-flags
   #:read-scrollback
   #:find-transcript #:tail-transcript
   #:subscribe-transcript
   #:unsubscribe-transcript
   #:create-terminal
   #:list-agents #:list-prompts
   #:answer-question
   #:send-resume

   ;; Mock Transport (zero sockets, deterministic)
   #:mock-transport
   #:make-mock-transport
   #:mock-transport-inject-open
   #:mock-transport-inject-text
   #:mock-transport-inject-binary
   #:mock-transport-inject-close
   #:mock-transport-inject-error
   #:mock-transport-pop-sent
   #:mock-transport-sent-messages
   #:mock-transport-clear-sent
   #:mock-transport-set-deadline

   ;; Live Transports (defined in cl-side2/transport)
   #:ws-socket-transport
   #:ws-unix-transport
   #:make-ws-unix-transport
   #:ws-tcp-transport
   #:make-ws-tcp-transport
   #:tcp-transport-winner-endpoint
   #:default-side2-ws-unix-path

   ;; Endpoint configuration shared with external dialers in cl-side2/core
   #:ws-endpoint
   #:make-ws-endpoint
   #:ws-endpoint-host
   #:ws-endpoint-port
   #:ws-endpoint-path
   #:ws-endpoint-tls-p
   #:ws-endpoint-expected-pin
   #:parse-ws-url
   #:parse-ws-urls
   #:monotonic-ms))
