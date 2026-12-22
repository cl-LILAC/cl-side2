# cl-side2

Pure Common Lisp client library for SIDE2 (`side2.v2` and `side2.phone.v1`).

## Features

- **Zero C++ FFI & Zero Quicklisp dependencies:** Pure Common Lisp (`cl-side2/core`) + SBCL's built-in `sb-bsd-sockets` (`cl-side2/transport`).
- **32-bit & 64-bit SBCL clean & image-dump safe:** No sockets, threads, tokens, or live FDs captured in dumped SBCL images; exact integer handling for 64-bit decimal-string IDs works identically on 32-bit x86 (29-bit fixnum) and 64-bit SBCL.
- **Dual wire compatibility:** Speaks both unified `side2.v2` (WS-over-UDS & WS-over-TCP, decimal-string `uint64` IDs, `"S2F2"` binary terminal frames, `TranscriptStream` upsert revisions, epoch/cursor continuity) and legacy `side2.phone.v1`.
- **Preallocated flat grid buffers:** `side2-grid` stores terminal cells in reusable typed arrays with per-row dirty bitmasks to minimize steady-state GC churn.
- **Explicit transport contract:** Readiness FDs (`transport-fd`/`transport-fds`), monotonic deadlines (`transport-next-deadline-ms`), non-blocking partial read/write drain, bounded send queue with backpressure errors, jittered reconnect backoff, Happy-Eyeballs multi-endpoint racing, and fail-closed TLS hooks.

## Systems

- `cl-side2/core` — JSON codec, RFC 6455 framing/handshake/UTF-8, `"S2F2"` binary frame codec, CLOS model, deterministic reducer, RPC helpers, the callback-based WebSocket transport, and deterministic `mock-transport`.
- `cl-side2/transport` — `ws-socket-transport`, `ws-unix-transport` (`AF_UNIX`), and `ws-tcp-transport` (`AF_INET` + Happy-Eyeballs).
- `cl-side2` — Umbrella system loading both core and transport.

## Verified WSS

For network credentials use `wss://`. The optional transport loads
OpenSSL 4 or 3 only for a TLS connection. Supply a private service's public
trust anchor with `:tls-ca-file` or omit it to use system roots. TLS 1.3,
certificate verification and a matching DNS or IP subject alternative name
are required before the HTTP upgrade. The TCP race selects a single socket
before sending credentials. Mixed cleartext and TLS URLs are refused.
Authenticated cleartext is limited to a loopback tunnel.

```lisp
(cl-side2:make-ws-tcp-transport
 :urls '("wss://workstation.example:8786/v2" "wss://192.0.2.12:8786/v2")
 :tls-ca-file #P"/path/to/public-ca.pem"
 :token token)
```

A custom `:tls-wrapper` must verify the server. Passing `nil` explicitly
disables WSS. External nonblocking dialers can load `src/tls.lisp` after
the core and call `open-verified-tls-io` without loading SB-BSD-SOCKETS.
The test target uses Python 3 and the OpenSSL CLI for ephemeral certificates.

## Desktop clients

Workbench uses the local v2 socket. With a daemon advertising `desktop`,
`select-space`, `select-tab`, `update-tab`, `review-request`, `fleet-request`
and `list-agents` expose the desktop operations. Use `create-shell-tab` to
create a terminal and bind it to a new tab. If tab creation fails definitively,
the helper requests cleanup of the newly created terminal.

Pass `:target-peer` to `make-client` to bind one client to a peer through
the local hub, or `:single-peer-p t` to isolate the hub's own sessions.
For a unified fleet, leave both unset. `client-poll` accepts an optional
binary consumer after the timestamp. Return true after applying a frame
to a native grid to avoid decoding the same frame into the Lisp grid.
`client-handle-message` accepts decoded JSON objects and `event-payload`
returns the fields of direct or enveloped events.

A unified v2 client negotiates a unique stream ID per binary attachment when
the welcome advertises `stream_id`. On an older daemon use one connection
per peer or host-qualified JSON for overlapping session IDs. A single-peer
client keeps the original binary shape for native grid consumers.

`session-question-pending` reports a visible asynchronous question independently
of `session-state`. A working session can need a reply. The flag defaults to
NIL on older servers and survives unrelated partial updates. It carries no
question text and does not create an answerable Side2 prompt.

## Requests and replay

`make-client` accepts `:request-timeout-ms` (default 30000). Override it for a
single `client-send-request` with `:timeout-ms`. An immediate failure signals
when no error callback is installed. With `:on-error`, the callback runs once
and dispatch returns NIL. A timed out or disconnected non-idempotent write
has outcome `:outcome-unknown`. Reconcile it before retrying. A successful
write with a malformed local projection has outcome `:committed`.
An exception in a UI or completion callback emits `:callback-error`.

Include `client-next-deadline-ms` when computing waits. `client-poll` expires
pending requests. Manual message pumps call `client-expire-requests` on ticks.
Replay validates epoch and sequence order, reduces events and then commits
the cursor. On `:resync-required` refresh the affected snapshots.

## Driving the transport

Wait for reads on `transport-fd` and include write readiness while
`transport-wants-write-p` is true. During a TCP race, watch every descriptor
from `transport-fds`. Use `transport-next-deadline-ms` for the next timer
in the `monotonic-ms` clock. Queued output no longer forces a zero timeout.
Call `client-poll` when a descriptor is ready or a deadline expires, then
refresh the descriptors before the next wait.

`open-ws-stream` takes ownership of an already connected descriptor through
read, write and close callbacks. It runs the same handshake, frame decoder,
flow control and ping/pong timers as the SBCL socket transports. Cadrlet
loads this code without loading `sb-bsd-sockets`.

## Running Tests

```sh
make test
# or:
sbcl --noinform --non-interactive --load tests/run-tests.lisp
```

## Integration checks

The four repositories use the shared GitHub Actions workflow in
`.github/workflows/side2-integration.yml`. Pull requests and pushes to
`main` run the changed repository alongside the other repositories' main
branches. The workflow fetches Glish for Cadrlet shell tests and glisp for
Generix.

For coordinated revisions, dispatch the cl-side2 workflow on the branch to
test and set the `companions` input to a JSON object. For example,
`{"side2d":"feat/side2-hardening","generix":"main","cadrlet":"main"}`.
Each value can be a branch, tag or full commit SHA accessible in the named
repository. Omitted companions default to main. Check the resolved commits
in the run log. The workflow runs both decoders against a freshly captured
daemon frame when the selected side2d checkout includes the capture helper.

To run the same checks with local revisions, place `side2d`, `cl-side2`,
`generix`, `cadrlet`, `glish` and `glisp` in one directory. From that directory run

```sh
make -C side2d daemon JOBS=2
bash cl-side2/tests/run-stack.sh
```

The runner uses temporary homes and disposable daemons. It covers WebSocket
frames, WSS Chat, MCP workspace operations, agent traffic and the two UIs. It requires an
executable daemon at `side2d/build/side2d` or the path in `SIDE2D`.

## Transcript windows

The synchronous `:transcript-entries` event carries the session. Apply
`session-transcript-reset-p` first, remove `session-transcript-removed-uids`,
then apply `session-transcript-changes` by UID and revision. These fields
describe the latest notification. Use `session-transcript-list` once when
opening a view. It returns a fresh list in display order.

The cache follows the daemon's `meta.first_display_pos` and keeps at most
600 entries even with older servers. `session-transcript-truncated-p`
indicates a partial history. A reset can reuse a previous epoch number,
for example after the last subscriber closes and reopens a stream.
