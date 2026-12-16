# cl-side2

Pure Common Lisp client library for SIDE2 (`side2.v2` and `side2.phone.v1`).

## Features

- **Zero C++ FFI & Zero Quicklisp dependencies:** Pure Common Lisp (`cl-side2/core`) + SBCL's built-in `sb-bsd-sockets` (`cl-side2/transport`).
- **32-bit & 64-bit SBCL clean & image-dump safe:** No sockets, threads, tokens, or live FDs captured in dumped SBCL images; exact integer handling for 64-bit decimal-string IDs works identically on 32-bit x86 (29-bit fixnum) and 64-bit SBCL.
- **Dual wire compatibility:** Speaks both unified `side2.v2` (WS-over-UDS & WS-over-TCP, decimal-string `uint64` IDs, `"S2F2"` binary terminal frames, `TranscriptStream` upsert revisions, epoch/cursor continuity) and legacy `side2.phone.v1`.
- **Preallocated flat grid buffers:** `side2-grid` stores terminal cells in reusable typed arrays with per-row dirty bitmasks to minimize steady-state GC churn.
- **Explicit transport contract:** Readiness FDs (`transport-fd`/`transport-fds`), monotonic deadlines (`transport-next-deadline-ms`), non-blocking partial read/write drain, bounded send queue with backpressure errors, jittered reconnect backoff, Happy-Eyeballs multi-endpoint racing, and fail-closed TLS hooks.

## Systems

- `cl-side2/core` — JSON codec, RFC 6455 framing/handshake/UTF-8, `"S2F2"` binary frame codec, CLOS model, deterministic reducer, RPC helpers, and deterministic `mock-transport`.
- `cl-side2/transport` — `ws-socket-transport`, `ws-unix-transport` (`AF_UNIX`), and `ws-tcp-transport` (`AF_INET` + Happy-Eyeballs).
- `cl-side2` — Umbrella system loading both core and transport.

## Running Tests

```sh
make test
# or:
sbcl --noinform --non-interactive --load tests/run-tests.lisp
```
