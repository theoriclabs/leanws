# Changelog

User-visible changes are recorded here. Versions use semantic versioning and
are published as `vX.Y.Z` Git tags and GitHub releases.

## [Unreleased]

### Changed

- Requires Lean `v4.37.1`. Updated `Handshake.encode` for
  `Std.Http.Internal.Encode.encode` (now writing directly into a
  `ByteArray` instead of `Std.Http.Internal.ChunkedBuffer`) and handled
  `Std.Http.URI.Host.empty` in `Client.socketAddress` as
  `ConnectError.missingHost`.

## [0.4.0] - 2026-11-24

### Changed

- Requires Lean `v4.36.0`.

## [0.3.0] - 2026-11-07

### Changed

- Requires Lean `v4.35.0` (previously `v4.34.1`); `lean-toolchain` is updated
  accordingly. No source changes were needed, and the build has no warnings.
- Autobahn testsuite result recorded in the README: all 301 non-extension
  cases pass on Lean `v4.35.0` (292 OK, 3 informational, 6 non-strict, no
  failures).

## [0.2.0] - 2026-10-09

### Added

- `Handshake.Reject.unauthorized`, answered with `401 Unauthorized`, so hosts
  can refuse an upgrade on missing or invalid credentials separately from the
  `403` origin rejection.

### Changed

- Requires Lean `v4.34.1` (previously `v4.33.0`); `lean-toolchain` is updated
  accordingly. `Std.Http`'s `URI.query` is now `Option URI.Query`;
  `Handshake.client` still sends a bare origin-form request target when the
  query is absent or empty.
- Autobahn testsuite result recorded in the README: all 301 non-extension
  cases pass on Lean `v4.34.1` (293 OK, 3 informational, 5 non-strict, no
  failures).

## [0.1.0] - 2026-09-18

Initial release: a Lean-native WebSocket library (RFC 6455) over
`Std.Http.Transport`, with no C code and no OpenSSL.

### Added

- `LeanWs.Frame`: pure framing with an incremental parser, all three length
  encodings, masking, and `FrameError` for reserved opcodes, fragmented or
  oversized control frames and invalid lengths.
- `LeanWs.Close`: registered close codes, `CloseInfo`, close-payload
  encoding and validation.
- `LeanWs.Message`: text and binary messages, `Limits` (1 MiB frames, 4 MiB
  messages, 1024 fragments), fragment reassembly with UTF-8 validation, and
  outbound fragmentation.
- `LeanWs.Sha1` and `LeanWs.Base64` with RFC test vectors, used for the
  `Sec-WebSocket-Accept` key.
- `LeanWs.Handshake`: server-side validation and subprotocol negotiation
  with a caller-supplied origin predicate, client request construction and
  response verification, `426`/`400`/`403`/`405` rejection responses, and
  wire parsers built on `Std.Http`'s H1 request-line and header parsers.
- `LeanWs.Session`: reader and writer tasks per connection over any
  `Transport`; bounded outbound queue with `SendError.queueFull` after
  `sendTimeoutMs`; bounded inbound queue; ping/pong; idle timeout with pings
  at half the interval; close handshake with a 2 s timeout; protocol failures
  reported with close codes `1002`, `1007` and `1009`.
- `LeanWs.Tcp`: a socket `Transport` whose receive selector never blocks a
  worker thread, for thousands of concurrent sessions.
- `LeanWs.Server`: accept loop with `maxSockets`, handshake time and byte
  budgets, one task per session, `drain` (closes with `1001`) and `shutdown`,
  plus `Server.upgrade` for custom listeners.
- `LeanWs.Client`: `ws://` connect with DNS resolution, connect and handshake
  timeouts, subprotocol negotiation and extra headers.
- `leanws_echo`, an echo server for manual checks and the Autobahn testsuite.
- Test suite: frame codec property tests, SHA-1/base64/handshake vectors,
  session tests over `Std.Http.Internal.Mock`, and loopback integration with
  1,000 concurrent sockets and 10,000 messages followed by a drain.

### Not included

- Extensions, including permessage-deflate (Autobahn cases 12–13).
- `wss://`; TLS is left to an ingress.
- A recorded Autobahn report; see the README for how to run it.

[Unreleased]: https://github.com/theoriclabs/leanws/compare/v0.4.0...HEAD
[0.4.0]: https://github.com/theoriclabs/leanws/compare/ca462d91b31196f43addd09a3f482a83ece2c39f...v0.4.0
[0.3.0]: https://github.com/theoriclabs/leanws/compare/v0.2.0...ca462d91b31196f43addd09a3f482a83ece2c39f
[0.2.0]: https://github.com/theoriclabs/leanws/compare/v0.1.0...v0.2.0
[0.1.0]: https://github.com/theoriclabs/leanws/releases/tag/v0.1.0
