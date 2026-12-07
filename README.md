# web-skeleton

HTTP/1.1 and WebSocket server for SBCL on Linux,
written from the syscalls up.
One declared dependency is `sb-bsd-sockets`.

The epoll event loop, the request parser, the chunked codec,
the WebSocket framing, SSE, an epoll-integrated outbound HTTP client,
async DNS, SHA-1, SHA-256, HMAC, base64, ECDSA P-256, JSON and JWT
are all implemented here. libssl is optional and buys outbound TLS.

Meant to make development easier for deployer projects, but it's bones only!
There is no router, no ORM, no templating, and no inbound TLS.
It is the network and protocol layer; applications must bring their own flesh.

## Requirements

- SBCL (Steel Bank Common Lisp), 2.2.9 or later — the oldest the suite is
  run on. 2.2.9 has a compiler bug that code built with it should steer
  clear of: see DEPLOYMENT.md, "Environment".
- Linux
- `getent` on PATH, glibc's, for hostname resolution; Alpine's will not
  do (DEPLOYMENT.md, "Environment", says why)

SBCL built-ins used:
 `sb-bsd-sockets` (TCP),
 `sb-ext` (byte conversion, subprocess),
 `sb-alien` (epoll/fcntl/read/write FFI),
 `sb-thread` (log mutex; worker pool).
ASDF ships with SBCL.

## Running

```bash
sbcl --non-interactive --load run-server.lisp
```

Starts the demo server on port 8081 with four workers.
Load `http://localhost:8081/` in a browser, and in a second tab too.

**x-ray** is a live bulletin, the connections each worker owns, and the
server's own counters. Anything posted reaches every open connection,
including your own, by way of the worker that owns it — which is the only
worker allowed to write to it.

**x-periments** leads with lab samples — base64 both ways, a digest, a JWT
taken apart — each run as a real request that shows the request as the server
parsed it, and the response's body as received with its headers as `fetch()`
exposes them. An appendix hands malformed requests to the real parser and
shows what it said, which a browser cannot send itself because `fetch()`
normalises them.

Ctrl-C or SIGTERM triggers graceful shutdown (drains active connections).

## Building

```bash
sbcl --non-interactive --load build.lisp
./web-skeleton
```

Produces a standalone binary via `save-lisp-and-die`.
No SBCL installation required at runtime.

## Testing

```bash
sbcl --non-interactive --load run-tests.lisp
```

Exits with code 0 on success, 1 on failure.
On a machine with libssl loaded,
the default runner also re-exercises the pure-Lisp crypto paths
so edits to `src/algorithms/*.lisp` are caught even when libssl has
swapped them out of the default function cells.

For framework-dev work focused on the pure-Lisp crypto alone:

```bash
sbcl --non-interactive --load run-pure-lisp-tests.lisp
```

This loads the tests and (if present) `web-skeleton-tls`, then runs
only `test-pure-lisp-crypto` — the SHA-1 / SHA-256 / HMAC / ECDSA
suites with the function cells temporarily swapped back to their
`*-lisp` originals.

## Development (REPL)

```bash
sbcl
```

```lisp
(require :asdf)
(push *default-pathname-defaults* asdf:*central-registry*)
(asdf:load-system "web-skeleton-tests")
(web-skeleton-tests:test)                   ; run all tests
(web-skeleton-tests:test-algorithms)        ; SHA-1, SHA-256, Base64, ECDSA, HMAC, hex
(web-skeleton-tests:test-json)              ; JSON parser and serializer
(web-skeleton-tests:test-server)            ; HTTP, URL, query, routing, JWT
(web-skeleton-tests:test-connections)       ; request bodies, connection life, the runtime
(web-skeleton-tests:test-store)             ; concurrent store and reaper
(web-skeleton-tests:test-properties)        ; generated-input properties, cross-path parity
(web-skeleton-tests:test-harness)           ; live-server test harness round-trips
(web-skeleton-tests:test-tls)               ; TLS registration (skips if libssl absent)
(web-skeleton-tests:test-pure-lisp-crypto)  ; re-run crypto suites against the pure-Lisp originals
(asdf:load-system "web-skeleton-demo")
(web-skeleton-demo:start-demo)  ; run the demo server
```

## Project structure

```
web-skeleton.asd                ASDF system definition (the framework)
web-skeleton-tls.asd            ASDF system definition (optional TLS/HTTPS)
web-skeleton-test-harness.asd   ASDF system definition (optional test harness)
web-skeleton-tests.asd          ASDF system definition (framework test suite)
web-skeleton-demo.asd           ASDF system definition (demo app)
build.lisp                   Build standalone demo binary via save-lisp-and-die
run-server.lisp            Entry point — load demo system and start server
run-tests.lisp             Entry point — load test suite and run
run-pure-lisp-tests.lisp   Entry point — verify pure-Lisp crypto paths
src/
  package.lisp     Package (namespace) declaration
  clock.lisp       The monotonic clock intervals and deadlines are measured on
  log.lisp         Logging (DEBUG/INFO/WARN/ERROR, UTC timestamps)
  counters.lisp    Per-worker counts only the framework sees: accepts, responses, frames
  epoll.lisp       Linux epoll + fcntl + read/write FFI bindings
  json.lisp        JSON parser and serializer (RFC 8259)
  random.lisp      Crypto random bytes and tokens (/dev/urandom)
  address.lisp     IP address classification (SSRF allowlisting), IP literal parsers
  store.lisp       Concurrent keyed store with optional reaper
  tls.lisp         libssl FFI, TLS connections, HTTPS fetch (optional)
  algorithms/
    word32.lisp      32-bit unsigned word ops (shared by SHA-1, SHA-256)
    octets.lisp      Byte-vector input contract shared by the digests, HMAC and ECDSA
    hex.lisp         Hex encoding utilities
    sha1.lisp        SHA-1 digest (FIPS 180-4)
    sha256.lisp      SHA-256 digest (FIPS 180-4)
    hmac.lisp        HMAC-SHA256 (RFC 2104)
    base64.lisp      Base64 encoder/decoder + URL-safe variant (RFC 4648)
    siphash.lisp     SipHash-2-4, the keyed hash a store files its keys under
    ecdsa.lisp       ECDSA P-256 signature verification (FIPS 186-4)
  server/
    connection.lisp    Connection state machine, read/write buffers
    http.lisp          HTTP request parser, response builder, URL/query/routing
    chunked.lisp       Chunked transfer coding decoders, shared by both directions
    body.lisp          Request bodies decided at the head: per-request caps, receiving as they arrive
    multipart.lisp     multipart/form-data: forms and file uploads, buffered or as they arrive
    websocket.lisp     WebSocket handshake and incremental frame protocol
    jwt.lisp           JWT validation (ES256) and JWKS parsing
    static.lisp        In-memory static file cache and serving
    fetch.lisp         Outbound HTTP client (non-blocking fetch, streaming fetch, streamed request bodies)
    dns.lisp           Async DNS via getent ahosts subprocess
    streaming.lisp     Streamed responses, chunked or close-delimited, produced over time
    main.lisp          epoll event loop, handler dispatch, server entry point
demo/
  package.lisp     Demo package declaration
  handler.lisp     Bulletin fan-out, census endpoint, request lab, refusal bench
  test-demo.lisp   The demo's checks CI runs: the /ws Origin table and a few helpers
  static/          Demo static assets (HTML, CSS, JS, favicon, images)
  deploy/          Dockerfile, compose, nginx sample, container entry point
tests/
  package.lisp           Test package declaration
  run.lisp               Test utilities and combined runner
  harness.lisp           Ephemeral-port live server and request/frame builders
  ecdsa-corpus.lisp      P-256 verify cases with OpenSSL's verdicts, for the ECDSA tests
  test-algorithms.lisp   SHA-1, SHA-256, Base64, SipHash, ECDSA, HMAC, hex test vectors
  test-json.lisp         JSON parser and serializer tests
  test-server.lisp       HTTP, URL, query, routing, JWT tests
  test-connections.lisp  Request bodies, a connection's life, the runtime
  test-store.lisp        Concurrent store and reaper tests
  test-properties.lisp   Generated-input properties; buffered/streaming parity
  test-harness.lisp      Test harness self-tests (live-server round-trips)
  test-tls.lisp          TLS registration (skips if libssl absent)
```

## What's implemented

- **Handler abstraction** — `start-server` accepts `:handler` and `:ws-handler`
  functions. The framework handles sockets, HTTP, and WebSocket protocol;
  the application provides routing and message handling. A handler that
  raises costs its request a 500, or its WebSocket the connection, and a
  log line: the first of a condition type, or of a format string for an
  error signalled with one, at once, then at most one a minute per worker
  with a count, so a client that can make a handler raise cannot fill the
  log with it. `*throttle-handler-errors*` set to `nil`
  logs every one
- **Worker thread pool** — one event loop per CPU core, each with its own
  listener socket (`SO_REUSEPORT`), epoll fd, and connection table.
  Kernel distributes accepts across workers. Zero shared state in the hot path
- **Periodic work on a worker's own loop** — `:on-tick` runs an application
  function on every pass of every worker's event loop, on that worker's
  thread, with that worker's connection table and epoll fd bound. Those
  bindings are the point: they are what makes `ws-send` legal from inside it
  and its ownership guard effective rather than skipped. `map-worker-websockets`
  walks the connections that loop owns, so a broadcast to everyone is one pass
  per worker over that worker's share and the application keeps no registry.
  A hook runs inside the loop, so one that blocks stops that worker for every
  connection on it; one that raises is caught, reported once and then at most
  once a minute, and the loop continues
- **Census and counters** — `connection-census` reports connections per worker
  with their states, and cumulative counts of what only the framework sees:
  accepts taken and refused, responses by status class, WebSocket frames
  handed over. Each worker publishes its own slot on the maintenance tick and
  a reader on any thread sums them, so nothing is locked and what you read is
  up to a tick old. A response is counted where the framework produces it,
  once its bytes exist — `format-response` for anything built per request,
  and the static, range, streaming and connection-limit paths for the rest —
  which is why the refusals no handler ever ran for are in there.
  `format-response` and `serve-static` count on the worker that calls them,
  whether or not the bytes are then sent; off a worker they count nothing. A
  response the serializer refuses is never counted, so the 500 that replaces
  it is the only one that is, and a client that resets its connection is
  closed without one. Not counted either: a byte vector a handler builds and
  returns itself, and the interim `100 Continue` — so `informational` counts
  the 101 of each WebSocket upgrade. WebSocket frames count those an
  application hands over, by `ws-send` or as a ws-handler's reply, and not the
  pings, pongs and closes the framework sends itself. The counts are
  cumulative for the life of each worker and never windowed — five minutes
  and an hour are presentation, and a caller wanting a rate samples twice and
  subtracts, which can go negative across a worker restart. Its docstring
  splits the contract: some keys are stable, the state breakdown is
  diagnostic, and a consumer must render unknown keys generically.
  `*worker-id*` says which slot is the one you are running on, and
  `connection-serial` names a connection within its worker: a count of that
  worker's accepts that goes on counting across a restart, so unlike an fd
  number it never names two connections on one worker
- **epoll event loop** — edge-triggered, non-blocking I/O via `sb-alien`
  FFI to Linux epoll, fcntl, read, write
- **Connection state machine** — per-connection read/write buffers, tracks
  protocol state (HTTP request parsing, response writing, WebSocket framing)
- **Connection lifecycle** — idle timeout for HTTP (slowloris protection),
  server-initiated ping/pong for dead WebSocket detection,
  configurable idle timeout for inactive WebSocket connections
- **A clock that is never set** — every timeout and deadline is measured on
  a monotonic clock, so setting the system's clock (NTP after a boot, a
  hypervisor resyncing its guest, a date set by hand) fires none of them
  early and holds none back. `monotonic-seconds` reads the same clock for
  an application's own intervals, a session's idle time or a rate limit's
  window, and `get-universal-time` is left for what is a date
- **TCP listener** — binds a socket (IPv4 or IPv6), accepts connections, clean shutdown
- **HTTP request parser** — method, path, query string, headers, body;
  validates against configurable size limits. A rejection carries the
  status that describes it — 413 over a size cap, 414 for the request
  line, 431 for headers, 501 for an unimplemented method or transfer
  coding, 505 for a version that isn't 1.0 or 1.1 — rather than answering
  everything with 400. Empty lines (CRLF) before a request line are
  skipped, as RFC 9112 §2.2 asks, up to `*max-request-line-length*` bytes
  of them
- **HTTP response builder** — status codes, headers, body serialization.
  Bodies are strings or raw bytes: `make-bytes-response` emits a byte vector
  verbatim, for content a string cannot carry (a generated image, a zip, a
  protobuf payload) — a string body would be UTF-8 encoded on the way out and
  arbitrary bytes would come back corrupt
- **HTTP keep-alive** — persistent connections per HTTP/1.1 default. Connections
  are reused across requests; `Connection: close` and HTTP/1.0 are respected
- **Chunked request bodies** — `Transfer-Encoding: chunked` on a request is
  decoded and handed to the handler whole, so a client that cannot know its
  length up front (`curl -T -`, a non-seekable Go body, anything piping an
  upload) is served. The same walk reads it that reads a chunked *response*,
  so the two directions cannot drift apart. `Transfer-Encoding` with
  `Content-Length` is refused rather than reconciled, and a trailer section
  is refused rather than silently discarded — see Limitations for what that
  costs and why
- **Expect: 100-continue** — interim `100 Continue` sent before reading the
  body when a request carries the `Expect` header, for `Content-Length` and
  chunked bodies alike. Prevents 1-3s invisible latency with curl, Go,
  Python, and Java HTTP clients on large POSTs. The interim is skipped when
  the body has already arrived: a client that did not wait is not listening
  for it, and sending it would only add a round trip. With a body handler
  it goes out only once the body handler has accepted the body
- **Request bodies decided at the head** — `start-server`'s `:body-handler`
  is asked about a request's body once the head has arrived and before any
  of the body is read. `nil` reads it as usual. `(buffer-body :max-size n)`
  reads it under a cap of that request's own, above or below
  `*max-body-size*`, before `:handler` gets the whole request as usual.
  `(receive-body :on-data … :on-end … :on-abort …)` hands the body to the
  application as it arrives, a read at a time, and lets `:on-end` answer the
  request: the body is never held whole, so an upload of any size costs the
  head and one 64 KiB window of buffer, chunked or not, whatever its chunk
  sizes. `:on-abort` hears, exactly once, why a body that did not complete
  ended. `:on-data` can answer `:pause`, and the body waits in the kernel
  until `body-resume` — for a sink that answers later, such as a part
  forwarded upstream by a `fetch-into` on the receiving connection, whose
  `:then` resumes, or ends the body with `body-refuse`. An
  `http-response` is the answer, sent before the body: an upload
  that fails a login check is refused before its first byte is read, and a
  client that sent `Expect: 100-continue` is never told to send it. A body
  the body handler accepted is timed on its progress, by
  `*body-stall-timeout*`, rather than as a whole, so a large upload takes as
  long as it keeps arriving. The `:handler` contract does not change
- **Forms and file uploads** — `multipart/form-data`, read whole by
  `parse-multipart` from `:handler`, or as it arrives by a body handler's
  `receive-multipart`: text fields collected and handed to its `:on-end`,
  files streamed to `:on-part-data` a run at a time and never held, so an
  upload's size is the cap's business and the memory a form costs is
  bounded by `:max-collected-size`. A part can be refused at its head, and a
  field sent before a file — a token — can refuse the body before the file
  is read. A pause from any part's callbacks holds the body where it falls,
  which is how a file is forwarded to an upstream a piece at a time with
  `fetch-into`. One parser serves both, and it is strict where the format
  leaves room for two readings: a line beginning with the boundary is a
  delimiter or a 400, never content; CRLF only; one `Content-Disposition`
  per part with one name; no `filename*`; no `Content-Transfer-Encoding`
  that changes the bytes. Names and filenames are returned as sent
- **Request bodies sent as they are produced** — `(http-fetch … :body
  :stream)` makes a fetch's body the application's to send a piece at a
  time with `fetch-send` and end with `fetch-finish`: chunked, or framed by
  a `:content-length` declared up front for an upstream that needs one.
  `fetch-send` answers `nil` when the upstream falls behind, and a received
  body that pauses on that answer is resumed when the upload drains, so a
  client is held to its upstream's pace and nothing is held whole.
  `forward-body` is the upload proxy in one form: a body plan that sends
  the request's body upstream as it arrives and answers the client with
  what `:then` makes of the upstream's answer. One that answers before the
  body has all gone, a 413 or a 401, has answered the client, and the rest
  of the body is refused. A multipart file goes the same way from
  `:on-part-data`, and all of it works the same over `http://` and
  `https://`
- **URL and query utilities** — percent-decoding (`url-decode`), query string
  parsing (`parse-query-string`, `get-query-param`)
- **Cookies** — `get-cookie` reads a named cookie from the request
  header; `build-cookie` / `delete-cookie` emit Set-Cookie values with
  `HttpOnly`, `Secure`, `SameSite`, `Max-Age`, `Path`, `Domain`.
  Safe defaults (HttpOnly, Secure, SameSite=Lax); structural-character validation
- **Path matching** — `match-path` matches URL paths against patterns
  with `:param` captures (e.g. `/users/:id`), returns bindings alist or NIL.
  Literal segments match the path as it arrived unless
  `*match-path-literals*` says `:decoded`, so by default a route and
  `http-request-path` read the same bytes
- **JSON** — full parser and serializer (RFC 8259).
  Objects become `json-object` structs (read with `json-get`, which also
  accepts a bare alist); arrays become lists. `{}`, `[]`, and `null` are
  three distinct values that each round-trip to themselves.
  Objects are a distinct type rather than a bare alist because the two are
  otherwise the same Lisp object — an array of `[string, value]` pairs and
  an alist are indistinguishable, so a serializer that guessed re-emitted
  `[["a",1],["b",2]]` as `{"a":[1],"b":[2]}`: well-formed and silently wrong.
  To emit an object from data you built yourself, wrap it:
  `(json-serialize (make-json-object '(("a" . 1))))`.
  Handles all escape sequences including `\uXXXX` and surrogate pairs.
  `json-parse` reads a document from a string and `json-parse-bytes` from
  bytes, a request's body, decoded as UTF-8.
  What is not JSON, or not UTF-8, is refused with `json-parse-error`, a
  condition of its own, so a handler can answer a malformed body 400 by
  name and leave its own faults to be 500s
- **SHA-1** & **SHA-256** — complete implementations per FIPS 180-4
- **HMAC-SHA256** — RFC 2104 keyed-hash message authentication
- **Base64** — encoder/decoder, standard and URL-safe alphabets (RFC 4648).
  Decoding rejects non-zero trailing bits and padding that does not exactly
  complete the last group. Padding itself stays optional because base64url
  omits it, so `"Zg"` and `"Zg=="` both decode — one spelling per padding
  convention, not one outright
- **Crypto random** — `random-bytes` reads N bytes from `/dev/urandom`;
  `random-token` returns a base64url-encoded token (default 32 bytes / ~256 bits).
  For session IDs, CSRF tokens, nonces, PKCE verifiers
- **ECDSA P-256** — signature verification per FIPS 186-4.
  Pure Lisp bignum arithmetic, verification only (no signing, no key generation).
  Jacobian coordinates and Shamir's trick. DEPLOYMENT.md says what a
  verification costs a worker, and why a JWT-guarded app loads
  `web-skeleton-tls` for it
- **JWT validation** — ES256 token verification, JWKS key set parsing,
  claim extraction, expiration checking.
- **WebSocket handshake** — validates upgrade request, computes accept key.
  A handler that returns `ws-upgrade` instead of `:upgrade` shapes the 101:
  a subprotocol chosen from those the client offered (`ws-choose-protocol`),
  and headers of its own
- **WebSocket frame protocol** — incremental frame parser and builder per RFC 6455,
  handles text, binary, ping/pong, close, and fragmented messages
  (automatic reassembly, bounded in size and in the time a message may
  take to arrive)
- **Incremental relay** — `fetch-into` starts an outbound request against a
  connection the app already owns, so a streaming response or a WebSocket can
  forward an upstream as it arrives instead of buffering it or holding a worker.
  `:on-body` is called with each chunk as its framing is proved; return `:pause`
  to stop reading upstream and let its send window fill, and reading resumes when
  the connection being relayed into drains. Return `:stop` to end the fetch and
  keep the connection — the outbound closes, the target is left untouched, and
  `:then` gets the abort sentinel. A *failed* fetch closes the connection by
  default; `:failure-disposition :keep` leaves a WebSocket to the app that
  has its own error frame to send, and a body being received — a target
  too, for an upload forwarded as it arrives — to the app that refuses it. `:then` fires once at the end, its
  return value discarded — there is no parked request for it to answer. Chunked
  framing only, both schemes
- **Streaming responses** — a handler returns `make-stream-response` instead of
  a response and produces the body over time with `stream-send` / `stream-close`.
  No `Content-Length`; chunked framing for HTTP/1.1 and close-delimited for 1.0.
  The handler returns as soon as it has queued what it has, so a live stream
  costs a connection and not a worker
- **Server-Sent Events** — `make-sse-response` / `sse-send` handle the
  `text/event-stream` framing, the proxy headers an SSE stream needs, and a
  comment-line keepalive. Field values carrying a line break are refused
  rather than passed through, since either terminator would let an app's data
  dispatch an event it never wrote
- **WebSocket server push** — `ws-send` queues a frame and flushes what the
  socket takes immediately, so a handler can stream without returning and
  without a slow peer holding the worker. `ws-close` ends a WebSocket from
  the server's side, with a close frame when the peer has room for one
- **Static file serving** — `load-static-files` reads a directory tree into memory
  at startup; `serve-static` looks up the request path and returns a pre-built response.
  A file is served at the spellings of its path a browser sends, with an
  escape's hex digits in either case, which the router reads as one, and
  at no other, so a route in front of it sees what it serves
  (DEPLOYMENT.md, "Routes in front of static files").
  MIME detection (including `application/wasm`, without which browsers refuse
  `WebAssembly.instantiateStreaming`, and `text/javascript` for `.mjs`, without
  which they refuse a module script), with `*extra-mime-types*` for a type the
  table does not know, extensionless HTML aliases (`/login.html` → `/login`),
  directory-index aliases (`/docs/index.html` → `/docs`),
  directory traversal protection, ETag-based revalidation
  (`If-None-Match` → `304 Not Modified` using a SHA-256 strong entity tag
  computed at load time),
  per-path `:cache-control` override (string or function of URL path),
  optional per-file `:substitutions` for injecting deploy-time values
  (titles, API bases, build ids) via literal-string rewrites.
  Dotfiles and dot-directories are skipped (`.git/`, `.env`) — except a
  root-level `/.well-known/` (RFC 8615), which is served (ACME challenges,
  `security.txt`)
- **Range requests** — `Range: bytes=…` on static files returns `206 Partial Content`
  with `Content-Range` (RFC 7233), so `<video>` seeking and resumable downloads work
  instead of re-fetching from byte 0. Honors `If-Range` (a stale validator serves the
  whole file, so a resumed download can't splice two versions together), answers `416`
  with the true length when the range is out of bounds, and advertises
  `Accept-Ranges: bytes`. The slice is taken from the pre-built response, so no file
  is held in memory twice and a full GET still takes the zero-work path
- **Concurrent keyed store** — `make-store` returns a thread-safe
  hash-table-backed store for app state (sessions, caches, rate-limit counters).
  Keys are hashed with SipHash-2-4 under a secret of the process's own, so a
  store keyed by what a client sends cannot be made to pile its keys into one bucket.
  Optional background reaper sweeps entries on an app-supplied predicate
  and registers its stop via the cleanup hook machinery — no app-side teardown needed;
  `stop-store-reaper` retires one early
- **HTTP client** — non-blocking outbound HTTP via `http-fetch`. Integrates with
  the event loop — outbound connections use the same epoll, zero blocking.
  Handler returns a fetch descriptor; the framework parks the inbound connection,
  makes the outbound call, and resumes with the callback result.
  `build-outbound-request` refuses a caller-supplied `Content-Length` or
  `Transfer-Encoding`, and the header serializer rejects control bytes —
  the framework will not emit what it will not accept
- **Async DNS resolution** — non-numeric hostnames are resolved via a `getent ahosts`
  subprocess whose stdout pipe is registered with the worker's epoll;
  the parked inbound resumes when the address lands.
  Numeric IPv4 and IPv6 literals (including `http://[::1]:8080/`) skip DNS entirely
  via a fast path. Both families supported. A name's addresses are dialed in
  the system's order of preference, the next taken when one refuses or does
  not answer within two seconds, so `localhost` reaches a service bound to
  `127.0.0.1` alone, and an IPv6 route that goes nowhere costs that budget
  rather than the fetch
  Optional per-worker resolution cache (`*dns-cache-ttl*`, off by default) —
  a hit skips the subprocess entirely, and is re-gated on the address filter
- **Outbound address policy (SSRF)** — `*fetch-address-filter*` is consulted for
  every address a fetch is about to dial, including the IP-literal fast paths.
  Because the framework resolves hostnames itself, this is the only place a
  DNS-rebinding race can be closed — an app that resolves, approves, then hands
  over the *name* is racing a second lookup. Pair it with `is-public-address-p`
- **Streaming fetch** — `http-fetch-stream` reads a response body line by line,
  calling a callback per line. Designed for NDJSON/SSE streaming APIs.
  Blocking — call from within a handler
- **Outbound TLS** — HTTPS support in `http-fetch` and `http-fetch-stream` via
  optional `web-skeleton-tls` system. libssl FFI bindings, system CA verification, SNI.
  Same API — just use `https://` URLs. Loading this system
  also swaps `sha1`, `sha256`, and `ecdsa-verify-p256` for
  libssl-backed implementations via `setf symbol-function`;
  the pure-Lisp versions remain reachable internally and `hmac-sha256` benefits
  transparently because it calls `sha256` through the function cell
- **Graceful shutdown** — on Ctrl-C or SIGTERM, closes its listeners,
  sends WebSocket close frames, flushes in-progress writes,
  force-closes after drain timeout
- **Shutdown cleanup hooks** — apps register zero-argument functions via
  `register-cleanup` to run during graceful shutdown.
  Hooks fire in LIFO order inside the shutdown path after connection drain,
  each wrapped in `handler-case` so a raising hook cannot block the rest
- **Standalone binary** — `save-lisp-and-die` produces a single executable
- **Test suite** — FIPS/RFC test vectors for all crypto primitives,
  JSON round-trip tests, HTTP parser tests, JWT validation tests.
  Alongside those, generated-input properties over fixed seeds: the request
  parser signals only `http-parse-error` and never leaks another condition
  type, the JSON parser only `json-parse-error`, of text and of bytes,
  JSON and base64 round-trip, base64 accepts only the canonical spelling
  of the bytes it yields, and byte ranges stay inside the resource.
  Plus parity assertions between paths that must agree — the buffered and
  streaming chunked decoders on the same framing, the same generated
  chunked corpus driven through the request path so the inbound and
  outbound acceptance sets cannot drift apart, and the buffered and
  streaming response readers on the same interim blocks. Seeds are fixed
  rather than drawn from the clock, so a failure is reproducible and a
  seed that once found a bug stays in the corpus
- **Test harness** — optional `web-skeleton-test-harness` ASDF system.
  `with-test-server` spins an ephemeral-port live server,
  `test-http-request` makes real HTTP round-trips inside test bodies,
  `make-test-request` and `make-test-ws-frame` build structs for
  unit-style handler tests. Downstream apps can depend on it in their test build
  without pulling in the framework's own test suite
- **Demo application** — a separate ASDF system, and the only thing in this
  repository that reaches the framework the way an application would. It
  broadcasts to every connected WebSocket across every worker using nothing
  but the exported surface — `:on-tick`, `map-worker-websockets`, `ws-send`
  and `make-store` — which is the one check that the exported surface
  composes, since the test suite reaches `::` internals wherever convenient.
  It also serves its own census, runs a small lab of ordinary GETs that report
  the request as the server parsed it alongside both sides' clocks, and hands
  malformed requests to the real parser so the framing claims above can be
  performed rather than read.
  `demo/deploy/` holds a Dockerfile and an nginx sample, so the deployment
  notes are runnable rather than only written down

## Limitations

The boundaries of the list above. Each is a deliberate choice rather than
an oversight, but a boundary you meet in production is worse than one you
read about here.

- **Fan-out is per worker, and a send from the wrong worker is refused rather
  than dropped — but only from a worker.** A stream or a WebSocket can only be
  written from the worker that owns it — the write queue has no lock precisely
  because nothing else touches it — so an application holding a registry of
  subscribers must hold one per worker and push from the owning thread.
  There are four write entry points an application can reach, and **three of
  the four refuse a connection another worker owns**: `ws-send`,
  `stream-close` and `fetch-into` each ask the connection table and raise
  before anything is queued. Before is the point: a check that ran later —
  such as the arm after a write that left a remainder, which fails for an fd
  on another worker's epoll — would report the misuse after appending the
  bytes, and in `stream-close`'s case after telling the application the
  stream had closed normally.

  **`stream-send` is the exception and does not check.** A cross-worker
  `stream-send` appends to the unsynchronised queue and calls `send(2)` from
  the wrong thread; it is noticed only when the write leaves a remainder,
  because the arm that follows gets `ENOENT` — so the common case, where the
  bytes fit, returns `T` and says nothing. It is left unguarded because
  guarding it is a contract change: a cross-worker `stream-send` mostly
  succeeds and code may lean on that accidentally, where an unguarded
  cross-worker `stream-close` would raise every time anyway.

  A second boundary, and it applies to all four: the question they ask is
  "is this fd on **this worker's** table", and only a worker can ask it. A
  thread that is not one — a timer, a queue consumer, a background pump — has
  no table to check against, so all three checks are skipped and the writes go
  through silently. `fetch-into` refuses that case too, but for its own
  reason: it opens an outbound that needs an event loop to drive. Closing it
  for the rest would mean refusing every call from outside an event loop —
  reachable, but a change to three functions at once, and one they have to
  make together or not at all.

  Fan-out *across* workers is not provided, but it is buildable:
  `:on-tick` runs application code on each worker's own event loop with that
  worker's connection table and epoll fd bound, and `map-worker-websockets`
  walks the connections that loop owns. Together they are the one place a
  `ws-send` to those connections is legal, and a broadcast to everyone needs
  nothing else — it is one pass per worker over that worker's share.

  What the framework still does not supply is the registry. Deciding *who*
  receives an event stays the application's, because a framework owning that
  would own per-process state and become the horizontal-scaling limit. An
  application addressing a subset therefore keeps its own set, and there is
  no notification when a WebSocket closes, so that set goes stale and has to
  prune on the refusal. Broadcasting to all of them avoids the problem by
  keeping no set at all.

  `demo/handler.lisp` is the worked example: a shared store holding recent
  lines, one integer per worker recording how far that worker has got, and a
  tick that sends the difference to the connections it owns. No registry, no
  membership, and no worker aware that another exists.
- **Only origin-form request targets.** The request line must start with `/`.
  RFC 7230 §5.3.2 requires a server to accept absolute-form
  (`GET http://host/p HTTP/1.1`), which a client behind a forward proxy
  sends, and §5.3.4 defines asterisk-form (`OPTIONS * HTTP/1.1`), which some
  health checkers use. Both are answered `400` here. Deliberate — one
  accepted shape is one shape to get wrong, and behind a reverse proxy
  neither form arrives — but it is a boundary rather than an oversight.
- **Percent-decoding assumes UTF-8.** `url-decode` decodes to a string and
  raises on a byte sequence that is not valid UTF-8, so `?q=%FF` — a legal
  percent-encoding — becomes a `400` raised from inside the handler at
  `get-query-param` time, and the log line reads like a parse failure rather
  than an encoding one. There is no byte-returning sibling for an
  application that wants the raw octets.
- **No inbound TLS.** The server cannot serve HTTPS. A reverse proxy
  (nginx, caddy) terminates TLS in front of it. Outbound TLS *is*
  supported — `web-skeleton-tls` gives `https://` fetches — so the
  feature list above can read as if the inbound case were covered too. It
  isn't.
- **A body reaches `:handler` whole, or not at all.** `Transfer-Encoding:
  chunked` is decoded and the handler receives the whole body exactly as it
  does for a `Content-Length` request — the wire bytes accumulate, and the
  body is decoded once when the terminator arrives. So `curl -T -` is
  served, and "chunked requests are supported" does *not* mean a 4 GiB
  upload *to the handler*: the whole body is buffered before it is called,
  and the body's cap — `*max-body-size*`, or the one a body handler chose —
  is enforced incrementally as the decoded total grows, plus on a chunk
  header that declares more than the cap on its own, which is refused the
  moment it arrives rather than after its bytes fail to turn up. A body
  that should not be held belongs to a body handler's `receive-body`, which
  hands it to the application as it arrives and answers the request from
  its `:on-end`; the handler is never called for it.
- **Two different 413s, and they say which.** The body cap above answers
  `chunked body too large`; the read buffer answers `request too large
  (buffer full)`. Both are reachable for a chunked request and neither is
  redundant: the wire carries framing the decoded body does not, and a
  1-byte chunk costs six wire bytes, so a body made of very small chunks
  fills the buffer well before its decoded total reaches the body's
  cap. Which one fires depends on the chunk sizes, not on
  the amount of data — so read the reason, not just the code.
- **Trailers on a request are refused with 400.** A non-empty trailer
  section after the zero-size chunk gets a 400, not a silent discard.
  Nothing in the framework surfaces trailers to an app, so accepting them
  would drop data the client believed it sent — and refusing means the
  request boundary for a trailer-bearing request is never computed, which
  is the strongest available answer to a trailer carrying a smuggled
  second request. A client that needs trailers delivered has no path here.
- **`Transfer-Encoding` and `Content-Length` together are refused, never
  reconciled**, and so is any coding other than a bare final `chunked`.
  RFC 7230 §3.3.3 says TE overrides CL; every smuggling CVE in the genre
  is two hops applying that rule differently. `gzip, chunked` is 501 —
  legal, unimplemented. `chunked, gzip`, a repeated header, an obs-folded
  value, and `Transfer-Encoding` on an HTTP/1.0 request are 400.
- **No response compression.** No gzip, no `Content-Encoding`
  negotiation. Compressing static assets is the proxy's job.
- **No HTTP/2.** A request whose version token is not HTTP/1.0 or
  HTTP/1.1 gets 505.
- **`multipart/form-data`, and not the rest of MIME.** A
  `Content-Transfer-Encoding` that changes the bytes and an RFC 2231
  `filename*` are each refused with 400: reading either would mean reading
  a body one way while a filter in front of the application may read it
  another, and no browser sends one. A part whose own type is
  `multipart/mixed` — how RFC 2388 sent several files under one name,
  which RFC 7578 §4.3 retired — is not parsed into its files: it arrives as
  one part, with that type and its content as sent.
- **Static files are served from memory only.** `load-static-files` reads
  the tree into the heap at startup and pre-builds each response; there
  is no serve-from-disk path, so every file you serve is resident for the
  life of the process. The tree is capped at 256 MiB
  (`:max-total-bytes`). Large media belongs behind the reverse proxy.
- **JWT is verification only.** `jwt-verify`, `parse-jwks` and
  `jwt-claim` check tokens someone else issued. There is no signer — no
  key generation, no token minting — so an app that issues its own
  tokens needs another component for that half.
- **Multi-range requests are ignored.** `Range: bytes=0-99,200-299`
  serves the whole file rather than a `multipart/byteranges` response.
  RFC 7233 §3.1 permits this, and no media player or download manager
  asks for it; single ranges are fully supported.
- **A paused fetch resumes only when the target's write backlog drains.**
  `:pause` from `:on-body` stops reading the upstream, and reading
  restarts by itself when the connection being relayed into empties its
  queue. That is the backpressure case the mechanism exists for, and it
  needs the target to have *actually backed up*: `stream-send` and
  `ws-send` flush inline, and a flush that completes never reaches the
  event loop's write path, so a pause taken while the target's queue was
  empty has no drain coming and needs an explicit `fetch-resume`. An app
  that pauses with neither condition arranged strands that fetch until
  `*fetch-timeout*`. Pausing when `stream-send` or `ws-send` answers `NIL`
  — part of the chunk still queued — is the shape that always has a drain
  coming (DEPLOYMENT.md, "Backpressure is a return value").
- **A failed detached fetch takes a `:streaming` target with it, and on
  that path there is no opt-out.** The connection closes without its
  chunked terminator, so the peer sees truncation rather than a failed
  body claimed complete — writing the terminator would be a claim that the
  body was whole. A `:websocket` target defaults to the same fate, a
  `1011` close frame, but there the framing is already the application's,
  and `fetch-into`'s `:failure-disposition :keep` opts out of it.
- **`:stop` on a handler-returned fetch fails the request.** The verdict
  belongs to `:on-body`, which `http-fetch` takes on both paths, but there
  is only a connection to keep on the detached one. On the parked path a
  stop answers the waiting client `502` — the same code every other
  ending that produces no response there already gives. "Stop the upstream
  and let me answer the client myself" is not expressible; let the fetch
  finish and answer from `:then` instead.
- **A streamed request body is chunked unless its length is declared.**
  `:body :stream` without `:content-length` sends `Transfer-Encoding:
  chunked`, which an upstream that needs a length up front refuses, S3's
  PutObject among them. A client that sent its own body chunked declared no
  length to forward, so its upload reaches such an upstream a piece at a
  time, each piece a request of its own (DEPLOYMENT.md, "Forms and file
  uploads").
- **A fetch never reuses a connection.** `http-fetch`, `fetch-into` and
  `http-fetch-stream` each open a connection for their one request and
  close it when the response has ended. The request goes out with
  `Connection: close`, and the connection is closed whatever the
  upstream answered, so a `keep-alive` passed in `:headers` changes the
  header and nothing else. Over `https://` that is a full TLS handshake
  for every fetch as well, with no session to resume. An application
  that calls an upstream for every request it serves, an auth check or
  a gateway route, pays for both each time, as latency and as the
  worker's CPU. `*dns-cache-ttl*` removes the name lookup and nothing
  more (DEPLOYMENT.md, "One connection a fetch").
- **`https://` to an IP-literal host is refused.** Certificate hostname
  verification uses `SSL_set1_host`, which does not match IP SANs — that
  needs `X509_VERIFY_PARAM_set1_ip_asc`, which is not wired up. Refusing
  is the honest answer; silently skipping verification would not be.
  Plain `http://` to an IP literal works.
- **No network operation holds a worker; your own code does.** "Blocking"
  here means the worker rather than the connection, and a held worker is
  every connection that worker is serving, not only the one that asked.
  `http-fetch` runs on the event loop for **both** schemes: the inbound
  parks, the outbound uses the same epoll, and one `*fetch-timeout*`
  bounds the whole exchange. For `https://` that includes the TLS
  handshake and every encrypted read and write. What remains below is
  your code, or the one API that blocks by design.

  - **`http-fetch-stream`, both schemes**, blocks and has **no total
    deadline of any kind**. `SO_RCVTIMEO` bounds each individual read, so
    an upstream that emits one byte before every timeout expires holds a
    worker indefinitely. It is a separate, line-oriented API and was left
    blocking on purpose; `http-fetch` with `:on-body` is the non-blocking
    way to consume a response incrementally.
  - **Your handler, `ws-handler`, and any fetch `:then` callback** block
    for as long as they run, with no bound. Inherent rather than a
    shortcoming — that is your code on the worker thread — but it is the
    same worker.
- **TLS renegotiation mid-transfer is handled but not exercised.** OpenSSL
  can answer a read with "I need to write first" and a write with "I need
  to read first" — a renegotiation or a post-handshake message. The state
  machine represents both: it arms the opposite direction and re-issues
  the *same* operation, which is what OpenSSL requires. What has not been
  provoked is OpenSSL actually producing the condition, because that needs
  a peer that renegotiates at a chosen moment and `openssl s_server` gives
  no way to arrange one. Review-verified and unit-tested through a
  scripted transport; not observed against a real peer.
- **A truncated HTTPS response is an error, but only ECONNRESET proves
  it.** The classifier that separates a clean end of stream from a
  transport failure is asserted directly rather than provoked, for the
  same reason: nothing available makes a peer send RST at a chosen point
  mid-body.
- **A WebSocket peer that reads slowly enough is never timed out.**
  Separate from the list above, because what it holds is one connection
  rather than a worker. `*write-stall-timeout*` bounds *inactivity* on the
  write queue, not the total time a frame may take: every byte the peer
  accepts restarts the clock, so a client taking one byte per interval
  keeps its connection open indefinitely. Memory is still bounded —
  `*max-write-backlog*` caps what may pile up behind it — so the cost is
  a connection slot and its backlog, not unbounded growth. This is the
  deliberate trade for `ws-send` not holding the worker: a total deadline
  would bound the frame rather than the stall.

## Configuration

All configurable via `setf` before calling `start-server`.

| Variable                       | Default   | Description                                                                                                                                                                                                                                        |
|--------------------------------|-----------|----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `*log-level*`                  | `:info`   | Minimum log level (`:debug`, `:info`, `:warn`, `:error`)                                                                                                                                                                                           |
| `*log-stream*`                 | `nil`     | Stream for log output (`nil` uses `*standard-output*`)                                                                                                                                                                                             |
| `*throttle-handler-errors*`    | `t`       | An error that escapes a handler is logged through the throttle: the first of a condition type, or of a format string for an error signalled with one, at once, then at most one a minute per worker with a count. `nil` logs every one, which suits development                                            |
| `*max-request-line-length*`    | `8192`    | Max HTTP request line (bytes), and the most bytes of empty lines skipped before one. Validated when the server starts                                                                                                                              |
| `*max-header-count*`           | `100`     | Max number of headers per request. Validated when the server starts                                                                                                                                                                                |
| `*max-header-line-length*`     | `8192`    | Max single header line (bytes). Validated when the server starts                                                                                                                                                                                   |
| `*max-total-header-bytes*`     | `65536`   | Max cumulative header bytes per request, default 64 KiB. The per-line and per-count caps alone permit 800 KiB of header-string allocation per request; this is the running total that makes the real bound the stated one. Over it answers 431. Validated when the server starts |
| `*max-body-size*`              | `1048576` | Max request body (bytes, default 1MB). A body handler can choose another cap for a request, above or below this one, with `buffer-body` or `receive-body` — the latter's can be `nil`, since a received body is never held. `0` takes no body. Validated when the server starts |
| `*max-outbound-response-size*` | `8388608` | Max bytes an outbound response holds in the read buffer, headers included, either scheme (default 8MB). A buffered `http-fetch` holds the whole response, so this caps its size. An `:on-body` relay of a chunked response frees each chunk once it is handed on, so here it caps the head plus one chunk and the stream itself can be any length. Separate from `*max-body-size*` so 1MB+ responses with normal headers don't get rejected. Validated when the server starts |
| `*max-streaming-line-size*`    | `1048576` | Max single line in a streamed response (NDJSON, SSE, chunked text, bytes, default 1MB). Per-line cap on the `http-fetch-stream` paths, distinct from `*max-outbound-response-size*` (per-response) and `*max-body-size*` (inbound). Validated when the server starts |
| `*max-interim-responses*`      | `8`       | Max 1xx interim blocks an upstream may send before its final response (RFC 7231 §6.2) — CDNs emit `103 Early Hints` unsolicited. The ninth fails the fetch with a 502. All three transports read this one value. `0` allows none. Validated when the server starts |
| `*max-upstream-header-count*`  | `nil`     | Max header fields in an upstream's response head; `nil` takes `*max-header-count*`'s value. With the next two, what an upstream's head is held to, apart from what a client's is: raise them for an upstream that sends more than a client may, a CDN's long `Set-Cookie` or `Link` line say, without widening what every client may send. Past them the fetch fails with a 502. Validated when the server starts |
| `*max-upstream-header-line-length*` | `nil` | Max length of one field line in an upstream's response head; `nil` takes `*max-header-line-length*`'s value |
| `*max-upstream-total-header-bytes*` | `nil` | Max field-line bytes in an upstream's response head; `nil` takes `*max-total-header-bytes*`'s value |
| `*json-max-depth*`             | `256`     | Max nesting depth for `json-parse`. Bounds the recursive descent so deeply nested input cannot overflow the stack. Validated when the server starts                                                                                                 |
| `*json-max-string-length*`     | `1048576` | Max decoded length of one JSON string, default 1 MiB. Bounds the per-string accumulator so an attacker-controlled response body (up to `*max-outbound-response-size*`) cannot force an 8 MiB allocation per value. Raise it if you need to; don't disable it. Validated when the server starts |
| `*max-ws-payload-size*`        | `65536`   | Max individual WebSocket frame payload (bytes, default 64KB). Per-frame memory bound on the read path. Validated when the server starts                                                                                                            |
| `*max-ws-message-size*`        | `1048576` | Max reassembled WebSocket message (bytes, default 1MB). Applies to fragmented messages (opcode TEXT/BINARY + CONTINUATION frames). Separate from `*max-ws-payload-size*` so fragmentation can actually deliver messages larger than a single frame. Validated when the server starts |
| `*max-connections*`            | `10000`   | Max connections **per worker**, not per server. The default worker count is the core count, so the real ceiling is `10000 × cores` — 160,000 on a 16-core box. Each connection's read buffer can grow to roughly 1.07 MiB (body cap plus the header budgets) before the keep-alive reset shrinks it back to 4 KiB, and a WebSocket's to its payload cap until the frame is consumed, so size this against memory rather than accepting the default because it looks like one number. At the limit a new accept is answered `503` with `Retry-After: 2` and closed. Counts every fd in the worker's table, not just client connections — an in-flight `http-fetch` outbound and a `getent` DNS pipe each occupy a slot, so a relay-heavy app reaches the limit with fewer clients than the number suggests. That is honest as an fd budget and worth knowing when sizing. `0` is no limit. Validated when the server starts. New accepts are refused the same way when the process is nearly out of descriptors, whatever this is: see "Descriptors" in DEPLOYMENT.md's Environment section |
| `*listen-backlog*`             | `128`     | Each worker's accept queue: connections the kernel has completed and holds until the worker accepts them. Per worker, since each binds its own `SO_REUSEPORT` listener, so the server's is this × workers. Linux clamps it to `net.core.somaxconn`, so raise that too to raise this. Overflow shows only as clients' SYN retransmits, so a reverse proxy that opens bursts of connections at a server with few workers is the case for raising it. Validated when the server starts |
| `*max-write-backlog*`          | `2097152` | Max unsent bytes one connection may hold (default 2MB) — the in-flight buffer plus anything queued behind it. Reached when a producer outruns the peer. Must clear `*max-ws-message-size*` by at least 10 bytes, the largest frame header, or a maximal legal WebSocket message cannot be sent even onto an empty queue; the default leaves a full MiB of room. Validated when the server starts, so a deployment that trims this below the message size is told at boot rather than at the first maximal message. A send that would exceed it is refused whole rather than truncated, and the caller decides what that means. Per connection, so the ceiling is this × `*max-connections*` × workers, and it takes every connection simultaneously backed up to get there |
| `*max-write-backlog*` (query)  | —         | `stream-full-p` answers whether a connection is at the bound, for a producer deciding whether to generate more at all. A hint about bytes already queued, never a promise about the next send — only `stream-send`'s own return gives that |
| `*stream-idle-timeout*`        | `300`     | Seconds a streaming response may go without the app producing anything before the connection is closed (`0` disables). Distinct from `*idle-timeout*` and `*ws-idle-timeout*`, which would be wrong in opposite directions — ten seconds reaps healthy streams, a day holds dead ones. Distinct again from `*write-stall-timeout*`: that asks whether bytes are leaving, this asks whether any are arriving to send. A keepalive counts as production, so a stream that emits them is never reaped by this. Validated when the server starts |
| `*stream-keepalive-interval*`  | `30`      | Seconds of quiet before a streaming connection is sent its keepalive bytes (`0` disables). The bytes come from the `make-stream-response` call, because there is nothing generic to send: a chunked stream's only zero-content emission is the empty chunk, and that is the terminator. An SSE comment line is the usual choice. Validated when the server starts |
| `*idle-timeout*`               | `10`      | Seconds before an idle HTTP connection is closed. It bounds a connection that *might* still finish; one that cannot does not wait for it — a request still short of its framing when the peer's FIN arrives can never be completed, and is closed on the spot rather than holding a slot for ten seconds with nobody on the other end. It is also the whole budget for one request to arrive, body included — partial reads do not extend it, which is what stops a client dripping a request — so an upload slower than that is cut off: accept the body from a body handler, which then times it by `*body-stall-timeout*` instead, or have the proxy buffer bodies (see DEPLOYMENT.md). Validated when the server starts |
| `*body-stall-timeout*`         | `30`      | Seconds the body of a request a body handler accepted may go without a byte arriving before the connection is closed. Measured from the last bytes of it, not from the request's start, so an upload is bounded by its stalls and not by its size. The head is still `*idle-timeout*`'s, and so is a body no body handler accepted. Must be positive; validated when the server starts, since it is the only time bound on an accepted body. A client sending a byte per interval is never closed by it — the proxy is where a client that slow belongs |
| `*linger-timeout*`             | `2`       | Seconds a connection closed after an early error response (a 413 for a body over the cap, a 431, any refusal of a request still arriving), or a WebSocket closed after its close frame, keeps reading and discarding what its client is still sending, so the response or the close frame is followed by a FIN. Closed at once, Linux sends a reset instead, which discards bytes not yet sent and reads as a failure to a peer that treats resets as one: a WebSocket client whose send fails that way can miss the close code. A WebSocket whose client has closed its end is gone at once; one whose client has not holds its slot until this runs out. At shutdown the drain lets a linger end too, the one after a WebSocket's `1001` included, so a client that never closes holds the drain this long, within `*drain-timeout*`. `0` closes at once. Validated when the server starts |
| `*ws-idle-timeout*`            | `86400`   | Seconds before an inactive WebSocket is closed. `0` disables. Validated when the server starts                                                                                                                                                     |
| `*ws-message-timeout*`         | `30`      | Seconds a WebSocket message may take to arrive, from its first byte to its last. A fragmented message short of its final fragment, or a frame not all here, is closed 1008 once it passes. Not moved by fragments, so it bounds how long an unfinished message holds its buffer, which `*ws-idle-timeout*` does not. `0` disables. Validated when the server starts |
| `*ws-ping-interval*`           | `30`      | Seconds between server-initiated WebSocket pings. Must be positive; validated when the server starts                                                                                                                                               |
| `*ws-max-missed-pongs*`        | `3`       | Missed pongs before a WebSocket is declared dead. A ping goes out each `*ws-ping-interval*` and the close comes at the round after the last one missed, so at the defaults a peer that vanishes without a word is closed 90 to 120 seconds after its last pong: it is a bound on how long a dead socket is held, not a 30-second detector. A peer that stops reading while the server is sending to it is closed sooner, by `*write-stall-timeout*`. A positive integer; validated when the server starts |
| `*write-stall-timeout*`        | `10`      | Inactivity bound on a write backlog, not a total — the time half of the pair whose byte half is `*max-write-backlog*`. Seconds a connection may sit without the queue moving before it is closed; any byte accepted restarts it, so a peer reading one byte per interval is never closed — memory stays capped, time does not. Measured from the last forward progress, not the connection's last activity, so a peer that keeps sending while refusing to read cannot hold its own backlog open. Applies in every state, not just WebSocket. Must be positive; validated when the server starts. Bounds one connection, not the worker. See Limitations |
| `*fetch-timeout*`              | `30`      | A **total** on the parked `http-fetch` path, both schemes: the `:awaiting` reap covers DNS + connect + TLS handshake + request I/O together, and it is the inbound's deadline that makes it a total. A **detached** fetch — `fetch-into` — has no parked inbound and so no reap over the whole exchange: the DNS phase carries its own deadline and the TCP phase gets another, which bounds a detached fetch **to a name** at twice this value. An IP literal skips the DNS phase and is bounded at one. A **streamed** request body (`:body :stream`) is bounded by its progress while it goes out, every piece sent or taken moving the deadline, and its answer by this value from when the body has gone. Per-phase on `http-fetch-stream` and the blocking setup paths, where it bounds DNS, connect, and each individual socket read separately — so a trickling upstream never trips it. See Limitations. A positive whole number of seconds; validated when the server starts |
| `*connect-fallback-delay*`     | `2`       | Seconds a connect to one of a name's addresses is given, while the name has more, before the next is dialed instead: RFC 8305's longest Connection Attempt Delay. A refused or unreachable address gives way at once; this is for one that does not answer, a black-holed IPv6 route say. The last address has what is left of `*fetch-timeout*`. Both paths, parked and blocking. A positive whole number of seconds; validated when the server starts |
| `*fetch-address-filter*`       | `nil`     | Policy hook `(ip family host) -> boolean` consulted for every address an outbound fetch is about to dial, IP literals included. `nil` allows all. Set it (typically to `is-public-address-p`) when fetch URLs come from user input — SSRF defense   |
| `*dns-cache-ttl*`              | `0`       | Seconds a hostname resolution is cached, per worker. `0` disables caching — every fetch re-runs `getent`. `getent` reports no TTL, so the value is the app's judgment. Hits are re-gated on `*fetch-address-filter*`. Whole seconds; validated when the server starts |
| `*dns-cache-max-entries*`      | `256`     | Max hostnames cached per worker. On overflow, expired entries are swept and the table cleared if that isn't enough. Validated when the server starts                                                                                               |
| `*jwt-clock-skew*`             | `60`      | Seconds of clock skew tolerance for JWT exp/nbf checks. Whole seconds; validated when the server starts                                                                                                                                            |
| `*match-path-literals*`        | `:exact`  | How `match-path` compares a pattern's literal segments. `:exact` matches the path as it arrived, the spelling `http-request-path` shows, read through `canonical-path`: `/%61dmin` does not match `/admin`, and `/a%5B1%5D` does match `/a[1]`. `:decoded` percent-decodes the segment first (RFC 3986 §6.2.2.2), and then access decisions belong on the matched route, never on the raw path. Captures are decoded either way. Validated when the server starts |
| `*extra-mime-types*`           | `nil`     | Extension and Content-Type pairs `load-static-files` consults before its own table, for a type the table does not know or one it should answer differently: `'(("glb" . "model/gltf-binary"))`. Extensions without the dot, matched in any case. Read as each file is loaded, so set it before `load-static-files`, which refuses an entry that is not two strings |
| `*drain-timeout*`              | `5`       | Seconds to wait for connections to drain on shutdown. Whole seconds; validated when the server starts                                                                                                                                              |
| `*worker-wake-interval*`       | `1`       | Seconds a worker's event loop may sleep before waking to do periodic work, and the longest `start-server`'s wait goes between looks at its run. SIGTERM and Ctrl-C wake the workers and the wait at once whatever it is. The floor under everything periodic: a worker with no I/O is asleep in the kernel, so nothing riding the event loop can happen more often than this. Lowering it is the only way to make periodic work prompt, and the cost is one syscall return per worker per interval. Converted to ms for `epoll_wait`, with a 10ms floor. Lowering it does not speed up maintenance, which is gated separately at 1 Hz; raising it past a second slows maintenance for an idle worker, which checks that gate only when it wakes. Must be positive; validated when the server starts |

The `host`, `port`, `workers`, `handler`, `ws-handler`, `body-handler`,
`on-listen`, `on-tick`, and `share-port` are passed as keyword arguments:

```lisp
(start-server :host #(127 0 0 1)  ; localhost only (default)
              :port 8081
              :workers 4
              :handler #'my-app:handle-request
              :ws-handler #'my-app:handle-ws-message)
```

`:port 0` asks the kernel for an ephemeral port, and `:on-listen` — a
function of one argument, called once after the workers are spawned —
receives the port actually bound. It fires for a fixed port too, so a
caller need not know which kind it asked for.

```lisp
(start-server :port 0
              :on-listen (lambda (port) (format t "listening on ~d~%" port))
              :handler #'my-app:handle-request)
```

Resolve the port this way rather than binding port 0 yourself, reading the
number, closing, and passing it in. The port is free between your close
and the server's bind, and anything may take it. Another web-skeleton
server handed that number refuses this start, or is refused by it, by the
claim below; but another program that sets `SO_REUSEPORT`, run by the
same user, binds it all the same — both hold the port and the kernel
splits traffic between them, with nothing in either log. `start-server`
hands its own bound socket to worker 0, so the port is never free between
being chosen and being served.

It binds that first socket for a port given by number too, before it
starts a worker. A port that cannot be bound, because another program
holds it, or it is a privileged one, or the host has no such address, is
an error from `start-server` that names the address. That refusal and
the claim's below both come before `start-server` has changed anything,
so a server already running in the image is left as it was.

A second server on a port is refused as well, though its bind would not
fail. `start-server` claims the port number and looks at the port before
it binds, and signals an error when a socket listens where this one would
bind: a second process started by mistake, or a second call in one image,
whether or not it holds the claim. A claim held where nothing listens
refuses nothing: the start says so at WARN, and takes the claim once it
is free. `:share-port t` starts beside the holder instead, which is how a new
process takes over from the one it replaces with no gap. With `:port 0`
nothing is refused, and a claimed number is passed over. DEPLOYMENT.md,
"One server to a port", has what the claim is, how to see who holds it,
and what it does not cover.

`:host` accepts a 4-byte IPv4 vector or a 16-byte IPv6 vector
and dispatches the listener family accordingly.
Use `:host #(0 0 0 0)` to listen on all IPv4 interfaces,
or `:host #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)` to listen on all IPv6 interfaces.
On Linux's default (`net.ipv6.bindv6only = 0`) the IPv6 wildcard serves
IPv4 peers too, as v4-mapped addresses logged as `0:0:0:0:0:ffff:a.b.c.d`,
so it is the one listener a dual-stack host needs.
IPv6 loopback is `:host #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1)`.
The number of workers defaults to the CPUs the process can use: the
host's cores, or fewer under a container's or a systemd unit's CPU limit
(DEPLOYMENT.md, "CPUs and workers").
Without a handler, the server returns 501 for all requests.

## Async HTTP fetch

A handler that needs to call an upstream API
**returns a continuation instead of blocking**.
`defer-to-fetch` (or `http-fetch` directly) builds the continuation — a descriptor
carrying the outbound method, URL, headers, body, and a `:then` callback.
The framework recognizes the continuation as the handler's return value,
parks the inbound connection, resolves the hostname asynchronously via a `getent`
subprocess if needed, makes the outbound call on the same epoll loop
(non-blocking for both schemes — an `https://` fetch runs its handshake
and every encrypted read and write there too), then invokes the callback with
`(status headers body-bytes)`. Whatever the callback returns becomes
the final response to the original caller:

```lisp
(defun handle-proxy (request)
  (declare (ignore request))
  (defer-to-fetch :get "http://upstream/api/data"
    :then (lambda (status headers body-bytes)
            (declare (ignore headers))
            (if (= status 200)
                (make-text-response
                 200
                 (sb-ext:octets-to-string body-bytes
                                          :external-format :utf-8))
                (make-error-response 502)))))
```

The callback can itself return another continuation for chained fetches —
the framework detects the nested continuation and runs the chain.
A regular `http-response` object terminates the chain.
See `demo/handler.lisp`'s `/demo-fetch` endpoint for a runnable example.

A fetch's body can also be sent as it is produced: `:body :stream` makes it
the application's to send with `fetch-send` and end with `fetch-finish`,
and `forward-body` is a body plan built from the two that sends a
request's body upstream as it arrives. DEPLOYMENT.md's "Sending a request
body as it is produced" has the contract.

`http-fetch-stream` is a separate, **blocking** variant that
reads the response body line by line via a per-line callback.
It holds the worker thread for the duration of the upstream call
and is intended for NDJSON / SSE streaming APIs inside a `ws-handler`,
where the event loop is already paused while the handler runs.

## Deployment

See [DEPLOYMENT.md](DEPLOYMENT.md) for project setup, configuration,
and practical notes on building with web-skeleton.
