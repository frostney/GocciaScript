# Fetch Runtime APIs

*The loader runtime's bounded WHATWG fetch and cancellation surface.*

## Executive Summary

- **Network authority stays explicit** — `fetch` supports `GET`, `HEAD`, `POST`, `PUT`, `PATCH`, and `DELETE`, and every network destination needs the engine's `net` capability; a `data:` URL is answered locally. `fetch` never throws: a refusal rejects the returned promise with `PermissionDenied`, and an invalid argument with its error, as Web IDL makes every promise-returning operation do.
- **Cancellation is fetch-scoped** — `AbortController`, `AbortSignal.abort`, and `AbortSignal.timeout` reject associated fetch promises with the signal's exact reason.
- **Bounded concurrency** — each engine runs at most 16 requests at once; later ones wait their turn in call order instead of failing.
- **Timeouts are timer tasks** — an `AbortSignal.timeout` signal aborts when its timer on the [virtual timer queue](adr/0113-deterministic-virtual-timer-queue.md) runs, or when the fetch pump finds its deadline passed while a request waits on it, never when its state is read.
- **Real EventTarget base** — `EventTarget`, `Event` and `CustomEvent` are runtime globals, and `AbortSignal` inherits from `EventTarget` for `addEventListener`, `onabort`, and the `abort` event.
- **The network client is the built-in one** — redirects, credentials, TLS, DNS and the address checks below are the built-in client's. An embedder's [fetch transport](embedding.md#fetch-transport) answers requests after every check `fetch` makes, and its own I/O has only the guarantees it gives; so does its [function for `fetch`](embedding.md#a-function-that-answers). A WebAssembly build has no client of its own: its requests go to the host's [fetch device](webassembly.md#fetch-through-the-host) when the host offers one, and fail without connecting otherwise.
- **Focused object model** — `Request`, streaming bodies, CORS and event propagation are not implemented.

## fetch

`fetch(url, options?)` implements a subset of the [WHATWG Fetch Standard](https://fetch.spec.whatwg.org/#fetch-method) and returns `Promise<Response>`. A [`data:` URL](#data-urls) is answered locally. Without an embedder's fetch transport, each other request goes over the network with the built-in client, as this page's sections on redirects, credentials, transport security, the threat model and runtime limits describe. With one, the transport answers each request after the checks `fetch` makes, and what it does on the network is its own ([Embedding — Fetch Transport](embedding.md#fetch-transport)). An embedder can give a function instead, which script or the host wrote ([A Function That Answers](embedding.md#a-function-that-answers)).

`fetch` converts its arguments as Web IDL does before anything else happens. With no argument it rejects with a `TypeError`. `url` converts as a `USVString` (there is no `Request`, so an object converts through its `toString`). Then `options` converts as a `RequestInit` dictionary: `undefined` and `null` are no options, any other value that is not an object is a `TypeError`, and its 15 members are each read once and converted before the next is read, in this order: `body`, `cache`, `credentials`, `duplex`, `headers`, `integrity`, `keepalive`, `method`, `mode`, `priority`, `redirect`, `referrer`, `referrerPolicy`, `signal`, `window`. An enumeration member (`cache`, `credentials`, `duplex`, `mode`, `priority`, `redirect`, `referrerPolicy`) converts as a string that must be one of the standard's values. Next come the checks `new Request(url, options)` makes, in the standard's order:

- a URL that does not parse, or has a username or password (a `data:` URL is not checked here);
- a non-null `window`;
- a `referrer` that does not parse (there is no base URL, so a relative one does not);
- the mode `"navigate"`;
- `"only-if-cached"` outside the mode `"same-origin"` (the mode is `"cors"` by default);
- the method;
- a method other than `GET`, `HEAD` or `POST` in the mode `"no-cors"`;
- the headers;
- a body with `GET` or `HEAD`.

Only after all of these does `fetch` ask the `net` capability. A call that fails a conversion or a check rejects its promise with that error, sends nothing and writes no `net.fetch` audit event. `fetch` never throws. A URL that fails the first check is the exception: the `net` layer is asked about it, without a method. It refuses most such URLs itself, with its `TypeError` and a refused `net.fetch` event whose subject is `<invalid URL>`, or the host when it can read one. A URL that only the URL Standard refuses, as the `net` layer reads URLs more loosely, writes no event and rejects with a `TypeError` of `fetch`'s own. A member that fails to convert comes before the URL's error. Of the members, only `method`, `headers`, `body`, `redirect` and `signal` change the request. The others are converted and checked, then not used ([#3628](https://github.com/frostney/GocciaScript/issues/3628)).

The URL is parsed only when the outcome depends on it, so a request the `net` capability refuses builds no URL record ([#2737](https://github.com/frostney/GocciaScript/issues/2737)): when a check fails, and for a request whose host `net` allows. When the checks pass, `net` first judges the host without a method, which writes an event only for a refusal, then the URL is parsed, then `net` judges the method and writes the allow. So a URL whose host `net` refuses rejects with `PermissionDenied` even when the URL Standard would refuse the URL too, and a call that fails a check or the URL's parse is never audited as allowed; the allow does not say that the request was sent, as one whose signal is already aborted is judged first and then rejects ([ADR 0374](adr/0374-fetch-parses-its-url-with-the-url-standard-before-its-other-checks.md)).

The members that change the request:

- `method`: `"GET"`, `"HEAD"`, `"POST"`, `"PUT"`, `"DELETE"` (each in any case), or `"PATCH"`, which must be in upper case: [WHATWG Fetch](https://fetch.spec.whatwg.org/#concept-method-normalize) changes the case of the other five only, so `"patch"` is another method, and a `TypeError` here ([ADR 0310](adr/0310-fetch-supports-put-patch-and-delete-requests.md)). It converts as a `ByteString` first, so a Symbol or a character beyond U+00FF is a `TypeError` of its own;
- `headers`: anything [`new Headers(init)`](#headers) accepts: a `Headers` instance, a sequence of name/value pairs, or a record (a plain object's own enumerable keys); `null` or an init `Headers` refuses is a `TypeError`;
- `body`: on any method but `GET` and `HEAD`, a buffered body (`string`, `URLSearchParams`, `Blob`, `ArrayBuffer`, typed array, or `DataView`), `null`, or `undefined` ([ADR 0251](adr/0251-fetch-supports-post-requests-with-bodies.md)). A buffer converts as a Web IDL `BufferSource`: a resizable `ArrayBuffer`, or a view of one or of a `SharedArrayBuffer`, is a `TypeError`, a detached one is empty, and a `SharedArrayBuffer` itself is no `BufferSource`, so it converts as a string, as for `Response`. A non-null, non-undefined `body` with `GET` or `HEAD`, or a `Symbol`, rejects with `TypeError`. The request takes its own copy of the bytes synchronously, inside the `fetch()` call, and counts it against `--max-memory`; changing the body afterwards does not change what is sent. For a string, `Blob`, `ArrayBuffer`, typed array or `DataView` that copy is all starting the request adds (a string is encoded to UTF-8 as it is copied). `URLSearchParams` and any other value are first turned into text, which is held as well while the request starts: for `URLSearchParams`, two strings, each twice the text's size in bytes. When `headers` omits `Content-Type`, a string defaults to `text/plain;charset=UTF-8`, `URLSearchParams` to `application/x-www-form-urlencoded;charset=UTF-8`, and a `Blob` with a non-empty `type` to that type. The built-in client always sends `Content-Length` on `POST`, `PUT` and `PATCH` (including `0` when empty), on `DELETE` when the body is not empty, and ignores caller `Content-Length` and `Transfer-Encoding` headers;
- `redirect`: `"follow"` (the default), `"error"`, or `"manual"`;
- `signal`: an `AbortSignal`, `null`, or `undefined`; any other value is a `TypeError`.

### data: URLs

A `data:` URL is answered without the network, through WHATWG Fetch's [data: URL processor](https://fetch.spec.whatwg.org/#data-url-processor): the response has status 200, `statusText` `"OK"`, type `"basic"`, the URL without its fragment, a `Content-Type` of the URL's MIME type parsed and serialized as [MIME Sniffing](https://mimesniff.spec.whatwg.org/#parsing-a-mime-type) has it (`text/plain;charset=US-ASCII` when it is missing or invalid), and the body percent-decoded, then decoded by forgiving-base64 when the type ends in `;base64`. A `HEAD` request's response has no body. The response comes in a task, as WHATWG Fetch's [fetch response handover](https://fetch.spec.whatwg.org/#fetch-finale) queues it: after the caller's microtasks, every one they queue included, so a signal aborted in the code that follows `fetch()`, after its `await`s too, rejects the promise with its reason; once the response has come, the signal no longer holds it. The event loop runs that task before it waits on any request in flight or other host work, and before the timers, so a zero-delay timer started before the call runs after the response ([ADR 0284](adr/0284-a-data-urls-fetch-response-comes-in-a-fetch-task.md)). A URL without a comma or with invalid base64 rejects with a `TypeError`. The `net` capability and `--max-fetch-bytes` do not apply, as nothing is read from the network; the body counts against the memory limit, and decoding one past it rejects with the limit's `RangeError`, not a `TypeError`. `fetch`'s other arguments are checked as for any request ([#2645](https://github.com/frostney/GocciaScript/issues/2645)).

### Redirects

A redirect status is 301, 302, 303, 307 or 308; any other status, a 300 or 306 with a `Location` included, is the response. What a redirect does depends on the `redirect` option ([WHATWG Fetch, HTTP fetch](https://fetch.spec.whatwg.org/#http-fetch); [ADR 0156](adr/0156-fetch-honours-the-redirect-mode.md)):

- `"follow"` follows up to 20 redirects. A twenty-first rejects with `TypeError: redirect limit exceeded: more than 20 redirects`. A redirect response without a `Location` is the response. A `POST` answered with `301` or `302`, and any method but `GET` and `HEAD` answered with `303`, changes to `GET` and drops its body and the headers that describe it: the four the Fetch Standard names (`Content-Encoding`, `Content-Language`, `Content-Location`, `Content-Type`) and, as RFC 9110 section 15.4 advises, `Content-Digest`, `Content-Disposition`, `Content-MD5`, `Content-Range`, `Digest`, `Last-Modified` and `Repr-Digest`. Every other redirect keeps the method, the body and its headers, so a `PUT` answered with `301` is sent again as a `PUT`. A redirected request that is not `GET` or `HEAD` opens a connection of its own rather than reusing one, so a connection the server closed never makes the client send it twice.
- `"error"` rejects any redirect, one without a `Location` included, with `TypeError: redirect refused: the request's redirect mode is "error"`, as soon as its status line and headers arrive, without reading its body.
- `"manual"` resolves with the redirect response itself: its status, `statusText`, headers (`Location` included) and body, `redirected` false, and `url` the request's URL. A browser answers with an opaque-redirect response (status 0, no headers) here; GocciaScript has no origin model to protect, so it answers as Node.js and Bun do.

`Authorization`, `Cookie` and `Proxy-Authorization` headers the script sets are sent only while the redirects stay on the request's origin (scheme, host and port). The first redirect to another origin drops them for that hop and every later one, even one that returns to the original origin. An HTTPS-to-HTTP redirect changes the scheme, so the credentials never travel without TLS. Other headers are sent on every hop.

A redirect's `Location` is parsed by the URL Standard's parser with the redirecting response's URL as the base (relative, `./`, `../`, absolute-path, query-only and scheme-relative forms), and the URL sent, for the first request and every hop, has its dot segments removed (`https://h/a/./b/../c` is requested as `https://h/a/c`); a `Location` that does not parse is a network error.

A host with a non-ASCII code point, in the request's URL or a `Location`, written as it is or percent-encoded, is given its UTS #46 ToASCII form before the `net` checks, as `new URL()` gives it: `fetch("https://bücher.example/")` checks, resolves and requests `xn--bcher-kva.example`, an embedder's transport receives that URL, and `PermissionDenied` and `Response.url` name that form. A name ToASCII refuses keeps its code points: the `net` checks judge the host as written, and a refused one is `PermissionDenied` naming it. Such a name makes a URL that does not parse, so one the `net` capability allows rejects with `fetch`'s own `TypeError` before the method is judged, as [above](#fetch) says, and a `Location` with one is a network error. The client's refusal of a host with a non-ASCII code unit (`TypeError: HTTP host contains a non-ASCII code unit at offset <n>`) stays as a second guard ([ADR 0221](adr/0221-fetch-and-net-scopes-give-a-non-ascii-host-its-ascii-form.md)).

A connection carries further requests to its origin when its last response ended cleanly ([ADR 0170](adr/0170-fetch-reuses-the-connection-within-an-origin.md)): it is HTTP/1.1 without `Connection: close`, and its body is framed by `Content-Length` with nothing after it, by `chunked` read to its end with nothing after it, or it has none (a `HEAD` response, a 204 or a 304). `chunked` counts only as the final coding of a single `Transfer-Encoding` field with no `Content-Length` beside it. A redirect to the same origin takes the connection that carried it, and a later `GET` or `HEAD` request one an earlier request of the same engine left idle ([ADR 0315](adr/0315-requests-share-idle-connections-within-an-engine.md)); up to 16 stay idle, none is used once it was idle for 60 seconds, and all close when the engine ends. The request's checks run against the address the connection was opened to, without a second lookup; when they refuse the address of an idle one, the request looks the name up and opens its own. A request on a reused connection is sent once more, on a new connection to an address it looked up and checked again, when its request cannot be written, when the connection ends or fails before the first byte of the response, when what arrives first is not an HTTP/1.x status line (bytes the previous response left behind), or when it is a 408, which a server says as it closes an idle connection; any other response that did arrive is never requested again. Any other request opens a connection of its own, among them every one whose method is not `GET` or `HEAD`, because it must not be sent twice.

Over HTTPS, where TLS comes from OpenSSL (on Linux, not on macOS or Windows), the client also offers HTTP/2, and a server that chooses it gets every request of the engine to its origin on one connection, at the same time and with any method ([ADR 0316](adr/0316-requests-to-one-origin-share-an-http-2-connection.md)). While the first request opens the connection, the others wait to share it. A server that limits the requests at once gets further connections; up to 16 HTTP/2 connections stay idle beside the 16 of HTTP/1.1, for as long. A request the server refused without looking at it is sent again, and a `GET` or `HEAD` also once when a connection that answered before ends without a byte of its response. A response over HTTP/2 has no reason phrase, so its `statusText` is `""`.

The built-in client asks no server to close the connection for `fetch`, so one that answers with neither `Content-Length` nor `chunked` and keeps the connection open holds the fetch until its timeout.

Interim responses (100, 103 and any other 1xx but 101) are read past, and `fetch` answers with the final response alone ([RFC 9110, section 15.2](https://www.rfc-editor.org/rfc/rfc9110#section-15.2)). The request's timeout and its signal hold for all of them together, over HTTP/1.1 the 64 KiB limit on a response's headers too, and a request that got one is not sent again. A 101 rejects with a `TypeError`, since the client never asks for an upgrade.

### Compressed responses

A request asks for a compressed response with `Accept-Encoding: gzip, deflate, br`, or `gzip, deflate` over plain http, and the script reads the body decoded ([WHATWG Fetch, HTTP-network fetch](https://fetch.spec.whatwg.org/#http-network-fetch); [ADR 0311](adr/0311-fetch-decodes-compressed-responses.md)). A script's own `Accept-Encoding` replaces the client's, and a request with a `Range` header asks for `identity`.

The response's `Content-Encoding` decides what is undone, whatever the request asked for: `gzip` (or `x-gzip`), `deflate` and `br`, several in one list from the last to the first. A list that names another coding, such as `zstd`, leaves the body as it came. The response's headers do not change, so `content-length` is the length of the compressed body.

A body that does not decode (malformed, cut short, a wrong checksum, or more than five codings) rejects with `TypeError: HTTP response body could not be decoded: <reason>`. The response-body ceiling (`--max-fetch-bytes`) holds for the bytes received and for the decoded body. A `data:` URL's body and an embedder transport's answer are never decoded.

### Transport security

HTTPS uses SecureTransport on macOS, SChannel on Windows, and OpenSSL on Linux. On Linux the first HTTPS request loads OpenSSL once for the whole process, so concurrent first requests share that load. If OpenSSL is missing, every HTTPS request rejects with a `TypeError` saying that HTTPS requires OpenSSL.

With OpenSSL the process reads the trust store once, and again for the next connection after `SSL_CERT_FILE` or `SSL_CERT_DIR` changes, the CA file is changed or replaced, or an entry is added to, replaced in or removed from a certificate directory in use (those `SSL_CERT_DIR` names, or OpenSSL's default) ([ADR 0414](adr/0414-an-https-connection-reads-the-trust-store-again-only-after-a-change.md)). A certificate file that is overwritten in place in such a directory, or the changed target of a link there, is not noticed: a certificate that was already loaded can stay trusted until the next such change or a restart. No TLS session is kept for a later connection.

### Network capability

Every network destination needs the engine's `net` capability (a [`data:` URL](#data-urls) does not); see
[Permissions](permissions.md#net-scopes-and-private-ranges) for the scopes
(including optional method prefixes such as `GET+HEAD api.example.com` and
`POST api.example.com`) and how they combine. A refused request rejects with a
`PermissionDenied` whose message names the host (and a non-default port, plus
the HTTP method when the host is allowed only for other methods), never the
request path:

```js
try {
  await fetch("http://blocked.example/data");
} catch (error) {
  error instanceof PermissionDenied; // true
  error.message;                     // "net: blocked.example"
}
```

`fetch` checks the URL before the request exists, normalized as it is sent: a
host refused there rejects with `PermissionDenied` before lookup, and that
request is never pending and never takes a worker. The request keeps the URL normalized, and its
worker checks the host again, as it does on every redirect hop; a host refused
there rejects the pending request's promise with `PermissionDenied` too. The
request skips any resolved address the capability refuses and rejects the
promise with `PermissionDenied` if no address is permitted.

On the command line `--allow-net` and `--deny-net` fill the capability. A
trusted config file or a config accepted for the run with `-P` can set the
same grants. See [Net scopes](permissions.md#net-scopes-and-private-ranges)
and [Config trust](permissions.md#config-trust).

`--max-fetch-bytes` sets the response-body ceiling (default `8MiB`); it is a
setting, not a capability. See [Permissions](permissions.md#command-line) for
the grammar and [Limits and units](permissions.md#limits-and-units) for the
accepted sizes:

```bash
./build/GocciaRunner example.js \
  --allow-net=api.example.com,127.0.0.1:8080 \
  --max-fetch-bytes=1MiB
```

A response over the ceiling rejects with `TypeError`.

### Response bodies and the memory limit

A response body is fully buffered, and its bytes count against the engine's
memory limit (`--max-memory`) like any other allocation the script makes. The
bytes are reserved when the fetch settles, so a body that does not fit the
room left rejects the fetch with the catchable
`RangeError: Allocation failed: GC heap size exceeds the configured memory limit`,
whatever `--max-fetch-bytes` allows. A body is then an ordinary heap
allocation: it stays live as long as its response holds it, so bodies that
each fit can together pass the limit. Reading a body takes its bytes: the
response lets go of them, so it holds nothing once read. `arrayBuffer()` and
`bytes()` hand them over without a copy (every body a response holds covers
its whole buffer), so the body is in memory once while it is read. `text()` and
`json()` decode the bytes into a string while they are still alive, and
`blob()` copies them into its `Blob` before they can be collected, so those
need room for the body and their result at once. A `new Response(body)` holds its
encoded body in a `Uint8Array`, whose bytes are reserved as any typed array's
are, and throws the `RangeError` when they do not fit. See [Garbage Collector —
what `bytesAllocated` tracks](garbage-collector.md#what-bytesallocated-tracks).

The capability set and the ceiling belong to one engine: embedders fix the set
at engine construction and set `FetchMaxResponseBytes` on the engine. Each
request carries them to the worker that performs it, so two engines, such as a
sandbox `runScript` child and its parent, neither see nor change each other's policy. An embedder can answer requests
itself through the engine's fetch transport or a function, after every check
`fetch` makes; see [Embedding — Fetch Transport](embedding.md#fetch-transport).

### Threat model notes

These are documented candidly, in the spirit of [VISION.md](../VISION.md): the
sandbox is a reduced attack surface, not a verified security boundary.

**DNS rebinding is addressed.** The host is resolved once per new connection,
and only approved numeric addresses can be dialed. The socket that connects
keeps its approved address. A redirect on that socket rechecks the address,
as does a later request on it, while one that opens another connection
resolves and checks its own candidates.

TLS verification still runs against the **hostname**, never the pinned
literal. Pinning changes which address is dialed, not which identity the peer
must prove.

**SSRF is reduced, not eliminated.** Private ranges are refused unless a grant
names them, which blocks the common targets — cloud instance metadata at `169.254.169.254`, loopback services,
RFC1918 hosts. It cannot stop a *public* address that proxies to an internal
one.

Address classification is deliberately deny-biased: anything that is not
exactly four decimal octets or a recognizable IPv6 form is treated as private
rather than reinterpreted. Shortened and hex forms (`127.1`, `0x7f.0.0.1`)
are a standard way to smuggle loopback past a textual filter, so they are
refused rather than parsed.

### Runtime behavior and limits

Requests run on fetch-specific background workers, or go to an embedder's [fetch transport](embedding.md#fetch-transport) where one is installed, and settle promises on the owning runtime thread. `await fetch(...)` synchronously waits by pumping fetch completions; the Promise microtask queue is not a general I/O event loop. What this section says about sockets, DNS and addresses is the built-in worker's.

The platform resolver returns both IPv4 and IPv6 candidates. Fetch starts with the first [permitted address](permissions.md#net-scopes-and-private-ranges), alternates families when both are available, and starts another TCP connection after up to 250 ms while an earlier one is pending. A failed attempt advances immediately. All attempts share the request deadline. Scoped IPv6 literals with a zone identifier are unsupported: the URL Standard refuses them, so `fetch()` rejects such a URL as invalid. See [ADR 0190](adr/0190-fetch-connects-across-address-families.md).

Two kinds of name never reach the platform resolver, as [RFC 6761](https://www.rfc-editor.org/rfc/rfc6761) section 6 asks of name-resolution libraries. `localhost` and any name under it get `127.0.0.1` and then `::1` as their address candidates (section 6.3), which the capability checks like any others. `invalid` and any name under it reject with `TypeError: Failed to resolve host: <host> (an .invalid name never resolves)` as soon as the request reaches name resolution, without a DNS query (section 6.4). A platform resolver can send one for such a name and hold the run up until a DNS server replies or the resolver times out.

Each engine runs at most 16 requests at once, each on its own worker, also where [several engines](several-engines.md) share a thread. A request made while all 16 are taken waits its turn: waiting requests start in the order `fetch()` was called, as workers finish, and hold no thread or socket while they wait. A waiting request is otherwise the run's work like a running one: its URL, headers and request body count against [`--max-memory`](permissions.md#limits-and-units), and a request that does not fit rejects with the memory `RangeError`; its `AbortSignal.timeout()` deadline runs from the `fetch()` call; the run waits for it; and an abort, a timed-out test, or an aborted run drops it before it starts. A worker frees its slot when it finishes. The cap is fixed ([ADR 0193](adr/0193-fetch-requests-past-the-worker-cap-wait-their-turn.md)). An abort rejects the pending promise and discards any late completion. It also stops the request wherever it waits on the network: connecting, in a TLS handshake, sending headers or a request body, or reading over HTTP or HTTPS. Its worker closes the socket and frees its slot within one 50 ms poll, however silent the server, so a request waiting behind aborted ones starts then. An aborted run, a timed-out test and a freed engine stop their running requests the same way. One wait is the exception: a request aborted during its DNS lookup stops when the lookup returns, which the resolver's own timeouts bound ([ADR 0196](adr/0196-an-aborted-fetch-stops-at-its-next-socket-poll.md)). `AbortSignal.timeout()` also supplies its deadline to the HTTP worker so platform I/O is bounded by that timeout. An engine waits for, and on failure discards, only the requests it started itself, so a nested engine ending leaves its parent's in-flight requests running. The run's own deadline is not a fetch error: when `--timeout` elapses while requests are pending, the run ends with the uncatchable [`TimeoutError`](json-output.md#timeouterror-in-json), and under `--test-timeout` the test that was waiting is marked as timed out, instead of a fetch promise rejecting with a network error. The requests a timed-out test started are dropped as an abort drops them: the next test does not wait for them, and their promises stay pending. A request is given the deadline in force when it started, so one that outlives it otherwise rejects later with `TypeError: HTTP request timed out`. That message applies to connecting, sends and uploads, and reads over plain HTTP and HTTPS alike: a TLS handshake, send or read ends at the request's deadline however the server paces its bytes, whether it goes silent or trickles a record one byte at a time, and the worker ends with the request. A response that arrives after its `AbortSignal.timeout()` deadline but before the run looks again, while a script is busy, loses to the signal: the run observes a due signal before it delivers any answer.

The worker guarantees above (the address families, the DNS and socket checks, the 50 ms stop of an aborted request) are the built-in worker's. A request an [embedder's fetch transport](embedding.md#fetch-transport) answers holds a slot under the same cap and order, and frees it when it leaves the pending set; an abort or a discard cancels it at once for the script, while the transport sees it only through `IsCancelled`, so the transport's own I/O, `FetchOverNetwork`'s included, runs to its own deadline. A [function that answers](embedding.md#a-function-that-answers) is called on the engine's thread when it runs pending work, for as many requests at a time as the cap allows, and the `signal` it is given aborts.

A response body that ends early is a network error, as the Fetch Standard requires for an incomplete message. When the connection closes before the `Content-Length` bytes, the fetch rejects with `TypeError: Invalid HTTP response: truncated fixed-length body`; before a `chunked` body's last chunk, with `TypeError: Invalid HTTP response: truncated chunked body`. A `chunked` body that does not follow the chunked coding rejects with `TypeError: Invalid HTTP chunk size: <line>` for a chunk-size line that is not hexadecimal, and with `TypeError: Invalid HTTP response: malformed chunked body` for chunk data not followed by CRLF or a malformed trailer. The trailer section after the last chunk is read through its closing empty line and its fields are dropped. A `Content-Length` that is not decimal digits rejects with `TypeError: Invalid HTTP Content-Length: <value>`, and two that differ with `TypeError: Invalid HTTP response: conflicting Content-Length headers`. A body with neither header ends when the connection closes, and a connection that fails rather than closes rejects.

A peer that resets the connection never ends the process with `SIGPIPE`: a reset that lands on the request or the response rejects the one fetch with a `TypeError` (unless it lands on a reused connection before any of the response arrives, which sends the request again; see [Redirects](#redirects)), and one that lands only on the `close_notify` alert that closing a TLS connection writes, after the response is complete, leaves the fetch's result alone. Every write to a socket carries `MSG_NOSIGNAL` on Linux and macOS, OpenSSL's included, which goes through a socket writer of the client's own. The process-wide disposition of `SIGPIPE`, which an embedder may have set, is never changed.

The focused subset has no `Request` object, streaming request or response body, or CORS processing.

## AbortController and AbortSignal

The cancellation values follow [WHATWG DOM §3, Aborting ongoing activities](https://dom.spec.whatwg.org/#aborting-ongoing-activities) for the supported surface.

| API | Behavior |
|-----|----------|
| `new AbortController()` | Creates a controller with one stable `signal` object |
| `controller.signal` | Returns the controller's `AbortSignal` |
| `controller.abort(reason?)` | Aborts once; defaults to an `AbortError` `DOMException` |
| `signal.aborted` | Reports whether the signal has an abort reason |
| `signal.reason` | Returns the exact supplied reason or default `DOMException` |
| `signal.throwIfAborted()` | Throws the exact reason when aborted |
| `AbortSignal.abort(reason?)` | Returns an already-aborted signal |
| `AbortSignal.timeout(milliseconds)` | Returns a signal that aborts with a `TimeoutError` `DOMException` |
| `AbortSignal.any(signals)` | Returns a signal that aborts with the reason of the first of `signals` to abort; already aborted if one of them is |

`AbortSignal` cannot be constructed directly. Abort is one-shot: later calls to `controller.abort()` do not replace the first reason. `fetch` rejects with the exact signal reason, including non-Error JavaScript values.

An `AbortSignal.timeout(ms)` signal aborts on a timer task, as the DOM Standard has it: its timer runs on the [virtual timer queue](adr/0113-deterministic-virtual-timer-queue.md) in due order with the script's own timers, so `AbortSignal.timeout(0).aborted` is `false` until the code that created it yields. Reading its state never aborts it. Its deadline on the monotonic clock also bounds the I/O of a `fetch` that uses it, and when the fetch pump finds that deadline passed while a request waits on the signal, it aborts the signal then. Fake timers do not move it ([Testing API](testing-api.md#fake-timers)). See [ADR 0258](adr/0258-abortsignal-timeout-aborts-from-its-timer-task.md).

`AbortSignal.any(signals)` converts `signals` as a Web IDL `sequence<AbortSignal>`: it must be an object with a callable `[Symbol.iterator]`, so a string or a number is a `TypeError`, and each member is checked as the iterator gives it, so the iteration stops at the first that is not an `AbortSignal`. It follows the DOM Standard's dependent signals: the signal it returns links to the signals given, or to their own sources when one of them was itself made by `AbortSignal.any()`. When a source aborts, it and every signal that depends on it are marked aborted first; then the source's abort algorithms and `abort` event run, and then each dependent's, in the order the dependents were made. If an `abort` listener throws, the remaining signals still run theirs; the exception is reported to [the global object's error event](#the-global-objects-error-event), not thrown out of `abort()`. A dependent holds its sources weakly, as the standard's weak set does, so it never keeps them alive; a source holds its dependents until it aborts. A `fetch` given a dependent signal is bounded by the nearest deadline among its sources that are `AbortSignal.timeout()` signals. When the fetch pump finds a deadline passed, it aborts every timeout signal past its deadline among the waiting requests' signals and their sources, in the order their timer tasks would run: by deadline, and in the order they were made when deadlines are equal. A source's abort reaches its dependents, so each request rejects with the reason of its source due first.

### The abort event

`AbortSignal` inherits from [`EventTarget`](#eventtarget-event-and-customevent), so an abort is observable as an event as well as a state change.

| API | Behavior |
|-----|----------|
| `signal.addEventListener("abort", listener)` | Registers a listener for the one-shot `abort` event |
| `signal.onabort` | Event handler attribute for the `abort` event; `null` when unset |
| `event.type` / `event.target` | `"abort"` and the signal itself |

Per [WHATWG DOM §3.2](https://dom.spec.whatwg.org/#abortsignal-signal-abort), a signal aborts at most once, so the `abort` event fires at most once and a listener registered after the abort never runs. `controller.abort()` dispatches synchronously, and it runs the signal's abort algorithms before firing the event: an in-flight `fetch` registers one, so its promise is already rejected and the abort reason already readable by the time any listener runs.

```js
const controller = new AbortController();
controller.signal.addEventListener("abort", (event) => {
  console.log(event.type, event.target.reason.name); // "abort" "AbortError"
});
controller.abort();
```

An `AbortSignal.timeout()` signal's `abort` event fires from the timer task that aborts it, or from the fetch pump that finds its deadline passed, exactly once. See [ADR 0258](adr/0258-abortsignal-timeout-aborts-from-its-timer-task.md).

## EventTarget, Event and CustomEvent

`EventTarget` implements the [WHATWG DOM `EventTarget` interface](https://dom.spec.whatwg.org/#interface-eventtarget) for single-target dispatch. The global object is an `EventTarget` too (see [The global object's error event](#the-global-objects-error-event) and [its promise rejection events](#the-global-objects-promise-rejection-events)).

| API | Behavior |
|-----|----------|
| `new EventTarget()` | Creates a dispatch target with an empty listener list |
| `target.addEventListener(type, callback, options?)` | Registers a listener; `options` is a boolean capture flag or `{ capture, once, passive, signal }` |
| `target.removeEventListener(type, callback, options?)` | Removes the listener matching `(type, callback, capture)` |
| `target.dispatchEvent(event)` | Invokes matching listeners in registration order; returns `false` when a cancelable event was canceled |
| `new Event(type, eventInit?)` | Creates an event; `eventInit` accepts `bubbles`, `cancelable` and `composed` |
| `event.type`, `event.target`, `event.currentTarget`, `event.eventPhase`, `event.timeStamp` | Event identity and dispatch state; `eventPhase` compares with `Event.NONE`, `Event.CAPTURING_PHASE`, `Event.AT_TARGET` and `Event.BUBBLING_PHASE`. `timeStamp` is what `performance.now()` answered when the event was created |
| `event.bubbles`, `event.cancelable`, `event.defaultPrevented`, `event.preventDefault()` | Cancellation surface |
| `event.stopPropagation()`, `event.stopImmediatePropagation()` | `stopPropagation()` keeps the event from reaching other targets, while the current target's other listeners still run; `stopImmediatePropagation()` also skips the current target's remaining listeners. Neither interrupts the listener that calls it |
| `event.isTrusted` | `true` for an event the engine fires, such as `AbortSignal`'s `abort` event; `false` for one a script constructs or dispatches |
| `event.initEvent(type, bubbles?, cancelable?)` | Legacy: resets the type and flags of an event that is not being dispatched |
| `new CustomEvent(type, customEventInit?)` | An `Event` that carries `detail` (default `null`) from `customEventInit`; `initCustomEvent(type, bubbles?, cancelable?, detail?)` is its legacy initializer |

A listener is identified by `(type, callback, capture)` and is never added twice. `once` removes the listener before invoking it, removal during a dispatch is respected, and listeners added during a dispatch are not invoked for that event. A non-callable object listener is invoked through its `handleEvent` method. `dispatchEvent` throws an `InvalidStateError` `DOMException` when the event is already being dispatched.

```js
const target = new EventTarget();
target.addEventListener("ready", (event) => console.log(event.type), { once: true });
target.dispatchEvent(new Event("ready")); // logs "ready"
target.dispatchEvent(new Event("ready")); // listener already removed
```

An exception thrown by a listener is reported to the global object's `error` event, as the DOM Standard's "inner invoke" reports it, and the listeners after it still run: `dispatchEvent` and `controller.abort()` never throw on a listener's behalf.

GocciaScript has no node tree, so `bubbles`, `composed` and `capture` are recorded and reported but cause no propagation: a dispatch runs the target's listeners only, with `eventPhase` at `AT_TARGET`, and `composedPath()` returns just the target during a dispatch and an empty list otherwise. A `passive` listener's `preventDefault()` has no effect, and a listener added with a `signal` is removed when that signal aborts. The attributes of `Event`, `CustomEvent`, `ErrorEvent`, `PromiseRejectionEvent`, `AbortSignal` and `AbortController` are enumerable accessors on their prototypes, as Web IDL defines them, so `Object.keys(Event.prototype)` and a `for...in` over an event list them with the operations and the phase constants ([ADR 0275](adr/0275-the-event-classes-attributes-are-enumerable-as-web-idl-defines-them.md)). `isTrusted` is an own, enumerable, non-configurable accessor on each event, as DOM's `[LegacyUnforgeable]` makes it, so it is an event's one own key: `Object.keys(new Event("x"))` is `["isTrusted"]`.

### The global object's error event

The global object is an `EventTarget`, as WinterTC's Minimum Common Web API asks of a runtime's global scope: `EventTarget.prototype` is its prototype, and `addEventListener`, `removeEventListener` and `dispatchEvent` work on it, bare or through `globalThis`, with one listener list for the realm.

An exception that a listener, a timer callback or a `queueMicrotask` callback throws, or that `reportError(e)` is given, is reported as HTML's "report an exception" has it: a trusted, cancelable `ErrorEvent` named `error` fires at the global object. A listener that calls `preventDefault()` handles it. One that no listener cancels is the run's uncaught error, as Deno has it: it fails the run, or under the test runner the test or hook that scheduled the callback, or the file when that has ended ([Errors](errors.md#timer-callbacks)). An `error` listener's own exception fires no second event and is uncaught. A fake timer's callback is not reported: its exception is rethrown at the advance that ran it.

| API | Behavior |
|-----|----------|
| `new ErrorEvent(type, errorEventInit?)` | An `Event` with `message`, `filename`, `lineno`, `colno` and `error` (defaults `""`, `""`, `0`, `0`, `undefined`) |
| `reportError(e)` | Reports `e` as above |
| `onerror` | HTML's `OnErrorEventHandler` on the global object: called with `(message, source, lineno, colno, error)`; returning `true` cancels the event |

The event's `error` is the exception; `filename`, `lineno` and `colno` come from the first located frame of an error's stack, and `message` reads as a browser's (`Uncaught TypeError: x is not a function`). See [ADR 0260](adr/0260-global-object-is-an-eventtarget-and-reports-exceptions.md).

```js
addEventListener("error", (event) => {
  console.log(event.message); // "Uncaught Error: boom"
  event.preventDefault(); // handled: the run goes on
});
queueMicrotask(() => {
  throw new Error("boom");
});
```

### The global object's promise rejection events

A promise left rejected with no handler is reported as HTML's "notify about rejected promises" has it. Once the microtask checkpoint that rejected it has run, a task fires a trusted, cancelable `PromiseRejectionEvent` named `unhandledrejection` at the global object, for each such promise that still has no handler, in the order they were rejected. A promise that gets a handler first, from a later job of the same checkpoint, fires nothing. A listener that calls `preventDefault()` handles the rejection. One that no listener cancels and that still has no handler when the run has nothing left to do fails the run, or under the test runner the test, hook or file that left it ([Errors](errors.md#unhandled-promise-rejections)). The test runner fires the events for what a unit left at the unit's end, before it decides. When a promise that fired `unhandledrejection` gets a handler later, a task fires a trusted `rejectionhandled` (not cancelable) at the global object, and the rejection no longer fails the run.

| API | Behavior |
|-----|----------|
| `new PromiseRejectionEvent(type, init)` | An `Event` with `promise` and `reason`; `init.promise` is required and must be an object |
| `onunhandledrejection`, `onrejectionhandled` | Event handler attributes on the global object, called with the event; `onunhandledrejection` returning `false` cancels it (`rejectionhandled` is not cancelable) |

See [ADR 0282](adr/0282-global-object-fires-promise-rejection-events.md).

```js
addEventListener("unhandledrejection", (event) => {
  console.log(event.reason.message); // "left"
  event.preventDefault(); // handled: the run passes
});
Promise.reject(new Error("left"));
```

## Headers

`Headers` implements the [WHATWG Fetch `Headers` interface](https://fetch.spec.whatwg.org/#headers-class) with `append`, `set`, `delete`, `get`, `getSetCookie`, `has`, `forEach`, `entries`, `keys`, `values`, and `[Symbol.iterator]`.

`new Headers(init)` converts `init` as Web IDL's `(sequence<sequence<ByteString>> or record<ByteString, ByteString>)`, the whole init before any header is added:

- no argument, or `undefined`, is empty; `null` and any other non-object are a `TypeError`;
- another `Headers` instance converts like any other object, through its `[Symbol.iterator]`, as Fetch's `HeadersInit` has no `Headers` member;
- an object whose `[Symbol.iterator]` is callable is a sequence, each item converted as the iterator yields it: each must itself be an iterable object (a string is not), with exactly two items; a `[Symbol.iterator]` that is neither callable nor `undefined` or `null` is a `TypeError`;
- an object whose `[Symbol.iterator]` is `undefined` or `null` is a record: its own enumerable keys in property order, an enumerable Symbol key being a `TypeError`.

Every name and value is a ByteString: a Symbol, or a code unit above U+00FF, is a `TypeError`. A request sends each code unit as the byte it stands for, so `é` (U+00E9) reaches the server as the byte `E9`, as browsers send it, and a response's header bytes read back as the code units U+0000 to U+00FF. Each method checks how many arguments it was given before it converts any: `append` and `set` take two, `delete`, `get`, `has` and `forEach` one, and fewer is a `TypeError` (`undefined` given counts). `append` and `set` convert both arguments before they check either. A name must be an HTTP token, and a value, once its surrounding tabs, spaces, CRs and LFs are trimmed, must contain no NUL, CR or LF. Each `append` adds an entry of its own, as Fetch's header list keeps them: `get` joins the values of a name with a comma and a space, `set` replaces them all with one, and `getSetCookie()` returns each `Set-Cookie` value. `entries`, `keys`, `values`, `[Symbol.iterator]` and `forEach` go through the names in sorted order with their joined values, except that each `Set-Cookie` value is a pair of its own. The iterators are Web IDL's default iterator objects (`[object Headers Iterator]`, inheriting from `%IteratorPrototype%`): each `next()` reads the headers again, so a header added or removed while iterating is seen. A request sends one field per name, its values joined. `fetch` fills a request's headers the same way, and rejects with the same errors, as it does for its other arguments. A response whose header fields these rules refuse rejects its `fetch` with the `TypeError`.

A `Headers` object has WHATWG Fetch's guard. A `Response` made by `new Response()` or `Response.json()` has the `response` guard: `append` and `set` of `Set-Cookie` or `Set-Cookie2` do nothing, in its init's `headers` too. The headers of `Response.error()`, `Response.redirect()` and a response `fetch` returns are immutable: `append`, `set` and `delete` throw a `TypeError` once the name and value are checked. A fetched response's headers keep every field the server sent, `Set-Cookie` included. `new Headers()` has no guard, and `clone()` keeps the guard it copies.

## Response

`Response` implements the focused [WHATWG Fetch `Response` interface](https://fetch.spec.whatwg.org/#response-class):

- metadata: `status`, `statusText`, `ok`, `url`, `headers`, `type` (`"default"` for a response made by script, `"error"` for `Response.error()`, `"basic"` for one `fetch` returns), and `redirected`;
- body state: `bodyUsed`;
- buffered body methods: `text()`, `json()`, `arrayBuffer()`, `bytes()`, and `blob()`;
- `clone()`, which copies an unread body;
- construction: `new Response(body?, init?)`, `Response.error()`, `Response.json(data, init?)` (content type `application/json` unless `init.headers` names one) and `Response.redirect(url, status?)`.

`new Response(body, init)` converts its body (a buffer as a `BufferSource`, as for [`fetch`](#fetch)'s), then its init as a `ResponseInit` dictionary, reading `headers`, `status` and `statusText` once each, in that order. Then it checks them: a `status` outside 200 to 599 is a `RangeError`, then a `statusText` that is not a reason phrase is a `TypeError`, then the headers fill, then a body with a status that takes none (204, 205 or 304) is a `TypeError`. `status` converts as Web IDL's `unsigned short`: through `ToNumber`, so a BigInt or a Symbol is a `TypeError`, then modulo 2^16, so `65736` is `200`. `Response.json(data, init)` requires its data and converts its init before it serializes the data. `Response.redirect(url, status)` requires its URL. It converts the URL and the status, then parses the URL (a `TypeError`), then checks that the status is a redirect status (a `RangeError`).

`init.statusText` is a ByteString that must match HTTP's reason-phrase (tabs, spaces, visible ASCII and bytes 0x80 to 0xFF); anything else, such as a line break or a code unit above U+00FF, is a `TypeError`.

There is no `Response.body` `ReadableStream` (`body` reads `null`) and no `formData()`. The body is fully buffered and can be consumed once.
