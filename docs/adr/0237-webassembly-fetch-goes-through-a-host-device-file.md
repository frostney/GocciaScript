# A WebAssembly build fetches through a device file its host offers

**Date:** 2026-12-02
**Area:** `apps`, `runtime`, `website`
**Related:** [ADR 0146](0146-embedder-fetch-transport.md), [ADR 0235](0235-applications-build-for-webassembly-with-freepascal.md),
[ADR 0236](0236-playground-runs-webassembly-modules-in-the-browser.md)

## Context

The `wasm32-wasip1` modules have no sockets, so `fetch` failed in them without connecting (ADR 0235). ADR 0236 keeps
the playground's server as its default engine until, among other things, the page answers `fetch` itself. The engine
already has a seam for that: an embedder's transport receives each request after every check `fetch` makes and
answers through a responder (ADR 0146). What the module lacked was a way to hand a request to whatever runs it.

WASI preview 1 offers files, clocks and randomness, and nothing that carries a request out; a function a host
supplies would be an import beyond `wasi_snapshot_preview1`, which the browser's WASI host and every other preview 1
runtime would then have to provide, and which `scripts/check-wasm-modules.js` refuses. In the browser, a dedicated
worker can make a synchronous `XMLHttpRequest`, so a host can perform a request inside a WASI call that blocks.

## Decision

- **A request goes to the host through a file.** A host that can perform HTTP requests preopens the directory
  `/.goccia` holding the file `fetch` (`FETCH_DEVICE_PATH`). For each request the applications' transport
  (`Goccia.CLI.FetchDevice`) opens that file for reading and writing, writes one request, reads the answer to its
  end and closes it. The host performs the request at the descriptor's first read; each opening is one exchange. The
  modules keep importing only `wasi_snapshot_preview1`.
- **The contract is JSON, then the body's bytes** (`Goccia.FetchDevice.Protocol`). The request is one UTF-8 JSON
  object: `version` (1), `method`, `url` (as the built-in client would send it), `headers` (`[name, value]` pairs,
  each character one byte), `redirect` (`follow`, `error` or `manual`), `timeoutMs` (0 for none) and
  `maxResponseBytes`. The answer is one line of UTF-8 JSON ended by a line feed: `ok: true` with `status`,
  `statusText`, `url` (the final URL), `redirected`, `headers` and `bodyLength`, followed by exactly that many bytes;
  or `ok: false` with `error`, the `TypeError`'s message, and `deniedScope` when the host refused the destination.
  Unknown fields are skipped, so a host may add some; an answer that breaks the rest fails the fetch with
  `TypeError: fetch device answered malformed data: …`.
- **A host without the file offers nothing.** The applications look for the file once per process, on a build
  without sockets only (`GOCCIA_NO_SOCKETS`), and install the transport where they set an engine's settings
  (`ApplySettings`). Without it no transport is installed and `fetch` fails as before, without connecting.
- **The engine still decides everything before network work** (ADR 0146): the URL, the host by name against
  `--allow-net`, the method, an aborted signal, the cap on requests in flight. The device sees nothing the engine
  refused. A host that follows redirects itself reports the final URL, and the transport holds that URL's host to
  `--allow-net` too, answering a refused one with `PermissionDenied` as a refused redirect hop is answered.
- **The engine's deadlines come first.** `timeoutMs` is the time left before the run's deadline or the request's
  `AbortSignal.timeout()`, whichever is sooner, plus one second, as a worker's socket timeout runs past them. A module
  has one thread, so while the host performs a request the run waits in that call; once it returns, a deadline that
  passed ends the run or aborts the signal before the answer is delivered.
- **The playground's browser runner offers the device when a run allows the network.** `website/src/lib/wasi-shim.ts`
  preopens `/.goccia` after the run's own directory (FreePascal's runtime takes the first preopened directory as the
  current one) and hands each request to `createXhrFetchDevice` (`website/src/lib/fetch-device.ts`), which performs
  it with a synchronous `XMLHttpRequest` in the worker, with the request's timeout, and checks the response against
  the ceiling. It refuses a host outside the playground's `ALLOWED_HOSTS` itself, so that nothing else in the module
  that writes to the device reaches the page's own origin or another host.
- **Node runs offer it for tests.** `scripts/run-wasi.js --fetch-device` serves the file through `node:wasi`'s
  imports and performs each request in a child Node process (`scripts/lib/wasi-fetch-device-request.js`), which
  blocks the WASI call as a host must. `scripts/check-wasm-fetch.js`, run by `scripts/check-wasm-modules.js` in the
  `wasm` job, checks the module against a local server.

## Considered options

- **An import of our own** (`goccia.fetch`). A direct call with no serialization, but every host, the browser's
  included, would have to supply it, and the modules would stop being plain WASI programs.
- **Sockets through WASI preview 2 or `wasi-http`.** FreePascal targets preview 1, and a browser offers no socket
  to back them.
- **Asynchronous `fetch` in the worker with the module suspended** (JSPI or Asyncify). It would let the browser
  apply `redirect: "manual"`, but JSPI is not in every browser the playground serves and Asyncify rewrites the whole
  module; a synchronous request needs neither.
- **The browser's `fetch` from the page instead of the worker.** The worker blocks in the WASI call, so the page
  could answer only through shared memory, which needs cross-origin isolation (ADR 0236 declines it).

## Consequences

- A script's `fetch` works in the playground's browser engine, for the hosts the server allows, which takes one of
  the two conditions ADR 0236 set on making it the default.
- The browser cannot do all the server's client does. It follows redirects itself without showing the hops, so
  `redirect: "error"` and `"manual"` fail only once one was followed (`"manual"` cannot be answered with the
  redirect itself), and a hop off the allowlist is refused only after the browser requested it. It checks no
  resolved address. CORS applies: a server that does not allow the page's origin fails as a network error, and only
  the response headers it exposes are seen (`icanhazdadjoke.com`, the playground's example, sends
  `Access-Control-Allow-Origin: *` and exposes none beyond the CORS-safelisted ones). It drops request headers it
  forbids, and checks the body against the ceiling once the whole body has arrived.
- A transport request still records no hop decisions in the capability audit (ADR 0146); the final URL check is not
  audited either.
- An abort cannot interrupt a request the host is performing: the module's one thread waits in the read until the
  host answers or its `timeoutMs` passes, and the run's or the page's kill timer bounds that.
- The contract has a version; a change that a reader would misread takes a new one.
