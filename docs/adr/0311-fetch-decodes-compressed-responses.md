# fetch decodes compressed responses

**Date:** 2026-12-23
**Area:** `runtime`, `embedding`
**Related:** [ADR 0146](0146-embedder-fetch-transport.md), [ADR 0237](0237-webassembly-fetch-goes-through-a-host-device-file.md)

## Context

The built-in client sent no `Accept-Encoding` and gave a script the body as it
came. A server that compresses whatever the request says left the script with
bytes it could not read, and every other server sent text at several times its
compressed size. WHATWG Fetch requires a client to undo the response's content
codings.

## Decision

- **The client asks for `gzip`, `deflate` and, over https, `br`,** as browsers
  do: some proxies damage a coding they do not know, and only plain http lets
  them see it. A script's own `Accept-Encoding` replaces the client's. A
  request with a `Range` asks for `identity`, since a part of a compressed body
  cannot be decoded.
- **The body is decoded whatever the request asked for,** by the response's
  `Content-Encoding`, the last coding first. A list with a coding the client
  does not have leaves the body as it came, as the standard says. A body that
  does not decode is a network error.
- **The headers stay as the server sent them,** `Content-Encoding` and
  `Content-Length` included, so `Content-Length` is the compressed length.
- **The decoders are Pascal units of our own** (`Inflate`, `BrotliDecoder`) in
  the engine's binary, not the system's zlib and libbrotli: not every platform
  the engine ships for has them, and a script reads the same body on each. The
  compiler's own Pascal zlib (`paszlib`) has no Brotli, and neither an output
  limit nor a point at which to stop it.
- **Hostile input is bounded.** The response ceiling holds for the bytes
  received and again for the result of each coding, at most five codings are
  undone, and the decoder looks at the request's deadline and at a cancel while
  it works.

## Consequences

- A script or test server that reads request headers sees an `Accept-Encoding`
  it did not see before.
- `--max-fetch-bytes` bounds what a script receives: a compressed body within
  it that decodes to more is refused.
- An embedder's transport answers with a body that is already decoded; the
  engine undoes no coding in it. `FetchOverNetwork` answers so too.
- Every user of the client gets decoded bodies: provider packages
  ([ADR 0211](0211-a-provider-download-runs-on-a-worker-the-run-stops-waiting-for.md))
  are fetched compressed where the host offers it, and their pinned hashes
  are, as before, those of the decoded file.
- The binary carries Brotli's static dictionary, about 120 KB.
