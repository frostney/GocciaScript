# Requests to one origin share an HTTP/2 connection

**Date:** 2026-12-23
**Area:** `runtime`, `embedding`
**Supersedes in part:** over HTTP/2, [ADR 0315](0315-requests-share-idle-connections-within-an-engine.md)'s "Only `GET`
and `HEAD` take one" and "Requests that run at the same time still use a connection each"; ADR 0315's other decisions
stand.
**Related:** [ADR 0170](0170-fetch-reuses-the-connection-within-an-origin.md), [ADR 0313](0313-the-http-client-reports-each-hop-it-makes-to-its-caller.md)

## Context

ADR 0315 lets one request after another use a connection. Requests that run at
the same time still open one each, with a lookup, a TCP and a TLS handshake
each, and `POST`, `PUT`, `PATCH` and `DELETE` always do. HTTP/2 (RFC 9113)
carries many requests on one connection at the same time and says which of them
a server did nothing with, and most public servers speak it.

## Decision

- **The client offers `h2` before `http/1.1` in the TLS handshake (ALPN),**
  whenever its requests may share connections, and the server chooses. Plain
  `http` stays HTTP/1.1, and so does every request without connections to share.
- **Every request to the origin uses the one HTTP/2 connection, with any
  method.** While the first request opens it, others to the origin wait for it.
  When it turns out to be HTTP/1.1, or fails, each of them opens its own; the
  engine remembers an HTTP/1.1 origin, whose requests do not wait again. A
  server that limits the requests at once gets another connection for more; the
  engine remembers the limit, because a server refuses what goes beyond it before
  its settings have arrived.
- **A request is sent again only when that is safe:** any method when the server
  said it did nothing with it (`REFUSED_STREAM`, or a `GOAWAY` that does not
  include it), up to five times; `GET` and `HEAD` also once when a connection
  that had answered before ends without a byte of the response.
- **Each request keeps its own checks, timeout, cancellation and body limit.**
  One that ends early resets its own stream, and the connection goes on.
- **No thread belongs to a connection.** Of the threads that wait for a
  response, one reads for all of them and hands that on when it has its own. So
  a connection no request uses costs a socket and no thread, and builds without
  sockets are not affected.
- **The protocol is our own Pascal,** in two parts without a socket
  (`HTTP2Session`, `HPACK`), so that they are tested byte by byte. It is a small
  part of the protocol: server push is off, priorities are not sent, and header
  compression adds nothing to the server's table, so the size of one request
  never tells about the headers of another (CRIME). What a server can make the
  client keep is bounded: 64 KiB of response headers, 1 MiB of frames it does
  not take, and the body limit of each request.

## Consequences

- A response over HTTP/2 has no reason phrase, so its `statusText` is empty.
- HTTP/2 needs a TLS library whose offer this code can make: OpenSSL, on Linux.
  With SecureTransport and SChannel every connection stays HTTP/1.1.
- `THTTPExchange` has `HTTP/2` as the response's protocol, the pseudo-header
  fields (`:method`, `:path` and so on) among the request's, and no time for the
  wait for another request's connection in any step.
- A server that breaks the protocol, or sends a header block of more than
  64 KiB, ends every request on the connection. Fields that decode to more than
  that end only their own request.
- Requests to different origins never share a connection, also when one
  certificate names them all.
