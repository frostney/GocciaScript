# Requests share idle connections within an engine

**Date:** 2026-12-23
**Area:** `runtime`, `embedding`
**Supersedes in part:** [ADR 0170](0170-fetch-reuses-the-connection-within-an-origin.md)'s "no connection outlives the
request", "A response that did arrive is never requested twice" and "`Connection: close` is sent only when no reuse can
follow"; ADR 0170's other decisions stand.
**Related:** [ADR 0170](0170-fetch-reuses-the-connection-within-an-origin.md), [ADR 0190](0190-fetch-connects-across-address-families.md), [ADR 0313](0313-the-http-client-reports-each-hop-it-makes-to-its-caller.md)

## Context

ADR 0170 let a redirect ride the connection that answered it, and closed every
connection with its request. A script that makes many requests to one server,
as an API client or a page does, paid for a lookup, a connection and a TLS
handshake with each of them. ADR 0170 left reuse across requests for later.

## Decision

- **A connection whose response ended cleanly stays open for later requests to
  the same origin** (scheme, host and port). "Cleanly" is ADR 0170's rule.
- **Only `GET` and `HEAD` take one.** An idle connection can turn out dead only
  once the request was written, and such a request is made once more on a new
  connection. A request with any other method is never sent twice, so it opens
  its own, which later requests may use.
- **The request that takes one runs its own checks:** the name, and the address
  the connection was opened to, against its own policy. When that address is
  refused, the connection is closed and the request looks the name up. A
  request that is made once more checks its addresses again, not its name.
- **One that is not silent is closed, not used:** the server ended it, or sent
  bytes no request asked for. A `408` that answers a request on an open
  connection says the same (RFC 9110 section 15.5.9), so that request is made
  once more too.
- **An engine has its own connections,** at most 16 idle ones, none of them
  used once it was idle for 60 seconds, and closes them when it ends. They are never shared between
  engines, so one script cannot learn from the time a request takes which
  servers another one used.
- **An embedder that forwards requests decides for itself.**
  `THTTPRequestPolicy.Connections` and `FetchOverNetwork` take the connections
  to share (`CreateHTTPConnections`). Without them the client closes each
  connection with its request, as before.

## Consequences

- `Connection: close` is no longer sent by `fetch()`. In every redirect mode a
  server that answers without a length and keeps the connection open holds the
  fetch until its timeout.
- An engine can hold up to 16 sockets while it makes no request. The limits are
  applied when a request takes or leaves a connection, so an engine that makes
  none keeps an expired one until it ends.
- A server that signs in a connection rather than a request (NTLM, Negotiate)
  takes a later request on it for the same user, whatever headers it has. An
  embedder that shares connections between engines shares that too.
- A changed trust store applies to new connections; one that is idle was
  verified against the old one.
- Requests that run at the same time still use a connection each.
