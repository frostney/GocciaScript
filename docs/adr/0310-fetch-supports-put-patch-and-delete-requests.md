# fetch supports PUT, PATCH and DELETE requests

**Date:** 2026-12-23
**Area:** `runtime`, `embedding`, `permissions`
**Supersedes in part:** [ADR 0251](0251-fetch-supports-post-requests-with-bodies.md)'s "rejects all other methods
(such as `PUT`, `PATCH`, `DELETE`, `OPTIONS`)" and "Accept `options.body` on `POST` only"; ADR 0251's other decisions
stand.
**Related:** [ADR 0122](0122-unified-capability-model.md), [ADR 0170](0170-fetch-reuses-the-connection-within-an-origin.md), [ADR 0237](0237-webassembly-fetch-goes-through-a-host-device-file.md)

## Context

[ADR 0251](0251-fetch-supports-post-requests-with-bodies.md) added `POST` and
left `PUT`, `PATCH` and `DELETE` for a later decision. Most REST services need
all three: a script could create a record there and could not change or remove
it. Userland cannot fill the gap, as `fetch` is the only way to the network.

## Decision

- **`fetch()` accepts `PUT`, `PATCH` and `DELETE`, each with or without a
  body,** which converts, is copied and counts against the memory limit as a
  `POST` body does. `OPTIONS`, `CONNECT`, `TRACE` and any other method still
  reject with `TypeError`.
- **`PATCH` must be in upper case.** WHATWG Fetch normalizes the case of
  `DELETE`, `GET`, `HEAD`, `OPTIONS`, `POST` and `PUT` and leaves `patch` as
  another method, which servers refuse. `fetch` refuses it before the request,
  with the message that lists the methods it takes.
- **The length a request without a body states follows RFC 9110, section
  8.6:** `Content-Length: 0` on `POST`, `PUT` and `PATCH`, which define a
  meaning for content, and none on `DELETE`, which does not. WHATWG Fetch
  states no length on a `PATCH` without a body, and `Content-Length: 0` on a
  `DELETE` whose body is an empty string. An empty body and none reach the
  client alike, so the method alone decides here.
- **Redirects follow WHATWG Fetch:** a 303 makes any of the three a `GET`
  without its body, and 301, 302, 307 and 308 keep the method and the body.
  Only a `POST` becomes a `GET` on 301 and 302.
- **Only `GET` and `HEAD` ride a reused connection.** `PUT` and `DELETE` are
  idempotent, but a server may still answer the second of two differently, so
  no request that can change something is ever sent twice.
- **A `net` scope's method list takes the three names,** and a scope without
  a list covers all six methods.
- **A host behind the fetch device or an embedder's transport receives the
  three methods as they are.** The device's contract keeps its version: a host
  that does not know a method refuses the request.

## Consequences

- An existing grant of a host without a method list now also allows the three
  methods there, as ADR 0251 did for `POST`. A host that means a grant to read
  only writes `GET+HEAD`, which covers no method added later.
- `GET+HEAD+POST`, until now the same as no list, now excludes the three. **A
  deny written that way blocked the whole host and now lets the three
  through.** The scope's text does not change, so a permission block that was
  trusted with it stays trusted. A deny of a whole host has no method list.
- An embedder's transport that knew only `GET`, `HEAD` and `POST` must handle
  or refuse the new values of `TGocciaFetchTransportRequest.Method`.
