# Each HTTPS connection reads the trust store

**Date:** 2026-12-27
**Area:** `runtime`, `embedding`
**Refines:** [ADR 0170](0170-fetch-reuses-the-connection-within-an-origin.md), whose shared OpenSSL context this
replaces. Its reuse of a connection for a redirect, and `Connection: close` only when no reuse can follow, now hold
only for requests with a connection pool, as `fetch` has. Its other decisions stand.
**Related:** [ADR 0355](0355-gocciascript-is-an-lwpt-package.md), [#880](https://github.com/frostney/GocciaScript/issues/880),
[lwpt#708](https://github.com/frostney/lwpt/issues/708)

## Context

ADR 0170 gave the process one OpenSSL client context, so that the CA bundle was read once and not for every
connection. ADR 0355 replaces GocciaScript's HTTP client with the `httpclient` package of lwpt. That package makes a
context for each connection, because its options can give a request trust anchors or a client certificate of its own.

## Decision

**`fetch` takes the package's behavior.** On Linux each new HTTPS connection makes its own context and reads the trust
store. GocciaScript keeps no TLS code of its own beside the package. Reading the store once again is work for the
package ([lwpt#708](https://github.com/frostney/lwpt/issues/708)).

**A request without a connection pool uses one connection for each redirect hop** and asks the server to close it.
A package download and an embedder's `FetchOverNetwork` without `AConnections` are such requests.

## Consequences

- A new HTTPS connection on Linux costs about 10 ms more: 100 requests, each on a connection of its own, took 1.08 s
  instead of 0.12 s with a bundle of 121 certificates. A request on a connection that is already open costs nothing
  more, and `fetch` keeps connections open within an origin ([ADR 0315](0315-requests-share-idle-connections-within-an-engine.md)).
- A CA file replaced at the same path is read by the next connection. Before, it took a restart.
