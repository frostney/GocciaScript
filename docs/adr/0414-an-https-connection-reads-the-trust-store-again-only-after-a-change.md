# An HTTPS connection reads the trust store again only after a change

**Date:** 2026-12-28
**Area:** `runtime`, `embedding`
**Refines:** [ADR 0396](0396-each-https-connection-reads-the-trust-store.md), whose reading of the trust store for each
connection this replaces. Its other decisions stand.
**Related:** [#3805](https://github.com/frostney/GocciaScript/issues/3805),
[lwpt#708](https://github.com/frostney/lwpt/issues/708), [lwpt#719](https://github.com/frostney/lwpt/pull/719)

## Context

ADR 0396 took the behavior of lwpt's `httpclient` package, which read the trust store for each new HTTPS connection on
Linux, and left reading it once to the package. lwpt 1.1.0 does that.

## Decision

**`fetch` takes the package's behavior again.** With OpenSSL, connections without TLS options of their own share one
context, which all `fetch` requests use. Before each new connection, the client compares `SSL_CERT_FILE` and
`SSL_CERT_DIR` and the state (`stat`) of the CA file and of each directory with what the context was made from, and
makes a new context when one of them differs. GocciaScript still keeps no TLS code of its own.

## Consequences

- A new HTTPS connection on Linux no longer reads the CA bundle: lwpt measured 0.14 s instead of 1.1 s for 100 requests,
  each on a connection of its own.
- A changed variable, a changed or replaced CA file, and an entry added to, replaced in or removed from a certificate
  directory in use hold from the next connection on, as before. The directories are those `SSL_CERT_DIR` names, or
  OpenSSL's default one.
- The client looks at the state of a directory, not of its entries. A certificate file overwritten in place there, or a
  changed target of a link there, as distributions fill the default directory with links, goes unnoticed. OpenSSL keeps
  the certificates it has loaded from a directory, so an old one can stay trusted until another change or a restart.
