# The HTTP client reports each hop it makes to its caller

**Date:** 2026-12-23
**Area:** `embedding`
**Related:** [ADR 0146](0146-embedder-fetch-transport.md), [ADR 0170](0170-fetch-reuses-the-connection-within-an-origin.md), [ADR 0311](0311-fetch-decodes-compressed-responses.md)

## Context

A host that forwards a script's requests with `FetchOverNetwork` learns the
final response and nothing else. A host that wants to show how a page loaded,
as a HAR file does, needs every request the client made: the redirects it
followed, the headers it added, the compressed size, and where the time went.
Only the client knows these, and measuring around the call gives one number
for all of it.

## Decision

- **A request policy carries an optional event, `OnExchange`,** which the
  client calls once for each hop when the hop's response was read or it
  failed. `FetchOverNetwork` takes the same event.
- **The record (`THTTPExchange`) holds what was sent and what arrived:** the
  header fields as they went over the wire, the response's as they came, the
  sizes before any decoding, the address, whether the connection was reused,
  and the error or the refused destination.
- **Time is measured for each step,** in nanoseconds of the monotonic clock:
  the lookup, the connection, the TLS handshake, the send, the wait for the
  first byte and the receive. A step the hop did not make is marked, not zero.
  A step that failed keeps its time up to the failure.
- **A hop the client makes again because its reused connection was dead is
  reported once,** with the steps of the attempt that counted; its whole time
  includes the first attempt.
- **Only a host sees it.** `fetch()` in a script does not change, and there is
  no command-line switch.

## Consequences

- The record holds credentials and cookies as they were sent. A host that
  stores or shows it removes them itself.
- The body is not in it: the caller has the decoded one from the response.
- A body that arrives whole and does not decode is a hop without an error
  followed by a failed request.
- Without an event the client records nothing.
