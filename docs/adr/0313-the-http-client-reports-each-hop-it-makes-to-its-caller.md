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
  client calls once for each hop: for a redirect before the next hop begins,
  for the last one once the request has succeeded or failed.
  `FetchOverNetwork` takes the same event.
- **The record (`THTTPExchange`) holds what was sent and what arrived:** the
  request's header fields as they went over the wire, the response's in their
  order with lower-case names, the sizes before any decoding, the address,
  whether the connection was reused, and the error or the refused
  destination.
- **The last hop carries the error the request ended with,** also when its
  response arrived whole and could not be used: a redirect the redirect mode,
  the limit or its `Location` ended, or a body that does not decode.
- **Time is measured for each step,** in nanoseconds of the monotonic clock:
  the lookup, the connection, the TLS handshake, the send, the wait for the
  first byte and the receive. A step the hop did not make is marked, not zero.
  A step that failed keeps its time up to the failure. The hop's start is also
  given on the wall clock.
- **A hop the client makes again because its reused connection was dead is
  reported once,** with the steps of the attempt that counted; its whole time
  includes the first attempt. What the steps leave of a hop's time, this
  included, belongs to none of them.
- **Only a host sees it.** `fetch()` in a script does not change, and there is
  no command-line switch.

## Consequences

- The record holds credentials and cookies as they were sent. A host that
  stores or shows it removes them itself.
- The body is not in it: the caller has the decoded one from the response.
- The steps are those of a HAR entry's `timings`, with two differences a host
  accounts for: HAR counts the TLS handshake in `connect` as well, and has no
  place for time that belongs to no step.
- A request that ends before its first hop, such as one for a URL that does
  not parse, reports none; nor does a build without sockets.
- An event that raises fails its request.
- Without an event the client records nothing.
