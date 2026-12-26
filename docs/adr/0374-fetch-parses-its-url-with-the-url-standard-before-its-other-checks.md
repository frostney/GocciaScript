# fetch parses its URL with the URL Standard before its other checks

**Date:** 2026-12-26
**Area:** `runtime`, `url`, `permissions`
**Refines:** [ADR 0149](0149-fetch-urls-go-through-the-url-parser.md)'s "What the client refuses today stays refused"
and [ADR 0221](0221-fetch-and-net-scopes-give-a-non-ascii-host-its-ascii-form.md)'s "A host ToASCII refuses stays
refused", for the URL a script passes to `fetch()`; a redirect's `Location` and their other decisions stand.
**Related:** [#3646](https://github.com/frostney/GocciaScript/issues/3646),
[#3628](https://github.com/frostney/GocciaScript/issues/3628), [Fetch](../built-ins-fetch.md#fetch),
[Capability Audit](../capability-audit.md)

## Context

WHATWG Fetch's `fetch(input, init)` runs `new Request(input, init)`, which parses the URL with the URL Standard's
parser, and refuses a URL with a username or password, before it looks at `init`'s members. `fetch()` left the URL to
the `net` layer (`fetchCheck`), which it asks only after every member has been checked. That layer reads URLs more
loosely than the URL Standard (a space in a host, a label ToASCII refuses), so a URL `new URL()` refuses could reach
the `net` checks and the client, which refused it there with its own error, and a failed member check hid the URL's
error.

## Decision

- **The URL is parsed first.** Once its arguments are converted, `fetch()` (`prelude/fetch.js`) parses a URL that is
  not a `data:` URL with the URL Standard's parser, as `new URL()` does, and refuses one that does not parse or has
  credentials, before the Request constructor's other checks.
- **The `net` layer is asked about such a URL without a method.** It refuses most of them itself, with its
  `TypeError` and an audit event that refuses `<invalid URL>` or the host it reads. Asked without a method, it writes
  no event for a URL it would allow. A URL it would allow, or whose host it refuses first, rejects with `fetch()`'s
  own `TypeError`; the host's refusal writes its event.
- **Nothing in the HTTP client changes.** `Goccia.Fetch.pas` and its parse are as they were; the prelude makes the
  check before the request reaches them.

## Consequences

- A URL `new URL()` refuses is a `TypeError` from `fetch()` and never reaches the `net` checks' allow or the client,
  so the client's `HTTP host contains a non-ASCII code unit` no longer answers a script's own URL.
- A conversion error still comes first, as Web IDL converts the arguments before the constructor's steps.
- A call that sends a request parses its URL twice, once in the prelude and once in the `net` layer; a `data:` URL
  is parsed once, as before.
- An invalid URL's audit event depends on which parser refuses it: the `net` layer's refusal writes one, a URL only
  the URL Standard refuses writes none.
