# fetch parses its URL with the URL Standard before its other checks

**Date:** 2026-12-26
**Area:** `runtime`, `url`, `permissions`
**Refines:** [ADR 0149](0149-fetch-urls-go-through-the-url-parser.md)'s "What the client refuses today stays refused"
and [ADR 0221](0221-fetch-and-net-scopes-give-a-non-ascii-host-its-ascii-form.md)'s "A host ToASCII refuses stays
refused", for the URL a script passes to `fetch()`; a redirect's `Location` and their other decisions stand.
**Related:** [#3646](https://github.com/frostney/GocciaScript/issues/3646),
[#3628](https://github.com/frostney/GocciaScript/issues/3628), [#2737](https://github.com/frostney/GocciaScript/issues/2737),
[Fetch](../built-ins-fetch.md#fetch), [Capability Audit](../capability-audit.md)

**Refined by [ADR 0434](0434-one-parser-reads-every-fetch-url.md):** the URL is parsed before the `net` layer judges its
host, so a URL that does not parse is a `TypeError` whether or not a grant covers it.

## Context

WHATWG Fetch's `fetch(input, init)` runs `new Request(input, init)`, which parses the URL with the URL Standard's
parser, and refuses a URL with a username or password, before it looks at `init`'s members. `fetch()` left the URL to
the `net` layer (`fetchCheck`), which it asks only after every member has been checked. That layer reads URLs more
loosely than the URL Standard (a space in a host, a label ToASCII refuses), so a URL `new URL()` refuses could be
audited as allowed and reach the client, which refused it there with its own error, and a failed member check hid the
URL's error. Parsing the URL on every call would undo #2737's change, after which a refused request builds no URL
record: for a long URL the record is most of what such a call allocates.

## Decision

- **The URL's error comes first wherever it can be seen.** Once its arguments are converted, `fetch()`
  (`prelude/fetch.js`) runs the Request constructor's checks on `init`. When one fails, it parses the URL with the URL
  Standard's parser, as `new URL()` does, and a URL that does not parse or has credentials gives its error instead.
- **The `net` layer judges the host before the URL is parsed.** When the checks pass, `fetchCheck` is called without a
  method, which audits only a refusal: a URL it cannot read is its `TypeError`, a host it refuses its
  `PermissionDenied`. Only a request it lets through is parsed with the URL Standard; one that does not parse rejects
  with `fetch()`'s own `TypeError`. Then `fetchCheck` judges the method and audits the allow.
- **On the failure path the `net` layer gives the URL's error when it can.** A URL that fails the parse there goes to
  `fetchCheck` without a method: its `TypeError` and its refusal's audit event are kept, and a URL it reads, or whose
  host it refuses, gives `fetch()`'s own `TypeError`.
- **Nothing in the HTTP client changes.** `Goccia.Fetch.pas` and its parse are as they were.

## Consequences

- A call that fails a conversion, a check or the URL's parse is never audited as allowed, and a URL `new URL()` refuses
  never reaches the client from `fetch()`'s own URL. The allow does not say that the request was sent: one whose signal
  is already aborted is judged, and audited, before it rejects.
- A URL whose host the `net` capability refuses rejects with `PermissionDenied` even when the URL Standard would refuse
  the URL too: where Node gives a `TypeError`, the capability's refusal comes first. A refused request parses nothing.
- A request that is sent parses its URL with the URL Standard once, besides the `net` layer's own parse, and calls
  `fetchCheck` twice; the second call takes the URL the first normalized. A `data:` URL is parsed once, as before.
- That parse is the host's (`urlRequestParses`), which answers only whether the URL parses without credentials and
  builds no `URL` object. Built in the script's heap, the object would double what a sent request with a long URL
  allocates, and under `--max-memory` its refusals would come before the waiting request's own reservation: what
  each one's collection leaves depends on how far the parse got, so they would not count as a row toward the run's
  end ([ADR 0210](0210-a-refused-reservation-counts-toward-the-memory-limits-end.md)), and a script that catches
  them would run on.
- An error the engine raises while parsing, such as a `RangeError` at the stack's limit, goes to the caller and is
  not taken for a URL that does not parse.
