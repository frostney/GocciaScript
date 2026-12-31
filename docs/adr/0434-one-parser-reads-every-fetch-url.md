# One parser reads every fetch URL, before the net capability judges its host

**Date:** 2026-12-30
**Area:** `runtime`, `url`, `permissions`
**Supersedes:** [ADR 0374](0374-fetch-parses-its-url-with-the-url-standard-before-its-other-checks.md)'s "The `net` layer
judges the host before the URL is parsed", its "Nothing in the HTTP client changes" and the consequence that a refused
host's `PermissionDenied` comes before the error of a URL that does not parse; its order of the URL's error and the
Request constructor's checks stands.
**Refines:** [ADR 0149](0149-fetch-urls-go-through-the-url-parser.md)'s "What the client refuses today stays refused" and
[ADR 0221](0221-fetch-and-net-scopes-give-a-non-ascii-host-its-ascii-form.md)'s "A host ToASCII refuses stays refused",
for every URL: a script's, a redirect's `Location` and a transport's final URL.
**Related:** [#3117](https://github.com/frostney/GocciaScript/issues/3117),
[#2737](https://github.com/frostney/GocciaScript/issues/2737), [Fetch](../built-ins-fetch.md#fetch),
[Capability Audit](../capability-audit.md)

## Context

`Goccia.HTTP` read a request's URL twice. The URL parser gave the URL that was sent, and a second, hand-written parser
gave its scheme, host, port and path. When the URL parser refused a URL, the second one still read it, so the `net`
capability judged hosts that no URL can have, such as `example.com%00.evil.test`, and a grant for `*.evil.test` covered
it. [ADR 0374](0374-fetch-parses-its-url-with-the-url-standard-before-its-other-checks.md) stopped such a URL before the
client, but only after `net` had judged that host, and only for the URL a script gives to `fetch()`. A redirect's
`Location`, the final URL of an embedder's transport or fetch handler, the fetch device of a WebAssembly build and the
package provider's transport still used the second parser.

ADR 0374 let `net` judge the host first for two reasons: a refused request should cost no more than it must, and a parse
in the script's heap would change which refusals count toward the memory limit's end. Both are about where the parse runs
rather than when: the `net` layer already ran the URL parser outside that heap for every request, to normalize the URL.

## Decision

- **One parser reads every request URL.** `ReadHTTPRequestURL` (`Goccia.HTTP`) runs the parser `new URL()` uses and
  takes the scheme, host, port and path from its record. The hand-written parser is gone, and so is the fallback that kept
  a domain ToASCII refuses. `NormalizeHTTPRequestURL`, `ParseHTTPRequestURL` and `ResolveHTTPRedirectURL`, through which
  the client, the transports, the fetch device and the package provider read their URLs, are built on it.
- **The URL's error comes first.** `fetchCheck` parses the URL once, on the host's side. One that does not parse, has a
  username or password, has port 0 or has no host is a `TypeError`, whatever `net` allows. Only then does `net` judge the
  host, for any method and then for the request's. When a check of `new Request(url, options)` fails first, `fetchCheck`
  answers only what that constructor refuses before its checks, a URL that does not parse or has credentials: port 0 and
  a missing host are the request's faults, not the URL's.
- **The host that is judged is the host that is used.** The name lookup, the `Host` header and TLS take the URL that
  parse serialized.
- **A redirect and a transport's final URL are held to the same parse.** A `Location` it refuses is a network error
  before the hop is judged. A final URL is read when the answer settles, on the engine's thread, where a host's IDNA can
  poll the run's limits.

- **The audit log says what was refused.** A `fetch()` URL that does not parse is one refused `net.fetch` event whose
  subject is `<invalid URL>`, or its host when it has one, as a URL with a password does. A `Location` or a transport's
  final URL that does not parse names no host and leaves no event of its own. A host `net` refuses is audited as before,
  and an allow is written only after the parse and both judgements.
- **No raw control character leaves the parse.** The client sends the serialized URL, so none can reach the request line,
  the `Host` header or TLS's server name. An error's message and the subject of `net.dispatch`, which repeat the URL as the
  script wrote it, write each one as `\uXXXX`. The check of the request target before a transport is asked stays, as a
  second barrier, and so does lwpt's own in its client.

## Consequences

- `fetch()` refuses every URL `new URL()` refuses, with a `TypeError` as in Node, also where no grant covers the host. A
  script without the `net` capability can tell a malformed URL from a refused one, as it can with `new URL()`. A Pascal
  host that takes `PermissionDenied` for the answer to such a URL now gets a `TypeError`.
- `fetch()` accepts what `new URL()` accepts: tabs and line breaks inside the URL and spaces and control characters
  around it are removed, and a control character in the path is percent-encoded. The second parser refused every URL with a control character.
- **A refused request costs less.** Measured per call on x86-64 Linux, over a loop that catches each refusal
  (instructions of the process and bytes allocated in the script's heap, before and after):

  | URL | Instructions | Bytes |
  | --- | --- | --- |
  | short, host refused by `net` | 98,000 → 96,000 | 1,877 → 1,877 |
  | short, refused by `new URL()` | 103,000 → 32,000 | 1,893 → 1,285 |
  | 60,000 ASCII characters, host refused by `net` | 17.2 million → 15.8 million | 1,864 → 1,864 |
  | 20,000 euro signs, host refused by `net` | 13.1 million → 10.8 million | 1,864 → 1,864 |
  | 20,000 euro signs, refused by `new URL()` | 2.3 million → 1.2 million | 1,880 → 3,168 |

  The last row's bytes are the error's message, which repeats at most 500 characters of the URL. Repeating all of it would
  have allocated 81,000.
- The parse stays outside the script's heap, so what counts toward the memory limit's end
  ([ADR 0210](0210-a-refused-reservation-counts-toward-the-memory-limits-end.md),
  [ADR 0423](0423-the-memory-limit-counts-a-refusal-by-what-the-script-still-holds.md)) is as it was: a script that catches
  every `fetch` the limit refuses still ends.
