# Capability Audit Events

GocciaScript can report structured events when source reaches a
host-controlled capability boundary. Embedders install a sink on
the `AuditSink` property of `TGocciaEngine`; CLI hosts use
`--audit-log=<path>` to write the same events as UTF-8 JSON Lines.

## Executive Summary

- **One event per decision** — a host records what a script was allowed or refused, such as a network host, a file read or a native library, with the reason and the script's file, line and column
- **The decision, not the outcome** — `allow` means that the operation was permitted, not that it then succeeded
- **Two ways to receive it** — a Pascal callback on `TGocciaEngine.AuditSink`, or JSON Lines in a file with `--audit-log=<path>`
- **A failed delivery ends the run** — a sink that raises or a log that cannot be written stops the script, and no `try`/`catch` in it can prevent that
- **URLs in the log** — `net.fetch` names only the host, but `net.dispatch` holds the whole URL of an allowed request, path and query included, so treat a log as sensitive

## Event Contract

Every event has schema version `1` and these fields:

```json
{
  "schemaVersion": 1,
  "kind": "net.fetch",
  "decision": "deny",
  "subject": "blocked.example",
  "reason": "the net capability does not allow port 443 of this host",
  "source": {
    "file": "app.js",
    "line": 12,
    "column": 5
  }
}
```

`decision` records the capability decision, not whether the requested
operation eventually succeeded. For example, `ffi.open` reports `allow` before
the dynamic library is loaded; a missing library may still fail afterward.
Line and column are `null` only when an event originates outside an active
source call site.

Kinds named after a [capability](permissions.md) report every decision that
consulted it, allow and deny alike:

| Kind | Meaning |
|------|---------|
| `capabilities.effective` | The engine's capability set, as JSON in `subject`; once per root engine |
| `read.file` | A host read that needed the `read` capability; `subject` is the canonical path, or, in a denial whose reason says the real path is unknown, the requested path made absolute with its links not followed ([ADR 0263](adr/0263-a-path-whose-real-path-is-unknown-is-refused-not-judged-by-its-spelling.md)) |
| `net.fetch` | A `net` decision for a fetch destination: the host name, the address it resolved to, and every redirect hop |
| `net.dispatch` | An allowed fetch request reached the dispatch boundary; `subject` is the URL as the script passed it, before the host's ASCII form, with each control character and line break written as `\uXXXX` ([ADR 0221](adr/0221-fetch-and-net-scopes-give-a-non-ascii-host-its-ascii-form.md)) |
| `ffi.open` | An `ffi` decision for a library-open attempt |
| `import.node-modules` | An `import` decision for a bare specifier resolved against `node_modules`; one a virtual module, import-map alias, or host module serves never reaches `node_modules` and emits none |
| `import.provider` | A [provider import](provider-imports.md) decision: the grant for a package, each file fetched, and each cached or loaded file checked against its pin |
| `import.provider.install` | A change install mode made to a provider pin, or one it refused |

The remaining kinds report engine features that are not capabilities:

| Kind | Meaning |
|------|---------|
| `function.constructor` | Dynamic Function construction was allowed or denied |
| `shadow-realm.construct` | An installed ShadowRealm constructor was invoked |
| `eval.call` | `eval` was called; `reason` says whether the call was a direct or an indirect eval. A `TGocciaEngine` host has no `eval` ([Changing the Defaults](embedding.md#changing-the-defaults)), so its sink receives none |
| `sandbox.fs.path` | A sandbox path attempted to cross above the virtual root |
| `config.permissions` | A host's [trust](permissions.md#config-trust) decision on a config's permission requests; `subject` is the config path |

The CLI emits one `config.permissions` event per config that requests a grant,
before any file runs and before the engines' own events. `allow` reasons are
`trusted sha256:<hex>`, `accepted for this run (-P)`, and `not needed:
<Program> honors none of these requests`; `deny` reasons are `not trusted`,
`changed since trusted`, and `ignored (--ignore-config-permissions)`. A denied
config still contributes its `deny-*` permissions.

`net.fetch` subjects contain only the checked host. URL user information,
paths, and query parameters are not included in host-authorization events.
A `fetch` URL that `new URL()` refuses, or one with credentials, port 0 or no
host, is refused with the reason `fetch URL is invalid`. Its subject is the
URL's host when it has one, or else `<invalid URL>`
([fetch](built-ins-fetch.md#fetch)). One whose scheme `fetch` has no request
for, such as `ftp:`, is judged like any other destination, and rejects with a
`TypeError` when `net` allows its host. A redirect's `Location` that does not
parse names no host, so it has no event of its own: the events are those of the
hops before it, and the request rejects with a `TypeError`. Neither has the
invalid final URL of an embedder's transport.
Static imports inside the project, and those that reach a package by its bare
name through a granted `node_modules` scope or stay inside it, are exempt from `read`
([the module graph](permissions.md#the-module-graph-exemption)) and emit
nothing.

Disabled `FFI` and `ShadowRealm` remain absent globals. Auditing does not
install throwing stubs or alter feature detection. Their use events therefore
exist only when the host has installed those capabilities.

Sandbox root escapes retain their existing behavior: the escape portion is
denied and reported once for the path normalization request, while the
resulting in-jail path remains clamped and the filesystem operation continues.
Ordinary sandbox reads and writes do not generate events.

A globals module, a JavaScript manifest and the host environment module run
before the entry, and their decisions reach the log as the entry's do, located
in their own file.

`capabilities.effective` is the first event of a run's log. `TGocciaEngine` does
not emit it: the host does, before the entry runs, as GocciaRunner does in host and
sandbox mode, and an embedder that installs `AuditSink` sends its own. Child contexts that
inherit the set — ShadowRealm realms and sandbox `runScript` children — do not
repeat it. Its `subject` is
`TGocciaCapabilities.ToJSON`: one object per layer, each with `allowAll`,
`allow`, `denyAll`, and `deny` for every capability. Its `reason` is the
host's account of where the set came from; GocciaRunner records the
command-line grants and the governing config's trust decision, such as
`cli --allow-read=data; config /repo/goccia.json trusted sha256:<hex>`, or
`config /repo/goccia.json denies only` for a config that only denies, or
`defaults` when neither contributes.

`import.node-modules` subjects are the bare specifier; the reason carries the
ceiling the walk was bounded by. See [Module Resolution](module-resolution.md)
for what the grant permits.

`import.provider` subjects are the package key (`github:<owner>/<repo>@<ref>`)
for the grant, the derived URL for a fetch, and `<package key>/<path>` for a
pin check; [Provider Imports](provider-imports.md#audit-events) lists the
reasons.

Every event is delivered on the runtime thread. The decisions a fetch worker
makes for resolved addresses and redirect hops are recorded with the request
and delivered when its completion arrives, attributed to the `fetch()` call
that started it. The HTTP worker never calls the sink.

An engine does not wait for requests the script stopped waiting for: a
request its signal aborted, one a failed or aborted run discards, and one a
timed-out test drops. A worker that reports after the engine has ended has no
one to report to. So each of these records a `net.fetch` event of its own when
the engine lets go of the request, attributed to its `fetch()` call. Its
subject is the request's host, as for every `net.fetch` event (never the URL's
path or query), and its reason starts with `abandoned:` and says that hop
decisions reported after the engine ends are not audited. Its decision is
`allow`, because the request was allowed and dispatched; the `abandoned:` tag
is what tells it apart from a destination check. Decisions that do arrive while
the engine still runs follow it as usual. The log never silently stops at such
a request's `net.dispatch`. A request is let go of once: a signal that aborts
after a timed-out test dropped the request adds no second event.

A request an embedder's [fetch transport](embedding.md#fetch-transport) or
[function](embedding.md#a-function-that-answers) answers, or would answer once a
slot frees, makes no hop decisions the engine sees: its events are the `net.dispatch` and the `net.fetch` name check
`fetch()` records before handing it over, and none of the three cases adds an
`abandoned:` event. A destination the transport refuses (an answer with a
denied scope) is audited when it settles, as a `net.fetch` `deny` of the
scope's host at the `fetch()` call, with the transport's message as its
reason. The fetch device of a WebAssembly build refuses that way a final URL
the net rules refuse, a name only `private` allows, and a hop or address its
host refused ([ADR 0237](adr/0237-webassembly-fetch-goes-through-a-host-device-file.md)).

## Embedding

The sink is a Pascal method callback:

```pascal
uses
  Goccia.CapabilityAudit,
  Goccia.Embed;

procedure TMyHost.HandleCapabilityAudit(
  const AEvent: TGocciaCapabilityAuditEvent);
begin
  WriteLn(AEvent.ToJSON);
end;

Engine.AuditSink := HandleCapabilityAudit;
```

Install the sink before the first run. The realms of a run's ShadowRealms
report to it too.

An exception the sink raises ends the run: `Aborted` in its result is
`gaHostAbort`, and `TGocciaEngine.AuditDeliveryFailed` tells it from a host's
own abort. An `EGocciaHostStop` comes out of `Run` instead. The command-line programs report such a failure as
`EGocciaCapabilityAuditDeliveryError`. Script-level `try`/`catch` and promise
rejection handlers cannot intercept delivery failures. Hosts must treat delivery
as part of the security contract: serialize concurrent calls when engines run on
multiple threads, and do not swallow storage or transport failures.

## CLI

All `TGocciaCLIApplication`-based hosts accept:

```bash
./build/GocciaRunner app.js --audit-log=capabilities.jsonl
./build/GocciaRunner main.js --copy data \
  --audit-log=capabilities.jsonl
```

The file is created before execution. Failure to open it or write an event is
fatal. Writes are serialized, so batch hosts may safely combine events from
`--jobs=N` workers into one JSONL stream. `--log` and `--audit-log` must name
different files; the CLI rejects equivalent expanded paths before opening
either output.
