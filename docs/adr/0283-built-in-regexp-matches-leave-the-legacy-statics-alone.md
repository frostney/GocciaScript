# A built-in's own regular expression matches leave RegExp's legacy statics alone

**Date:** 2026-12-19
**Area:** `engine`, `runtime`
**Related:** refines [ADR 0269](0269-the-web-platform-is-set-up-on-its-first-use.md),
[Adding built-in types — Captured intrinsics](../adding-built-in-types.md#captured-intrinsics), issue #2649

## Context

`RegExp.$1` to `$9`, `input`, `lastMatch`, `lastParen`, `leftContext` and `rightContext` are always on, from the
Stage 3 [Legacy RegExp features](https://github.com/tc39/proposal-regexp-legacy-features) proposal. Its
UpdateLegacyRegExpStaticProperties runs in RegExpBuiltinExec, so they describe the last successful match a
regular expression made: the script's own, in every other engine, because the built-ins that a specification
defines run no RegExp a script can see. WHATWG Fetch's header checks, HTML's forgiving-base64 decode and ECMA-402's
ToIntlMathematicalValue (ECMA-402 2026, 16.5.16 `sec-tointlmathematicalvalue`, which parses a
|StringNumericLiteral|) are written as grammar and code-point checks.

Goccia writes several built-ins in JavaScript preludes, and those checked and scanned their input with
`RegExp.prototype.exec`: `Headers`, `Response` and `fetch` (header names, values and ByteStrings), `atob`, the JSON5
parser and serializer (which also parse a `.json5` import and a JSON5 globals, manifest or config file), JSONL's
`parseChunk`, Intl's number strings, offset time zones and DurationFormat's zero test, and the virtual-module path
join. Each successful match was recorded as the script's: after `/(keep)/.exec("keep"); new Headers({ a: "1" })`,
`RegExp.$1` read `""` and `RegExp.lastMatch` `"a"`, where Node.js gives `"keep"` twice. ADR 0269 made a deferred
build and the host's install record nothing, and left these call-time matches open.

## Decision

- **One native for every prelude match.** `Goccia.RegExpV` exports `RegExpInternalExec`, RegExpBuiltinExec as
  `RegExp.prototype.exec` runs it (the same lastIndex handling, result array and errors), with the running realm's
  legacy record muted for the match: `RecordLegacy` already returns early while `Mute` is above zero, the counter a
  deferred build raises in every realm. The host gives it to its preludes as `n.regexpExec`, and `Goccia.Intl` passes
  it to `intl.js` as its `regexpExec` argument. Each prelude binds its `RegExpPrototypeExec` to it in place of
  `uncurryThis(RegExp.prototype.exec)`, so the callers and their patterns stay as they were.
- **A prelude's own match runs on it.** A built-in written in a prelude matches its input with `n.regexpExec` (or
  Intl's `regexpExec`), or with a loop over code units, never with a RegExp method a script can also call. Where a
  prelude runs a RegExp on behalf of the script, the match stays the script's: `regexp.js`, the spec layer of
  `RegExp.prototype[Symbol.replace]` and the others. `testing.js` keeps `RegExp.prototype.exec`: it is the test
  library, written as a library is, and a JavaScript test library's matches record in other engines too.
- **The counter, not a parameter.** The mute is a counter the native raises and lowers around the match, in a
  `try`/`finally`, so `BuiltinExec`, which every script match runs, is unchanged. ToString of the subject runs
  before the mute, so code it calls records its own matches.

## Consequences

- Every listed caller leaves the statics as the script left them, whether it accepts or refuses its input, with
  deferred set-up and with `GOCCIA_LAZY_SETUP=0`. A test per caller captures the statics right after the call
  (`Headers/constructor.js`, `Response/constructor.js`, `fetch/fetch-validation.js`, `atob.js`, `JSON5/parse.js`
  with a `.json5` import, `JSON5/stringify.js`, `JSONL/parseChunk.js`, `Intl/legacy-regexp-statics.js`), and
  `scripts/test-cli-apps.ts` reads them as the first statement of a script given a JSON5 `--globals` file.
- The virtual-module path join matches only a Windows directory, so no test on a POSIX runner shows its match; it
  runs on the same native.
- A new prelude that calls `RegExp.prototype.exec`, `test` or a String method with a RegExp records its matches
  again. The guidance in [Adding built-in types](../adding-built-in-types.md#captured-intrinsics) says which to use.
