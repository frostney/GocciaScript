# goccia:ast parse accepts per-call language modes as options

**Date:** 2026-12-22
**Area:** `runtime`, `source pipeline`
**Refines:** [ADR 0117](0117-javascript-visible-ast-module.md)'s rule that `parse` inherits only the host's compatibility flags; the rest of ADR 0117 stands.
**Related:** [#1526](https://github.com/frostney/GocciaScript/issues/1526),
[ADR 0046](0046-remove-compat-all-flag.md),
[ADR 0222](0222-html-like-comments-are-read-in-script-code-only-under-compat-annex-b.md)

## Context

[ADR 0117](0117-javascript-visible-ast-module.md) designed `goccia:ast`'s `parse(text, options)` so its options described the input text (`jsx`, `module`, `fileName`, `tokens`, `expressions`) while the language profile followed the host's active compatibility flags, matching `eval` and the `Function` constructor.

That couples a tool's own language profile to the syntax of the files it inspects. A lint rule or codemod written in GocciaScript's recommended profile that reads ordinary JavaScript or TypeScript containing `function` declarations, `var`, `while`, `for (;;)`, `for...in`, `==`, labels, or ASI had to launch the whole run with nine `--compat-*` flags, loosening what the tool's own code was permitted to use ([#1526](https://github.com/frostney/GocciaScript/issues/1526)). Parsing never executes the parsed tree, so widening the parser's accepted syntax for a single `parse()` call grants no runtime capability.

On 22 December 2026, asked whether `parse()` should take language options per call (such as `parse(text, { compat: [...] })`) or keep inheriting the host's flags, Johannes answered:

> "Yes, let's allow for parse to set the modes as options"

## Decision

Refines [ADR 0117](0117-javascript-visible-ast-module.md):

- **Per-call `compat` option.** `parse(text, options)` accepts an optional `compat` property: an array of mode name strings.
  - When `compat` is omitted or `undefined`, `parse()` keeps its existing behavior and uses the host's active compatibility modes.
  - When `compat` is given, it sets the exact compatibility mode set used for that single parse, replacing the host's modes for that call. It can widen the host's profile (for example, enabling `"function"` and `"var"` inside a recommended-profile run) or narrow it (for example, passing `compat: []` inside a host launched with `--compat-*` flags).
  - Duplicate entries in `compat` are idempotent.
- **Canonical mode names.** Each mode name is the CLI flag / `goccia.json` key without its `--compat-` / `compat-` prefix, defined as `COMPATIBILITY_MODE_*` constants and `COMPATIBILITY_MODE_NAMES` alongside `TGocciaCompatibility` in `Goccia.SourcePipeline` and reused by `Goccia.CLI.Options`:
  - `"asi"` (`--compat-asi`)
  - `"var"` (`--compat-var`)
  - `"function"` (`--compat-function`)
  - `"traditional-for-loop"` (`--compat-traditional-for-loop`)
  - `"while-loops"` (`--compat-while-loops`)
  - `"loose-equality"` (`--compat-loose-equality`)
  - `"non-strict-mode"` (`--compat-non-strict-mode`; script source only, `module: false`)
  - `"arguments-object"` (`--compat-arguments-object`; accepted for 1:1 parity with the `--compat-*` flag set, with no separate parser syntax gate)
  - `"label"` (`--compat-label`)
  - `"for-in-loop"` (`--compat-for-in-loop`)
  - `"annex-b"` (`--compat-annex-b`; script source only, `module: false`, enabling B.1.1 HTML-like comments per [ADR 0222](0222-html-like-comments-are-read-in-script-code-only-under-compat-annex-b.md))

  Following [ADR 0046](0046-remove-compat-all-flag.md), there is no `"all"` shorthand: callers enumerate the modes they need. Non-compatibility parser/runtime switches are excluded from `compat`: `jsx` and `module` are already top-level `parse()` options; `--warning-unsupported-features` discards unsupported syntax into empty statements and `undefined` placeholders and remains disabled in `ASTReportJSON`; `--strict-types` and `--experimental-js-module-source` are compiler/loader switches that do not gate parser syntax.
- **Validation.** Passing a non-array `compat` value (other than `undefined`) or any non-string element throws a `TypeError`. Passing an unknown string (including prefixed names such as `"compat-function"` or `"all"`) throws a `RangeError`.
- **Strict per-call isolation.** `Host_ASTParse` builds a local `TGocciaSourcePipelineOptions` value and hands it to `ASTReportJSON` without mutating the thread's `ActiveProfile` or pipeline scope. The option never affects the calling script, `eval`, the `Function` constructor, or subsequent `parse()` calls that omit `compat`.

## Consequences

- Codemods, linters, and formatters can run in GocciaScript's recommended profile while parsing arbitrary JavaScript and TypeScript files by passing `compat: [...]` to `parse()`.
- Hosts launched with compatibility flags can still check code against the recommended profile by passing `compat: []`.
- Existing `parse()` callers that omit `compat` observe no behavior change.
- Because `COMPATIBILITY_MODE_NAMES` is indexed by `TGocciaCompatibility`, adding a future compatibility enum member requires updating the table at compile time.
- [ADR 0117](0117-javascript-visible-ast-module.md) remains immutable per the append-only ADR policy.
