# A host has no way to install `eval`, and one is added only when an embedder needs it

**Date:** 2026-12-29
**Area:** `engine`, `embedding`
**Supersedes:** [ADR 0179](0179-eval-is-an-engine-only-opt-in-installer.md)
**Related:** [#2065](https://github.com/frostney/GocciaScript/issues/2065), [#2187](https://github.com/frostney/GocciaScript/pull/2187), [ADR 0075](0075-shadowrealm-conformance.md), [Embedding: Changing the Defaults](../embedding.md#changing-the-defaults)

## Context

[ADR 0179](0179-eval-is-an-engine-only-opt-in-installer.md) gave embedders `EnableEval(Engine)` in
`Goccia.Builtins.GlobalEval`. [#2187](https://github.com/frostney/GocciaScript/pull/2187) moved every application to a
new engine and deleted that unit with the old one. The new engine got no replacement, and no record said whether it
should have one.

## Decision

`TGocciaEngine` offers no way to install `eval`: no call, no field of `Profile`, no command-line flag and no config
key. One is added only when an embedder needs it, with a new ADR that says what it looks like; ADR 0179's design does
not bind that one. Code that works on the engine's own units instead, as the test262 host does, is not a supported way.

What holds today:

- **`eval`** — the engine creates every realm with it, and the host that `TGocciaEngine` installs deletes the global
  before a script runs, whatever the profile: `source/engine/prelude/host.js` in the first realm, `CLIRealmInit`
  (`Goccia.HostAPI`) in each later one. A `ShadowRealm`'s realm therefore has none either, which replaces ADR 0179's
  rule that a child gets `eval` when its creator enabled it. The test262 host (`Goccia.Test262`) runs without that
  set-up, so its realms keep `eval`.
- **`Function()`** — a host turns it on with `Profile.FunctionCtor`, or with the whole language by
  `Profile.Restricted` False. While it is off, the constructor is there and throws a `TypeError`.
- **`ShadowRealm`** — a host installs the global with `Profile.ShadowRealm`, which `Profile.Restricted` does not
  change. While it is off, the global is absent.

## Consequences

- A host that turns on `Function()` or `ShadowRealm` still lets scripts run source text they build. Leaving `eval` out
  does not prevent that, so a host of untrusted code leaves both off.
- The engine keeps its implementation of direct and indirect `eval`, which test262 covers, so adding an option later
  means keeping the global, not writing `eval`.
- The `eval.call` audit kind stays defined, and a `TGocciaEngine` host's sink receives none.
