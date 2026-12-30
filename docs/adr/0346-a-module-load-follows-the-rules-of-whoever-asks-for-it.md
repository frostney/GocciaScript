# A module load follows the rules of whoever asks for it

**Date:** 2026-12-25
**Area:** `engine`, `embedding`
**Related:** [ADR 0122](0122-unified-capability-model.md), [ADR 0321](0321-an-import-waits-for-a-module-its-provider-supplies-later.md), [#3510](https://github.com/frostney/GocciaScript/issues/3510)

## Context

An engine's import settings (its resolver, content check, compiled module cache, provider package check and read
policy) were put on the thread when a run started and taken off when it ended, so that a module the host loads to set
the engine up reached none of a run's callbacks. An `import()` does not belong to a run, though. It loads its module
when its job runs, and the host can cause that between two runs: with the event loop, or with a globals module that
waits at a top-level `await`. Such an import resolved with the plain resolver, no check saw the bytes, and a provider
package was refused.

The host environment's module had the reverse defect. The read policy was off while it loaded, so an `import()` of an
earlier run whose job ran meanwhile read a file that no grant covers. And between two runs the last run's read policy
judged a set-up load, which failed when its module was outside the project.

## Decision

**An engine's import settings are in force from when they are set until the engine is freed, and a load follows the
rules of whoever asks for it, not of the moment it happens in.**

- A setting takes effect when the host assigns it, between runs and during one.
- Each load has its rules (`Goccia.Modules` `TLoadRules`). The engine's rules are the default. A set-up load (a globals
  module, a module manifest) reaches none of the settings, and the host environment's load reaches all but the read
  policy. A config's load is judged by the read policy, as before.
- A module record remembers which of the host's loads made it. Its own `import()` follows that load's rules, only while
  that very load is under way. Every other import follows the engine's: one of a script whose job runs during the load,
  and one of a module an earlier load left, whose functions a script can call. The loads before the first entry, the
  first host environment's included, count as one, because no script has run yet.
- Code made from a string (`eval`, `Function`) resolves from its caller, which can be a set-up module that only called
  a script's function. The caller cannot show whose code it is, so its import follows the engine's rules. What it loads
  is host-owned when the caller is, so its source stays out of a script's error reports.
- A set-up call made from a callback of a run, such as a module provider, loads as a part of that run.

Turning the settings off for the whole of a set-up load was the alternative. It is what let a script's queued import
escape them.

## Consequences

- A host keeps the objects behind its settings alive until it assigns `nil` or frees the engine, not only until `Run`
  returns.
- `import.meta.resolve()` answers as an import of its module would resolve.
- A set-up module's own `eval` code that calls `import()` gets the engine's settings, and is judged by its read policy.
- So does an `import()` in a module an earlier set-up load left, when a set-up load after a run reuses that module.
- A file a set-up load brought in is in the engine's module table. A script's import of it is resolved and judged by
  the engine's rules, but the file is not read again, so `ModuleContentCheck` does not see it and what it imports stays
  as the set-up load found it.
- A set-up module that hands a script a function while it is still loading lends it that load's rules until the load
  ends.
