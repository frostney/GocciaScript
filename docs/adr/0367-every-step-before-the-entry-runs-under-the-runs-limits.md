# Every step a run takes before its entry runs under the run's limits

**Date:** 2026-12-26
**Area:** `engine`, `embedding`, `cli`
**Related:** refines [ADR 0277](0277-a-runs-deadline-covers-its-compile.md), [ADR 0242](0242-every-abort-leaves-cut-short-module-evaluations-to-load-again.md) and [ADR 0359](0359-pending-work-in-steps.md), which held a manifest and a config to the limits only once steps had left work; [ADR 0207](0207-a-runs-limits-live-in-the-engine.md), [#3624](https://github.com/frostney/GocciaScript/issues/3624), [#3625](https://github.com/frostney/GocciaScript/issues/3625), [#3626](https://github.com/frostney/GocciaScript/issues/3626)

## Context

Before a file's entry runs, a host may have the engine parse and evaluate other inputs: a `--modules` manifest (a
JavaScript or TypeScript module's default export, or a data file's map), the `modules` a config names, a `--globals`
module or data file, a `--global` value, a `--module` definition and the host environment module. [ADR
0277](0277-a-runs-deadline-covers-its-compile.md) gave the host environment module and `InjectModuleGlobals` a
deadline of their own, of the same length as the entry's, armed when they start. Nothing else was armed:

- a manifest that never ended kept `GocciaRunner`, `GocciaTestRunner` and `GocciaBenchmarkRunner` running whatever
  `--timeout` or `--max-instructions` said (#3624);
- every step but the host environment module ran under the thread's default heap ceiling (half the memory available,
  at most 8 GB) instead of `--max-memory`: under a cap of 3 GB a globals module, a manifest or a data file could
  allocate 1.5 GiB, about 100 times a limit of 16 MiB, before it was refused (#3625);
- `--max-stack` bounded no step, the host environment module's included;
- the decisions a globals module's or a manifest's code made (`new Function`, `eval`, `fetch`) reached no audit sink,
  because the engine installs its audit hook only for the entry;
- a step that a limit stopped was reported at the entry, not at the file that spent it.

## Decision

- **Every step is armed.** `TGocciaEngine`'s set-up methods (`InjectModuleGlobals`, `InjectDataGlobals`,
  `InjectInlineGlobal`, `DefineModuleManifestVirtualModules`, `DefineManifestVirtualModules`,
  `DefineConfigVirtualModules` and `DefineInlineVirtualModule`) run through one pair, `BeginSetUp` and
  `EndSetUp`; `Run` arms the host environment module's load with the same limits itself. A step called from
  inside an entry, or from a callback of another step (a module provider that defines a module), runs under the
  limits in force, arms nothing of its own and leaves the outer step's record of a spent limit alone.
  A step under the limits runs as an entry does ([ADR 0359](0359-pending-work-in-steps.md)'s one way in), so
  `InjectModuleGlobals`, refused inside an entry, is refused inside another step's callback too. A step called
  between a test or benchmark file's entry and its suites also runs under the limits in force, the ones the entry
  left armed for the suites. Every step puts back the audit hook it found.
- **Time and instructions: one window per step.** Each step gets a deadline and an instruction budget of its own, of
  the run's length, armed when it starts and disarmed when it ends, as ADR 0277 gave the host environment module and
  a globals module. The entry's own window starts when it is handed to the engine. A run whose set-up has three steps
  may so take up to four times its `--timeout` before it ends. An engine with a shared instruction budget
  ([ADR 0197](0197-engines-share-an-instruction-budget-through-reserves.md)) charges every step to it, as it charges
  the entry, so a job's set-up spends the job's one budget. One shared window was weighed and not taken: the entry's
  limit would then depend on how much its host's set-up spent, and the rule the two existing steps followed would
  change for every embedder. The host's own work in a step is counted too: installing a data file's or a globals
  module's names charges one instruction for each name and looks at the deadline there, as other native loops do,
  and the step's end looks at the deadline once more, as an entry run in steps does, so a step that outlasts its
  window ends as a timeout rather than counting as done. The install takes time linear in the number of names: a
  name the host injected before is found in a hashed set, not by a walk through every earlier name.
- **Memory: one budget for the whole engine.** The ceiling is `MaxMemory` (`--max-memory`) from the first step on, and
  what a step keeps alive (a global's value, a virtual module's source) stays counted while the entry runs. A step
  meets the limit as an entry does: a catchable `RangeError` first, a spent limit when the refusals go on. A refusal
  while the host parses a data file (a globals file, a manifest, a config, a `--global` value) ends the step as the
  spent limit does (`EndOnMemoryRefusal` in `Goccia.VM`), since no script can catch it.
- **The frame bound** counts from the step's own first frame, as the entry's does.
- **The audit hook** is installed for each step when the engine has an `AuditSink`, so a step's decisions reach the
  sink located where its code made them.
- **A spent limit names the file that spent it.** `SetupAborted` says which limit stopped the step, and
  `SetupAbortFile` which file: the manifest a config named rather than the config (or the config it extends, when
  that config's parse spent it), the globals module or data file, or none for a `--global` value or a `--module`
  definition. The command-line runners report it by the limit's own text and error type, followed by an indented
  `--> <file>` line in a text report, and with that file as the error's `fileName` in a JSON report; a step with no
  file has no such line, and its JSON error names the entry. A host environment module that spends a limit is named
  the same way. In sandbox mode the run ends as the same limit spent by its code ends it (a nested run's
  `failureKind` is `timeout` or `resource-limit`), and only the root's report names the file: it is a host path, which
  a nested run's caller does not see.
- **A second file starts fresh.** Each file a runner runs gets an engine of its own, which runs the set-up again under
  fresh limits; nothing the first file's set-up spent counts against the second.

## Consequences

- A manifest, a config's `modules`, a globals module or data file, a `--global` value and a `--module` definition
  end at `--timeout` and `--max-instructions`, are refused at `--max-memory` and bounded by `--max-stack`, in every
  runner that takes them.
- A set-up that fit under a small `--max-memory` only because its step ran under the default ceiling no longer fits:
  the memory it keeps alive counts against the limit as the entry's does. That is the point of the limit.
- `GocciaBenchmarkRunner` names a spent limit by its own text and type in its report, on stderr and in JSON (#3626).
- A manifest or a config's `modules` that a limit stops discards the work it left pending (queued jobs, module
  evaluations it started), as `InjectModuleGlobals` already did after a failure, and what the abort cut short loads
  again (ADR 0242). The limits are read when each step starts, so an embedder sets `TimeoutMs`, `MaxInstructions`,
  `MaxMemory` and `MaxFrames` before the first step.
