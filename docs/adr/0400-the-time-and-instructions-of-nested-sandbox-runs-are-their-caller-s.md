# The limits of nested sandbox runs are their caller's

**Date:** 2026-12-28
**Area:** `engine`, `sandbox`, `embedding`
**Refines:** [ADR 0398](0398-the-sandbox-host-runs-nested-programs-on-its-callers-thread.md), in which the caller's
deadline waited while a nested run executed, and each nested run had the whole of its caller's instruction and memory
limits. Its other decisions stand.
**Related:** [Running programs over files in memory](../sandbox-host.md),
[ADR 0103](0103-layered-untrusted-execution-boundaries.md), [#3742](https://github.com/frostney/GocciaScript/issues/3742),
[#1509](https://github.com/frostney/GocciaScript/issues/1509)

## Context

A host sets a timeout, an instruction limit and a memory limit for code that it does not trust. A sandboxed script can
start other programs (`runScript`, the shell's `goccia`), and such a nested run is a part of what the host started.

A nested run had the time its caller had left, and the caller's clock stood still meanwhile, so that the caller could
still report `failureKind: "timeout"` (#1509). Each nested run also had an instruction limit of its own, as high as its
caller's. A loop over `runScript` thus ran for as long as it liked: 20 nested runs of 200 ms each ended well under a
timeout of 500 ms, and the whole took 6 seconds. The memory limit was each engine's own too, and up to 33 engines hold
their memory at the same time when each starts the next.

## Decision

**What a nested run spends of time and instructions, its caller spends.** The caller's clock goes on while the nested
run executes, and the caller pays for the instructions that the nested run counts. The limits that the host set for the
first program are then those of the whole, at every depth, without an allowance on top.

**The caller keeps a part for itself.** A nested run gets what its caller has left, less a fifth of the time, at most
250 ms, and less a tenth of the instructions, at most 100,000. A nested run that spends all it got ends as `"timeout"`
or `"resource-limit"`, and its caller has the rest to report it or to go on. A caller that starts one endless program
after another has less left each time, and ends at its own limit.

**What a nested run gets is one allowance for its engine**, an end by the clock and a number of instructions
(`TGocciaEngine.LimitWithin`), and each of the engine's steps runs within what is left of it: its set-up steps, such as
a globals module, its host environment and its program. Once the end has passed, no step begins. A step of the host's
that waits for pending work (`RunPending`) does not count the wait against its `TimeoutMs`, but it waits no longer than
to the end. `TimeoutMs`, `MaxInstructions` and `InstructionBudget`, which `OnConfigureEngine` can set, hold inside the
allowance: they can lower it and not raise it. A nested run with a budget of its own is charged to that budget and to
the allowance.

**The instructions are paid for as they are spent.** The allowance is an instruction budget within the caller's, so that
all callers up to the first program pay at once. The first program has `MaxInstructions` rather than a budget: the
allowance is set aside from it when the nested run starts, and what is left of it is given back when the run ends. A
callback of the nested run that calls a function of the caller's thus cannot spend the same instructions again.

An engine that a host attached to the sandbox host is the caller of what its scripts start, like the program of a run.

**One memory limit holds for a run and all that runs inside it.** An engine and the engines that run inside its calls
each have a share of the outermost one's limit (`THeapShare`). One of them runs at a time, so what each holds is noted
when the thread leaves it for another engine, and the next one's ceiling is the limit less what the others hold. Nothing
is kept back: a nested run can take all that is free, the caller has it again when the nested run's engine is gone, and a
function of the caller's that the host calls from a callback of the nested run can take what is free at that time. A
nested engine's own `MaxMemory` holds inside this. What an engine holds is counted as its limit counts it: its cells and
the native storage charged to it. The blocks of `SharedArrayBuffer`s count in every engine, so no engine has them taken
off for another.

**An engine is refused memory only when the memory is in use.** An engine that waits counts with its garbage, which the
running one cannot free. So before the running engine is refused, and when a full collection leaves it less than a
quarter of its ceiling, the engines of the same call that wait are collected too, one after another, until there is room.
Each is collected once while it waits, as it makes no new garbage meanwhile. An engine is collected where it waits for
a nested run, or in a host function called with handles: the script's values are all rooted there, since such a function
can allocate in its own engine as well. In another callback, such as `OnConsole` or the audit sink, a built-in may hold
a value that no collection would find. An engine that waits there for a run that the host started keeps its garbage until
it goes on, and so does an attached engine that was idle.

An engine takes 1 to 2 MB before its script starts. A nested run whose engine alone does not fit ends as
`"resource-limit"` before its first step. Without that, each depth could add an engine to a limit that is used up.

A host's shared `InstructionBudget` is a caller's limit like `MaxInstructions`: a nested run gets a part of what is left
of it, or of a budget that it charges when that has less left. A budget without a limit counts the nested run too.

## Alternatives

- **Let the caller's clock stand still, and add a fixed allowance once the time is over.** Every caller of a nested run
  needs time to report, so the allowance has to be divided among them, and the whole takes longer than the host allowed.
- **Give a nested run all that is left.** It is the strictest use of the limit, but when a nested run spends it, its
  caller ends too, and nobody can tell which program it was (#1509).
- **Let a script choose the limits of a nested run** (`runScript` with a timeout). It can be added, below what this
  decision gives. It would not bound a script that does not ask for it.
- **Fix a nested run's share of the memory when it starts**, less a part that the caller keeps. A caller needs no memory
  to report a nested run, only for functions that the host calls meanwhile, and any fixed part is either too small for
  those or takes memory from every depth.
- **Collect each caller before its nested run starts.** Done always, or from some size on, a caller that holds much pays
  for a full collection at every nested run, though most need no room. The garbage below that size still adds up over the
  depths: a quarter of the ceiling at each of eight depths leaves a tenth of the limit.

## Consequences

- The host's timeout, instruction limit and memory limit are what a sandboxed program can use, whatever it starts. The
  set-up steps of the first program's engine still have a window of their own each
  ([ADR 0367](0367-every-step-before-the-entry-runs-under-the-runs-limits.md)); those of a nested run's engine share its
  allowance.
- A nested run that needs nearly all of the time its caller has left now ends as `"timeout"`. A script that ran long in
  many nested runs needs a higher `--timeout` or `--max-instructions`.
- The instruction count of a run with a limit includes its nested runs.
- A nested run has less memory than its caller, and a chain of nested runs that each hold much ends as
  `"resource-limit"` at a smaller depth than before.
- Creating a nested run's engine is time of its caller's, but no instructions. A host that sets only an instruction limit
  does not bound that time.
