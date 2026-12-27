# The sandbox host is part of the engine and runs nested programs on its caller's thread

**Date:** 2026-12-27
**Area:** `engine`, `embedding`, `sandbox`
**Refines:** [ADR 0068](0068-goccia-sandbox-runner.md), whose sandbox host is now a unit of the engine;
[ADR 0198](0198-an-abort-handle-belongs-to-the-next-run.md), whose request now reaches a nested sandbox run while it
executes; [ADR 0235](0235-applications-build-for-webassembly-with-freepascal.md), which refused nested runs on a system without threads;
[ADR 0276](0276-compiled-code-keeps-a-runs-limits.md), whose nested runs were always interpreted. Their other
decisions stand.
**Related:** [Running programs over files in memory](../sandbox-host.md),
[ADR 0387](0387-a-thread-holds-several-engines-and-a-call-makes-its-own-current.md),
[#3517](https://github.com/frostney/GocciaScript/issues/3517), [#823](https://github.com/frostney/GocciaScript/issues/823)

## Context

Running untrusted code over a filesystem in memory was a part of `GocciaRunner`: `TGocciaSandboxHost` lived in
`source/app` and used units of the command line. A thread held one engine, so each run, nested `runScript` runs
included, got a thread of its own while its caller waited. The callbacks that a host sets then arrived on threads that
the host had not made, and WebAssembly, which has no threads, refused nested runs. A host in another language (#823)
can use neither.

A thread can now hold several engines (ADR 0387), but that decision keeps them apart: a stop request or a deadline of
one never ends another. Runs that a script starts are different. They are a part of the program that the host started.

## Decision

`TGocciaSandboxHost` is `source/engine/Goccia.Sandbox.Host.pas`, uses no unit of the command line, and makes no thread.
A nested run is carried out in an engine of its own inside the native that its caller called, and every callback of the
host's is on the thread that called `Run`.

- **A stop is passed inwards.** `TGocciaEngine.FollowStop` ties an engine's entries to the signal of the entry that they
  run inside of. The request is handed on under the outer signal's lock, so one that comes while the inner entry starts
  or ends is not lost. The nested run ends, then its caller at its next check. An abort handle for the nested run alone
  still stops only that one. This is the sandbox host's choice, not a rule for all engines of a thread.
- **Limits go in when the run starts.** A nested run gets the time its caller has left, and its caller's instruction,
  memory and frame limits. The caller's own deadline waits meanwhile, as before, so that the caller can still report
  what ended the nested run.
- **Settings are inherited.** A nested run starts with its caller's profile, host configuration, capabilities and
  audit sink, and `OnConfigureEngine` changes what the host wants to be different. Before, a host that forgot to repeat
  a setting there gave the nested run another language than its caller's.
- **The stack that is left is what a nested run has.** The nesting limit stays at 32. Below it, `runScript` first asks
  whether the native stack holds what a nested engine needs, and else throws the `RangeError` that recursion in one
  engine ends with, which a script can catch.
- **An exception of the host's ends every script it passes.** Raised by a callback in a nested run, it ends that run and
  its callers, and `Run` returns it as a host error. It used to be the nested run's result, so a script could go on past
  a failure of its host. One from `OnConfigureEngine` stays the nested run's result: no script of it has run.
- **The engine is freed however the run ends**, and `OnRunEnded` then tells the host once, so that it can free what it
  made for the run.
- **An engine of the host's can have the files** (`Attach`), for a host that keeps an engine and calls it in steps. Its
  scripts can start nested runs like any other.

`GocciaRunner --sandbox` runs the whole program, nested runs included, on one thread that it makes for it, for its large
stack. The compiled code of a nested run is the thread's to run now, so `CompileRootRuns` became `CompileRuns`.

## Alternatives

- **Keep a thread for each run behind the interface**, and hand the callbacks over to the caller's thread. Every host
  function then costs two wake-ups, and a system without threads still has no nested runs.
- **Let a deadline or stop of any engine reach the ones that run inside it.** ADR 0387 rejected it: a plug-in that
  uses an engine of its own inside a host function is not the script's.
- **End the program when the stack has no room for another run**, as at the nesting limit. A script that recurses in one
  engine can catch that error, and how much stack a host's thread has is not a ceiling that the host set.

## Consequences

- A host in Pascal runs programs over files in memory with units of the engine alone, on a thread of its own choosing,
  and the C interface can offer the same.
- A run no longer starts a thread for each nested run. Medians of `GocciaRunner --sandbox` before and after, in
  milliseconds, of 15 to 60 runs in turn of production builds on a Linux x86-64 virtual machine:

  | | Before | After |
  | --- | --- | --- |
  | A program of one line | 6.0 | 5.8 |
  | 100 nested runs, one after another | 262 | 231 |
  | 30 nested runs, each inside the last | 116 | 107 |
  | A nested run that computes for about 30 ms | 39.8 | 39.0 |

- WebAssembly modules have nested runs, up to the same limit of 32.
- Nested runs share one stack. A host on a thread with a small one reaches the `RangeError` before the nesting limit: a
  nested run needs 72 KB beside what the engine keeps free. `GocciaRunner` reaches the limit.
- Hosts of the former unit change its name, and `CompileRootRuns`. What they do in callbacks now happens on their own
  thread. A nested run that they configured only in part now has its caller's profile where it had the default one.
- `scripts/engine/sandbox-host-nesting-test.pas` is linked without `source/app` and holds these rules: threads, stops at
  three depths, limits, stacks from 256 KB to 8 MB, exceptions, and what is freed.
