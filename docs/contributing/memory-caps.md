# Memory Caps on a Shared Linux Machine

*How to start a heavy run on a machine that several people or agents share so that a runaway run can only end itself, and how to read a kernel OOM report.*

## Executive Summary

- **No default ceiling** — the engine's programs grow until the host stops them unless `--max-memory` is set
- **Cap every heavy run** — a whole gate, build, full suite, test262 or benchmark run is one command inside a memory-capped systemd scope
- **Probes get both** — a limit probe runs in a capped scope and passes the limit under test as `--max-memory`
- **Read the constraint** — `CONSTRAINT_MEMCG` in a kernel OOM report is a cap doing its job; `CONSTRAINT_NONE` is the machine-wide kill

## Why

`GocciaRunner`, `GocciaTestRunner` and the other programs that run a guest
script have no default memory ceiling. A script that only pushes small objects
onto an array reached 6 GB in 14 s under `GocciaRunner` and in 16 s under
`GocciaTestRunner`, each in a 6 GB scope with no `--max-memory`. On a shared
machine an uncapped run that grows sets off the kernel's machine-wide OOM
killer, which ends whichever process is largest at that moment, not the one
that grew.

## Starting a Run

- **Cap every heavy run.** Start a whole gate, a build, the full test suite, a
  test262 run or a benchmark run as one command inside a memory-capped scope:
  `systemd-run --user --scope -q -p MemoryMax=<size> -p MemorySwapMax=0 -- <command>`,
  or the wrapper your machine's own instructions name for it. A size near 40%
  of the machine's memory leaves the others room. `MemorySwapMax=0` keeps a
  run that outgrows its cap from spilling into swap instead of ending.
- **Cap every probe, and give it `--max-memory`.** A probe that tests a limit
  runs in its own scope and also passes the limit under test, so the engine's
  refusal, not the cap, ends it. A probe that reaches the cap is a finding:
  record the program and the limit it passed.
  [Depth and Fuzz Probe](tooling.md#depth-and-fuzz-probe) caps its probes this way.

## Reading a Kernel OOM Report

`journalctl -k` reports each kill with its constraint:

| Report | Meaning |
|--------|---------|
| `oom-kill:constraint=CONSTRAINT_MEMCG` naming a `*.scope` cgroup, and `Memory cgroup out of memory` | The cap did its job: only that scope's processes were at risk |
| `oom-kill:constraint=CONSTRAINT_NONE` and `Out of memory: Killed process` | The machine-wide kill the cap exists to prevent |

The victim is the largest process in the scope or on the machine, not
necessarily what grew. The report's task list (resident pages per process) and
the scope's name help establish what ran.
