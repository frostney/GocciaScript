# The test-file sweeps run GocciaTestRunner and fail a file that fails plainly

**Date:** 2026-12-22
**Area:** `testing`, `gc`, `bytecode`
**Refines:** [ADR 0241](0241-goccia-build-gcstress-follows-the-run-time-switches.md): `Goccia.Engine` reads
`GOCCIA_GC_VERIFY` for every host, not the test262 host alone, and the stress sweep reports a file that fails plainly
instead of comparing it. Its comparison (passed and skipped tests together) holds.

## Context

`scripts/engine/gcstress-tests.py` (GC stress) and `scripts/engine/artifact-roundtrip-tests.py` (bytecode files) run
every file under `tests/` twice, plainly and under a test mode, and report a file whose two runs differ. Both ran each
file through `goccia --test`, the engine binary's own small test host, and printed `OK` when the runs agreed.

`goccia --test` reads a file's `goccia.json` itself and maps only some of its keys. GocciaTestRunner, which the
suite's CI runs and whose results define a passing test, resolves the same file through the applications' shared
settings, module resolver and config inputs. On 22 Dec 2026, 15 of the 2,365 test files at `2915069d` failed under
`goccia --test` and passed under `GocciaTestRunner -P`: nine in `tests/language/modules/source-phase-experimental`,
whose config's `experimental-js-module-source` `goccia --test` did not read; four in
`tests/language/modules/node-modules`, which import packages from `node_modules`; one whose config names virtual
`modules`; and `tests/built-ins/prelude-intrinsics/testing.js`, which takes an inline snapshot where `goccia --test`
installs no snapshot host. Each failed the same way in both runs, so both sweeps reported `OK` for all of them and
checked none.

## Decision

**The sweeps run each file through GocciaTestRunner**, as `GocciaTestRunner -P --no-progress --timeout=0
--output=compact-json <file>`, so a file runs under its config exactly as the suite's CI runs it. Only the
environment differs between a file's two runs: `GOCCIA_NURSERY_KB=16` and `GOCCIA_GC_VERIFY=1` for GC stress,
`GOCCIA_ARTIFACT_ROUNDTRIP=1` for the round trip. `Goccia.Engine` reads `GOCCIA_GC_VERIFY` at start-up for every
host, as it reads `GOCCIA_NURSERY_KB`, since the applications take no `--gc-verify`. Run one file at a time, the runner
gave the same totals as the whole-suite run for every file.

**A file whose plain run does not pass is `FAIL`, and the sweep fails.** A plain run passes when it reports no failed
test, no suite error and no file error, and neither crashes nor times out. Two runs that fail alike say nothing about
the collector or the bytecode files, so such a file is reported as not checked instead of agreeing. The other run is
compared only with a passing plain run. A stressed run past its time limit stays `TIMEOUT`,
not a failure, since verifying the heap at every collection is slow; a round trip has no such reason and is `BAD`.

The shared part lives in `scripts/engine/testfile_sweep.py`, and `scripts/engine/testfile-sweep-test.py` checks both
scripts against a stand-in runner and, given a built runner, against GocciaTestRunner.

## Consequences

- The 15 files above are checked by both sweeps; a test that later needs a key, a package or a config input
  `goccia --test` lacks is still checked, and a test that stops passing plainly fails the sweep by name.
- The round trip runs in the Engine workflow's `suite` job, which builds GocciaTestRunner, instead of the `engine`
  job; the GC-stress workflow builds GocciaTestRunner beside the engine. A `FAIL` there fails the workflow as a
  comparison it could not complete, not as a GC finding, so it files no GC-stress issue by itself. Findings of the
  same run are still filed, with the files it could not check listed below them.
- `goccia --test` stays the engine binary's test host and now reads `experimental-js-module-source` too; packages
  under `node_modules`, a config's virtual modules and globals, and snapshots remain GocciaTestRunner's alone.
