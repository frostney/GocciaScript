#!/usr/bin/env bash
# The Engine workflow's `suite` job (Linux x86-64): the JavaScript tests in every way the runner runs them.
# step.sh says how to add a test.
set -euo pipefail

cd "$(dirname "$0")/../../.."
# shellcheck source=scripts/engine/ci/step.sh
source scripts/engine/ci/step.sh

step "Build GocciaTestRunner" <<'STEP'
lwpt build --mode release testrunner
STEP

step "Build FFI fixture library" <<'STEP'
./fixtures/ffi/build.sh
STEP

# The interpreter: the steps below run the suite compiled.
step "Run all JavaScript tests, round-tripping what they observe through heap snapshots" <<'STEP'
export GOCCIA_JIT=0
status=0
build/GocciaTestRunner -P tests --heap-snapshots --silent --no-progress \
  --output=engine-test-results.json 2> engine-heap-snapshots.log || status=$?
grep -E '^Heap snapshots:' engine-heap-snapshots.log
if grep -q '^Heap snapshot failure' engine-heap-snapshots.log; then
  grep '^Heap snapshot failure' engine-heap-snapshots.log | head -20
  echo "::error::A value the suite observed did not round-trip through a heap snapshot"
  exit 1
fi
exit "$status"
STEP

# Every worker compiles its own files (ADR 0399), up to the optimizing tier (#2465); this step's own timeout
# ends a run that hangs, and the progress lines name the file it was in.
step --timeout 30m "Run all JavaScript tests with the JIT and its optimizing tier" <<'STEP'
build/GocciaTestRunner -P tests --timeout=0 --silent --output=engine-jit-test-results.json
STEP

# Every template compiled on its first entry, its instructions charged block by block (ADR 0276); an
# instruction budget keeps the optimizing tier out.
step --timeout 30m "Run all JavaScript tests compiled under an instruction count" <<'STEP'
export GOCCIA_JIT_HOT=1
build/GocciaTestRunner -P tests --timeout=0 --max-instructions=10000000000000 --silent \
  --output=engine-jit-counted-test-results.json
STEP

# GOCCIA_CLONE=1 makes every engine a clone of one image of a bare engine (Goccia.Clone, ADR 0274), captured
# at the first engine; the runner refuses to start an engine if the image is refused. Each run has a worker
# per core, so clones are made side by side: the first in the interpreter, the second compiled and with no
# per-file timeout, as in the step above. Each must say how many engines it cloned.
# Each run's standard error goes to its own log, printed when the run fails and uploaded by the job.
step --timeout 30m "Run all JavaScript tests on engines cloned from an engine image, on every worker and with the JIT" <<'STEP'
for run in "engine-clone|0|--output=engine-clone-test-results.json" \
  "engine-clone-jit|1|--timeout=0 --output=engine-clone-jit-test-results.json"; do
  IFS='|' read -r name jit args <<< "$run"
  status=0
  # shellcheck disable=SC2086 # args holds several options
  GOCCIA_JIT=$jit GOCCIA_CLONE=1 build/GocciaTestRunner -P tests --silent --no-progress $args 2> "$name.log" || status=$?
  if [ "$status" -ne 0 ] || ! grep -E '^GOCCIA_CLONE: [1-9][0-9]* engine\(s\) cloned$' "$name.log"; then
    echo "::error::$name: the runner exited $status or cloned no engine; its standard error follows"
    tail -n 200 "$name.log"
    exit 1
  fi
done
STEP

# Compiled code runs in a library as in a program (ADR 0399): GocciaTestRunner and the programs that test the
# JIT are each built as a library, which a launcher loads as a host loads a plugin.
step --timeout 30m "Run all JavaScript tests and the JIT's own tests in a shared library loaded with dlopen" <<'STEP'
scripts/library/program-as-library.sh testrunner source/app/GocciaTestRunner.dpr
build/library/GocciaTestRunner -P tests --timeout=0 --silent --output=engine-library-test-results.json
for test in jit-thread-test jit-limits-test several-engines-test sandbox-host-jit-test jit-permissions-test lazy-bytecode-bodies-test; do
  scripts/library/program-as-library.sh testrunner "scripts/engine/$test.pas"
done
export GOCCIA_JIT=1
timeout 120 build/library/jit-thread-test
GOCCIA_JIT_HOT=1 timeout 120 build/library/jit-thread-test
GOCCIA_JIT_HOT=1 timeout 300 build/library/several-engines-test
timeout 60 build/library/sandbox-host-jit-test
timeout 120 build/library/lazy-bytecode-bodies-test
timeout 20 build/library/jit-permissions-test
timeout 900 python3 scripts/engine/jit-limits-test.py build/library/jit-limits-test scripts/engine/jit-limits
STEP

# Both run whatever the suite's steps above found, so a pull request sees every result at once.
step --always "The GC-stress and round-trip sweeps report what they could not check" <<'STEP'
python3 scripts/engine/testfile-sweep-test.py build/GocciaTestRunner
STEP

# Each file through GocciaTestRunner under its goccia.json, plainly and with GOCCIA_ARTIFACT_ROUNDTRIP=1; a
# file whose plain run does not pass fails the step, since two runs that fail alike would agree.
step --always "Bytecode files round-trip every test file" <<'STEP'
python3 scripts/engine/artifact-roundtrip-tests.py build/GocciaTestRunner 4 tests
STEP

finished=1
