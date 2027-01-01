#!/usr/bin/env bash
# The Engine workflow's `platform-build` job: builds what platform-test.sh runs on the target, and tests what the
# building runner can. The job uploads every build/*-test*, so a test program built here is there for platform-test.sh.
# step.sh says how to add a test.
# Usage: platform-build.sh <target, such as aarch64-darwin>
set -euo pipefail

cd "$(dirname "$0")/../../.."
# not a step, which a broken step.sh could pass
bash scripts/engine/ci/step-test.sh || { echo "::error::scripts/engine/ci/step.sh fails its own test"; exit 1; }
# shellcheck source=scripts/engine/ci/step.sh
source scripts/engine/ci/step.sh
export ENGINE_TARGET=$1

step "Build GocciaTestRunner" <<'STEP'
lwpt build --mode release testrunner
STEP

# macOS delays a plain timed wait by up to 150 ms: the deadline's timer must still fire within 20 ms of each
# deadline, because the timer thread sleeps on a critical kqueue timer (ADR 0314).
# The ends of a test's own deadline move the timer's deadline, which wakes that timer through its kqueue
if [[ $ENGINE_TARGET == *-darwin ]]; then
step "The deadline's timer wakes on time, and wakes when its deadline moves (macOS)" <<'STEP'
set -euo pipefail
for t in limit-timer-on-time-test test-deadline-end-test; do
  scripts/engine/unit-fpc.sh testrunner -obuild/$t scripts/engine/$t.pas
done
perl -e 'alarm 180; exec @ARGV or die' build/limit-timer-on-time-test
perl -e 'alarm 120; exec @ARGV or die' build/test-deadline-end-test
STEP
fi

# The waits of a host that runs an engine in steps, its floating-point settings, its threads, the numbers a
# handle is packed into and where its threadvars lie are each platform's own. So are the locks and events that
# memory refused to agents, requests, waits and native calls must not leave held. A deadline's timer thread waits for the
# next run (ADR 0327) everywhere but on macOS.
step "Build the tests that platform-test.sh runs" <<'STEP'
tests=(pending-steps-test value-handles-test several-engines-test sandbox-host-nesting-test hosts-no-memory-test)
exe=
case "$ENGINE_TARGET" in
  *-darwin) ;;
  *-linux) tests+=(limit-timer-kept-test) ;;
  *) tests+=(limit-timer-kept-test); exe=.exe ;;
esac
for t in "${tests[@]}"; do
  scripts/engine/unit-fpc.sh testrunner "-obuild/$t$exe" "scripts/engine/$t.pas"
done
STEP

# For platform-test.sh's command-line step, and its heap-verification step on i386-win32: that runs with --gc-verify,
# which only the goccia host takes.
if [[ $ENGINE_TARGET == *-win* ]]; then
step "Build the engine (Windows)" <<'STEP'
lwpt build --mode release engine
STEP
fi

# platform-library.sh uses both from C: the second causes engine faults
step "Build the shared library" <<'STEP'
lwpt build --mode release goccia goccia-fault-injection
STEP

# As engine.sh's step, for this target. The masked-test scanner
# finds nothing to report in aarch64 code (it has no je or jne); the
# result scanner reads it.
step "Miscompiles in the compiler's listings" <<'STEP'
bash scripts/engine/listing-scan.sh
STEP

finished=1
