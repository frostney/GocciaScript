#!/usr/bin/env bash
# The Engine workflow's `platform-test` job: the tests that run on each target's own runner.
# step.sh says how to add a test.
# Usage: platform-test.sh <target, such as aarch64-darwin>
set -euo pipefail

cd "$(dirname "$0")/../../.."
# not a step, which a broken step.sh could pass
bash scripts/engine/ci/step-test.sh || { echo "::error::scripts/engine/ci/step.sh fails its own test"; exit 1; }
# shellcheck source=scripts/engine/ci/step.sh
source scripts/engine/ci/step.sh
export ENGINE_TARGET=$1

if [[ $ENGINE_TARGET == *-win* ]]; then
step "Link with the shared library's import library, as Microsoft's compiler does" <<'STEP'
bits=64
if [[ $ENGINE_TARGET == i386-win32 ]]; then bits=32; fi
cmd //c 'scripts\library\link-test.cmd' $bits
build/library/link-test.exe | tr -d '\r' | diff scripts/library/languages/expected.txt -
STEP
fi

# Windows gives a program one line of text, which the program splits into its arguments itself (#2856)
if [[ $ENGINE_TARGET == *-win* ]]; then
step "Engine binary command-line options (Windows)" <<'STEP'
bash scripts/engine/cli-options-test.sh build/engine/goccia.exe
STEP
fi

# Linux's GC stress runs never see what i386 does differently, such as the order it evaluates a call's
# arguments in: a root read before an allocating argument went stale there (#2311).
if [[ $ENGINE_TARGET == i386-win32 ]]; then
step "Regress scripts under a 16 KB nursery with heap verification (i386-win32)" <<'STEP'
export GOCCIA_NURSERY_KB=16
build/engine/goccia.exe --gc-verify scripts/engine/regress/realm-setup-moves.js
build/engine/goccia.exe --gc-verify scripts/engine/regress/return-dead-registers.js
build/engine/goccia.exe --gc-verify scripts/engine/regress/callee-dead-registers.js
build/engine/goccia.exe --gc-verify scripts/engine/regress/error-ctor-proto-moves.js
build/engine/goccia.exe --gc-stress --gc-verify scripts/engine/regress/typed-array-reduce-gc.js
STEP
fi

# A 16 KB nursery never collected while InitPromise's DefineOwn call read its young target before an allocating
# argument; a 4 KB one does, and the stale target faulted (#2662). --gc-stress cannot stand in for it: it promotes
# every object at once, so the target is never young at that call.
if [[ $ENGINE_TARGET == i386-win32 ]]; then
step "Realm setup under a 4 KB nursery (i386-win32)" <<'STEP'
export GOCCIA_NURSERY_KB=4
build/engine/goccia.exe scripts/engine/regress/realm-setup-moves.js
STEP
fi

if [[ $ENGINE_TARGET != *-darwin ]]; then
step "A deadline's timer that is kept for the next run never stops it, and stops it at its own deadline" <<'STEP'
chmod +x build/limit-timer-kept-test*
timeout 300 build/limit-timer-kept-test
STEP
fi

step "A host runs an engine in steps, with timers in real time and limits on direct calls" <<'STEP'
chmod +x build/pending-steps-test*
if [ "$RUNNER_OS" = macOS ]; then perl -e 'alarm 300; exec @ARGV or die' build/pending-steps-test
else timeout 300 build/pending-steps-test; fi
STEP

# the second run checks the heap at every collection of a small nursery
step "A host's handles keep their values over collections and are checked on every thread" <<'STEP'
chmod +x build/value-handles-test*
run() { if [ "$RUNNER_OS" = macOS ]; then perl -e 'alarm 300; exec @ARGV or die' "$@"; else timeout 300 "$@"; fi; }
run build/value-handles-test
GOCCIA_GC_VERIFY=1 GOCCIA_NURSERY_KB=16 run build/value-handles-test held
STEP

step "Several engines on one thread stay apart, however they are made, called, collected and freed" <<'STEP'
chmod +x build/several-engines-test*
if [ "$RUNNER_OS" = macOS ]; then perl -e 'alarm 600; exec @ARGV or die' build/several-engines-test
else timeout 600 build/several-engines-test; fi
STEP

# How much of the native stack an engine's set-up takes is each platform's own
step "Nested sandbox runs end in an error on small stacks, and stops, limits and host exceptions reach them" <<'STEP'
chmod +x build/sandbox-host-nesting-test*
if [ "$RUNNER_OS" = macOS ]; then perl -e 'alarm 600; exec @ARGV or die' build/sandbox-host-nesting-test
else timeout 600 build/sandbox-host-nesting-test; fi
STEP

# engine.sh runs every case on Linux. These wait, take locks or call native code, which each platform does in its own way
step "Memory refused to requests, agents, waits and native calls leaves the engine whole" <<'STEP'
chmod +x build/run-no-memory-test*
if [ "$RUNNER_OS" = macOS ]; then limit=(perl -e 'alarm 600; exec @ARGV or die'); else limit=(timeout 600); fi
printf '%s\n' 'the first request' 'callbacks of native calls' 'waiting entries' 'waits on shared memory' \
  'shared buffers' agents requests 'a callback of another engine' |
  xargs -P 4 -I '{}' "${limit[@]}" build/run-no-memory-test '{}'
STEP

# An engine with a second realm calls natives through Execute's multi-realm path, and the engine after it has one realm
# again (MultiRealm). On that path TakeRejections returned a stale register (#2232): the files after a ShadowRealm file
# failed on x86_64-darwin once FastLoop's code changed. --jobs=1 runs them in order.
step "A ShadowRealm file, then an ordinary file, in one process" <<'STEP'
build/GocciaTestRunner -P tests/built-ins/ShadowRealm/annex-b-globals-absent.js \
  tests/built-ins/TypedArray/buffer-sharing.js --jobs=1 --silent --no-progress --timeout=120s
STEP

# --timeout=120s: these runners are several times slower than the Linux ones (the bytecode-limits
# class-bodies file took 48 s on macos-15-intel, 7 s on a Linux desktop), and the default 30 s per
# file is there to stop a hang, not to time a file.
step "Run all JavaScript tests" <<'STEP'
build/GocciaTestRunner -P tests --silent --no-progress --timeout=120s \
  --output=engine-test-results.json
STEP

finished=1
