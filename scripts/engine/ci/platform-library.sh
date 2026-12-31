#!/usr/bin/env bash
# The Engine workflow's `platform-test` job, before platform-test.sh: C programs use the shared library that
# platform-build.sh built. A script of its own, because the 32-bit Windows one needs MSYS2's C compiler and shell.
# step.sh says how to add a test.
# Usage: platform-library.sh <target, such as aarch64-darwin>
set -euo pipefail

cd "$(dirname "$0")/../../.."
# not a step, which a broken step.sh could pass
bash scripts/engine/ci/step-test.sh || { echo "::error::scripts/engine/ci/step.sh fails its own test"; exit 1; }
# shellcheck source=scripts/engine/ci/step.sh
source scripts/engine/ci/step.sh
export ENGINE_TARGET=$1

step "Use the shared library from C" <<'STEP'
if [[ $ENGINE_TARGET == i386-win32 ]]; then
  CC=gcc scripts/library/library-test.sh build/engine/goccia.exe
  CC=gcc scripts/library/library-test.sh --faults
  CC=gcc scripts/library/package-test.sh "$ENGINE_TARGET"
else
  bash scripts/library/library-test.sh
  bash scripts/library/library-test.sh --faults
  bash scripts/library/package-test.sh "$ENGINE_TARGET"
fi
STEP

finished=1
