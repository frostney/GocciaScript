#!/bin/sh
# scripts/engine/build.sh: builds the engine into build/engine/goccia with `./build.pas --prod engine`, which compiles
# with the fpc-toolchain build toolchain.lock pins when it is installed, and logs the build to build/engine/build.log.
set -u
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT"
mkdir -p build/engine
./build.pas --prod engine > build/engine/build.log 2>&1; rc=$?
tail -5 build/engine/build.log
exit $rc
