#!/usr/bin/env bash
# Two FPC miscompiles that only the generated code shows, both fixed in fpc-toolchain's 3.3.1+10 and kept out by this
# check: a masked test compiled away (flagscan.py) and a function result returned from the wrong place after an early
# exit (resultscan.py). Compiles every engine program afresh with its flags in lwpt.toml, writing assembler listings
# (-al) and neither assembling nor linking (-s), and fails when either script finds a case. FPC_TARGET_CPU and
# FPC_TARGET_OS select a target as they do for lwpt. Build the programs first, for the includes a build writes.
# Usage: listing-scan.sh
set -euo pipefail
cd "$(dirname "$0")/../.."

units=build/listings
target=()
if [[ -n "${FPC_TARGET_CPU:-}" ]]; then
  units+=-$FPC_TARGET_CPU-${FPC_TARGET_OS:?}
  target=("-P$FPC_TARGET_CPU" "-T$FPC_TARGET_OS")
fi
rm -rf "$units"
mkdir -p "$units"
while read -r name source; do
  echo "Listing $source..."
  flags=()
  while IFS= read -r flag; do flags+=("${flag%$'\r'}"); done < <(python3 scripts/lwpt-flags.py "$name")
  [[ ${#flags[@]} -gt 0 ]]
  fpc ${target[@]+"${target[@]}"} -vw-n-h-i-l-d-u-t-p-c-x- @lwpt.cfg "${flags[@]}" "-Fu$units" "-FU$units" \
    "-o$units/$name" -s -al "$source" > "$units/$name.log" 2>&1 || {
    cat "$units/$name.log"
    echo "$source did not compile for the listing scan"
    exit 1
  }
done <<'PROGRAMS'
engine source/engine/goccia.dpr
runner source/app/GocciaRunner.dpr
testrunner source/app/GocciaTestRunner.dpr
repl source/app/GocciaREPL.dpr
benchmarkrunner source/app/GocciaBenchmarkRunner.dpr
bundler source/app/GocciaBundler.dpr
test262runner source/app/GocciaTest262Runner.dpr
fuzzharness source/app/GocciaFuzzHarness.dpr
loaderbare source/app/GocciaScriptLoaderBare.dpr
PROGRAMS
python3 scripts/engine/flagscan.py "$units" || {
  echo "A masked test FPC compiled away; rewrite it as a countdown (Goccia.VM's StringToBigIntV does)"
  exit 1
}
python3 scripts/engine/resultscan.py "$units" || {
  echo "A function result FPC returns from the wrong place after an early Exit; give the function one exit" \
    "(Goccia.Promise's TakeRejections does)"
  exit 1
}
