#!/bin/bash
# scripts/engine/gcstress.sh [KB]: every Web Tooling (digest) and JetStream bundle (and AWFY bundle, when given,
# without --gc-verify) under a small nursery (default 256 KB) with --gc-verify; a GC rooting bug shows here long
# before the default nursery does. Then each scripts/engine/regress/*.js under 16, 64 and 128 KB nurseries (each prints ok
# last; GOCCIA_HOST gives them GocciaHost.gc()), and every test file under tests/ (scripts/engine/gcstress-tests.py).
# A bundle or script that exits with anything but 0 is BAD, whatever it printed; one past its time limit is TIMEOUT.
#   GOCCIA_WT_DIR  the Web Tooling digest bundles; GOCCIA_JS_DIR  the JetStream bundles (jetstream-*.js);
#   GOCCIA_AWFY_DIR  the AWFY bundles (awfy-*.js, optional); GOCCIA_ENGINE_BIN  the binary (default build/engine/goccia);
#   GOCCIA_TESTRUNNER_BIN  the GocciaTestRunner that runs tests/ (default build/GocciaTestRunner)
# Every step runs a copy of those binaries, made in a temporary directory at the start and removed at the end, so a
# rebuild of build/engine/goccia during the run (the build replaces that file) does not fail what is left of it.
# Writes build/engine/gcstress.txt and prints its count of OK lines and every BAD, FAIL, TIMEOUT and LEFT OUT line. A part
# that did not run, such as the bundles without their folder, is LEFT OUT with its reason; the other parts still run. The report is made in the
# temporary directory, so another run, or a file removed or not writable in build/engine, cannot hide a finding.
# Exit status: 0 when all of it passed; 1 when something is BAD or FAIL; 2 when nothing is, but something is TIMEOUT or
# LEFT OUT, the report could not be written or the run could not start, so the pass is incomplete.
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT" || exit 2
KB=${1:-256}; ref=scripts/engine/digests.txt
# the engine would take its default nursery for anything else
[ "$KB" -gt 0 ] || { echo "gcstress.sh: not a nursery size in KB: $KB" >&2; exit 2; }
WORK=$(mktemp -d "${TMPDIR:-/tmp}/gcstress.XXXXXX") || exit 2
trap 'rm -rf "$WORK"' EXIT
ENGINE=$WORK/goccia
cp "${GOCCIA_ENGINE_BIN:-build/engine/goccia}" "$ENGINE" || exit 2
TESTRUNNER=$WORK/GocciaTestRunner
cp "${GOCCIA_TESTRUNNER_BIN:-build/GocciaTestRunner}" "$TESTRUNNER" || exit 2
REPORT=$WORK/report
finding=; incomplete=
# add FILE: adds its lines to the report, each ended even when its writer was cut off, notes what they say of the pass,
# and publishes the report so far. A grep that fails with anything but 1 did not read them.
add() {
  grep -qaE '^(BAD|FAIL) ' "$1" && finding=1
  grep -qaE '^(TIMEOUT|LEFT OUT) ' "$1"; [ $? = 1 ] || incomplete=1
  grep -a '' "$1" >> "$REPORT" || [ $? = 1 ] || incomplete=1
  cp "$REPORT" build/engine/gcstress.txt || incomplete=1
}
mkdir -p build/engine && : > "$REPORT" && cp "$REPORT" build/engine/gcstress.txt || exit 2
run() {
  f=$1; n=$(basename "$f" .js)
  # AWFY without --gc-verify: verifying after every collection walks the whole heap, and Havlak's takes hours
  case $n in awfy-*) v=;; *) v=--gc-verify;; esac
  out=$(GOCCIA_NURSERY_KB=$KB timeout 3600 "$ENGINE" $v "$f" 2>&1); rc=$?
  [ $rc = 124 ] && { echo "TIMEOUT $n: past 3600 s"; return; }
  [ $rc = 0 ] || { echo "BAD $n: exit $rc, $(echo "$out" | grep -av '^\s*$' | tail -1 | cut -c1-120)"; return; }
  case $n in
    web-tooling-*) d=$(echo "$out" | grep -a DIGEST | head -1); r=$(grep "^$n |" $ref | cut -d'|' -f2 | xargs); [ -n "$d" ] && [ "$d" = "$r" ] && echo "OK $n" || echo "BAD $n: $(echo "$out" | grep -av '^\s*$' | tail -1 | cut -c1-120)";;
    *) if echo "$out" | grep -q '"verificationPassed":true' || { echo "$out" | grep -q '"verificationKind":"execution' && ! echo "$out" | grep -q Uncaught; }; then echo "OK $n"; else echo "BAD $n: $(echo "$out" | grep -av '^\s*$' | tail -1 | cut -c1-120)"; fi;;
  esac
}
regress() {
  f=$1; n=$(basename "$f" .js)
  # a first line "// goccia-flags: ..." adds options (--gc-stress: a collection at every allocation)
  flags=$(sed -n '1s|^// goccia-flags: ||p' "$f")
  for kb in 16 64 128; do
    # 1800 s: overflow-add takes about 30 s under --gc-verify at 16 KB; a loaded machine needs more
    r=$(GOCCIA_HOST=1 GOCCIA_NURSERY_KB=$kb timeout 1800 "$ENGINE" --gc-verify $flags "$f" 2>&1; echo "__rc=$?")
    rc=$(echo "$r" | sed -n 's/^__rc=//p'); r=$(echo "$r" | grep -av '^__rc=' | grep -av '^\s*$' | tail -1)
    # a timeout is no finding, but it hides the sizes after it: say so, so it is rerun rather than written off
    [ "$rc" = 124 ] && { echo "TIMEOUT regress-$n ($kb KB): rerun it at 16, 64 and 128 KB"; return; }
    [ "$r" = "ok" ] && [ "$rc" = 0 ] || { echo "BAD regress-$n ($kb KB): exit $rc, $(echo "$r" | cut -c1-120)"; return; }
  done
  echo "OK regress-$n"
}
export -f run regress; export ENGINE KB ref
# left_out PART REASON: said at once, before hours of other parts, and again with the report
left_out() {
  incomplete=1   # also when the line cannot be written
  echo "LEFT OUT $1: $2" > "$WORK/left"
  cat "$WORK/left" >&2
  add "$WORK/left"
}
# bundles VARIABLE PREFIX PART: adds the bundles in the folder VARIABLE names to BUNDLES
BUNDLES=()
bundles() {
  local dir=${!1} found
  [ -n "$dir" ] || { left_out "$3" "$1 is not set"; return; }
  found=("$dir/$2"-*.js)
  [ -e "${found[0]}" ] || { left_out "$3" "$1 has no $2-*.js: $dir"; return; }
  BUNDLES+=("${found[@]}")
}
# each JOBS FUNCTION PART FILE...: the line FUNCTION prints for each FILE. xargs stops at a worker that was killed, so
# the lines are counted
each() {
  local jobs=$1 function=$2 part=$3 lines; shift 3
  printf '%s\0' "$@" | xargs -0 -n 1 -P "$jobs" bash -c "$function \"\$1\"" _ | sort > "$WORK/lines"
  add "$WORK/lines"
  lines=$(wc -l < "$WORK/lines")
  [ "$lines" -eq $# ] || left_out "$part" "$(($# - lines)) of $# gave no result"
}
bundles GOCCIA_WT_DIR web-tooling "Web Tooling bundles"
if [ ${#BUNDLES[@]} != 0 ]; then
  missing=$(while read -r n _; do [ -e "$GOCCIA_WT_DIR/$n.js" ] || echo "$n"; done < $ref | xargs)
  [ -z "$missing" ] || left_out "Web Tooling bundles" "GOCCIA_WT_DIR lacks $missing"
fi
bundles GOCCIA_JS_DIR jetstream "JetStream bundles"
[ -z "${GOCCIA_AWFY_DIR:-}" ] || bundles GOCCIA_AWFY_DIR awfy "AWFY bundles"
[ ${#BUNDLES[@]} = 0 ] || each 16 run bundles "${BUNDLES[@]}"
each 8 regress "regression scripts" scripts/engine/regress/*.js
# GocciaScript's own tests through GocciaTestRunner at a 16 KB nursery (scripts/engine/gcstress-tests.py): one OK
# line, or a line for each file that did not pass
python3 scripts/engine/gcstress-tests.py "$TESTRUNNER" 12 tests > "$WORK/tests"; rc=$?
add "$WORK/tests"
if [ $rc -gt 1 ] || ! grep -qaE '^(OK tests|BAD|FAIL) ' "$WORK/tests"; then
  left_out "test files" "gcstress-tests.py ended without a result (exit status $rc)"
fi
# -a: a line can quote bytes that are no text
echo "ok: $(grep -ac '^OK' "$REPORT")"
grep -aE '^(BAD|FAIL|TIMEOUT|LEFT OUT) ' "$REPORT"
[ -z "$finding" ] || exit 1
[ -z "$incomplete" ] || exit 2
