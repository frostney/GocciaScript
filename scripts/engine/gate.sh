#!/bin/sh
# scripts/engine/gate.sh NAME [BASE]: the engine gate. Runs test262 (contract 4: every category, both modes where the
# test needs them) with build/engine/goccia into build/engine/gate/NAME.json, compares it with build/engine/gate/BASE.json when
# given, and checks the Web Tooling digests against scripts/engine/digests.txt.
#   GOCCIA_TEST262  a test262 checkout (pinned 91c70759)
#   GOCCIA_WT_DIR   the Web Tooling bundles that print a DIGEST line (web-tooling-*.js); skipped with a stderr note when unset
#   GOCCIA_DIGESTS  expected digest table (default scripts/engine/digests.txt)
#   GOCCIA_JOBS     parallel test262 workers (default 16)
#   GOCCIA_BIN      engine binary to test (default build/engine/goccia)
#   GOCCIA_GATE_OUT output directory for reports and copies (default build/engine/gate)
set -u
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT" || exit 1
N=$1; B=${2:-}
OUT=${GOCCIA_GATE_OUT:-build/engine/gate}
SRC_BIN=${GOCCIA_BIN:-build/engine/goccia}
DIGESTS=${GOCCIA_DIGESTS:-scripts/engine/digests.txt}
if [ -n "$B" ] && [ "$N" = "$B" ]; then
  echo "gate: NAME and BASE must differ ($N)" >&2
  exit 2
fi
if [ -n "$B" ] && [ ! -f "$OUT/$B.json" ]; then
  echo "gate: baseline report not found: $OUT/$B.json" >&2
  exit 1
fi
mkdir -p "$OUT" || exit 1
BIN=$OUT/goccia-$N
cp "$SRC_BIN" "$BIN" || exit 1
gate_rc=0

check_report() {
  label=$1
  file=$2
  zero_reason=$3
  infra_reason=$4
  counts=$(python3 -c 'import json, sys; s = json.load(open(sys.argv[1]))["summary"]; print(int(s["totalRun"]), int(s["wrapperInfraFailures"]))' "$file" 2>/dev/null) || {
    echo "gate: cannot read summary of $file" >&2
    exit 1
  }
  read -r total_run infra <<EOF
$counts
EOF
  if [ "$total_run" -eq 0 ]; then
    echo "gate: $label ran 0 tests; $zero_reason" >&2
    gate_rc=1
  fi
  if [ "$infra" -ne 0 ]; then
    echo "gate: $label had $infra wrapper-infra failure(s); $infra_reason" >&2
    gate_rc=1
  fi
}

python3 scripts/engine/run262.py "$GOCCIA_TEST262" "$BIN" "$OUT/$N.json" "${GOCCIA_JOBS:-16}" > "$OUT/$N-summary.txt" 2> "$OUT/$N.err"
run262_rc=$?
[ -s "$OUT/$N-summary.txt" ] && tail -1 "$OUT/$N-summary.txt"
if [ "$run262_rc" -ne 0 ]; then
  cat "$OUT/$N.err" >&2
  exit "$run262_rc"
fi
grep '^note:' "$OUT/$N.err" >&2 || true
check_report "$N" "$OUT/$N.json" "check GOCCIA_TEST262" "runner output cannot be trusted"
if [ -n "$B" ]; then
  check_report "baseline $B" "$OUT/$B.json" "comparison cannot be trusted" "comparison cannot be trusted"
  python3 scripts/engine/diff_c4.py "$OUT/$B.json" "$OUT/$N.json" 60 > "$OUT/$N-diff.txt" || exit 1
  awk '/^newly failing/{f=1} NR<=12 || f {print} /^newly passing/{f=0}' "$OUT/$N-diff.txt" | head -40
  if grep -qE '^newly failing [1-9]' "$OUT/$N-diff.txt"; then
    gate_rc=1
  fi
fi
# digest COMMAND...: the bundle's line for the comparison below. A run that does not exit 0 matches no digest, and
# neither does a bundle the table does not list.
digest() {
  out=$("$@" 2>&1) && rc=0 || rc=$?
  d=$(printf '%s\n' "$out" | grep -a 'DIGEST' | head -1)
  [ "$rc" = 0 ] || d="exit $rc $d"
  echo "$n | $d"
}
if [ -n "${GOCCIA_WT_DIR:-}" ]; then
  for f in "$GOCCIA_WT_DIR"/web-tooling-*.js; do
    [ -e "$f" ] || continue
    n=$(basename "$f" .js)
    if command -v timeout >/dev/null 2>&1; then
      digest timeout 900 "$BIN" "$f" &
    else
      digest perl -e 'alarm 900; exec { $ARGV[0] } @ARGV' "$BIN" "$f" &
    fi
  done > "$OUT/$N-digests.raw" 2>/dev/null
  wait
  python3 - "$OUT/$N-digests.raw" "$DIGESTS" <<'PY' || gate_rc=1
import sys
new = {l.split(' | ')[0]: l.split(' | ', 1)[1].strip() for l in open(sys.argv[1]) if ' | ' in l}
# the second column is the expected digest; the table's third repeats it
ref = {l.split(' | ')[0]: l.split(' | ')[1].strip() for l in open(sys.argv[2]) if ' | ' in l}
bad = [n for n in sorted(ref.keys() | new.keys()) if ref.get(n) != new.get(n)]
print('digests', len(new), 'mismatch:', bad)
for n in bad: print(n, ref.get(n), '|', new.get(n))
if bad: sys.exit(1)
PY
else
  echo "note: GOCCIA_WT_DIR unset; Web Tooling digests skipped" >&2
fi
exit "$gate_rc"
