#!/bin/sh
# scripts/engine/gate.sh NAME [BASE]: the engine gate. Runs test262 (contract 4: every category, both modes where the
# test needs them) with build/engine/goccia into build/engine/gate/NAME.json, compares it with build/engine/gate/BASE.json when
# given, and checks the Web Tooling digests against scripts/engine/digests.txt.
#   GOCCIA_TEST262  a test262 checkout (pinned 91c70759)
#   GOCCIA_WT_DIR   the Web Tooling bundles that print a DIGEST line (web-tooling-*.js); skipped when unset
#   GOCCIA_JOBS     parallel test262 workers (default 16)
#   GOCCIA_BIN      engine binary to test (default build/engine/goccia)
#   GOCCIA_GATE_OUT output directory for reports and copies (default build/engine/gate)
set -u
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT" || exit 1
N=$1; B=${2:-}
OUT=${GOCCIA_GATE_OUT:-build/engine/gate}
SRC_BIN=${GOCCIA_BIN:-build/engine/goccia}
mkdir -p "$OUT" || exit 1
BIN=$OUT/goccia-$N
cp "$SRC_BIN" "$BIN" || exit 1
gate_rc=0
python3 scripts/engine/run262.py "$GOCCIA_TEST262" "$BIN" "$OUT/$N.json" "${GOCCIA_JOBS:-16}" > "$OUT/$N-summary.txt" 2> "$OUT/$N.err"
run262_rc=$?
[ -s "$OUT/$N-summary.txt" ] && tail -1 "$OUT/$N-summary.txt"
if [ "$run262_rc" -ne 0 ]; then
  cat "$OUT/$N.err" >&2
  exit "$run262_rc"
fi
grep '^note:' "$OUT/$N.err" >&2 || true
read -r total_run infra <<EOF
$(python3 -c 'import json, sys; s = json.load(open(sys.argv[1]))["summary"]; print(s["totalRun"], s["wrapperInfraFailures"])' "$OUT/$N.json")
EOF
if [ -z "${total_run:-}" ] || [ -z "${infra:-}" ]; then
  exit 1
fi
if [ "$total_run" -eq 0 ]; then
  echo "gate: $N ran 0 tests; check GOCCIA_TEST262" >&2
  gate_rc=1
fi
if [ "$infra" -ne 0 ]; then
  echo "gate: $N had $infra wrapper-infra failure(s); runner output cannot be trusted" >&2
  gate_rc=1
fi
if [ -n "$B" ]; then
  if [ ! -f "$OUT/$B.json" ]; then
    echo "gate: baseline report not found: $OUT/$B.json" >&2
    exit 1
  fi
  read -r base_total base_infra <<EOF
$(python3 -c 'import json, sys; s = json.load(open(sys.argv[1]))["summary"]; print(s["totalRun"], s["wrapperInfraFailures"])' "$OUT/$B.json")
EOF
  if [ -z "${base_total:-}" ] || [ -z "${base_infra:-}" ]; then
    exit 1
  fi
  if [ "$base_total" -eq 0 ]; then
    echo "gate: baseline $B ran 0 tests; comparison cannot be trusted" >&2
    gate_rc=1
  fi
  if [ "$base_infra" -ne 0 ]; then
    echo "gate: baseline $B had $base_infra wrapper-infra failure(s); comparison cannot be trusted" >&2
    gate_rc=1
  fi
  python3 scripts/engine/diff_c4.py "$OUT/$B.json" "$OUT/$N.json" 60 > "$OUT/$N-diff.txt" || exit 1
  awk '/^newly failing/{f=1} NR<=12 || f {print} /^newly passing/{f=0}' "$OUT/$N-diff.txt" | head -40
  if grep -qE '^newly failing [1-9]' "$OUT/$N-diff.txt"; then
    gate_rc=1
  fi
fi
if [ -n "${GOCCIA_WT_DIR:-}" ]; then
  for f in "$GOCCIA_WT_DIR"/web-tooling-*.js; do
    [ -e "$f" ] || continue
    n=$(basename "$f" .js)
    if command -v timeout >/dev/null 2>&1; then
      ( d=$(timeout 900 "$BIN" "$f" 2>&1 | grep -a 'DIGEST' | head -1); echo "$n | $d" ) &
    else
      ( d=$(perl -e 'alarm 900; exec { $ARGV[0] } @ARGV' "$BIN" "$f" 2>&1 | grep -a 'DIGEST' | head -1); echo "$n | $d" ) &
    fi
  done > "$OUT/$N-digests.raw" 2>/dev/null
  wait
  python3 - "$OUT/$N-digests.raw" scripts/engine/digests.txt <<'PY' || gate_rc=1
import sys
new = {l.split(' | ')[0]: l.split(' | ', 1)[1].strip() for l in open(sys.argv[1]) if ' | ' in l}
ref = {l.split(' | ')[0]: l.split(' | ', 1)[1].strip() for l in open(sys.argv[2]) if ' | ' in l}
bad = [n for n in ref if ref[n] != new.get(n)]
print('digests', len(new), 'mismatch:', bad)
for n in bad: print(n, ref[n], '|', new.get(n))
if bad: sys.exit(1)
PY
fi
exit "$gate_rc"
