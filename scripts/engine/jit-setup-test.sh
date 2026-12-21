#!/usr/bin/env bash
# The Engine workflow runs this on Linux x86-64, where the JIT is available.
set -euo pipefail
runner=${1:-build/GocciaRunner}
fixture=${2:-build/jit-setup-test}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export GOCCIA_JITMAP=1 GOCCIA_JIT=1 GOCCIA_CLONE=0
unset GOCCIA_JIT_HOT

no_blocks() {
  if grep '^jitmap ' "$work/map" >&2; then
    echo "unexpected JIT compilation during $1" >&2
    exit 1
  fi
}

printf 'console.log(42);\n' > "$work/startup.js"
cat > "$work/hot.js" <<'JS'
const compute = (n) => n + 3;
let sum = 0;
for (let i = 0; i < 5000; i++) sum += compute(i);
console.log(sum);
JS

"$runner" "$work/startup.js" > "$work/out" 2> "$work/map"
grep -qx '42' "$work/out"
no_blocks startup

for clone in 0 1; do
  GOCCIA_CLONE=$clone "$runner" --compat-traditional-for-loop "$work/hot.js" > "$work/out" 2> "$work/map"
  grep -qx '12512500' "$work/out"
  grep -E '^jitmap [[:xdigit:]]+ [0-9]+ base compute len ' "$work/map"
  if [ "$clone" = 1 ]; then grep -E '^GOCCIA_CLONE: [1-9][0-9]* engine' "$work/map"; fi
done

GOCCIA_JIT=0 "$runner" --compat-traditional-for-loop "$work/hot.js" > "$work/out" 2> "$work/map"
grep -qx '12512500' "$work/out"
no_blocks 'GOCCIA_JIT=0'

for clone in 0 1; do
  GOCCIA_CLONE=$clone GOCCIA_JIT_HOT=1 "$fixture" 2> "$work/map" || { cat "$work/map" >&2; exit 1; }
  no_blocks 'embedded setup'
done
