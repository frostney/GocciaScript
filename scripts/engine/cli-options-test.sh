#!/bin/bash
# scripts/engine/cli-options-test.sh [GOCCIA]: command-line option handling of the engine host (source/engine/goccia.dpr).
# Checks that unknown options, values on boolean flags, missing option values, and multiple file arguments are refused
# before anything runs with an error and usage line on stderr and exit status 2; that -- ends options so files starting
# with - can run; that --help/-h prints the usage and every option on stdout with exit 0; that --test262 applies the
# same rules (including --harness with no value); and that all existing options and bad-value messages keep working.
# Prints one line per failing case and exits 1 when any fails.
set -u
ENGINE=${1:-build/engine/goccia}
case "$ENGINE" in
  /*) ;;
  *) ENGINE="$PWD/$ENGINE" ;;
esac
D=$(mktemp -d)
trap 'rm -rf "$D"' EXIT
fails=0
passed=0

MAIN_USAGE='Usage: goccia [options] [--] <file>'
T262_USAGE='Usage: goccia --test262 [--strict] [--module] [--harness <file>]... [--] <file>'

printf 'console.log("a-ran");\n' > "$D/a.js"
printf 'console.log("b-ran");\n' > "$D/b.js"
printf 'console.log("dash-ran");\n' > "$D/-dash.js"
printf 'console.log("ddash-ran");\n' > "$D/--ddash.js"
printf 'const r = new ShadowRealm(); console.log("sr=" + r.evaluate("1 + 2"));\n' > "$D/sr.js"
printf 'test("ok", () => { expect(1 + 1).toBe(2); });\n' > "$D/t.js"
printf 'let y = 1; console.log(2 <!--y\n);\n' > "$D/annexb.js"
printf 'try { throw new Error("boom"); } catch (e) { console.log("caught"); }\n' > "$D/throw.js"
printf 'print("t262-ok");\n' > "$D/t262.js"
printf 'print("t262-b");\n' > "$D/t262-b.js"
printf 'print("t262-dash");\n' > "$D/-t262.js"
printf 'var HARNESS_LOADED = 42;\n' > "$D/harness.js"
printf 'if (HARNESS_LOADED !== 42) throw new Error("missing harness"); print("harness-ok");\n' > "$D/t262-uses-harness.js"
printf 'var isStrict = (function () { return this === undefined; })(); if (!isStrict) throw new Error("not strict"); print("strict-ok");\n' > "$D/t262-strict.js"
printf 'export const v = 7; print("module-ok");\n' > "$D/t262-module.js"

# run_in_d ARGS...: runs ENGINE in $D, recording stdout in $D/out, stderr in $D/err, status in LAST_RC
run_in_d() {
  (cd "$D" && "$ENGINE" "$@" > "$D/out" 2> "$D/err")
  LAST_RC=$?
}

fail_case() {
  echo "FAIL $1: $2"
  fails=$((fails + 1))
}

pass_case() {
  passed=$((passed + 1))
}

# check_refusal NAME USAGE NEEDLE1 [NEEDLE2] -- ARGS...
# Expects exit 2, empty stdout, stderr has an error line containing NEEDLE1 (and NEEDLE2 if non-empty) plus USAGE.
check_refusal() {
  local name=$1 usage=$2 n1=$3 n2=$4
  shift 4
  [ "${1:-}" = "--" ] && shift
  run_in_d "$@"
  local out err
  out=$(cat "$D/out")
  err=$(cat "$D/err")
  if [ "$LAST_RC" -ne 2 ]; then
    fail_case "$name" "exit $LAST_RC (want 2); stdout='$out' stderr='$err'"
    return
  fi
  if [ -n "$out" ]; then
    fail_case "$name" "stdout not empty: '$out' (stderr='$err')"
    return
  fi
  if ! printf '%s\n' "$err" | grep -Fqx "$usage"; then
    fail_case "$name" "stderr missing usage line '$usage': '$err'"
    return
  fi
  local first_line
  first_line=$(printf '%s\n' "$err" | head -1)
  if ! printf '%s\n' "$first_line" | grep -Fq -- "$n1"; then
    fail_case "$name" "stderr first line missing '$n1': '$first_line'"
    return
  fi
  if [ -n "$n2" ] && ! printf '%s\n' "$first_line" | grep -Fq -- "$n2"; then
    fail_case "$name" "stderr first line missing '$n2': '$first_line'"
    return
  fi
  pass_case "$name"
}

# check_usage_only NAME USAGE -- ARGS...
# Expects exit 2, empty stdout, stderr equals USAGE.
check_usage_only() {
  local name=$1 usage=$2
  shift 2
  [ "${1:-}" = "--" ] && shift
  run_in_d "$@"
  local out err
  out=$(cat "$D/out")
  err=$(cat "$D/err")
  if [ "$LAST_RC" -ne 2 ] || [ -n "$out" ] || [ "$err" != "$usage" ]; then
    fail_case "$name" "exit $LAST_RC stdout='$out' stderr='$err' (want exit 2 stderr='$usage')"
    return
  fi
  pass_case "$name"
}

# check_ok NAME WANT_STDOUT -- ARGS...
# Expects exit 0 and stdout containing WANT_STDOUT.
check_ok() {
  local name=$1 want=$2
  shift 2
  [ "${1:-}" = "--" ] && shift
  run_in_d "$@"
  local out err
  out=$(cat "$D/out")
  err=$(cat "$D/err")
  if [ "$LAST_RC" -ne 0 ] || ! printf '%s\n' "$out" | grep -Fq -- "$want"; then
    fail_case "$name" "exit $LAST_RC stdout='$out' stderr='$err' (want exit 0 containing '$want')"
    return
  fi
  pass_case "$name"
}

# --- Main mode: refusals (new behavior, each fails on baseline) ---
check_refusal unknown-long-before-file "$MAIN_USAGE" "--nonsense-flag" "" -- --nonsense-flag a.js
check_refusal misspelt-gc-verify "$MAIN_USAGE" "--gc-verfy" "" -- --gc-verfy a.js
check_refusal misspelt-max-memory "$MAIN_USAGE" "--max-memroy=1k" "" -- --max-memroy=1k a.js
check_refusal value-on-boolean-flag "$MAIN_USAGE" "--gc-verify=1" "" -- --gc-verify=1 a.js
check_refusal value-on-test-flag "$MAIN_USAGE" "--test=true" "" -- --test=true a.js
check_refusal value-on-help-flag "$MAIN_USAGE" "--help=1" "" -- --help=1
check_refusal value-on-short-help "$MAIN_USAGE" "-h=1" "" -- -h=1
check_refusal missing-value-max-memory "$MAIN_USAGE" "--max-memory" "" -- --max-memory a.js
check_refusal missing-value-timeout "$MAIN_USAGE" "--timeout" "" -- --timeout a.js
check_refusal missing-value-max-instructions "$MAIN_USAGE" "--max-instructions" "" -- --max-instructions a.js
check_refusal missing-value-max-stack "$MAIN_USAGE" "--max-stack" "" -- --max-stack a.js
check_refusal unknown-short-option "$MAIN_USAGE" "-x" "" -- -x a.js
check_refusal bare-dash "$MAIN_USAGE" "-" "" -- - a.js
check_refusal unknown-after-file "$MAIN_USAGE" "--nope" "" -- a.js --nope
check_refusal unknown-alone "$MAIN_USAGE" "--nonsense-flag" "" -- --nonsense-flag
check_refusal unsafe-shadowrealm-refused "$MAIN_USAGE" "--unsafe-shadowrealm" "" -- --unsafe-shadowrealm a.js
check_refusal test262-not-first "$MAIN_USAGE" "--test262" "" -- --gc-verify --test262 a.js
check_refusal two-files "$MAIN_USAGE" "a.js" "b.js" -- a.js b.js
check_refusal two-files-first-missing "$MAIN_USAGE" "missing.js" "a.js" -- missing.js a.js
check_refusal two-files-after-ddash "$MAIN_USAGE" "a.js" "b.js" -- -- a.js b.js
check_refusal two-files-across-ddash "$MAIN_USAGE" "a.js" "b.js" -- a.js -- b.js
check_refusal two-files-empty-first "$MAIN_USAGE" "a.js" "" -- "" a.js
check_refusal dash-file-without-ddash "$MAIN_USAGE" "-dash.js" "" -- -dash.js
check_usage_only no-args "$MAIN_USAGE" --
check_usage_only only-option-no-file "$MAIN_USAGE" -- --gc-verify
check_usage_only ddash-no-file "$MAIN_USAGE" -- --

# --- Main mode: -- end-of-options ---
check_ok ddash-allows-dash-file "dash-ran" -- -- -dash.js
check_ok ddash-allows-double-dash-file "ddash-ran" -- -- --ddash.js

# --- Main mode: --help and -h ---
check_main_help() {
  local name=$1 flag=$2
  run_in_d "$flag"
  local out err
  out=$(cat "$D/out")
  err=$(cat "$D/err")
  if [ "$LAST_RC" -ne 0 ] || [ -n "$err" ]; then
    fail_case "$name" "exit $LAST_RC stderr='$err' (want exit 0 empty stderr)"
    return
  fi
  if ! printf '%s\n' "$out" | grep -Fqx "$MAIN_USAGE"; then
    fail_case "$name" "missing usage line '$MAIN_USAGE': '$out'"
    return
  fi
  local opt
  for opt in "-h, --help" "--test" "--test262" "--compat-annex-b" "--gc-stress" "--gc-verify" "--trace-throw" \
    "--max-memory=<size>" "--timeout=<duration>" "--max-instructions=<n>" "--max-stack=<n>" "--"; do
    if ! printf '%s\n' "$out" | grep -Eq "^  ${opt}(  |\$)"; then
      fail_case "$name" "missing option line for '$opt' in help output"
      return
    fi
  done
  pass_case "$name"
}
check_main_help main-help-long --help
check_main_help main-help-short -h

# --- --test262 mode: refusals and help (new behavior, each fails on baseline) ---
check_refusal t262-unknown-long "$T262_USAGE" "--bogus" "" -- --test262 --bogus t262.js
check_refusal t262-unknown-short "$T262_USAGE" "-x" "" -- --test262 -x t262.js
check_refusal t262-duplicate-test262 "$T262_USAGE" "--test262" "" -- --test262 --test262 t262.js
check_refusal t262-value-on-strict "$T262_USAGE" "--strict=1" "" -- --test262 --strict=1 t262.js
check_refusal t262-value-on-module "$T262_USAGE" "--module=1" "" -- --test262 --module=1 t262.js
check_refusal t262-harness-inline-eq "$T262_USAGE" "--harness=harness.js" "" -- --test262 --harness=harness.js t262.js
check_refusal t262-harness-missing-value-trailing "$T262_USAGE" "--harness" "" -- --test262 t262.js --harness
check_refusal t262-harness-missing-value-alone "$T262_USAGE" "--harness" "" -- --test262 --harness
check_refusal t262-two-files "$T262_USAGE" "t262.js" "t262-b.js" -- --test262 t262.js t262-b.js
check_refusal t262-dash-file-without-ddash "$T262_USAGE" "-t262.js" "" -- --test262 -t262.js
check_usage_only t262-no-file "$T262_USAGE" -- --test262
check_usage_only t262-only-strict-no-file "$T262_USAGE" -- --test262 --strict
check_usage_only t262-ddash-no-file "$T262_USAGE" -- --test262 --
check_ok t262-ddash-allows-dash-file "t262-dash" -- --test262 -- -t262.js

check_t262_help() {
  local name=$1 flag=$2
  run_in_d --test262 "$flag"
  local out err
  out=$(cat "$D/out")
  err=$(cat "$D/err")
  if [ "$LAST_RC" -ne 0 ] || [ -n "$err" ]; then
    fail_case "$name" "exit $LAST_RC stderr='$err' (want exit 0 empty stderr)"
    return
  fi
  if ! printf '%s\n' "$out" | grep -Fqx "$T262_USAGE"; then
    fail_case "$name" "missing usage line '$T262_USAGE': '$out'"
    return
  fi
  local opt
  for opt in "-h, --help" "--strict" "--module" "--harness <file>" "--"; do
    if ! printf '%s\n' "$out" | grep -Eq "^  ${opt}(  |\$)"; then
      fail_case "$name" "missing option line for '$opt' in test262 help output"
      return
    fi
  done
  pass_case "$name"
}
check_t262_help t262-help-long --help
check_t262_help t262-help-short -h

# --- Guards (must keep passing on both baseline and new build) ---
check_ok guard-normal-run "a-ran" -- a.js
check_ok guard-shadowrealm-default "sr=3" -- sr.js
check_ok guard-opt-test '"passed":1' -- --test t.js
check_ok guard-opt-compat-annex-b "2" -- --compat-annex-b annexb.js
check_ok guard-opt-gc-stress "a-ran" -- --gc-stress a.js
check_ok guard-opt-gc-verify "a-ran" -- --gc-verify a.js
check_ok guard-opt-trace-throw "caught" -- --trace-throw throw.js
check_ok guard-opt-max-memory "a-ran" -- --max-memory=32MiB a.js
check_ok guard-opt-timeout "a-ran" -- --timeout=5s a.js
check_ok guard-opt-max-instructions "a-ran" -- --max-instructions=100000 a.js
check_ok guard-opt-max-stack "a-ran" -- --max-stack=100 a.js
check_ok guard-opt-after-file "a-ran" -- a.js --gc-verify
check_ok guard-t262-normal "t262-ok" -- --test262 t262.js
check_ok guard-t262-strict "strict-ok" -- --test262 --strict t262-strict.js
check_ok guard-t262-module "module-ok" -- --test262 --module t262-module.js
check_ok guard-t262-harness "harness-ok" -- --test262 --harness harness.js t262-uses-harness.js

check_bad_value() {
  local name=$1 want_err=$2
  shift 2
  run_in_d "$@"
  local out err
  out=$(cat "$D/out")
  err=$(cat "$D/err")
  if [ "$LAST_RC" -ne 2 ] || [ -n "$out" ] || [ "$err" != "$want_err" ]; then
    fail_case "$name" "exit $LAST_RC stdout='$out' stderr='$err' (want exit 2 stderr='$want_err')"
    return
  fi
  pass_case "$name"
}

check_bad_value guard-bad-max-memory \
  "Invalid value for --max-memory: --max-memory=bogus (use a whole number of bytes, KiB, MiB, or GiB)" \
  --max-memory=bogus a.js
check_bad_value guard-bad-timeout \
  "Invalid value for --timeout: --timeout=bogus (use a duration such as 500ms, 5s, or 2m, or plain milliseconds)" \
  --timeout=bogus a.js
check_bad_value guard-bad-max-instructions \
  "Invalid value for --max-instructions: --max-instructions=bogus" \
  --max-instructions=bogus a.js
check_bad_value guard-bad-max-stack \
  "Invalid value for --max-stack: --max-stack=bogus" \
  --max-stack=bogus a.js

run_in_d missing.js
if [ "$LAST_RC" -ne 1 ] || [ "$(cat "$D/err")" != "Error: Path not found: missing.js" ]; then
  fail_case guard-missing-file "exit $LAST_RC stderr='$(cat "$D/err")'"
else
  pass_case guard-missing-file
fi

if [ "$fails" -ne 0 ]; then
  echo "cli-options-test: $fails failed, $passed passed"
  exit 1
fi
echo "cli-options-test: all $passed cases passed"
