#!/bin/bash
# scripts/engine/cli-options-test.sh [GOCCIA]: command-line option handling of the engine host (source/engine/goccia.dpr).
# Checks that unknown options, values on boolean flags, missing option values, empty file arguments, and multiple file
# arguments are refused before anything runs with an error and usage line on stderr and exit status 2; that -- ends
# options so files starting with - can run; that --help/-h prints the usage and every option on stdout with exit 0;
# that --test262 applies the same rules (including --harness with no value); and that all existing options keep working
# and a bad option value prints its message and exits 1 (#2858).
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
printf 'console.log("apostrophe-ran");\n' > "$D/it's.js"
printf 'console.log("dash-ran");\n' > "$D/-dash.js"
printf 'console.log("ddash-ran");\n' > "$D/--ddash.js"
printf '(typeof print === "function" ? print : console.log)("ddash-file-ran");\n' > "$D/--"
printf 'const r = new ShadowRealm(); console.log("sr=" + r.evaluate("1 + 2"));\n' > "$D/sr.js"
printf 'test("ok", () => { expect(1 + 1).toBe(2); });\n' > "$D/t.js"
# --test under a goccia.json: a source phase import of a JavaScript module needs experimental-js-module-source
mkdir "$D/module-source" "$D/no-module-source"
for d in module-source no-module-source; do
  printf 'export const x = 1;\n' > "$D/$d/lib.mjs"
  printf 'import source lib from "./lib.mjs";\ntest("source", () => { expect(typeof lib).toBe("object"); });\n' > "$D/$d/t.mjs"
done
printf '{ "experimental-js-module-source": true }\n' > "$D/module-source/goccia.json"
printf '{}\n' > "$D/no-module-source/goccia.json"
printf 'let y = 1; console.log(2 <!--y\n);\n' > "$D/annexb.js"
# --test takes --compat-annex-b too: an HTML-like comment parses and escape is defined
printf 'const x = 2 <!-- to the end of the line\n;\ntest("annex b", () => { expect(x).toBe(2); expect(escape("a b")).toBe("a%%20b"); });\n' \
  > "$D/annexb-test.js"
printf 'try { throw new Error("boom"); } catch (e) { console.log("caught"); }\n' > "$D/throw.js"
printf 'print("t262-ok");\n' > "$D/t262.js"
printf 'print("t262-b");\n' > "$D/t262-b.js"
printf 'print("t262-dash");\n' > "$D/-t262.js"
printf 'var HARNESS_LOADED = 42;\n' > "$D/harness.js"
cp "$D/harness.js" "$D/har'ness.js"
printf 'if (HARNESS_LOADED !== 42) throw new Error("missing harness"); print("harness-ok");\n' > "$D/t262-uses-harness.js"
printf 'var isStrict = (function () { return this === undefined; })(); if (!isStrict) throw new Error("not strict"); print("strict-ok");\n' > "$D/t262-strict.js"
printf 'export const v = 7; print("module-ok");\n' > "$D/t262-module.js"

# run_in_d ARGS...: runs ENGINE in $D, recording stdout in $D/out, stderr in $D/err, status in LAST_RC. Windows ends a
# line with CR LF; the files hold LF.
run_in_d() {
  (cd "$D" && "$ENGINE" "$@" > "$D/out.raw" 2> "$D/err.raw")
  LAST_RC=$?
  tr -d '\r' < "$D/out.raw" > "$D/out"
  tr -d '\r' < "$D/err.raw" > "$D/err"
}

fail_case() {
  echo "FAIL $1: $2"
  fails=$((fails + 1))
}

pass_case() {
  passed=$((passed + 1))
}

# check_refusal NAME USAGE EXPECTED_FIRST_LINE -- ARGS...
# Expects exit 2, empty stdout, and stderr equal to EXPECTED_FIRST_LINE followed by USAGE.
check_refusal() {
  local name=$1 usage=$2 want_first=$3
  shift 3
  [ "${1:-}" = "--" ] && shift
  run_in_d "$@"
  local out err want_err got_err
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
  want_err=$(printf '%s\n%s\n' "$want_first" "$usage"; printf x)
  got_err=$(cat "$D/err"; printf x)
  if [ "$got_err" != "$want_err" ]; then
    fail_case "$name" "stderr='$err' (want '$want_first' then '$usage')"
    return
  fi
  pass_case "$name"
}

# check_stderr_line NAME LINE -- ARGS...
# Expects exit 2 (WANT_RC when set), empty stdout, and stderr equal to LINE alone (the usage line, or the message for a
# bad option value).
check_stderr_line() {
  local name=$1 usage=$2 want_rc=${WANT_RC:-2}
  shift 2
  [ "${1:-}" = "--" ] && shift
  run_in_d "$@"
  local out err
  out=$(cat "$D/out")
  err=$(cat "$D/err")
  if [ "$LAST_RC" -ne "$want_rc" ] || [ -n "$out" ] || [ "$err" != "$usage" ]; then
    fail_case "$name" "exit $LAST_RC stdout='$out' stderr='$err' (want exit $want_rc stderr='$usage')"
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

# --- Main mode: refusals (each fails on main; five already exited 2 there and fail only on standard error: no-args and
# only-option-no-file on the updated usage line, empty-arg-alone, empty-arg-after-file and empty-arg-after-ddash on the
# error line they now print before it) ---
check_refusal unknown-long-before-file "$MAIN_USAGE" "Error: Unknown option: --nonsense-flag" -- --nonsense-flag a.js
check_refusal misspelt-gc-verify "$MAIN_USAGE" "Error: Unknown option: --gc-verfy" -- --gc-verfy a.js
check_refusal misspelt-max-memory "$MAIN_USAGE" "Error: Unknown option: --max-memroy=1k" -- --max-memroy=1k a.js
check_refusal value-on-boolean-flag "$MAIN_USAGE" "Error: Option does not take a value: --gc-verify=1" -- --gc-verify=1 a.js
check_refusal value-on-test-flag "$MAIN_USAGE" "Error: Option does not take a value: --test=true" -- --test=true a.js
check_refusal value-on-help-flag "$MAIN_USAGE" "Error: Option does not take a value: --help=1" -- --help=1
check_refusal value-on-short-help "$MAIN_USAGE" "Error: Option does not take a value: -h=1" -- -h=1
check_refusal missing-value-max-memory "$MAIN_USAGE" "Error: Missing value for --max-memory (use --max-memory=<size>)" -- --max-memory a.js
check_refusal missing-value-timeout "$MAIN_USAGE" "Error: Missing value for --timeout (use --timeout=<duration>)" -- --timeout a.js
check_refusal missing-value-max-instructions "$MAIN_USAGE" "Error: Missing value for --max-instructions (use --max-instructions=<n>)" -- --max-instructions a.js
check_refusal missing-value-max-stack "$MAIN_USAGE" "Error: Missing value for --max-stack (use --max-stack=<n>)" -- --max-stack a.js
check_refusal unknown-short-option "$MAIN_USAGE" "Error: Unknown option: -x" -- -x a.js
check_refusal bare-dash "$MAIN_USAGE" "Error: Unknown option: -" -- - a.js
check_refusal unknown-after-file "$MAIN_USAGE" "Error: Unknown option: --nope" -- a.js --nope
check_refusal unknown-alone "$MAIN_USAGE" "Error: Unknown option: --nonsense-flag" -- --nonsense-flag
check_refusal unsafe-shadowrealm-refused "$MAIN_USAGE" "Error: Unknown option: --unsafe-shadowrealm" -- --unsafe-shadowrealm a.js
check_refusal test262-not-first "$MAIN_USAGE" "Error: --test262 must be the first argument" -- --gc-verify --test262 a.js
check_refusal two-files "$MAIN_USAGE" "Error: Unexpected file argument: b.js (already have a.js)" -- a.js b.js
check_refusal two-files-first-missing "$MAIN_USAGE" "Error: Unexpected file argument: a.js (already have missing.js)" -- missing.js a.js
check_refusal two-files-after-ddash "$MAIN_USAGE" "Error: Unexpected file argument: b.js (already have a.js)" -- -- a.js b.js
check_refusal two-files-across-ddash "$MAIN_USAGE" "Error: Unexpected file argument: b.js (already have a.js)" -- a.js -- b.js
check_refusal empty-arg-alone "$MAIN_USAGE" "Error: Empty file argument" -- ""
check_refusal two-files-empty-first "$MAIN_USAGE" "Error: Empty file argument" -- "" a.js
check_refusal empty-arg-after-file "$MAIN_USAGE" "Error: Empty file argument" -- a.js ""
check_refusal empty-arg-after-ddash "$MAIN_USAGE" "Error: Empty file argument" -- -- ""
check_refusal dash-file-without-ddash "$MAIN_USAGE" "Error: Unknown option: -dash.js" -- -dash.js
check_stderr_line no-args "$MAIN_USAGE" --
check_stderr_line only-option-no-file "$MAIN_USAGE" -- --gc-verify
check_stderr_line ddash-no-file "$MAIN_USAGE" -- --

# --- Main mode: -- end-of-options (all three also pass on main, which treated -- as a file name and kept the last
# argument). Only the first -- ends the options: a second one is a file name. ---
check_ok ddash-allows-dash-file "dash-ran" -- -- -dash.js
check_ok ddash-allows-double-dash-file "ddash-ran" -- -- --ddash.js
check_ok ddash-second-is-file "ddash-file-ran" -- -- --

# --- The Windows runtime's own splitter takes an apostrophe for a quote character: the file name lost it, and the option
# after it became part of the name (#2856). ---
check_ok apostrophe-file "apostrophe-ran" -- "it's.js" --gc-verify
check_ok apostrophe-t262 "harness-ok" -- --test262 --harness "har'ness.js" t262-uses-harness.js
WANT_RC=1 check_stderr_line option-after-apostrophe \
  "Invalid value for --max-memory: --max-memory=bogus (use a whole number of bytes, KiB, MiB, or GiB)" \
  -- "it's.js" --max-memory=bogus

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

# --- --test262 mode: refusals, -- and help (each fails on main except t262-ddash-allows-dash-file and
# t262-ddash-second-is-file, which pass there because main treated -- as a file name and kept the last argument) ---
check_refusal t262-unknown-long "$T262_USAGE" "Error: Unknown option: --bogus" -- --test262 --bogus t262.js
check_refusal t262-unknown-short "$T262_USAGE" "Error: Unknown option: -x" -- --test262 -x t262.js
check_refusal t262-duplicate-test262 "$T262_USAGE" "Error: Unknown option: --test262" -- --test262 --test262 t262.js
check_refusal t262-value-on-strict "$T262_USAGE" "Error: Option does not take a value: --strict=1" -- --test262 --strict=1 t262.js
check_refusal t262-value-on-module "$T262_USAGE" "Error: Option does not take a value: --module=1" -- --test262 --module=1 t262.js
check_refusal t262-harness-inline-eq "$T262_USAGE" "Error: Option --harness takes a separate argument: --harness=harness.js" -- --test262 --harness=harness.js t262.js
check_refusal t262-harness-missing-value-trailing "$T262_USAGE" "Error: Missing value for --harness" -- --test262 t262.js --harness
check_refusal t262-harness-missing-value-alone "$T262_USAGE" "Error: Missing value for --harness" -- --test262 --harness
check_refusal t262-two-files "$T262_USAGE" "Error: Unexpected file argument: t262-b.js (already have t262.js)" -- --test262 t262.js t262-b.js
check_refusal t262-empty-arg-alone "$T262_USAGE" "Error: Empty file argument" -- --test262 ""
check_refusal t262-empty-arg-before-file "$T262_USAGE" "Error: Empty file argument" -- --test262 "" t262.js
check_refusal t262-dash-file-without-ddash "$T262_USAGE" "Error: Unknown option: -t262.js" -- --test262 -t262.js
check_stderr_line t262-no-file "$T262_USAGE" -- --test262
check_stderr_line t262-only-strict-no-file "$T262_USAGE" -- --test262 --strict
check_stderr_line t262-ddash-no-file "$T262_USAGE" -- --test262 --
check_ok t262-ddash-allows-dash-file "t262-dash" -- --test262 -- -t262.js
check_ok t262-ddash-second-is-file "ddash-file-ran" -- --test262 -- --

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
check_ok test-config-module-source '"passed":1' -- --test module-source/t.mjs
check_ok test-config-no-module-source 'has no source phase representation' -- --test no-module-source/t.mjs
check_ok guard-opt-compat-annex-b "2" -- --compat-annex-b annexb.js
check_ok test-opt-compat-annex-b '"passed":1' -- --compat-annex-b --test annexb-test.js
check_ok guard-opt-gc-stress "a-ran" -- --gc-stress a.js
check_ok guard-opt-gc-verify "a-ran" -- --gc-verify a.js
run_in_d --trace-throw throw.js
if [ "$LAST_RC" -ne 0 ] || ! printf '%s\n' "$(cat "$D/out")" | grep -Fq "caught" || \
   ! printf '%s\n' "$(cat "$D/err")" | grep -Eq '^throw in <script> line 1: boom'; then
  fail_case guard-opt-trace-throw "exit $LAST_RC stdout='$(cat "$D/out")' stderr='$(cat "$D/err")'"
else
  pass_case guard-opt-trace-throw
fi
check_ok guard-opt-max-memory "a-ran" -- --max-memory=32MiB a.js
# 0 is the default ceiling, as for GocciaRunner (#2858), and wins over a test file's goccia.json: a test file, which
# has the Goccia global that a plain run lacks, sees the default ceiling where its goccia.json asks for 1000 bytes
check_ok guard-opt-max-memory-zero "a-ran" -- --max-memory=0 a.js
mkdir "$D/tiny-memory"
printf '{ "max-memory": 1000 }\n' > "$D/tiny-memory/goccia.json"
printf 'test("ok", () => { expect(Goccia.gc.maxBytes).toBe(Goccia.gc.suggestedMaxBytes); });\n' > "$D/tiny-memory/t.js"
check_ok guard-opt-max-memory-zero-over-config '"passed":1,' -- --max-memory=0 --test tiny-memory/t.js
check_ok guard-opt-timeout "a-ran" -- --timeout=5s a.js
check_ok guard-opt-max-instructions "a-ran" -- --max-instructions=100000 a.js
check_ok guard-opt-max-stack "a-ran" -- --max-stack=100 a.js
check_ok guard-opt-after-file "a-ran" -- a.js --gc-verify
check_ok guard-t262-normal "t262-ok" -- --test262 t262.js
check_ok guard-t262-strict "strict-ok" -- --test262 --strict t262-strict.js
check_ok guard-t262-module "module-ok" -- --test262 --module t262-module.js
check_ok guard-t262-harness "harness-ok" -- --test262 --harness harness.js t262-uses-harness.js

# a bad value is a command that was attempted and failed: exit 1, as docs/contributing/cli-conventions.md lists it
WANT_RC=1 check_stderr_line guard-bad-max-memory \
  "Invalid value for --max-memory: --max-memory=bogus (use a whole number of bytes, KiB, MiB, or GiB)" \
  -- --max-memory=bogus a.js
WANT_RC=1 check_stderr_line guard-bad-timeout \
  "Invalid value for --timeout: --timeout=bogus (use a duration such as 500ms, 5s, or 2m, or plain milliseconds)" \
  -- --timeout=bogus a.js
WANT_RC=1 check_stderr_line guard-bad-max-instructions \
  "Invalid value for --max-instructions: --max-instructions=bogus" \
  -- --max-instructions=bogus a.js
WANT_RC=1 check_stderr_line guard-bad-max-stack \
  "Invalid value for --max-stack: --max-stack=bogus" \
  -- --max-stack=bogus a.js
WANT_RC=1 check_stderr_line guard-bad-max-memory-negative \
  "Invalid value for --max-memory: --max-memory=-1 (use a whole number of bytes, KiB, MiB, or GiB)" \
  -- --max-memory=-1 a.js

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
