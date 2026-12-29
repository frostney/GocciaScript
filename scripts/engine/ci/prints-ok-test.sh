#!/usr/bin/env bash
# Tests prints-ok.sh with commands that stand in for the engine: the exit status counts as well as the last line, and
# a failure's output is printed. (139: a crash, here after the `ok`)
set -euo pipefail

cd "$(dirname "$0")"
log=$(mktemp)
trap 'rm -f "$log"' EXIT

# check <exit status> <text the output has> <prints-ok.sh's arguments>...
check() {
  local want=$1 shown=$2 output status=0
  shift 2
  output=$(./prints-ok.sh "$@" 2>&1) || status=$?
  if [[ $status != "$want" || "$output" != *"$shown"* ]]; then
    printf 'prints-ok.sh %s\nexpected %s and "%s", got %s\n' "$*" "$want" "$shown" "$status"
    sed 's/^/| /' <<< "$output"
    exit 1
  fi
}

# (the text looked for is computed, since prints-ok.sh prints the command too)
check 0 "line 2" sh -c 'echo line $((1 + 1)); echo ok'
check 1 "FAILED 2" sh -c 'echo FAILED $((1 + 1))'
check 1 "last line: not ok" sh -c 'echo not ok'
check 1 "last line: ok 2" sh -c 'echo ok $((1 + 1))'
check 3 "line 2" sh -c 'echo line $((1 + 1)); echo ok; exit 3'
check 1 "last line: more" sh -c 'echo ok; echo more'
check 1 "last line: more" sh -c 'echo ok; echo more >&2'
check 1 "exit status 0" true
check 3 "exit status 3, last line: ok" sh -c 'echo ok; exit 3'
check 139 "exit status 139, last line: ok" sh -c 'echo ok; kill -SEGV $$'
check 0 "ok" --log "$log" sh -c 'echo ok; echo more >&2'
if [[ "$(cat "$log")" != more ]]; then echo "prints-ok.sh did not write the log"; exit 1; fi
check 139 "reason 2" --log "$log" sh -c 'echo ok; echo reason $((1 + 1)) >&2; kill -SEGV $$'
# `goccia --test262`: the outcome line after the script's output
outcome() { printf '%s\n\036GocciaT262 {"kind":"%s","name":"","message":"","file":""}\n' "$1" "$2"; }
export -f outcome
check 0 "ok" bash -c 'outcome ok ok' goccia --test262
check 1 'last line: FAILED 2' bash -c 'outcome "FAILED 2" ok' goccia --test262
check 1 '"kind":"crash"' bash -c 'outcome ok crash' goccia --test262
check 1 '"kind":"throw"' bash -c 'outcome ok throw' goccia --test262
check 1 "no ok outcome: ok" bash -c 'echo ok' goccia --test262
echo "prints-ok.sh: all checks passed"
