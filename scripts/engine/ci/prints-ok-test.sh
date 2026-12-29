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

check 0 "first" sh -c 'echo first; echo ok'
check 0 "ok" sh -c 'echo ok; printf "\036outcome\n"'
check 1 "FAILED 2" sh -c 'echo FAILED 2'
check 1 "last line: more" sh -c 'echo ok; echo more'
check 1 "last line: more" sh -c 'echo ok; echo more >&2'
check 1 "exit status 0" true
check 3 "exit status 3, last line: ok" sh -c 'echo ok; exit 3'
check 139 "exit status 139, last line: ok" sh -c 'echo ok; kill -SEGV $$'
check 0 "ok" --log "$log" sh -c 'echo ok; echo more >&2'
if [[ "$(cat "$log")" != more ]]; then echo "prints-ok.sh did not write the log"; exit 1; fi
check 139 "why" --log "$log" sh -c 'echo ok; echo why >&2; kill -SEGV $$'
echo "prints-ok.sh: all checks passed"
