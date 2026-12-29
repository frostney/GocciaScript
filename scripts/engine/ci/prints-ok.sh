#!/usr/bin/env bash
# prints-ok.sh [--log <file>] <command>...: runs a test script and passes when the command exits 0 and the last line
# it printed is `ok`. Both count: a script that fails a check may still exit 0, and an engine that crashes at its end
# has already printed `ok` (#3885). The output is printed first, whatever the result.
#
#   scripts/engine/ci/prints-ok.sh env GOCCIA_JIT_HOT=1 build/engine/goccia scripts/engine/regress/some-test.js
#
# --log gives the command's standard error, which goes with the output otherwise, a file of its own, such as for
# GOCCIA_OPTLOG's lines; a failure prints its end. `goccia --test262` exits 0 after an error or a crash that it can
# still report, and says so in an outcome line after the script's output: that line has to be there, with kind `ok`.
set -euo pipefail

log=
if [[ "$1" == --log ]]; then log=$2; shift 2; fi
status=0
if [[ -n "$log" ]]; then
  out=$("$@" 2> "$log") || status=$?
else
  out=$("$@" 2>&1) || status=$?
fi
printf '%s:\n%s\n' "$*" "$out"
last=$(printf '%s\n' "$out" | tail -1)
if [[ " $* " == *" --test262 "* ]]; then
  if [[ "$last" == $'\x1eGocciaT262 {"kind":"ok",'* ]]; then
    last=$(printf '%s\n' "$out" | tail -2 | sed -n 1p)
  else
    last="no ok outcome: $last"
  fi
fi
if [[ $status == 0 && "$last" == ok ]]; then exit 0; fi
if [[ -n "$log" ]]; then tail -20 "$log"; fi
echo "exit status $status, last line: $last"
if [[ $status == 0 ]]; then status=1; fi
exit "$status"
