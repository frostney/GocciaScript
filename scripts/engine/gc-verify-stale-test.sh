#!/usr/bin/env bash
# Heap verification reports a pointer to a moved nursery cell wherever it is stored, rooted or scanned (#2830).
# Runs scripts/engine/gc-verify-stale-test.pas, built as the program named by $1, once per case: each planted
# stale pointer ends the run with exit status 70 and the verifier's report naming where it was found; the control
# run, which stores live values in the same places, ends normally.
set -uo pipefail

bin="${1:?usage: gc-verify-stale-test.sh <built gc-verify-stale-test>}"
failed=0

expect_report() {
  local which="$1" text="$2" out status
  out=$(timeout 60 "$bin" "$which" 2>&1)
  status=$?
  if [ "$status" -ne 70 ]; then
    echo "FAIL $which: exit status $status, expected 70"
    printf '%s\n' "$out" | tail -n 5
    failed=1
  elif ! grep -qF -- "$text" <<<"$out" || ! grep -qF -- 'a stale nursery pointer' <<<"$out"; then
    echo "FAIL $which: the report does not name $text"
    printf '%s\n' "$out" | tail -n 5
    failed=1
  else
    echo "ok $which: $(grep -F -- 'a stale nursery pointer' <<<"$out" | head -n 1)"
  fi
}

expect_report slot 'scan (remembered cell'
expect_report element 'field data[0]'
expect_report temp ' at temp '
expect_report barrier 'write barrier (minor'
expect_report copied 'scan (copied cell'

out=$(timeout 60 "$bin" control 2>&1)
status=$?
if [ "$status" -ne 0 ] || ! grep -qF 'control: no report' <<<"$out"; then
  echo "FAIL control: exit status $status"
  printf '%s\n' "$out" | tail -n 5
  failed=1
else
  echo "ok control: live values in the same places pass"
fi

exit "$failed"
