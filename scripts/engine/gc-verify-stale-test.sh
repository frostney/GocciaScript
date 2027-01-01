#!/usr/bin/env bash
# Heap verification reports a pointer to a moved nursery cell wherever it is stored, rooted or scanned (#2830).
# Runs scripts/engine/gc-verify-stale-test.pas, built as the program named by $1, once per case: each planted
# stale pointer ends the run with exit status 70 and the verifier's report naming where it was found; the control
# run, which stores live values in the same places, ends normally.
set -uo pipefail

bin="${1:?usage: gc-verify-stale-test.sh <built gc-verify-stale-test>}"
failed=0

# expect_report <case> <text of the report> [<label>] (the case is one or more words)
expect_report() {
  local which="${3:-$1}" text="$2" out status
  # shellcheck disable=SC2086
  out=$(timeout 60 "$bin" $1 2>&1)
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
# after a collection that the system refused memory
expect_report dead ' at temp '
expect_report unlisted 'scan (old or kept cell'
# the same with the nursery's bound lowered below the address, by a heap near its memory limit
expect_report 'temp cut' ' at temp '
expect_report 'barrier cut' 'write barrier (minor'
expect_report 'copied cut' 'scan (copied cell'

# the stores a script makes, as each tier runs them (a target without the JIT interprets all three times)
for tier in optimized baseline interpreted; do
  unset GOCCIA_JIT GOCCIA_OPT
  case "$tier" in
    baseline) export GOCCIA_OPT=0 ;;
    interpreted) export GOCCIA_JIT=0 ;;
  esac
  for store in property overflow element hole captured push field object-literal array-literal \
    hot-property hot-element hot-captured; do
    expect_report "script $store" 'write barrier (minor' "script $store, $tier"
    expect_report "script $store cut" 'write barrier (minor' "script $store, bound lowered, $tier"
  done

  out=$(timeout 60 "$bin" control 2>&1)
  status=$?
  if [ "$status" -ne 0 ] || ! grep -qF 'control: no report' <<<"$out"; then
    echo "FAIL control, $tier: exit status $status"
    printf '%s\n' "$out" | tail -n 5
    failed=1
  else
    echo "ok control, $tier: live values in the same places pass"
  fi
done

exit "$failed"
