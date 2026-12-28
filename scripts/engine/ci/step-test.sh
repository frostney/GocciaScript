#!/usr/bin/env bash
# Tests step.sh, which decides whether the Engine workflow's tests passed. The runs' own output is printed only when a
# check fails, with its first characters changed, so that GitHub does not take their errors for this run's.
set -euo pipefail

cd "$(dirname "$0")"
directory=$(mktemp -d)
trap 'rm -rf "$directory"' EXIT

# check <exit status> <the lines of the output that are no command echo or group mark> < <script after step.sh>
check() {
  local want="$1:$2" output status=0 got
  { echo 'set -euo pipefail'; echo 'source ./step.sh'; cat; } > "$directory/script.sh"
  output=$(bash "$directory/script.sh" 2>&1) || status=$?
  got="$status:$(grep -E '^(::error::|Left out: |Passed in |said )' <<< "$output" | sed -E 's/ (in|after) [0-9]+ s/ \1 N s/' | tr '\n' '|')"
  if [[ "$got" != "$want" ]]; then
    printf 'expected %s\ngot      %s\n' "$want" "$got" | sed 's/::/: :/g'
    sed 's/^/| /' <<< "$output"
    exit 1
  fi
}

check 0 "said one|Passed in N s: one, \"a\"|Passed in N s: two|" <<'SCRIPT'
step "one, \"a\"" <<'STEP'
echo "said one"
STEP
step "two" <<'STEP'
true
STEP
SCRIPT

# the first command that fails ends the test, in a pipe too; the run goes on only with --always, and fails
check 1 "::error::Failed after N s (exit status 3): one|Left out: two|said three|Passed in N s: three|" <<'SCRIPT'
step "one" <<'STEP'
(exit 3) | cat
echo "said too much"
STEP
step "two" <<'STEP'
echo "said two"
STEP
step --always "three" <<'STEP'
echo "said three"
STEP
SCRIPT

# a test reads nothing from the script around it, and shares no variable with the next one
check 0 "Passed in N s: one|said nothing|Passed in N s: two|" <<'SCRIPT'
step "one" <<'STEP'
export VALUE=1
cat
STEP
step "two" <<'STEP'
echo "said ${VALUE:-nothing}"
STEP
SCRIPT

check 1 "::error::Failed after N s (exit status 2): no commands|" <<'SCRIPT'
step "no commands" < /dev/null
SCRIPT

# an error in the script between the tests fails the run too
check 1 "Passed in N s: one|" <<'SCRIPT'
step "one" <<'STEP'
true
STEP
false
SCRIPT

# --timeout passes a test that ends in time, and what the test starts is ended with it
if command -v timeout > /dev/null; then
  check 0 "Passed in N s: in time|" <<'SCRIPT'
step --timeout 1m "in time" <<'STEP'
true
STEP
SCRIPT
  check 1 "::error::Failed after N s (exit status 124, limit 1s): too long|" <<'SCRIPT'
step --timeout 1s "too long" <<'STEP'
sleep 60
STEP
SCRIPT
fi
echo "step.sh: all checks passed"
