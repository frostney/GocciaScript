#!/usr/bin/env bash
# Tests step.sh, which decides whether the Engine workflow's tests passed. The runs' own output is printed only when a
# check fails, with its first characters changed, so that GitHub does not take their errors for this run's.
set -euo pipefail

cd "$(dirname "$0")"
directory=$(mktemp -d)
trap 'rm -rf "$directory"' EXIT
mkdir "$directory/temp"

# check <exit status> <the lines of the output that are no command echo or group mark> < <script after step.sh>
# The script runs as it would by hand, without what GitHub's runner sets.
check() {
  local want="$1:$2" output status=0 got
  { echo 'set -euo pipefail'; echo 'source ./step.sh'; cat; echo 'finished=1'; } > "$directory/script.sh"
  output=$(env -u RUNNER_OS -u RUNNER_TEMP -u GITHUB_RUN_ID -u CI TMPDIR="$directory/temp" \
    bash "$directory/script.sh" 2>&1) || status=$?
  got="$status:$({ grep -E '^(::error::|Left out: |Passed in |said )' <<< "$output" || true; } | sed -E 's/ (in|after) [0-9]+ s/ \1 N s/' | tr '\n' '|')"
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

# the same for an unset variable, whose status bash 3.2 hides from an exit trap
check 1 "Passed in N s: one|" <<'SCRIPT'
step "one" <<'STEP'
true
STEP
[[ $MISSPELT == x ]]
SCRIPT

# and for a script that ends before its last line
check 1 "Passed in N s: one|" <<'SCRIPT'
step "one" <<'STEP'
true
STEP
exit 0
SCRIPT

# a step in a pipe or a subshell ends the script (143: ended by a signal)
check 143 "" <<'SCRIPT'
step "one" <<'STEP' | cat
true
STEP
step "two" <<'STEP'
true
STEP
SCRIPT
check 143 "" <<'SCRIPT'
( step "one" <<'STEP'
true
STEP
)
step "two" <<'STEP'
true
STEP
SCRIPT

# in a long pipe the signal comes before the last command has started
check 143 "" <<'SCRIPT'
step "one" <<'STEP' | cat | cat | cat | cat | cat | cat | cat | cat | cat | cat | cat | cat | cat | cat | cat | cat
true
STEP
SCRIPT

# a test that lost its last line does not swallow the next one, and an option after the name is refused
check 2 "" <<'SCRIPT'
step "one" <<'STEP'
exit 0
step "two" <<'STEP'
true
STEP
SCRIPT
check 2 "" <<'SCRIPT'
step "one" --always <<'STEP'
true
STEP
SCRIPT

# --timeout passes a test that ends in time and ends one that does not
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

# a run by hand has what the tests read of GitHub's runner, and removes the folder it made
check 0 "Passed in N s: by hand|" <<'SCRIPT'
step "by hand" <<'STEP'
case $(uname -s) in Linux) want=Linux ;; Darwin) want=macOS ;; *) want=Windows ;; esac
# not [[ ]], whose failure does not end a script in bash 3.2
[ "$RUNNER_OS" = "$want" ]
[ "$GITHUB_RUN_ID" -gt 0 ]
[ "$CI" = true ]
echo text > "$RUNNER_TEMP/file"
STEP
SCRIPT
if [[ -n "$(ls -A "$directory/temp")" ]]; then echo "step.sh left its temporary folder behind"; exit 1; fi

# what GitHub's runner sets is kept, its folder too
mkdir "$directory/given"
kept=$(RUNNER_OS=its-system RUNNER_TEMP="$directory/given" GITHUB_RUN_ID=its-run CI=its-ci \
  bash -c 'source ./step.sh; echo "$RUNNER_OS $RUNNER_TEMP $GITHUB_RUN_ID $CI"; finished=1')
if [[ "$kept" != "its-system $directory/given its-run its-ci" ]]; then echo "step.sh changed what was set: $kept"; exit 1; fi
if [[ ! -d "$directory/given" ]]; then echo "step.sh removed the runner's temporary folder"; exit 1; fi
echo "step.sh: all checks passed"
