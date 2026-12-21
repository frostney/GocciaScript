#!/usr/bin/env bash
#
# Runs the Pascal unit test programs, each with the temp folder pointed at a
# new, empty directory of its own, and fails when a program fails or leaves
# anything in that directory, naming the program and what it left.
#
# Usage: bash scripts/run-unit-tests.sh [program...]
# With no program named it runs every build/*.Test and build/*.Test.exe
# (./build.pas tests builds them). Run it from the repository root: some
# programs read fixtures by relative path.
#
# Free Pascal's GetTempDir reads TEMP, then TMP, then TMPDIR on Linux and
# macOS, and TEMP, then TMP on Windows, so all three name the directory; a
# child process a test starts inherits them. GOCCIA_UNIT_TEST_TEMP names it
# too, and TestingPascalLibrary.Test compares it with what GetTempDir answers:
# a program that took its temp folder from anywhere else would leave its files
# where this script does not look.

set -uo pipefail

report() {
  if [ "${GITHUB_ACTIONS:-}" = "true" ]; then
    echo "::error::$1"
  else
    echo "error: $1" >&2
  fi
}

if [ "$#" -gt 0 ]; then
  programs=("$@")
else
  programs=()
  for program in build/*.Test build/*.Test.exe; do
    if [ -f "$program" ]; then
      programs+=("$program")
    fi
  done
fi
if [ "${#programs[@]}" -eq 0 ]; then
  report "no Pascal unit test programs found in build/; run ./build.pas tests first"
  exit 1
fi

# macOS's TMPDIR ends in a slash; a doubled one in the path fails tests that
# compare a path with its normalized form
temp_root="${TMPDIR:-/tmp}"
# Both names are short, and a program's folder is its number in the run, not
# its file name: on a Windows system without long paths enabled a program
# cannot use a path of 260 characters or more (#2904), and the package store's
# tests come within 40 of that from the temp folder alone.
base="$(mktemp -d "${temp_root%/}/goccia-ut.XXXXXX")" || exit 1
trap 'chmod -R u+rwx "$base" 2>/dev/null; rm -rf "$base"' EXIT

failed=()
left=()
number=0
for program in "${programs[@]}"; do
  number=$((number + 1))
  temp="$base/$number"
  mkdir "$temp" || exit 1
  # a native Windows program needs the Windows form of the path
  temp_for_program="$temp"
  if command -v cygpath >/dev/null 2>&1; then
    temp_for_program="$(cygpath -w "$temp")"
  fi
  echo "== $program"
  TEMP="$temp_for_program" TMP="$temp_for_program" TMPDIR="$temp_for_program" \
    GOCCIA_UNIT_TEST_TEMP="$temp_for_program" "$program"
  status=$?
  if [ "$status" -ne 0 ]; then
    report "$program exited with status $status"
    failed+=("$program")
  fi
  # find does not follow links, so a dangling one is listed too. A folder that
  # cannot be listed (the program removed it or took its permissions away)
  # cannot be shown empty, so that fails as well
  listing=0
  leftovers="$(cd "$temp" && find . -mindepth 1 | LC_ALL=C sort)" || listing=$?
  if [ -n "$leftovers" ]; then
    report "$program left $(printf '%s\n' "$leftovers" | wc -l | tr -d ' ') entries in its temp folder: $(printf '%s\n' "$leftovers" | head -n 20 | tr '\n' ' ')"
    left+=("$program")
  elif [ "$listing" -ne 0 ]; then
    report "$program removed its temp folder or took its permissions away, so it cannot be shown empty"
    left+=("$program")
  fi
  chmod -R u+rwx "$temp" 2>/dev/null
  rm -rf "$temp"
done

echo
echo "${#programs[@]} unit test programs run; ${#failed[@]} failed; ${#left[@]} left something in the temp folder"
if [ "${#failed[@]}" -gt 0 ] || [ "${#left[@]}" -gt 0 ]; then
  exit 1
fi
