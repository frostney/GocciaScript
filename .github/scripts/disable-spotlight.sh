#!/usr/bin/env bash

# Switches Spotlight indexing off on the volumes `mdutil -a` lists, for the
# rest of a job on the Intel macOS runner. In a job's first minutes Spotlight
# indexes the runner's own files beside the job's steps; docs/build-system.md
# (the ci.yml section) gives what that costs and why the ARM runners keep
# indexing on (#3200). No job searches with Spotlight.
#
# Indexing off only saves time, so a switch that fails does not fail the job:
# the step then ends with a warning that gives the exit status of
# `sudo -n mdutil -a -i off` and each volume's state, and the job goes on with
# whatever indexing is still on. Nothing is put back, so a switch that worked
# on some volumes leaves those off.

set -uo pipefail

if [ "$(uname -s)" != Darwin ]; then
  echo "disable-spotlight.sh: not macOS, nothing to switch off"
  exit 0
fi

rc=0
sudo -n mdutil -a -i off || rc=$?

query_rc=0
state="$(mdutil -a -s 2>&1)" || query_rc=$?
printf '%s\n' "$state"

# mdutil prints each volume's path on a line that ends with a colon, then its
# state on a line of its own that starts with a tab: "Indexing disabled." once
# off, "Indexing and searching disabled." for a volume it does not index,
# "Indexing enabled." while on, or "Error: ..." when it cannot tell. Every
# state line must be one of the first two, and there must be at least one. Any
# other line is a message in place of a state, such as the "Error: invalid
# path ..." mdutil prints without a tab while still exiting 0, and counts as
# not off; so does a status query that fails.
states=0
not_off=0
while IFS= read -r line; do
  case "$line" in
    $'\t'*)
      states=$((states + 1))
      case "${line#$'\t'}" in
        'Indexing disabled.'* | 'Indexing and searching disabled.'*) ;;
        *) not_off=$((not_off + 1)) ;;
      esac
      ;;
    '' | *:) ;;
    *) not_off=$((not_off + 1)) ;;
  esac
done <<< "$state"

if [ "$rc" -ne 0 ] || [ "$query_rc" -ne 0 ] || [ "$states" -eq 0 ] || [ "$not_off" -ne 0 ]; then
  summary="$(printf '%s' "$state" | tr -s '\t\n' '  ' | sed 's/ *$//')"
  query_note=""
  if [ "$query_rc" -ne 0 ]; then
    query_note=" mdutil -a -s exited ${query_rc}."
  fi
  echo "::warning title=Spotlight indexing not switched off::sudo -n mdutil -a -i off exited ${rc}; volumes now: ${summary:-none listed.}${query_note} The job goes on; any volume not shown as disabled may still be indexed, which can make its steps take longer."
fi
exit 0
