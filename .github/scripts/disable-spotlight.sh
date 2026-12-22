#!/usr/bin/env bash

# Switches Spotlight indexing off on every mounted volume for the rest of a
# job on the Intel macOS runner (#3200). The runner image leaves indexing on,
# and in a job's first minutes Spotlight indexes the runner's own install
# tree (actions-runner/, its Node copies under cached/externals above all),
# whose directories the runner changes when it starts: about 400 processor
# seconds on the 4-core Intel runner, 0.65 to 1.7 cores while the job's first
# steps run, and as much in a job that does nothing. Switched off between two
# runs of one step on one runner, the second run of fault-build's compile took
# 23 to 49 % less time and the JavaScript suite 24 to 35 % less, against at
# most 10 % less with indexing off for both. On the ARM runners the same work
# takes 45 to 90 processor seconds and switching it off shortened nothing
# beyond the runner-to-runner spread, so they keep indexing on. No job
# searches with Spotlight.
#
# Indexing off only saves time, so a switch that fails does not fail the job:
# the step then ends with a warning that gives mdutil's exit status and each
# volume's state, and the job goes on with indexing as the image had it.

set -uo pipefail

if [ "$(uname -s)" != Darwin ]; then
  echo "disable-spotlight.sh: not macOS, nothing to switch off"
  exit 0
fi

rc=0
sudo -n mdutil -a -i off || rc=$?

state="$(mdutil -a -s 2>&1)"
printf '%s\n' "$state"

# mdutil prints each volume's path, then its state on the next line:
# "Indexing disabled." once off, "Indexing enabled." while on, or an
# "Error: ..." when it cannot tell.
if [ "$rc" -ne 0 ] || ! grep -q 'Indexing disabled' <<< "$state" \
  || grep -qE 'Indexing enabled|Error' <<< "$state"; then
  summary="$(printf '%s' "$state" | tr -s '\t\n' '  ' | sed 's/ *$//')"
  echo "::warning title=Spotlight indexing not switched off::mdutil -a -i off exited ${rc}; volumes now: ${summary} The job goes on with indexing as the runner image had it, so its steps can take longer."
fi
exit 0
