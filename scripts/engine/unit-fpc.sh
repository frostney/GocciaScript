#!/usr/bin/env bash
# Compiles a program that embeds the engine, such as the tests beside this script, with the compiler flags lwpt.toml
# gives one of its engine programs. The units go into build/units/<name>, which every call for that program shares, so
# only the first one compiles the engine. Build the program first (lwpt build <name>), so that its prelude snapshot is
# compiled in here too. The directory starts empty again when the compiler or the flags change: every build of FPC
# 3.3.1 writes the same unit version, so FPC would take the units of another one. FPC_TARGET_CPU and FPC_TARGET_OS
# select a target as they do for lwpt.
# With -Cg among the arguments, for a library, the units go into a directory of their own beside it.
# Usage: unit-fpc.sh <name in [build]> <fpc argument...>
set -euo pipefail

name=$1
shift
units=build/units/$name
target=()
if [[ -n "${FPC_TARGET_CPU:-}" ]]; then
  units+=-$FPC_TARGET_CPU-${FPC_TARGET_OS:?}
  target=("-P$FPC_TARGET_CPU" "-T$FPC_TARGET_OS")
fi
if [[ " $* " == *" -Cg "* ]]; then units+=-pic; fi
flags=()
while IFS= read -r flag; do flags+=("${flag%$'\r'}"); done < <(python3 scripts/lwpt-flags.py "$name")
[[ ${#flags[@]} -gt 0 ]]
stamp="$(fpc -iWD) ${flags[*]}"
if [[ "$(cat "$units/compiled-with" 2> /dev/null)" != "$stamp" ]]; then
  rm -rf "$units"
  mkdir -p "$units"
  echo "$stamp" > "$units/compiled-with"
fi
# FPC looks for the resources of a unit it does not compile again beside that unit
cp source/generated/*.res source/shared/WindowsManifest.res "$units/"
exec fpc ${target[@]+"${target[@]}"} -vw-n-h-i-l-d-u-t-p-c-x- @lwpt.cfg "${flags[@]}" "-Fu$units" "-FU$units" "$@"
