#!/usr/bin/env bash
# Builds every program and the shared library that ci.yml ships and fails unless a second compile of each gives the
# same file: one compile of FPC on a CI runner once dropped an instruction that seven other compiles of the same unit
# in that job kept, and no compile of the same source elsewhere reproduced it (#3027). The second build reads nothing
# from lwpt's cache.
# Usage: build-programs.sh
set -euo pipefail

# one build date for both builds, or a run across midnight would give two
GOCCIA_BUILD_DATE=${GOCCIA_BUILD_DATE:-$(date -u +%Y-%m-%d)}
export GOCCIA_BUILD_DATE

# only what this script builds counts, not a program an earlier build for another platform left
rm -f build/Goccia* build/engine/goccia* build/library/*goccia*
lwpt build --mode release
lwpt build --mode release goccia
first=build/first-compile
rm -rf "$first"
mkdir -p "$first"
programs=()
for file in build/Goccia* build/engine/goccia* build/library/*goccia*; do
  if [ -f "$file" ] && { [ -x "$file" ] || [[ "$file" == *.exe || "$file" == build/library/* ]]; }; then
    programs+=("$file")
    mv "$file" "$first/"
  fi
done
[ "${#programs[@]}" -gt 0 ]

lwpt build --mode release --no-cache
lwpt build --mode release --no-cache goccia
different=0
for file in "${programs[@]}"; do
  if ! cmp "$first/$(basename "$file")" "$file"; then
    echo "::error::Two compiles of $file differ, so FPC compiled the same source to different code (#3027); rerun the job"
    different=1
  fi
done
rm -rf "$first"
if [ "$different" -ne 0 ]; then exit 1; fi
echo "Both compiles of the ${#programs[@]} programs and library files gave the same files"
