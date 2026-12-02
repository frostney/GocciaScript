#!/usr/bin/env bash
# Compiles a program against a unit directory build.pas made, with the compiler that made it: the command build.pas
# recorded there (compiler-command.txt, its driver and then its options, one per line), else the fpc on PATH.
# Usage: unit-fpc.sh <unit dir> <fpc argument...>
set -euo pipefail

unit_dir=$1
shift
command=(fpc)
if [[ -f "$unit_dir/compiler-command.txt" ]]; then
  command=()
  while IFS= read -r line; do
    if [[ -n "$line" ]]; then command+=("$line"); fi
  done < "$unit_dir/compiler-command.txt"
  if [[ ${#command[@]} -eq 0 ]]; then command=(fpc); fi
fi
exec "${command[@]}" "$@"
