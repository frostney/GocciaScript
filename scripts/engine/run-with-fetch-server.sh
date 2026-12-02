#!/usr/bin/env bash
# Builds an embedding test program against an engine target's unit cache and runs it with the fetch test server
# (scripts/fetch_test_server.py) started for it. Each argument after the time limit has {base} replaced by the
# server's base URL (http://127.0.0.1:<port>).
# Usage: run-with-fetch-server.sh <unit dir> <program.pas> <timeout seconds> [argument...]
set -euo pipefail

unit_dir=$1
source_file=$2
seconds=$3
shift 3
name=$(basename "$source_file" .pas)
fixture_dir=$(mktemp -d "build/$name.XXXXXX")
server_pid=''
cleanup() {
  if [[ -n "$server_pid" ]]; then kill "$server_pid" 2>/dev/null || true; fi
  rm -rf "$fixture_dir"
}
trap cleanup EXIT

scripts/engine/unit-fpc.sh "$unit_dir" -vw-n-h-i-l-d-u-t-p-c-x- "-Fu$unit_dir" "-FU$fixture_dir" "-o$fixture_dir/$name" "$source_file"
python3 scripts/fetch_test_server.py "$fixture_dir/port" &
server_pid=$!
for _ in $(seq 1 300); do
  if [[ -s "$fixture_dir/port" ]]; then break; fi
  if ! kill -0 "$server_pid" 2>/dev/null; then break; fi
  sleep 0.1
done
if [[ ! -s "$fixture_dir/port" ]]; then
  echo "The fetch test fixture did not start" >&2
  exit 1
fi

base="http://127.0.0.1:$(cat "$fixture_dir/port")"
args=()
for argument in "$@"; do args+=("${argument//\{base\}/$base}"); done
timeout "$seconds" "$fixture_dir/$name" ${args[@]+"${args[@]}"}
