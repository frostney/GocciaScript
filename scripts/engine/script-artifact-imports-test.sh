#!/usr/bin/env bash
# Compiles with the flags of a program in lwpt.toml (default: engine); build that program first.
# Usage: script-artifact-imports-test.sh [name in [build]]
set -euo pipefail

entry=${1:-engine}
fixture_dir=$(mktemp -d build/script-artifact-imports.XXXXXX)
trap 'rm -rf "$fixture_dir"' EXIT

scripts/engine/unit-fpc.sh "$entry" "-o$fixture_dir/script-artifact-imports-test" \
  scripts/engine/script-artifact-imports-test.pas
mkdir "$fixture_dir/real" "$fixture_dir/link"
printf 'export const who = "real";\n' > "$fixture_dir/real/sib.mjs"
printf 'export const who = "link";\n' > "$fixture_dir/link/sib.mjs"
ln -s ../real/standalone.gbc "$fixture_dir/link/standalone.gbc"
timeout 20 "$fixture_dir/script-artifact-imports-test" "$fixture_dir"
