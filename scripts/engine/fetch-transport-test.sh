#!/usr/bin/env bash
# Compiles with the flags of a program in lwpt.toml (default: runner, which has the sandbox host); build that program
# first.
# Usage: fetch-transport-test.sh [name in [build]]
set -euo pipefail

bash scripts/engine/run-with-fetch-server.sh "${1:-runner}" scripts/engine/fetch-transport-test.pas 60 \
  "{base}"
