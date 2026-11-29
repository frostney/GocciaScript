#!/usr/bin/env bash
# Run against the unit cache of a built runner target (default: --prod runner), which has the sandbox host.
set -euo pipefail

bash scripts/engine/run-with-fetch-server.sh "${1:-build/compiled/targets/runner}" scripts/engine/fetch-transport-test.pas 60 \
  "{base}"
