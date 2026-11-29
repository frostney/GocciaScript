#!/usr/bin/env bash
# Run against the unit cache of a built engine target (default: --prod engine).
set -euo pipefail

# The second URL is a request the server holds for a minute: a server that does not answer.
bash scripts/engine/run-with-fetch-server.sh "${1:-build/compiled/targets/engine}" scripts/engine/aborted-run-test.pas 20 \
  "{base}/text" "{base}/sleep/60000/hang"
