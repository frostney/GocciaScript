#!/usr/bin/env bash
# Compiles with the flags of a program in lwpt.toml (default: engine); build that program first.
# Usage: aborted-run-test.sh [name in [build]]
set -euo pipefail

# The second URL is a request the server holds for a minute: a server that does not answer.
bash scripts/engine/run-with-fetch-server.sh "${1:-engine}" scripts/engine/aborted-run-test.pas 20 \
  "{base}/text" "{base}/sleep/60000/hang"
