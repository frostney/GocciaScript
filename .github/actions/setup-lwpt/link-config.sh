#!/usr/bin/env bash
# Writes the compiler configuration of a CI job that links other libraries than the compiler finds by itself, and
# exports PPC_CONFIG_PATH for the later steps: the toolchain's own configuration, then the options of one target.
# Usage: link-config.sh TARGET LIBRARIES (LIBRARIES is empty when link-libs/ is not used)
set -euo pipefail

target=$1
libraries=$2

probe=$(mktemp -d "$RUNNER_TEMP/fpc-config.XXXXXX")
echo 'begin end.' > "$probe/probe.pas"
toolchain=$(fpc -vt -s "-FE$probe" "$probe/probe.pas" 2>&1 | sed -n 's/^.*Reading options from file //p' | head -n 1) || true
rm -rf "$probe"

cpu=$(tr '[:lower:]' '[:upper:]' <<< "${target%%-*}")
os=$(tr '[:lower:]' '[:upper:]' <<< "${target#*-}")
directory=$RUNNER_TEMP/fpc-config
mkdir -p "$directory"
{
  if [ -n "$toolchain" ]; then echo "#INCLUDE $toolchain"; fi
  if [ -n "$libraries" ]; then
    libc=$(find "$PWD/link-libs" -name libc.so | head -n 1)
    if [ -z "$libc" ]; then
      echo "::error::libc.so not found in link-libs" >&2
      exit 1
    fi
    echo "#IFDEF CPU$cpu"
    echo "#IFDEF $os"
    # -Xd keeps the linker to these libraries; without it, FPC searches the runner's own directories first
    echo "-Xd"
    echo "-Fl$(dirname "$libc")"
    echo "#ENDIF"
    echo "#ENDIF"
  fi
  if [ "$(uname -s)" = Darwin ]; then
    sdk=$(xcrun --show-sdk-path)
    echo "#IFDEF DARWIN"
    echo "-Fl$sdk/usr/lib"
    echo "-k-F$sdk/System/Library/Frameworks"
    echo "#ENDIF"
  fi
} > "$directory/fpc.cfg"
cat "$directory/fpc.cfg"
echo "PPC_CONFIG_PATH=$directory" >> "$GITHUB_ENV"
