#!/bin/sh
# Build the FFI test fixture library for the current platform.
# Usage: ./fixtures/ffi/build.sh
#
# Each run links into a file of its own and renames it into place: two builds
# of the test runner at once (CI's compile-programs.py builds it twice) each
# build the library, and two linkers writing the same file fail.

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
SRC="$SCRIPT_DIR/fixture.c"

link() { # output, compiler and its options
  out="$1"
  shift
  "$@" -o "$out.$$.tmp" "$SRC" || { rm -f "$out.$$.tmp"; exit 1; }
  mv -f "$out.$$.tmp" "$out"
  echo "Built $out"
}

case "$(uname -s)" in
  Darwin*)
    link "$SCRIPT_DIR/libfixture.dylib" cc -shared -pthread
    ;;
  Linux*)
    link "$SCRIPT_DIR/libfixture.so" cc -shared -fPIC -pthread
    ;;
  MINGW*|MSYS*|CYGWIN*)
    link "$SCRIPT_DIR/libfixture.dll" gcc -shared
    ;;
  *)
    echo "Unsupported platform: $(uname -s)" >&2
    exit 1
    ;;
esac
