#!/bin/sh
# Build the FFI test fixture library for the current platform.
# Usage: ./fixtures/ffi/build.sh
#
# Each run links in a directory of its own under .link, under the library's own
# name, and renames the result into place: two builds of the test runner at once (CI's
# compile-programs.py builds it twice) each build the library, and two linkers
# writing the same file fail. The name it is linked under is the one the
# library records (a DLL's export name), and on macOS the install name is
# given as the final path, so the bytes are those of a link straight to it.

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
SRC="$SCRIPT_DIR/fixture.c"

link() { # output, compiler and its options
  out="$1"
  shift
  mkdir -p "$SCRIPT_DIR/.link"
  work="$(mktemp -d "$SCRIPT_DIR/.link/XXXXXX")"
  trap 'rm -rf "$work"' EXIT
  trap 'exit 1' HUP INT TERM
  "$@" -o "$work/${out##*/}" "$SRC"
  mv -f "$work/${out##*/}" "$out"
  echo "Built $out"
}

case "$(uname -s)" in
  Darwin*)
    link "$SCRIPT_DIR/libfixture.dylib" cc -shared -pthread \
      -Wl,-install_name,"$SCRIPT_DIR/libfixture.dylib"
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
