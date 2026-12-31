#!/usr/bin/env bash
# Packages the shared library in build/library as a release does and uses it as whoever downloads it would: the C program
# in examples/libgoccia is compiled with nothing but what the package holds, and run. It has to refuse a library whose
# interface has another version than its header.
# Usage: package-test.sh <target>
# CC names the C compiler, cc by default.
set -euo pipefail

cd "$(dirname "$0")/../.."
target=$1
work=build/library/package-test
package=$PWD/.github/scripts/package-library-archive.sh
rm -rf "$work"
mkdir -p "$work"

case "$target" in
  *-win*)
    # the archives are written on Linux: Windows has no zip
    directory=$(bash "$package" --directory "$target" build/library test)
    mv "$directory" "$work/"
    directory=$work/$directory
    ;;
  *)
    archive=$(bash "$package" "$target" build/library test)
    mv "$archive" "$work/"
    case "$archive" in
      *.zip) unzip -q "$work/$archive" -d "$work" ;;
      *) tar -xzf "$work/$archive" -C "$work" ;;
    esac
    directory=$work/${archive%.zip}
    directory=${directory%.tar.gz}
    ;;
esac
(cd "$directory" && find . ! -type d | sort)

# compiles the program against the headers in $1 into $2, and runs it
checkout() {
  local compile=("${CC:-cc}" -std=c99 -pedantic -Wall -Wextra -Werror "-I$1" examples/libgoccia/c/checkout.c)
  case "$target" in
    *-win*)
      "${compile[@]}" -o "$2.exe" "$directory/lib/goccia.lib"
      PATH=$PWD/$directory/bin:$PATH "$2.exe" | tr -d '\r'
      ;;
    *)
      "${compile[@]}" -o "$2" "-L$directory/lib" -lgoccia "-Wl,-rpath,$PWD/$directory/lib"
      "$2"
      ;;
  esac
}

checkout "$directory/include" "$work/checkout" > "$work/checkout.txt"
if [[ "$(< "$work/checkout.txt")" != "$(< scripts/library/languages/expected.txt)" ]]; then
  printf 'package-test.sh: the program has to print scripts/library/languages/expected.txt, and printed\n%s\n' \
    "$(< "$work/checkout.txt")" >&2
  exit 1
fi

mkdir "$work/other-version"
sed 's/^#define GOCCIA_INTERFACE_VERSION .*/#define GOCCIA_INTERFACE_VERSION 1000/' "$directory/include/goccia.h" \
  > "$work/other-version/goccia.h"
status=0
said=$(checkout "$work/other-version" "$work/checkout-other-version" 2>&1) || status=$?
if [[ $status -ne 1 || "$said" != "this program is made for version 1000 of libgoccia's interface, and the library has version "* ]]; then
  printf 'package-test.sh: with a header of another version the program ended with status %s and\n%s\n' "$status" "$said" >&2
  exit 1
fi
echo "the C program runs with the package, and refuses a library of another version"
