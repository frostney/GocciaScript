#!/usr/bin/env bash
# Packages the shared library in build/library as a release does and uses it as whoever downloads it would: the C programs
# are compiled with nothing but what the package holds, and run. checkout.c has to refuse a library whose interface has
# another version than its header.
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

# compiles the program $1 against the headers in $2 into $3, and runs it with the arguments that are left
program() {
  local compile=("${CC:-cc}" -std=c99 -pedantic -Wall -Wextra -Werror "-I$2" "$directory/examples/c/$1.c") output=$3
  # its callback leaves some parameters unused and is on the website's home page, so it has no lines to silence this
  [ "$1" != steps ] || compile+=(-Wno-unused-parameter)
  shift 3
  case "$target" in
    *-win*)
      "${compile[@]}" -o "$output.exe" "$directory/lib/goccia.lib"
      PATH=$PWD/$directory/bin:$PATH "$output.exe" "$@" | tr -d '\r'
      ;;
    *)
      "${compile[@]}" -o "$output" "-L$directory/lib" -lgoccia "-Wl,-rpath,$PWD/$directory/lib"
      "$output" "$@"
      ;;
  esac
}

for pair in checkout:expected steps:steps; do
  expected=scripts/library/languages/${pair#*:}.txt
  name=${pair%:*}
  program "$name" "$directory/include" "$work/$name" > "$work/$name.txt"
  if [[ "$(< "$work/$name.txt")" != "$(< "$expected")" ]]; then
    printf 'package-test.sh: %s has to print %s, and printed\n%s\n' "$name" "$expected" "$(< "$work/$name.txt")" >&2
    exit 1
  fi
done

# guide-test.py compares what these print, where the pages can be followed
prints() {
  local said
  said=$(program "$1" "$directory/include" "$work/$1" "$2")
  if [[ "$said" != "$3" ]]; then
    printf 'package-test.sh: %s "%s" has to print %s, and printed\n%s\n' "$1" "$2" "$3" "$said" >&2
    exit 1
  fi
}
prints hello "6 * 7" 42
prints shop "price('tea') + 2 * price('cup')" 14.25
program plugin "$directory/include" "$work/plugin"

mkdir "$work/other-version"
sed 's/^#define GOCCIA_INTERFACE_VERSION .*/#define GOCCIA_INTERFACE_VERSION 1000/' "$directory/include/goccia.h" \
  > "$work/other-version/goccia.h"
status=0
said=$(program checkout "$work/other-version" "$work/checkout-other-version" 2>&1) || status=$?
if [[ $status -ne 1 || "$said" != "this program is made for version 1000 of libgoccia's interface, and the library has version "* ]]; then
  printf 'package-test.sh: with a header of another version the program ended with status %s and\n%s\n' "$status" "$said" >&2
  exit 1
fi
echo "the C programs run with the package, and checkout refuses a library of another version"
