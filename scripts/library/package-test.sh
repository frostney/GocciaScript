#!/usr/bin/env bash
# Packages the shared library in build/library as a release does and uses it as whoever downloads it would: link-test.c is
# compiled with nothing but what the package holds, and run.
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

compile=("${CC:-cc}" -std=c99 -pedantic -Wall -Wextra -Werror "-I$directory/include" scripts/library/link-test.c)
case "$target" in
  *-win*)
    "${compile[@]}" -o "$work/link-test.exe" "$directory/lib/goccia.lib"
    PATH=$PWD/$directory/bin:$PATH "$work/link-test.exe"
    ;;
  *)
    "${compile[@]}" -o "$work/link-test" "-L$directory/lib" -lgoccia "-Wl,-rpath,$PWD/$directory/lib"
    "$work/link-test"
    ;;
esac
