#!/usr/bin/env bash

# Packages one target's shared library for a program that is linked with it or
# loads it, the way the tagged release (ci.yml) and the nightly prerelease
# (nightly.yml) publish it, as libgoccia-<label>-<platform>/:
#
#   LICENSE, THIRD-PARTY-LICENSES.txt   and on Windows ICU-LICENSE.txt
#   include/goccia.h
#   examples/                           examples/libgoccia, which
#                                       docs/libgoccia-tutorial.md builds
#   lib/libgoccia.so.<n>, libgoccia.so      Linux: the second is a link to the
#   lib/libgoccia.<n>.dylib, libgoccia.dylib   macOS: first, for -lgoccia
#   lib/goccia.lib                          Windows: the import library
#   bin/goccia-<n>.dll, ICU's DLLs          Windows: what a program needs
#                                           beside it
#
# <n> is the interface's number (docs/contributing/library-interface.md). The
# platforms' names and archive types are package-release-archive.sh's.
#
#   package-library-archive.sh --targets
#       Prints the targets that have a package, one per line.
#   package-library-archive.sh --archive-name <target> <label>
#       Prints the archive name a target's package gets.
#   package-library-archive.sh [--directory] <target> <library-dir> <label>
#       Writes the archive to the current directory, or with --directory the
#       directory it would hold. <library-dir> has what `lwpt build goccia`
#       writes to build/library, and for Windows ICU's files
#       (scripts/fetch-windows-icu.sh).
#
# Run from the repository root.

set -euo pipefail

targets=(aarch64-darwin x86_64-darwin x86_64-linux aarch64-linux x86_64-win64 i386-win32)
script_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

archive_name() {
  local name
  name="$(bash "$script_dir/package-release-archive.sh" --archive-name "$1" "$2")"
  echo "libgoccia-${name#gocciascript-}"
}

if [ "$#" -eq 1 ] && [ "$1" = "--targets" ]; then
  printf '%s\n' "${targets[@]}"
  exit 0
fi
if [ "$#" -eq 3 ] && [ "$1" = "--archive-name" ]; then
  archive_name "$2" "$3"
  exit 0
fi
directory_only=""
if [ "${1:-}" = "--directory" ]; then
  directory_only=1
  shift
fi
if [ "$#" -ne 3 ]; then
  echo "Usage: $0 --targets | --archive-name <target> <label> | [--directory] <target> <library-dir> <label>" >&2
  exit 1
fi
target="$1"
library_dir="$2"
archive="$(archive_name "$target" "$3")"
directory="${archive%.zip}"
directory="${directory%.tar.gz}"
version="$(sed -n 's/^#define GOCCIA_INTERFACE_VERSION //p' source/library/goccia.h)"

if [ -e "$directory" ]; then
  echo "::error::Staging directory $directory already exists"
  exit 1
fi
# a run that fails leaves nothing in the way of the next one
trap 'rm -rf "$directory"' EXIT
mkdir -p "$directory/include" "$directory/lib"
cp LICENSE packaging/THIRD-PARTY-LICENSES.txt "$directory/"
cp source/library/goccia.h "$directory/include/"
# the sources only, not what a build left beside them
(cd examples/libgoccia && find . -type f \( -name '*.c' -o -name '*.cs' -o -name '*.csproj' -o -name '*.nim' -o -name '*.rs' \
  -o -name Cargo.toml \) ! -path '*/obj/*' ! -path '*/target/*') | while IFS= read -r file; do
  mkdir -p "$directory/examples/$(dirname "$file")"
  cp "examples/libgoccia/$file" "$directory/examples/$file"
done
# cp ends the script when a file is missing
case "$target" in
  *-darwin)
    cp "$library_dir/libgoccia.$version.dylib" "$directory/lib/"
    ln -s "libgoccia.$version.dylib" "$directory/lib/libgoccia.dylib"
    ;;
  *-linux)
    cp "$library_dir/libgoccia.so.$version" "$directory/lib/"
    ln -s "libgoccia.so.$version" "$directory/lib/libgoccia.so"
    ;;
  *)
    mkdir "$directory/bin"
    cp "$library_dir/goccia-$version.lib" "$directory/lib/goccia.lib"
    cp "$library_dir/goccia-$version.dll" "$library_dir"/icuin*.dll "$library_dir"/icuuc*.dll "$library_dir"/icudt*.dll \
      "$directory/bin/"
    cp "$library_dir/ICU-LICENSE.txt" "$directory/"
    ;;
esac

if [ -n "$directory_only" ]; then
  trap - EXIT
  echo "$directory"
  exit 0
fi
rm -f "$archive"
case "$archive" in
  *.zip) zip -q -r -y "$archive" "$directory/" ;;
  *) tar -czf "$archive" "$directory/" ;;
esac
echo "$archive"
