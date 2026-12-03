#!/usr/bin/env bash

# Packages one target's downloaded build artifact into a release archive, the
# way the tagged release (ci.yml) and the nightly prerelease (nightly.yml)
# publish it: the shipped binaries plus tests/, benchmarks/ and examples/
# under a single gocciascript-<label>-<platform>/ directory. The archive is
# then checked with check-release-archive.sh, so a binary that is missing or
# not executable fails the packaging instead of reaching a release.
#
# This script owns the published asset names, so the release and the nightly
# cannot drift apart: .tar.gz for Linux and wasm32-wasip1, .zip for macOS and
# Windows. Homebrew, the website installers and packaging/apt depend on them.
# The wasm32-wasip1 archive holds the WebAssembly modules (--wasm-modules) as
# <name>.wasm instead of the native binaries, with ICU's data file under icu/,
# the directory a host offers the modules at /.goccia/icu, and ICU's license
# as ICU-LICENSE.txt (docs/webassembly.md#icu).
#
#   package-release-archive.sh --targets
#       Prints the supported targets, one per line.
#   package-release-archive.sh --archive-name <target> <label>
#       Prints the archive name a target's package gets.
#   package-release-archive.sh --wasm-modules
#       Prints the applications the wasm32-wasip1 archive holds, one per line.
#   package-release-archive.sh <target> <artifact-dir> <label>
#       Writes gocciascript-<label>-<platform>.<ext> to the current directory.
#
# Run from the repository root.

set -euo pipefail

targets=(aarch64-darwin x86_64-darwin x86_64-linux aarch64-linux x86_64-win64 i386-win32 wasm32-wasip1)
# the applications the wasm32-wasip1 build ships (docs/webassembly.md)
wasm_modules=(GocciaRunner GocciaTestRunner)

usage() {
  echo "Usage: $0 --targets" >&2
  echo "       $0 --archive-name <target> <label>" >&2
  echo "       $0 --wasm-modules" >&2
  echo "       $0 <target> <artifact-dir> <label>" >&2
  exit 1
}

if [ "$#" -eq 1 ] && [ "$1" = "--targets" ]; then
  printf '%s\n' "${targets[@]}"
  exit 0
fi

if [ "$#" -eq 1 ] && [ "$1" = "--wasm-modules" ]; then
  printf '%s\n' "${wasm_modules[@]}"
  exit 0
fi

name_only=""
if [ "$#" -eq 3 ] && [ "$1" = "--archive-name" ]; then
  name_only=1
  target="$2"
  label="$3"
elif [ "$#" -eq 3 ]; then
  target="$1"
  artifact_dir="$2"
  label="$3"
else
  usage
fi
script_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

case "$target" in
  aarch64-darwin) platform="macos-arm64"; format="zip" ;;
  x86_64-darwin)  platform="macos-x64"; format="zip" ;;
  x86_64-linux)   platform="linux-x64"; format="tar.gz" ;;
  aarch64-linux)  platform="linux-arm64"; format="tar.gz" ;;
  x86_64-win64)   platform="windows-x64"; format="zip" ;;
  i386-win32)     platform="windows-x86"; format="zip" ;;
  wasm32-wasip1)  platform="wasm32-wasip1"; format="tar.gz" ;;
  *)
    echo "::error::Unknown release target: $target"
    exit 1
    ;;
esac

if [ -z "$label" ]; then
  usage
fi

archive_name="gocciascript-${label}-${platform}"
pkg_dir="$archive_name"
archive="${archive_name}.${format}"

if [ -n "$name_only" ]; then
  echo "$archive"
  exit 0
fi

if [ -e "$pkg_dir" ]; then
  echo "::error::Staging directory $pkg_dir already exists"
  exit 1
fi

if [ "$target" = "wasm32-wasip1" ]; then
  # The WebAssembly build has the modules wasm_modules lists, named .wasm:
  # they run in a WASI host, not as executables.
  mkdir -p "$pkg_dir"
  for module in "${wasm_modules[@]}"; do
    if [ ! -f "$artifact_dir/$module" ]; then
      echo "::error::Missing WebAssembly module $module in $artifact_dir"
      exit 1
    fi
    cp "$artifact_dir/$module" "$pkg_dir/$module.wasm"
  done
  # ci.yml's wasm job uploads them from build/wasm-icu (scripts/build-wasm-icu.sh)
  icu_data=("$artifact_dir"/wasm-icu/icudt*l.dat)
  if [ ! -f "${icu_data[0]}" ] || [ ! -f "$artifact_dir/wasm-icu/ICU-LICENSE.txt" ]; then
    echo "::error::Missing ICU's data file or license in $artifact_dir/wasm-icu"
    exit 1
  fi
  mkdir -p "$pkg_dir/icu"
  cp "${icu_data[0]}" "$pkg_dir/icu/"
  cp "$artifact_dir/wasm-icu/ICU-LICENSE.txt" "$pkg_dir/ICU-LICENSE.txt"
else
  # Stages only the binaries derived from source/app/*.dpr and restores their
  # executable bit, which upload-artifact/download-artifact do not keep.
  bash "$script_dir/stage-build-artifacts.sh" "$artifact_dir" "$pkg_dir"
fi

cp -r tests/ "$pkg_dir/tests/"
cp -r benchmarks/ "$pkg_dir/benchmarks/"
cp -r examples/ "$pkg_dir/examples/"

rm -f "$archive"
if [ "$format" = "zip" ]; then
  zip -q -r "$archive" "$pkg_dir/"
else
  tar -czf "$archive" "$pkg_dir/"
fi

rm -rf "$pkg_dir"

bash "$script_dir/check-release-archive.sh" "$archive"
