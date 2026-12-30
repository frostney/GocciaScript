#!/usr/bin/env bash

# Packages one target's downloaded build artifact into a release archive, the
# way the tagged release (ci.yml) and the nightly prerelease (nightly.yml)
# publish it: the shipped binaries and licences plus tests/, the fixtures/
# those tests read, benchmarks/ and examples/ under a single
# gocciascript-<label>-<platform>/ directory. A native archive also carries
# the FFI tests' fixture library built for its target (ci.yml's test job builds
# it on that target's runner and uploads it as gocciascript-ffi-fixture-<target>),
# so the suite a native archive ships can pass when its own GocciaTestRunner
# runs it from the unpacked archive (#2874; pr.yml's release-packaging job runs
# it from the Linux x64 archive). The archive is then checked with
# check-release-archive.sh, so a binary, the fixtures or the fixture library
# that is missing, or a binary that is not executable, fails the packaging
# instead of reaching a release.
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
#   package-release-archive.sh --ffi-library <target>
#       Prints the FFI fixture library a target's archive carries
#       (libfixture.so, .dylib or .dll), or nothing for a target without FFI.
#   package-release-archive.sh <target> <artifact-dir> <label> [<ffi-fixture-dir>]
#       Writes gocciascript-<label>-<platform>.<ext> to the current directory.
#       <ffi-fixture-dir> holds the library --ffi-library names; it is
#       required for a target that has one and ignored for one that has none.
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
  echo "       $0 --ffi-library <target>" >&2
  echo "       $0 <target> <artifact-dir> <label> [<ffi-fixture-dir>]" >&2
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
library_only=""
ffi_fixture_dir=""
if [ "$#" -eq 2 ] && [ "$1" = "--ffi-library" ]; then
  library_only=1
  target="$2"
  label="-"
elif [ "$#" -eq 3 ] && [ "$1" = "--archive-name" ]; then
  name_only=1
  target="$2"
  label="$3"
elif [ "$#" -eq 3 ] || [ "$#" -eq 4 ]; then
  target="$1"
  artifact_dir="$2"
  label="$3"
  ffi_fixture_dir="${4:-}"
else
  usage
fi
script_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

case "$target" in
  aarch64-darwin) platform="macos-arm64"; format="zip"; ffi_suffix="dylib" ;;
  x86_64-darwin)  platform="macos-x64"; format="zip"; ffi_suffix="dylib" ;;
  x86_64-linux)   platform="linux-x64"; format="tar.gz"; ffi_suffix="so" ;;
  aarch64-linux)  platform="linux-arm64"; format="tar.gz"; ffi_suffix="so" ;;
  x86_64-win64)   platform="windows-x64"; format="zip"; ffi_suffix="dll" ;;
  i386-win32)     platform="windows-x86"; format="zip"; ffi_suffix="dll" ;;
  wasm32-wasip1)  platform="wasm32-wasip1"; format="tar.gz"; ffi_suffix="" ;;
  *)
    echo "::error::Unknown release target: $target"
    exit 1
    ;;
esac

if [ -n "$library_only" ]; then
  if [ -n "$ffi_suffix" ]; then
    echo "libfixture.$ffi_suffix"
  fi
  exit 0
fi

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

# the fixture library the FFI tests open as ./fixtures/ffi/libfixture<FFI.suffix>
ffi_library=""
if [ -n "$ffi_suffix" ]; then
  if [ -z "$ffi_fixture_dir" ]; then
    echo "::error::$target needs the directory with its FFI fixture library (libfixture.$ffi_suffix)"
    exit 1
  fi
  ffi_library="$ffi_fixture_dir/libfixture.$ffi_suffix"
  if [ ! -f "$ffi_library" ]; then
    echo "::error::Missing FFI fixture library $ffi_library"
    exit 1
  fi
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
    if [ ! -f "$artifact_dir/wasm32-wasip1/$module" ]; then
      echo "::error::Missing WebAssembly module $module in $artifact_dir/wasm32-wasip1"
      exit 1
    fi
    cp "$artifact_dir/wasm32-wasip1/$module" "$pkg_dir/$module.wasm"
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

cp LICENSE packaging/THIRD-PARTY-LICENSES.txt "$pkg_dir/"
cp -R tests/ "$pkg_dir/tests/"
# The tests import, read and load files from fixtures/ (#2874). Only the files
# git tracks go in: a library a local fixtures/ffi/build.sh run left there is
# the packaging machine's, so only the target's own is added.
git ls-files -z fixtures | tar --null -T - -cf - | tar -xf - -C "$pkg_dir"
if [ -n "$ffi_library" ]; then
  cp "$ffi_library" "$pkg_dir/fixtures/ffi/"
fi
cp -R benchmarks/ "$pkg_dir/benchmarks/"
cp -R examples/ "$pkg_dir/examples/"

rm -f "$archive"
if [ "$format" = "zip" ]; then
  zip -q -r "$archive" "$pkg_dir/"
else
  tar -czf "$archive" "$pkg_dir/"
fi

rm -rf "$pkg_dir"

bash "$script_dir/check-release-archive.sh" "$archive"
