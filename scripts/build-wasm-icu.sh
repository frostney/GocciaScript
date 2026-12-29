#!/usr/bin/env bash
# scripts/build-wasm-icu.sh DEST: builds ICU4C for the wasm32-wasip1 modules into DEST (docs/webassembly.md, "ICU"):
#
#   DEST/lib/libicuuc.a, libicui18n.a  ICU's common and i18n libraries, built with wasi-sdk's clang
#   DEST/lib/libicudata.a              ICU's empty built-in data, which sends ICU to its data file
#   DEST/lib/libgocciaicu.a            scripts/wasm-icu/icu-symbols.c: the table that source/shared/Goccia.ICU.pas resolves
#                                      ICU's functions from, and the call that points ICU at its data
#   DEST/icudt79l.dat                  ICU's data for the locales and services scripts/wasm-icu/data-filter.json keeps,
#                                      which a host offers the module as /.goccia/icu/icudt79l.dat
#   DEST/ICU-LICENSE.txt               ICU's license, which ships with the modules and the data
#   DEST/build-key                     what the build was made from; the script rebuilds when it differs
#
# ICU's sources, its data sources and wasi-sdk (whose clang compiles ICU; fpc-toolchain ships wasm-ld and the sysroot
# but no C compiler) are pinned by version and SHA-256. ICU needs a native build of its own first: its data tools
# build the filtered data, and the cross build runs them. The host needs a C++ compiler, make and python3.
set -euo pipefail

dest=${1:?usage: scripts/build-wasm-icu.sh DEST}
root=$(cd "$(dirname "$0")/.." && pwd)

icu_version=79.1
icu_major=79
icu_sources_sha256=06fa63ecb521048f8082f12ad988f6b678d90cbd88aafce24cbc94902b191d99
icu_data_sha256=b3a430009bb5fab77b1a4b98fab85cc8f887e26d4e4166121724298ae14d7224
wasi_sdk_version=34.0
case "$(uname -s)-$(uname -m)" in
  Linux-x86_64) wasi_sdk_host=x86_64-linux
    wasi_sdk_sha256=b761e3a0721dbae9c09a0059e5fdb2bf917d1b4a8a7b430fb3b5aafb0984b2c4 ;;
  Linux-aarch64) wasi_sdk_host=arm64-linux
    wasi_sdk_sha256=f7e243dff54d60bcc576e94d6166b69f410f2500ae4a9ceef34315be10e77971 ;;
  Darwin-x86_64) wasi_sdk_host=x86_64-macos
    wasi_sdk_sha256=87d27fa8adc68dee59bfbf2e22a6d34ef717c34d6bf1d8af2a56fc929d9ce0eb ;;
  Darwin-arm64) wasi_sdk_host=arm64-macos
    wasi_sdk_sha256=9c59398106b417f8f14913380fdf0097a8cc0ff4af9eb3ce0065a859e88d49e9 ;;
  *) echo "build-wasm-icu.sh: no pinned wasi-sdk for $(uname -s) $(uname -m)" >&2; exit 1 ;;
esac

filter=$root/scripts/wasm-icu/data-filter.json
symbols=$root/scripts/wasm-icu/icu-symbols.c
# ICU's compiler options: no exceptions or threads (wasm32-wasip1 has neither), no memory mapping (WASI preview 1 has
# none, so ICU reads its data file into memory), no legacy codepage converters (Intl needs none), and signal() from
# wasi-libc's emulation, which ICU's headers reach
icu_cflags="-Oz -fno-exceptions"
icu_cppflags="-DU_STATIC_IMPLEMENTATION -DU_HAVE_MMAP=0 -DUCONFIG_NO_LEGACY_CONVERSION=1 -D_WASI_EMULATED_SIGNAL"

sha256() { if command -v sha256sum > /dev/null; then sha256sum "$@"; else shasum -a 256 "$@"; fi | cut -d' ' -f1; }
# this script (its pins, options and the files it copies), the filter and the table
key=$(cat "$0" "$filter" "$symbols" | sha256)
if [ -f "$dest/build-key" ] && [ "$(cat "$dest/build-key")" = "$key" ]; then
  echo "ICU $icu_version for wasm32-wasip1 in $dest is up to date"
  exit 0
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
jobs=$(getconf _NPROCESSORS_ONLN 2>/dev/null || echo 4)

fetch() { # url sha256 file
  curl -fsSL --retry 3 --retry-all-errors -o "$3" "$1"
  [ "$(sha256 "$3")" = "$2" ] || {
    echo "::error::$(basename "$3") does not have the pinned SHA-256" >&2
    exit 1
  }
}
icu_release=https://github.com/unicode-org/icu/releases/download/release-${icu_version}
fetch "$icu_release/icu4c-${icu_version}-sources.tgz" "$icu_sources_sha256" "$work/icu-sources.tgz"
fetch "$icu_release/icu4c-${icu_version}-data.zip" "$icu_data_sha256" "$work/icu-data.zip"
fetch "https://github.com/WebAssembly/wasi-sdk/releases/download/wasi-sdk-${wasi_sdk_version%%.*}/wasi-sdk-${wasi_sdk_version}-${wasi_sdk_host}.tar.gz" \
  "$wasi_sdk_sha256" "$work/wasi-sdk.tar.gz"

# the sources, with their prebuilt data replaced by the data's sources, which the filter applies to
tar -xzf "$work/icu-sources.tgz" -C "$work"
rm -rf "$work/icu/source/data"
(cd "$work" && unzip -q icu-data.zip 'data/*' && mv data icu/source/data)
tar -xzf "$work/wasi-sdk.tar.gz" -C "$work"
sdk=$work/wasi-sdk-${wasi_sdk_version}-${wasi_sdk_host}
src=$work/icu/source

echo "ICU $icu_version: native build with the filtered data"
mkdir -p "$work/host"
(cd "$work/host" && ICU_DATA_FILTER_FILE=$filter "$src/configure" --disable-tests --disable-samples --disable-extras \
  --enable-static --disable-shared --with-data-packaging=archive > configure.log 2>&1 &&
  make -j"$jobs" > make.log 2>&1) || { tail -n 50 "$work/host/"*.log >&2; exit 1; }

echo "ICU $icu_version: wasm32-wasip1 build with wasi-sdk $wasi_sdk_version"
mkdir -p "$work/wasm"
(cd "$work/wasm" && CC="$sdk/bin/wasm32-wasip1-clang" CXX="$sdk/bin/wasm32-wasip1-clang++" \
  AR="$sdk/bin/llvm-ar" RANLIB="$sdk/bin/llvm-ranlib" CFLAGS="$icu_cflags" CXXFLAGS="$icu_cflags" \
  CPPFLAGS="$icu_cppflags" "$src/configure" --host=wasm32-unknown-wasi --with-cross-build="$work/host" \
  --enable-static --disable-shared --disable-dyload --disable-tools --disable-tests --disable-samples \
  --disable-extras --disable-icuio --with-data-packaging=archive > configure.log 2>&1 &&
  make -j"$jobs" > make.log 2>&1) || { tail -n 50 "$work/wasm/"*.log >&2; exit 1; }

"$sdk/bin/wasm32-wasip1-clang" $icu_cflags $icu_cppflags -I"$src/common" -I"$src/i18n" \
  -c "$symbols" -o "$work/icu-symbols.o"

rm -rf "$dest"
mkdir -p "$dest/lib"
cp "$work/wasm/lib/libicuuc.a" "$work/wasm/lib/libicui18n.a" "$work/wasm/stubdata/libicudata.a" "$dest/lib/"
"$sdk/bin/llvm-ar" rcs "$dest/lib/libgocciaicu.a" "$work/icu-symbols.o"
cp "$work/host/data/out/icudt${icu_major}l.dat" "$dest/"
cp "$work/icu/LICENSE" "$dest/ICU-LICENSE.txt"
echo "$key" > "$dest/build-key"
echo "ICU $icu_version for wasm32-wasip1 in $dest: data $(wc -c < "$dest/icudt${icu_major}l.dat") bytes"
