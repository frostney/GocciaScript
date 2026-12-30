#!/usr/bin/env bash
# scripts/install-binaryen.sh DEST: downloads and verifies Binaryen (wasm-opt) into DEST
# (docs/webassembly.md, "Building"):
#
#   DEST/bin/wasm-opt  Binaryen's WebAssembly optimizer, run by a release build for wasm32-wasip1
#   DEST/lib/          Binaryen's shared library (libbinaryen), loaded by wasm-opt at runtime
#   DEST/build-key     what the install was made from; the script skips when it matches
#
# Binaryen releases are pinned by version and SHA-256 per host platform.
set -euo pipefail

dest=${1:?usage: scripts/install-binaryen.sh DEST}

binaryen_version=version_133
case "$(uname -s)-$(uname -m)" in
  Linux-x86_64)
    binaryen_host=x86_64-linux
    binaryen_sha256=2dc9c7813f5375db93d96ead4b78222fcc3e2677bbb832297af4797782a37489 ;;
  Linux-aarch64)
    binaryen_host=aarch64-linux
    binaryen_sha256=89c07ea56faf38d0fbecf36ca8ec0721756716185f265b568e133d427f299bf8 ;;
  Darwin-x86_64)
    binaryen_host=x86_64-macos
    binaryen_sha256=13a9b90be775c6389ce3d1f879cb8627bea56708ba8c122983941d53a8199b95 ;;
  Darwin-arm64)
    binaryen_host=arm64-macos
    binaryen_sha256=ad66da82ac13f163e424b1643f16c6dfcccc98b5966296b43e52d3cab04f84a8 ;;
  *)
    echo "install-binaryen.sh: no pinned Binaryen archive for $(uname -s) $(uname -m)" >&2
    exit 1 ;;
esac

sha256() { if command -v sha256sum > /dev/null; then sha256sum "$@"; else shasum -a 256 "$@"; fi | cut -d' ' -f1; }

key=$( { cat "$0"; printf '%s\n' "$binaryen_host"; } | sha256 )
if [ -x "$dest/bin/wasm-opt" ] && [ -f "$dest/build-key" ] && [ "$(cat "$dest/build-key")" = "$key" ]; then
  echo "Binaryen $binaryen_version ($binaryen_host) in $dest is up to date"
  exit 0
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

archive="binaryen-${binaryen_version}-${binaryen_host}.tar.gz"
url="https://github.com/WebAssembly/binaryen/releases/download/${binaryen_version}/${archive}"

curl -fsSL --retry 3 --retry-all-errors -o "$work/$archive" "$url"
actual=$(sha256 "$work/$archive")
if [ "$actual" != "$binaryen_sha256" ]; then
  echo "::error::$archive SHA-256 mismatch: expected $binaryen_sha256, got $actual" >&2
  exit 1
fi

tar -xzf "$work/$archive" -C "$work"
extracted="$work/binaryen-${binaryen_version}"

rm -rf "$dest"
mkdir -p "$dest/bin"
cp -R "$extracted/bin/wasm-opt" "$dest/bin/wasm-opt"
if [ -d "$extracted/lib" ]; then
  cp -R "$extracted/lib" "$dest/lib"
fi
if [ -f "$extracted/LICENSE" ]; then
  cp "$extracted/LICENSE" "$dest/LICENSE"
fi
chmod +x "$dest/bin/wasm-opt"
printf '%s\n' "$key" > "$dest/build-key"
echo "Installed Binaryen $binaryen_version ($binaryen_host) into $dest"
