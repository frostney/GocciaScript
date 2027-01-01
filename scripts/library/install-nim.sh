#!/usr/bin/env bash
# scripts/library/install-nim.sh DEST: downloads and verifies Nim for Linux x64 into DEST, for languages-test.sh.
# DEST/bin/nim is the compiler. The script skips when DEST holds this version.
set -euo pipefail

dest=${1:?usage: scripts/library/install-nim.sh DEST}
version=2.4.4
sha256=8b6b8f7c633d2dd90051dbf22ab3b7cbac24a59d33dcf9a6426dceac2ac4ecd2

if [[ -x "$dest/bin/nim" && "$(cat "$dest/build-key" 2> /dev/null)" == "$sha256" ]]; then
  echo "Nim $version in $dest is up to date"
  exit 0
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
curl -fsSL --retry 3 --retry-all-errors -o "$work/nim.tar.xz" "https://nim-lang.org/download/nim-$version-linux_x64.tar.xz"
if ! sha256sum --check --quiet <<< "$sha256  $work/nim.tar.xz"; then
  echo "::error::Nim $version does not have its SHA-256" >&2
  exit 1
fi
tar -xJf "$work/nim.tar.xz" -C "$work"

rm -rf "$dest"
mkdir -p "$(dirname "$dest")"
mv "$work/nim-$version" "$dest"
echo "$sha256" > "$dest/build-key"
echo "Installed Nim $version into $dest"
