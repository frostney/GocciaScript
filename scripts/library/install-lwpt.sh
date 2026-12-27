#!/usr/bin/env bash
# Makes build/lwpt, the lwpt that builds the shared library: the exact commit that
# .github/actions/setup-lwpt/lwpt-commit.txt names, compiled with the Free Pascal build toolchain.lock pins. No
# release of lwpt builds libraries yet; the first one that does replaces this script and that file
# (docs/build-system.md, Shared Library). Does nothing when build/lwpt is that lwpt already.
set -euo pipefail

cd "$(dirname "$0")/../.."
commit=$(tr -d '[:space:]' < .github/actions/setup-lwpt/lwpt-commit.txt)
wanted=$(sed -n 's/^identity = //p' toolchain.lock)
compiler=$(fpc -iW)
if [[ "$compiler" != "$wanted" ]]; then
  echo "install-lwpt.sh: the fpc on PATH is $compiler and toolchain.lock pins $wanted; docs/build-system.md (Prerequisites) installs it" >&2
  exit 1
fi

if [[ -x build/lwpt && "$(cat build/lwpt.built-from 2>/dev/null)" == "$commit $compiler" ]]; then
  echo "build/lwpt is lwpt $commit already"
  exit 0
fi

mkdir -p build
source=$(mktemp -d build/lwpt-source.XXXXXX)
trap 'rm -rf "$source"' EXIT
git init -q "$source"
git -C "$source" fetch -q --depth 1 https://github.com/frostney/lwpt.git "$commit"
git -C "$source" checkout -q --detach FETCH_HEAD
(cd "$source" && ./bootstrap.sh)
mv "$source/build/lwpt" build/lwpt
echo "$commit $compiler" > build/lwpt.built-from
echo "build/lwpt is lwpt $commit"
