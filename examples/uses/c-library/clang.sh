#!/bin/sh
# Notes in clang.json where clang's library is, and where it finds the headers of
# clang and of the system. The setup runs it in libraries/.
set -eu

case "$(uname -s)" in
  Darwin) suffix=dylib system="$(xcrun --show-sdk-path)" ;;
  Linux) suffix=so system= ;;
  *) suffix=dll system= ;;
esac
own=$(clang -print-resource-dir | tr '\\' '/')
for library in "$own"/../../libclang.$suffix* "$own"/../../libclang-[0-9]*.$suffix* "$own"/../../../bin/libclang.$suffix; do
  [ -e "$library" ] && break
done
[ -e "$library" ] || { echo "There is no libclang beside clang, in $own" >&2; exit 1; }
printf '{ "library": "%s", "options": ["-resource-dir", "%s"%s] }\n' "$library" "$own" "${system:+, \"-isysroot\", \"$system\"}" > clang.json
