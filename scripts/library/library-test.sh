#!/usr/bin/env bash
# Compiles library-test.c against the shared library in build/library, linked with it and loading it, and runs both.
# With an engine program (build/engine/goccia) it also checks that the program computes what the library has to.
# Usage: library-test.sh [<engine program>]
# CC names the C compiler, cc by default.
set -euo pipefail

cd "$(dirname "$0")/../.."
engine=${1:-}
directory=$PWD/build/library
compile=("${CC:-cc}" -std=gnu11 -O1 -Wall -Wextra -Werror)
suffix=
case "$(uname -s)" in
  Darwin) library=libgoccia.dylib; link=(-L"$directory" -lgoccia -Wl,-rpath,"$directory"); system=(-lpthread) ;;
  Linux) library=libgoccia.so; link=(-L"$directory" -lgoccia -Wl,-rpath,"$directory"); system=(-pthread -ldl) ;;
  # the compiler's thread library goes into the program, which then needs nothing beside it but the library
  *) library=goccia.dll; link=("$directory/goccia.dll"); system=(-static -pthread -lpsapi); suffix=.exe ;;
esac
# On 64-bit Windows, code from Free Pascal 3.3.1+21 can change the upper half of these registers, which a call has to
# keep (frostney/fpc-toolchain#153). Until a compiler with the fix builds the library, the test's own code leaves them
# alone.
if [[ -n "$suffix" && "$("${compile[@]}" -dumpmachine)" == x86_64-* ]]; then
  compile+=(-ffixed-xmm{6..15})
fi

if [[ ! -f "$directory/$library" ]]; then
  echo "library-test.sh: no $directory/$library; build it with: build/lwpt build goccia --mode release" >&2
  exit 1
fi

# goccia.h has to serve every program: strict C, and C++, whose words no parameter may have
"${CC:-cc}" -x c -std=c99 -pedantic -Wall -Wextra -Werror -fsyntax-only source/library/goccia.h
"${CC:-cc}" -x c++ -std=c++11 -pedantic -Wall -Wextra -Werror -fsyntax-only source/library/goccia.h

"${compile[@]}" -o "$directory/library-test-loaded$suffix" scripts/library/library-test.c "${system[@]}"
"${compile[@]}" -DLINKED -o "$directory/library-test-linked$suffix" scripts/library/library-test.c "${link[@]}" "${system[@]}"

if [[ -n "$engine" ]]; then
  "$directory/library-test-loaded$suffix" --print-script > "$directory/arithmetic.js"
  expected=$("$directory/library-test-loaded$suffix" --print-result)
  computed=$("$engine" "$directory/arithmetic.js")
  if [[ "$computed" != "$expected" ]]; then
    printf 'library-test.sh: %s computes\n  %s\nand library-test.c expects\n  %s\n' "$engine" "$computed" "$expected" >&2
    exit 1
  fi
  echo "$engine computes what the library has to"
fi

# a program that cannot start, because the system does not find the library, may end without a word
run() {
  "$@" || { status=$?; echo "library-test.sh: $1 ended with status $status" >&2; exit "$status"; }
}

run "$directory/library-test-linked$suffix"
run "$directory/library-test-loaded$suffix" "$directory/$library"
