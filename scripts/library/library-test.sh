#!/usr/bin/env bash
# Compiles library-test.c against the shared library in build/library, linked with it and loading it, and runs both.
# With an engine program (build/engine/goccia) it also checks that the program computes what the library has to, and with
# GocciaBundler in build/ that the library runs what that compiles.
# Usage: library-test.sh [<engine program>]
#        library-test.sh --faults    only the tests that need the library of goccia-fault-injection: what a program is told
#                                    of an engine fault or of too little memory, and that goccia_shutdown waits for a
#                                    thread that ends late
# CC names the C compiler, cc by default.
set -euo pipefail

cd "$(dirname "$0")/../.."
engine=${1:-}
target=goccia
directory=$PWD/build/library
if [[ "$engine" == --faults ]]; then
  target=goccia-fault-injection
  directory=$directory/faults
fi
# the program that loads the library itself is in another directory, where the system would look for a library's own files
mkdir -p "$directory/host"
loads=$directory/host/library-test-loaded
version=$(sed -n 's/^#define GOCCIA_INTERFACE_VERSION //p' source/library/goccia.h)
compile=("${CC:-cc}" -std=gnu11 -O1 -Wall -Wextra -Werror)
suffix=
case "$(uname -s)" in
  Darwin) library=libgoccia.$version.dylib; link=("$directory/$library" -Wl,-rpath,"$directory"); system=(-lpthread) ;;
  # -rdynamic exports the test's own getaddrinfo, which the library then calls
  Linux) library=libgoccia.so.$version; link=("$directory/$library" -Wl,-rpath,"$directory"); system=(-pthread -ldl -rdynamic) ;;
  # the compiler's thread library goes into the program, which then needs nothing beside it but the library
  *)
    library=goccia-$version.dll; link=("$directory/$library"); system=(-static -pthread -lpsapi -lws2_32); suffix=.exe
    # GNU's linker takes the import library that is made for Microsoft's
    [[ ! -f "$directory/goccia-$version.lib" ]] || link=("$directory/goccia-$version.lib")
    ;;
esac

if [[ ! -f "$directory/$library" ]]; then
  echo "library-test.sh: no $directory/$library; build it with: lwpt build $target --mode release" >&2
  exit 1
fi

# goccia.h has to serve every program: strict C, and C++, whose words no parameter may have
"${CC:-cc}" -x c -std=c99 -pedantic -Wall -Wextra -Werror -fsyntax-only source/library/goccia.h
"${CC:-cc}" -x c++ -std=c++11 -pedantic -Wall -Wextra -Werror -fsyntax-only source/library/goccia.h

"${compile[@]}" -o "$loads$suffix" scripts/library/library-test.c "${system[@]}"

# what stops on an engine fault: it runs a script that causes one, and prints what its callbacks were told
fault() {
  local status=0 output errors="$directory/fault-errors.txt"
  output=$("$loads$suffix" "$directory/$library" --fault "$1" 2> "$errors" | tr -d '\r'; exit "${PIPESTATUS[0]}") || status=$?
  if [[ $status -ne 70 || "$output" != "$2" || $(grep -c '^Engine fault: ' "$errors") -ne 2 ]]; then
    printf 'library-test.sh: the fault %s ended with status %s and\n%s\n%s\n' "$1" "$status" "$output" "$(cat "$errors")" >&2
    exit 1
  fi
  echo "an engine fault ($1) is told to each engine's callback, and ends the program"
}
if [[ "$engine" == --faults ]]; then
  message='EInvalidPointer in <libgoccia>: Invalid pointer operation'
  fault invalid-pointer "first engine: $message"$'\n'"second engine: $message"
  # its callbacks run under the settings of the thread that met it
  fault of-a-clean-up "first engine: $message"$'\n'"second engine: $message"
  # its callback takes longer than a write of the engine's own report may
  message="the engine's injected check failed"
  fault engine-check "first engine: $message"$'\n'"second engine: $message"
  message='ECallOrder in <libgoccia>: a callback returned before a later call of its thread, on another stack, had ended'
  fault of-the-order "first engine: $message"$'\n'"second engine: $message"
  "$loads$suffix" "$directory/$library" --out-of-memory
  for site in fetch-left fetch-ending; do
    GOCCIA_FAULT_INJECTION=slow@$site "$loads$suffix" "$directory/$library" --late-thread
  done
  # What the processor refuses is the program's own, on Windows an exception that its handlers get and elsewhere a signal,
  # whether the engine causes it, a callback of the program's or a thread of the library's. No callback is told. The
  # shell has 139 for a process that ends with an access violation's code on Windows, or with SIGSEGV; macOS can send
  # SIGBUS, 138.
  ends_with_fault() {
    local status=0 output wanted=
    [[ -z "$suffix" ]] || wanted="the program's last handler gets c0000005 at 1"
    output=$("$loads$suffix" "$directory/$library" --fault "$@" 2>&1 | tr -d '\r'; exit "${PIPESTATUS[0]}") || status=$?
    if [[ $status -ne 139 && ( $status -ne 138 || "$(uname -s)" != Darwin ) || "$output" != "$wanted" ]]; then
      printf 'library-test.sh: the fault %s ended with status %s and\n%s\n' "$1" "$status" "$output" >&2
      exit 1
    fi
    echo "a fault of the processor's ($1) ends the program as its own"
  }
  ends_with_fault access-violation
  ends_with_fault of-the-program
  GOCCIA_FAULT_INJECTION=access-violation@fetch-worker ends_with_fault of-a-thread
  if [[ -n "$suffix" ]]; then
    for kind in access-violation of-the-program; do
      output=$("$loads$suffix" "$directory/$library" --fault $kind guarded 2>&1 | tr -d '\r')
      if [[ "${output%%$'\n'*}" != "the program's handler around the call gets c0000005" ]]; then
        printf 'library-test.sh: the handler around the call got\n%s\n' "$output" >&2
        exit 1
      fi
      echo "a handler around the call gets a fault of the processor's ($kind)"
    done
  fi
  exit
fi
"${compile[@]}" -DLINKED -o "$directory/library-test-linked$suffix" scripts/library/library-test.c "${link[@]}" "${system[@]}"

if [[ -n "$engine" ]]; then
  "$loads$suffix" --print-script > "$directory/arithmetic.js"
  expected=$("$loads$suffix" --print-result)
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

bytecode=
if [[ -x "build/GocciaBundler$suffix" ]]; then
  bytecode=$directory/library-test.gbc
  echo "{ const answer = 42; globalThis.fromBytecode = answer; Promise.reject('bytecode') }" > "$directory/bytecode.js"
  "build/GocciaBundler$suffix" "$directory/bytecode.js" --output="$bytecode" > /dev/null
fi

# console lines go to the program's own streams when its config says so. The engine records each prelude that it compiles
# in the file that GOCCIA_SNAPSHOT_OUT names: none, because the library carries them compiled
preludes=${directory#"$PWD/"}/preludes.bin
rm -f "$preludes"
lines=$(GOCCIA_SNAPSHOT_OUT=$preludes "$loads$suffix" "$directory/$library" --console 2> "$directory/console-errors.txt" | tr -d '\r')
errors=$(tr -d '\r' < "$directory/console-errors.txt")
if [[ "$lines" != $'a line\nInfo: and another' || "$errors" != 'Error: an error' ]]; then
  printf 'library-test.sh: the console wrote\n%s\nand to the standard error\n%s\n' "$lines" "$errors" >&2
  exit 1
fi

if [[ -f "$preludes" ]]; then
  echo "library-test.sh: the library compiled preludes instead of using its snapshot" >&2
  exit 1
fi
GOCCIA_NO_SNAPSHOT=1 GOCCIA_SNAPSHOT_OUT=$preludes "$loads$suffix" "$directory/$library" --console > /dev/null 2>&1
if [[ ! -s "$preludes" ]]; then
  echo "library-test.sh: GOCCIA_SNAPSHOT_OUT recorded nothing without a snapshot, so the check above shows nothing" >&2
  exit 1
fi
echo "the library starts from its prelude snapshot"

run "$directory/library-test-linked$suffix" "" ${bytecode:+"$bytecode"}
run "$loads$suffix" "$directory/$library" ${bytecode:+"$bytecode"}
