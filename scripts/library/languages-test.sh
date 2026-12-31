#!/usr/bin/env bash
# Uses the shared library from Rust, Nim and C# on Linux x64: builds the programs in examples/libgoccia with their
# languages' own tools against an unpacked package, compares what they print, and checks that they leave no memory behind.
# Usage: languages-test.sh <the unpacked package, as package-test.sh leaves it>
# It needs cargo, dotnet (its SDK 10) and nim (scripts/library/install-nim.sh installs the one that CI uses).
set -euo pipefail

cd "$(dirname "$0")/../.."
GOCCIA_DIR=$(realpath "$1")
export GOCCIA_DIR DOTNET_CLI_TELEMETRY_OPTOUT=1 DOTNET_NOLOGO=1
work=$PWD/build/library/languages

declarations=(examples/libgoccia/rust/src/goccia.rs examples/libgoccia/csharp/Goccia.cs)
scripts/library/check-declarations.py --self-test "$GOCCIA_DIR/include/goccia.h" "${declarations[@]}"
scripts/library/check-declarations.py "$GOCCIA_DIR/include/goccia.h" "${declarations[@]}"

# a copy, so that the tools write nothing beside the sources
rm -rf "$work"
mkdir -p "$work/examples" "$work/scripts/library"
cp -R examples/libgoccia "$work/examples/"
cp -R scripts/library/languages "$work/scripts/library/"
cd "$work"
expected=$work/scripts/library/languages/expected.txt

# printed <what it has to print> <program>
printed() {
  local file=$work/scripts/library/languages/$1.txt
  shift
  "$@" > "$work/$language.txt"
  diff "$file" "$work/$language.txt"
  echo "$language: ${file##*/}: the program prints what it has to"
}

rust() {
  (
    cd examples/libgoccia/rust
    cargo build --quiet
    printed expected target/debug/checkout
    printed steps target/debug/steps
  )
  rustc --edition 2024 -O -L "$GOCCIA_DIR/lib" -C "link-arg=-Wl,-rpath,$GOCCIA_DIR/lib" -o rust-memory \
    scripts/library/languages/memory.rs
  ./rust-memory "$expected"
}

nim() {
  # Nim switches the C compiler's warnings off, after any option on its command line, and a wrong pointer is only a
  # warning before GCC 14
  echo 'gcc.options.always = "-fmax-errors=3 -Werror=incompatible-pointer-types -Wno-discarded-qualifiers"' > nim.cfg
  command nim c --hints:off --nimcache:nim-cache/checkout --out:nim-checkout examples/libgoccia/nim/checkout.nim
  printed expected ./nim-checkout
  command nim c --hints:off --nimcache:nim-cache/steps --out:nim-steps examples/libgoccia/nim/steps.nim
  printed steps ./nim-steps
  command nim c --hints:off --nimcache:nim-cache/memory --out:nim-memory scripts/library/languages/memory.nim
  ./nim-memory "$expected"
}

csharp() {
  dotnet build --nologo --verbosity quiet examples/libgoccia/csharp
  printed expected examples/libgoccia/csharp/bin/Debug/net10.0/checkout
  dotnet build --nologo --verbosity quiet --property:AssemblyName=steps examples/libgoccia/csharp
  printed steps examples/libgoccia/csharp/bin/Debug/net10.0/steps
  dotnet build --nologo --verbosity quiet scripts/library/languages/csharp
  scripts/library/languages/csharp/bin/Debug/net10.0/memory "$expected"
}

# at the same time, and each stops at its first command that fails
running=()
for language in rust nim csharp; do
  "$language" > "$work/$language.log" 2>&1 &
  running+=($!)
done
status=0
for language in rust nim csharp; do
  wait "${running[0]}" || { status=1; echo "languages-test.sh: $language failed" >&2; }
  cat "$work/$language.log"
  running=("${running[@]:1}")
done
exit "$status"
