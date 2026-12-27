#!/usr/bin/env bash
# Builds a program of the engine's, or a test program, as a shared library that a launcher loads with dlopen, as a host
# loads a plugin. What tests the program then tests the engine in a library, where its code and its thread variables
# lie elsewhere (ADR 0399). Linux x64.
# Usage: program-as-library.sh <name in [build]> <program source> [<fpc argument> ...]
# compiles it as scripts/engine/unit-fpc.sh does, with the flags of that entry of lwpt.toml, and writes
# build/library/<program>, to run in the program's place with the program's arguments.
set -euo pipefail

cd "$(dirname "$0")/../.."
entry=$1
source=$2
shift 2
name=$(basename "${source%.*}")
mkdir -p build/library/sources
main=build/library/sources/library_${name//-/_}.dpr
python3 - "$source" "$main" <<'PY'
import os, re, sys
source, target = sys.argv[1:]
text = open(source, encoding="utf-8").read()
text, headers = re.subn(r"(?mi)^program \w+;", f"library {os.path.basename(target)[:-4]};", text, count=1)
start = text.rfind("\nbegin\n")
if not headers or start < 0 or not text.rstrip().endswith("\nend."):
    sys.exit(f"program-as-library.sh: {source} is not a program that starts with `program` and ends with its main block")
main = text[start:].rstrip()[: -len("end.")]
text = (text[:start] + "\nprocedure main_block;" + main + "end;\n\n"
        "function run_program: LongInt; cdecl;\nbegin\n  main_block;\n  Result := ExitCode;\nend;\n\n"
        "exports run_program;\n\nbegin\nend.\n")
open(target, "w", encoding="utf-8").write(text)
PY
scripts/engine/unit-fpc.sh "$entry" -Cg "$@" -o"build/library/$name.so" "$main"
"${CC:-cc}" -O1 -Wall -Wextra -Werror -o build/library/launch scripts/library/launch.c -ldl
cat > "build/library/$name" <<'SH'
#!/bin/sh
directory=$(cd "$(dirname "$0")" && pwd)
PROGRAM_LIBRARY=$directory/$(basename "$0").so exec "$directory/launch" "$@"
SH
chmod +x "build/library/$name"
