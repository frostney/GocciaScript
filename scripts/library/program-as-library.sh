#!/usr/bin/env bash
# Builds a program of the engine's, or a test program, as a shared library that a launcher loads with dlopen, as a host
# loads a plugin. What tests the program then tests the engine in a library, where its code and its thread variables
# lie elsewhere (ADR 0399). Linux x64.
# Usage: program-as-library.sh <program source> [<compiler option> ...]
# writes build/library/<name>, to run in the program's place with the program's arguments, for a source <name>.dpr or
# <name>.pas. Its units go to a directory for the compiler options given: delete build/library for a clean build.
set -euo pipefail

cd "$(dirname "$0")/../.."
source=$1
shift
name=$(basename "${source%.*}")
units=build/library/units-$(printf '%s ' "$@" | cksum | cut -d' ' -f1)
mkdir -p "$units"
main=$units/library_${name//-/_}.dpr
python3 - "$source" "$main" <<'PY'
import os, re, sys
source, target = sys.argv[1:]
text = open(source, encoding="utf-8").read()
text, headers = re.subn(r"(?mi)^program \w+;", f"library {os.path.basename(target)[:-4]};", text, count=1)
start = text.rfind("\nbegin\n")
if not headers or start < 0 or not text.rstrip().endswith("\nend."):
    sys.exit(f"program-as-library.sh: {source} is not a program that starts with `program` and ends with its main block")
main = text[start:].rstrip()[: -len("end.")]
text = (text[:start] + "\nfunction run_program: LongInt; cdecl;" + main + "  Result := ExitCode;\nend;\n\n"
        "exports run_program;\n\nbegin\nend.\n")
open(target, "w", encoding="utf-8").write(text)
PY
# the options come first: a directory they add (a program's prelude snapshot) is searched before the engine's
fpc -Cg -vw-n-h-i-l-d-u-t-p-c-x- "$@" -Fusource/engine -Fusource/units -Fusource/shared -Fusource/generated \
  -Fusource/app -Fisource/engine -Fisource/units -Fisource/shared -Fisource/generated -Fisource/app -Fisource \
  -FU"$units" -o"build/library/$name.so" "$main"
"${CC:-cc}" -O1 -Wall -Wextra -Werror -o build/library/launch scripts/library/launch.c -ldl
cat > "build/library/$name" <<'SH'
#!/bin/sh
directory=$(cd "$(dirname "$0")" && pwd)
PROGRAM_LIBRARY=$directory/$(basename "$0").so exec "$directory/launch" "$@"
SH
chmod +x "build/library/$name"
