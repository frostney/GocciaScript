#!/usr/bin/env bash
# Builds one of the engine's programs, or a test program, as a shared library whose run_program is its main block, and
# build/library/launch, which loads such a library with dlopen and runs it. So what tests the program tests the engine
# as a library: its code and its thread variables lie elsewhere there (ADR 0399). Linux x64.
# Usage: program-as-library.sh <program source> <name> [<compiler option> ...]
# writes build/library/<name>.so; run it with: PROGRAM_LIBRARY=build/library/<name>.so build/library/launch <arguments>
set -euo pipefail

cd "$(dirname "$0")/../.."
source=$1 name=$2
shift 2
work=build/library/program-$name
rm -rf "$work"
mkdir -p "$work"
python3 - "$source" "$work/$name.dpr" "$name" <<'PY'
import re, sys
source, target, name = sys.argv[1:]
text = open(source, encoding="utf-8").read()
text, headers = re.subn(r"(?mi)^program \w+;", f"library {name};", text, count=1)
start = text.rfind("\nbegin\n")
if not headers or start < 0 or not text.rstrip().endswith("\nend."):
    sys.exit(f"program-as-library.sh: {source} is not a program that starts with `program` and ends with its main block")
main = text[start:].rstrip()[: -len("end.")]
text = (text[:start] + "\nfunction run_program: LongInt; cdecl;" + main + "  Result := ExitCode;\nend;\n\n"
        "exports run_program;\n\nbegin\nend.\n")
open(target, "w", encoding="utf-8").write(text)
PY
fpc -Cg -vw-n-h-i-l-d-u-t-p-c-x- -Fusource/engine -Fusource/units -Fusource/shared -Fusource/generated -Fusource/app \
  -Fisource/engine -Fisource/units -Fisource/shared -Fisource/generated -Fisource/app -Fisource \
  -FU"$work" "$@" -o"build/library/$name.so" "$work/$name.dpr"
"${CC:-cc}" -O1 -Wall -Wextra -Werror -o build/library/launch scripts/library/launch.c -ldl
