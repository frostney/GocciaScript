#!/usr/bin/env python3
"""Every thread variable of the engine's units is registered (Goccia.ThreadState).

An engine's state is its thread's threadvars, and a change of engine moves the registered ones
(Goccia.EngineSwitch). One that is not registered is shared by all engines of the thread, which shows only when
two of them mix. scripts/generate-thread-state.ts writes the registrations from the source text; this test
compares them with what the compiler made, the TLS symbols of a linked program. It fails for a symbol of a Goccia
unit that no registration covers, for one of a unit it does not know, and for a registration whose size is not the
symbol's. It fails too when a change of engine would move a threadvar that is not the engine's, or leave one that is.

    thread-state-test.py <program>

<program> is scripts/engine/several-engines-test.pas compiled for Linux; it lists its registrations when it is run
with "state".
"""

import re
import subprocess
import sys

# Units that are not GocciaScript's: the state of Free Pascal's runtime, and the failure text of the server half of
# lwpt's TLS unit, which no engine uses, belong to the thread, whichever engine it runs
RUNTIME_UNITS = {
    "SYSTEM",
    "OBJPAS",
    "SYSUTILS",
    "CLASSES",
    "CTHREADS",
    "SOCKETS",
    "TRANSPORTSECURITY",
}
# Threadvars of the unit SYSTEM that have a public name: a library's block of thread variables (from FPC 3.3.1+23 on)
SYSTEM_PUBLIC_NAMES = {"FPC_TLSBLOCK", "FPC_TLSBLOCK_ENDS"}
ANCHOR = "GOCCIA.THREADSTATE", "ANCHOR"


def symbols(program):
    """(unit, name) -> (offset, size) of each TLS symbol"""
    table = subprocess.run(["readelf", "-sW", program], capture_output=True, text=True, check=True).stdout
    found = {}
    for line in table.splitlines():
        part = line.split()
        if len(part) < 8 or part[3] != "TLS" or part[6] == "UND":
            continue
        if part[7] in SYSTEM_PUBLIC_NAMES:
            found["SYSTEM", part[7]] = int(part[1], 16), int(part[2], 0)
            continue
        name = re.match(r"(?:U|TC)_\$?(?:P\$)?(.+?)_\$\$_(.+)$", part[7])
        if name is None:
            sys.exit(f"a TLS symbol of an unknown form: {part[7]}")
        found[name.group(1), name.group(2)] = int(part[1], 16), int(part[2], 0)
    return found


def main():
    program = sys.argv[1]
    listing = subprocess.run([program, "state"], capture_output=True, text=True, check=True).stdout
    registered = {}
    moves = []
    for line in listing.splitlines():
        kind, offset, size, name = line.split(" ", 3)
        if kind == "moves":
            moves.append((int(offset), int(offset) + int(size)))
            continue
        if int(offset) in registered:
            sys.exit(f"registered twice: {name} and {registered[int(offset)][2]}")
        registered[int(offset)] = kind, int(size), name
    found = symbols(program)
    if ANCHOR not in found:
        sys.exit("the anchor's symbol is missing: is the program stripped?")
    base = found[ANCHOR][0]
    problems = []
    covered = set()
    for (unit, name), (offset, size) in sorted(found.items()):
        entry = registered.get(offset - base)
        start = offset - base
        moved = sum(max(0, min(start + size, till) - max(start, first)) for first, till in moves)
        if moved != (size if entry and entry[0] not in ("thread-owned", "thread-scratch") else 0):
            problems.append(f"{unit}: {name}: a change of engine moves {moved} of its {size} bytes")
        if not unit.startswith("GOCCIA."):
            if unit not in RUNTIME_UNITS:
                problems.append(f"{unit}: {name} ({size} bytes) is a threadvar of a unit this test does not know")
            continue
        if entry is None:
            problems.append(f"{unit}: {name} ({size} bytes) is not registered")
            continue
        covered.add(offset - base)
        if entry[1] != size:
            problems.append(f"{unit}: {name} is {size} bytes and registered as {entry[1]}")
    for offset in sorted(set(registered) - covered):
        problems.append(f"{registered[offset][2]} is registered at a place where no threadvar is")
    if problems:
        print("\n".join(problems), file=sys.stderr)
        sys.exit(1)
    kinds = [entry[0] for entry in registered.values()]
    if not moves or kinds.count("engine") < 500 or kinds.count("thread-owned") < 10:
        sys.exit(f"the program lists only {len(registered)} threadvars")
    print(f"Thread state: {len(registered)} threadvars registered, none missing "
          f"({kinds.count('engine')} engine, {kinds.count('pre-engine')} pre-engine, {kinds.count('thread-owned')} thread-owned, "
          f"{kinds.count('thread-scratch')} thread-scratch)")


if __name__ == "__main__":
    main()
