#!/usr/bin/env python3
"""Compiles and runs the complete programs of docs/embedding.md and docs/late-modules.md: every
```pascal block that starts with `program`. One that a ```text block follows has to print exactly that. The other blocks
are fragments, which this leaves alone.

Usage: embedding-examples-test.py <unit directory> [<fpc>]
The unit directory holds the engine's compiled units (build/compiled/targets/engine)."""

import pathlib
import re
import subprocess
import sys
import tempfile

DOCS = pathlib.Path(__file__).resolve().parents[2] / "docs"
BLOCK = re.compile(r"^```(\w+)\n(.*?)^```$", re.M | re.S)
# a page that lost its programs, or whose fences changed, would otherwise pass with nothing compiled
EXPECTED = {"embedding.md": {"Hello", "Order", "Counter"}, "late-modules.md": {"Pages"}}


def programs(text):
    """name -> (source, printed text or None); the text has to follow with at most one line between"""
    found = {}
    blocks = list(BLOCK.finditer(text))
    for at, block in enumerate(blocks):
        name = re.match(r"program (\w+);", block.group(2))
        if block.group(1) != "pascal" or not name:
            continue
        printed = None
        if at + 1 < len(blocks) and blocks[at + 1].group(1) == "text":
            between = text[block.end() : blocks[at + 1].start()]
            if len(between.split("\n\n")) <= 3 and "#" not in between:
                printed = blocks[at + 1].group(2)
        found[name.group(1)] = (block.group(2), printed)
    return found


def main():
    if len(sys.argv) not in (2, 3):
        sys.exit(__doc__)
    units = sys.argv[1]
    fpc = sys.argv[2] if len(sys.argv) == 3 else "fpc"
    found = {}
    for page, expected in EXPECTED.items():
        here = programs((DOCS / page).read_text(encoding="utf-8"))
        if set(here) != expected:
            sys.exit(f"{page} has the programs {sorted(here)}, not {sorted(expected)}")
        found.update(here)
    failed = False
    with tempfile.TemporaryDirectory() as scratch:
        for name, (source, printed) in found.items():
            path = pathlib.Path(scratch) / f"{name}.pas"
            path.write_text(source, encoding="utf-8")
            compiled = subprocess.run(
                [fpc, "-vw-n-h-i-l-d-u-t-p-c-x-", f"-Fu{units}", f"-FU{scratch}", f"-o{scratch}/{name}.out", str(path)],
                capture_output=True, text=True, timeout=300)
            if compiled.returncode != 0:
                print(f"{name}: does not compile\n{compiled.stdout}{compiled.stderr}")
                failed = True
                continue
            ran = subprocess.run([f"{scratch}/{name}.out"], capture_output=True, text=True, timeout=60)
            if ran.returncode != 0 or (printed is not None and ran.stdout != printed):
                print(f"{name}: exit {ran.returncode}, printed\n{ran.stdout}{ran.stderr}instead of\n{printed}")
                failed = True
                continue
            print(f"{name}: compiled and ran" + (", and printed what the page says" if printed is not None else ""))
    if failed:
        sys.exit(1)
    print("Embedding examples: passed")


if __name__ == "__main__":
    main()
