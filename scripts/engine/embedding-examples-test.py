#!/usr/bin/env python3
"""Compiles and runs the complete programs of docs/embedding.md and docs/late-modules.md: every
```pascal block that starts with `program`. One that a ```text block follows has to print exactly that. The other blocks
are fragments, which this leaves alone. examples/embedding/Steps.pas has to print what its counterparts in other languages
do.

Usage: embedding-examples-test.py <name in lwpt.toml's [build]>
They are compiled through unit-fpc.sh with the engine's units and flags of that program (engine). The lwpt.toml of
docs/embedding.md builds the page's Hello as a project of its own, which depends on this checkout."""

import pathlib
import re
import subprocess
import sys
import tempfile

ROOT = pathlib.Path(__file__).resolve().parents[2]
DOCS = ROOT / "docs"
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


def consumer(scratch, page):
    """the page's lwpt.toml and its program Hello as a project: what fails, or None"""
    manifests = [block.group(2) for block in BLOCK.finditer(page) if block.group(1) == "toml" and "[dependencies]" in block.group(2)]
    if len(manifests) != 1:
        return f"embedding.md has {len(manifests)} lwpt.toml blocks with [dependencies], not 1"
    manifest, replaced = re.subn(r'source = "frostney/GocciaScript", version = "[^"]+"', f'source = "{ROOT.as_posix()}"', manifests[0])
    if replaced != 1:
        return "embedding.md's lwpt.toml does not depend on frostney/GocciaScript"
    project = pathlib.Path(scratch) / "hello"
    (project / "source").mkdir(parents=True)
    (project / "lwpt.toml").write_text(manifest, encoding="utf-8")
    (project / "source/Hello.pas").write_text(programs(page)["Hello"][0], encoding="utf-8")
    for command in (["lwpt", "install"], ["lwpt", "build", "--mode", "release"], ["build/hello"]):
        ran = subprocess.run(command, capture_output=True, text=True, timeout=600, cwd=project)
        if ran.returncode != 0:
            return f"{' '.join(command)}: exit {ran.returncode}\n{ran.stdout}{ran.stderr}"
    if ran.stdout != "hello from GocciaScript\n":
        return f"build/hello printed\n{ran.stdout}"
    if not (project / "build/snapshots/hello/Goccia.PreludeSnapshot.inc").exists():
        return "the build made no prelude snapshot"
    return None


def main():
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    found = {}
    for page, expected in EXPECTED.items():
        here = programs((DOCS / page).read_text(encoding="utf-8"))
        if set(here) != expected:
            sys.exit(f"{page} has the programs {sorted(here)}, not {sorted(expected)}")
        found.update(here)
    found["Steps"] = tuple((ROOT / path).read_text(encoding="utf-8")
                           for path in ("examples/embedding/Steps.pas", "scripts/library/languages/steps.txt"))
    failed = False
    with tempfile.TemporaryDirectory() as scratch:
        for name, (source, printed) in found.items():
            path = pathlib.Path(scratch) / f"{name}.pas"
            path.write_text(source, encoding="utf-8")
            compiled = subprocess.run(
                [str(ROOT / "scripts/engine/unit-fpc.sh"), sys.argv[1], f"-o{scratch}/{name}.out", str(path)],
                capture_output=True, text=True, timeout=300, cwd=ROOT)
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
        problem = consumer(scratch, (DOCS / "embedding.md").read_text(encoding="utf-8"))
        if problem:
            print(f"the project of embedding.md: {problem}")
            failed = True
        else:
            print("the project of embedding.md: installed, built and ran")
    if failed:
        sys.exit(1)
    print("Embedding examples: passed")


if __name__ == "__main__":
    main()
