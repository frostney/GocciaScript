#!/usr/bin/env python3
"""Reads the [build] entries of lwpt.toml for the scripts and CI steps that need them, one line each.

Usage: lwpt-flags.py <entry name>       the compiler profile's and the entry's flags, for a script that runs fpc itself
       lwpt-flags.py --names <suffix>   the entries whose name ends in -<suffix>, for lwpt build
       lwpt-flags.py --engine-programs  the name and source of each engine program that `lwpt build` builds
"""

import pathlib
import sys
import tomllib


def main():
    arguments = sys.argv[1:]
    if len(arguments) != (2 if arguments[:1] == ["--names"] else 1):
        sys.exit(__doc__)
    manifest = pathlib.Path(__file__).resolve().parent.parent / "lwpt.toml"
    project = tomllib.loads(manifest.read_text(encoding="utf-8"))
    entries = project["build"]
    if arguments[0] == "--engine-programs":
        lines = [f"{name} {entry['source']}" for name, entry in entries.items()
                 if entry.get("default", True) and "--engine" in entry.get("postbuild", {}).get("finish", {}).get("args", [])]
    elif arguments[0] == "--names":
        lines = [name for name in entries if name.endswith("-" + arguments[1])]
    else:
        entry = entries.get(arguments[0], {})
        profile = entry.get("compiler", project["compiler"]["default"])
        lines = entry.get("flags") and project["compiler"]["profiles"][profile]["args"] + entry["flags"]
    if not lines:
        sys.exit(f"lwpt.toml has nothing for {' '.join(arguments)}")
    print("\n".join(lines))


if __name__ == "__main__":
    main()
