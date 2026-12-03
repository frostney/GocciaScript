#!/usr/bin/env python3
"""Exercise check-glibc-floor.sh on ELF files the host's C compiler links.

On an x86-64 host whose glibc is 2.35 or later, a program that calls hypot
binds hypot@GLIBC_2.35 (glibc 2.35 versioned hypot anew), which is what the
released linux-x64 binaries did (#2574); one that calls only puts needs
GLIBC_2.34 at most. The tests are skipped where those do not hold."""

import os
from pathlib import Path
import platform
import shutil
import subprocess
import tempfile
import unittest

SCRIPT = Path(__file__).with_name("check-glibc-floor.sh")

HYPOT = r'''#include <math.h>
#include <stdio.h>
#include <stdlib.h>
int main(int argc, char **argv) { printf("%g\n", hypot(atof(argv[0]), argc)); return 0; }
'''
PUTS = r'''#include <stdio.h>
int main(void) { puts("hello"); return 0; }
'''


def host_glibc():
    """The host glibc's version as a tuple, or None when it is not glibc."""
    name, version = platform.libc_ver()
    if name != "glibc" or not version:
        return None
    return tuple(int(part) for part in version.split("."))


def check(target, *paths, env=None):
    return subprocess.run(["bash", str(SCRIPT), target, *map(str, paths)],
                          capture_output=True, text=True, env=env)


@unittest.skipUnless(platform.machine() == "x86_64" and shutil.which("cc")
                     and shutil.which("readelf") and (host_glibc() or (0,)) >= (2, 35),
                     "needs an x86-64 host with glibc 2.35 or later, cc and readelf")
class CheckGlibcFloor(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.dir = Path(self.temp.name)

    def tearDown(self):
        self.temp.cleanup()

    def link(self, name, source, *libs):
        c = self.dir / f"{name}.c"
        c.write_text(source)
        out = self.dir / "bin" / name
        out.parent.mkdir(exist_ok=True)
        subprocess.run(["cc", "-O0", "-o", str(out), str(c), *libs], check=True)
        c.unlink()
        return out

    def test_a_binary_that_needs_glibc_2_35_fails_the_linux_x64_limit(self):
        binary = self.link("hypot", HYPOT, "-lm")
        result = check("x86_64-linux", binary)
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn("needs glibc 2.35, newer than x86_64-linux's limit of 2.34", result.stdout)
        self.assertIn("hypot@GLIBC_2.35", result.stdout)

    def test_a_binary_within_the_limit_passes(self):
        binary = self.link("puts", PUTS)
        result = check("x86_64-linux", binary)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("the limit for x86_64-linux is 2.34", result.stdout)

    def test_a_directory_fails_when_any_binary_in_it_needs_more(self):
        self.link("puts", PUTS)
        self.link("hypot", HYPOT, "-lm")
        (self.dir / "bin" / "notes.txt").write_text("not an ELF file")
        result = check("x86_64-linux", self.dir / "bin")
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn("puts: needs glibc", result.stdout)
        self.assertIn("hypot needs glibc 2.35", result.stdout)
        self.assertNotIn("notes.txt", result.stdout)

    def test_each_target_has_its_own_limit(self):
        # __libc_start_main@GLIBC_2.34 is over linux-arm64's 2.17
        binary = self.link("puts", PUTS)
        result = check("aarch64-linux", binary)
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn("newer than aarch64-linux's limit of 2.17", result.stdout)

    def test_a_binary_readelf_cannot_read_fails(self):
        # a binary that needs glibc 2.35, so a failure read as "needs nothing" would pass it
        binary = self.link("hypot", HYPOT, "-lm")
        fake = self.dir / "fake-bin"
        fake.mkdir()
        (fake / "readelf").write_text("#!/bin/sh\nexit 42\n")
        (fake / "readelf").chmod(0o755)
        env = dict(os.environ, PATH=f"{fake}{os.pathsep}{os.environ['PATH']}")
        result = check("x86_64-linux", binary, env=env)
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn("readelf could not read the version needs", result.stdout)
        self.assertNotIn("needs glibc (none)", result.stdout)

    @unittest.skipIf(os.geteuid() == 0, "root reads a directory whatever its mode")
    def test_a_directory_it_cannot_list_fails(self):
        self.link("puts", PUTS)
        hidden = self.dir / "bin" / "hidden"
        hidden.mkdir()
        self.link("hypot", HYPOT, "-lm").rename(hidden / "hypot")
        hidden.chmod(0)
        try:
            result = check("x86_64-linux", self.dir / "bin")
        finally:
            hidden.chmod(0o755)
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn("Could not list every file below", result.stdout)

    def test_no_elf_file_is_an_error(self):
        (self.dir / "notes.txt").write_text("not an ELF file")
        result = check("x86_64-linux", self.dir)
        self.assertEqual(result.returncode, 1)
        self.assertIn("No ELF file found", result.stdout)

    def test_an_unknown_target_is_a_usage_error(self):
        result = check("x86_64-win64", self.dir)
        self.assertEqual(result.returncode, 2)


if __name__ == "__main__":
    unittest.main()
