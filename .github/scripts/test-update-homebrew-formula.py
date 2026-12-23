#!/usr/bin/env python3
"""Exercise update-homebrew-formula.py on a small formula and small archives."""

import hashlib
import io
from pathlib import Path
import subprocess
import sys
import tarfile
import tempfile
import unittest
import zipfile

SCRIPT = Path(__file__).with_name("update-homebrew-formula.py")
PLATFORMS = ["macos-arm64.zip", "macos-x64.zip", "linux-arm64.tar.gz", "linux-x64.tar.gz"]
RELEASES = "https://github.com/frostney/GocciaScript/releases/download"


def formula(version, digest, names):
    archives = "".join(
        f"    on_{platform.split('.')[0].replace('-', '_')} do\n"
        f'      url "{RELEASES}/{version}/gocciascript-{version}-{platform}"\n'
        f'      sha256 "{digest(platform)}"\n    end\n' for platform in PLATFORMS)
    listed = "".join(f"      {name}\n" for name in names)
    return (f"class Gocciascript < Formula\n{archives}"
            f"    executables = %w[\n{listed}    ]\nend\n")


class UpdateHomebrewFormula(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.dir = Path(temp.name)
        self.formula = self.dir / "gocciascript.rb"
        self.old = formula("0.9.0", lambda _: "0" * 64, ["GocciaGone", "GocciaRunner"])
        self.formula.write_text(self.old)

    def archive(self, version, platform, names):
        path = self.dir / f"gocciascript-{version}-{platform}"
        root = f"gocciascript-{version}-{platform.split('.')[0]}"
        files = [f"{root}/{name}" for name in names]
        # Neither a file that is no program, one below the top level nor a
        # directory counts.
        files += [f"{root}/README.md", f"{root}/GocciaDirectory/GocciaNested"]
        directories = [root, f"{root}/GocciaDirectory", f"{root}/GocciaEmpty"]
        if platform.endswith(".zip"):
            with zipfile.ZipFile(path, "w") as opened:
                for name in directories:
                    opened.writestr(f"{name}/", "")
                for name in files:
                    opened.writestr(name, name)
        else:
            with tarfile.open(path, "w:gz") as opened:
                for name in directories:
                    info = tarfile.TarInfo(name)
                    info.type = tarfile.DIRTYPE
                    opened.addfile(info)
                for name in files:
                    info = tarfile.TarInfo(name)
                    info.size = len(name)
                    opened.addfile(info, io.BytesIO(name.encode()))
        return path

    def release(self, version, names):
        for platform in PLATFORMS:
            self.archive(version, platform, names)

    def run_script(self, version):
        return subprocess.run([sys.executable, str(SCRIPT), str(self.formula), version,
                               str(self.dir)], capture_output=True, text=True)

    def test_sets_versions_checksums_and_programs(self):
        self.release("0.10.0", ["GocciaRunner", "GocciaFuzzHarness", "GocciaAdded"])
        result = self.run_script("0.10.0")
        self.assertEqual(result.returncode, 0, result.stderr)

        def digest(platform):
            archive = self.dir / f"gocciascript-0.10.0-{platform}"
            return hashlib.sha256(archive.read_bytes()).hexdigest()
        updated = formula("0.10.0", digest, ["GocciaAdded", "GocciaRunner"])
        self.assertEqual(self.formula.read_text(), updated)

        self.assertIn("already at 0.10.0", self.run_script("0.10.0").stdout)
        self.assertEqual(self.formula.read_text(), updated)

    def test_refuses_what_it_cannot_update(self):
        cases = {
            "no such archive": lambda: (self.dir / "gocciascript-0.10.0-macos-x64.zip").unlink(),
            "different programs": lambda: self.archive("0.10.0", "linux-x64.tar.gz", ["GocciaREPL"]),
            "macos-x64.zip holds no program": lambda: self.archive(
                "0.10.0", "macos-x64.zip", ["GocciaFuzzHarness"]),
            "expected one": lambda: self.formula.write_text(self.old.replace("%w[", "[")),
            "four release archives": lambda: self.formula.write_text(
                self.old.replace("macos-x64", "macos-arm64")),
        }
        for message, spoil in cases.items():
            with self.subTest(message):
                self.formula.write_text(self.old)
                self.release("0.10.0", ["GocciaRunner"])
                spoil()
                before = self.formula.read_text()
                result = self.run_script("0.10.0")
                self.assertNotEqual(result.returncode, 0)
                self.assertIn(message, result.stderr)
                self.assertEqual(self.formula.read_text(), before)


if __name__ == "__main__":
    unittest.main()
