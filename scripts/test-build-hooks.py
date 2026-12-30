#!/usr/bin/env python3
"""Exercises the hooks lwpt.toml runs (scripts/hooks, scripts/generate-preludes.pas) in a disposable directory.

Run on a Unix host with fpc: python3 scripts/test-build-hooks.py
"""

import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import tomllib

REPO = Path(__file__).resolve().parents[1]
FPC = shutil.which("fpc")
if not FPC:
    raise SystemExit("fpc is required")


def script(path, body):
    path.write_text(f"#!{sys.executable}\n{body}")
    path.chmod(0o755)
    return path


# The committed include has the package's version (docs/build-system.md): the release pull request changes both.
committed = (REPO / "source/generated/Goccia.Version.Generated.inc").read_text()
package = re.search(r'^version = "([^"]+)"$', (REPO / "lwpt.toml").read_text(), re.M).group(1)
assert f"BAKED_VERSION = '{package}';" in committed, f"lwpt.toml has version {package}, the committed include\n{committed}"

with tempfile.TemporaryDirectory(prefix="goccia-hooks-") as directory:
    root = Path(directory)
    tools = root / "tools"
    tools.mkdir()

    def compiled(source):
        # a copy, as fpc does not read past the #! line that instantfpc skips; its units' paths are the repository's
        copy = tools / Path(source).name
        copy.write_text((REPO / source).read_text().replace("#!/", "//#!/", 1).replace("in 'source/", f"in '{REPO}/source/"))
        result = subprocess.run([FPC, "-Fusource/shared", "-Fisource/shared", f"-FU{tools}", f"-FE{tools}", str(copy)],
                                cwd=REPO, capture_output=True, text=True)
        assert result.returncode == 0, result.stdout + result.stderr
        return copy.with_suffix("")

    def run(tool, *arguments, success=True, **variables):
        result = subprocess.run([str(tool), *map(str, arguments)], cwd=root, capture_output=True, text=True,
                                timeout=60, env=dict(os.environ, **{k: str(v) for k, v in variables.items()}))
        assert (result.returncode == 0) == success, (tool, arguments, result.returncode, result.stdout, result.stderr)
        return result

    # The version include: the version without a tag, "unknown" outside a repository, the date CI gives, and an
    # unchanged include that keeps its time, so that no unit compiles again for it.
    version = compiled("scripts/hooks/version-include.pas")
    include = root / "build/generated/Goccia.Version.Generated.inc"
    outside = {"GIT_CEILING_DIRECTORIES": root.parent, "GOCCIA_BUILD_DATE": "2026-02-28"}
    run(version, **outside)
    text = include.read_text()
    for line in ("BAKED_VERSION = '0.0.0-dev'", "BAKED_COMMIT = 'unknown'", "BAKED_BUILD_DATE = '2026-02-28'"):
        assert line in text, text
    os.utime(include, (1, 1))
    run(version, **outside)
    assert include.stat().st_mtime == 1
    assert "2026-02-30" in run(version, success=False, **dict(outside, GOCCIA_BUILD_DATE="2026-02-30")).stderr
    if shutil.which("git"):
        def git(*arguments):
            subprocess.run(["git", "-c", "user.name=test", "-c", "user.email=test@example.invalid", "-c",
                            "commit.gpgsign=false", "-c", "tag.gpgsign=false", *arguments],
                           cwd=root, check=True, capture_output=True)
        git("init", "-q")
        git("commit", "-q", "--allow-empty", "-m", "first")
        git("tag", "1.2.3")
        run(version)
        assert "BAKED_VERSION = '1.2.3'" in include.read_text(), include.read_text()
        git("commit", "-q", "--allow-empty", "-m", "second")
        run(version)
        assert "BAKED_VERSION = '1.2.3-dev'" in include.read_text(), include.read_text()
        # what git writes to standard error is no part of the version
        run(version, GIT_TRACE="1")
        assert "BAKED_VERSION = '1.2.3-dev'" in include.read_text(), include.read_text()

    # A prelude is UTF-8 text, written as a Pascal constant that holds its UTF-16 code units: a delphiunicode program
    # compiles the constant to the same text.
    preludes = compiled("scripts/generate-preludes.pas")
    sources = root / "source/engine/prelude"
    shutil.copytree(REPO / "source/engine/prelude", sources)
    (root / "source/generated").mkdir()
    text = "// URL Standard \u00a74.5\r\nG.p = '\u00a7\u00e9\u20ac\U0001F600\\'';\n\n"
    (sources / "url.js").write_bytes(text.encode("utf-8"))
    run(preludes)
    run(preludes, "--check")
    probe = root / "PreludeProbe.pas"
    probe.write_text("program PreludeProbe;\n{$mode delphiunicode}{$H+}\n"
                     "{$I source/generated/Goccia.UrlPrelude.inc}\n"
                     "var I: Integer;\nbegin\n"
                     "  for I := 1 to Length(UrlSrc) do Write(Ord(UrlSrc[I]), ' ');\n"
                     "end.\n")
    subprocess.run([FPC, f"-FE{root}", f"-FU{root}", str(probe)], cwd=root, check=True, capture_output=True)
    units = [int(unit) for unit in run(root / "PreludeProbe").stdout.split()]
    encoded = (text.replace("\r\n", "\n").rstrip("\n") + "\n").encode("utf-16-le")
    expected = [int.from_bytes(encoded[at:at + 2], "little") for at in range(0, len(encoded), 2)]
    assert units == expected, (units, expected)
    (sources / "url.js").write_bytes(b"void 0;\n")
    assert "out of date" in run(preludes, "--check", success=False).stderr
    # Text that is not UTF-8 is refused with its file, line and column.
    (sources / "url.js").write_bytes(b"void 0;\n// \xa74.5\n")
    assert "source/engine/prelude/url.js(2,4) Error: not valid UTF-8" in run(preludes, success=False).stderr

    # The test262 corrections: every patch in name order, in a committed include that --check compares.
    corrections = compiled("scripts/hooks/test262-corrections.pas")
    patches = root / "scripts/test262-patches"
    patches.mkdir(parents=True)
    embedded = root / "source/generated/Goccia.Test262Corrections.inc"
    assert "out of date" in run(corrections, "--check", success=False).stderr and not embedded.exists()
    (patches / "b.patch").write_bytes(b"two\r\n")
    (patches / "a.patch").write_bytes(b"one\n")
    run(corrections)
    text = embedded.read_bytes()
    assert b"\r" not in text and text.index(b"'b25lCg=='),") < text.index(b"'dHdvDQo='));"), text
    os.utime(embedded, (1, 1))
    run(corrections)
    run(corrections, "--check")
    assert embedded.stat().st_mtime == 1
    (patches / "a.patch").unlink()
    assert "out of date" in run(corrections, "--check", success=False).stderr

    # The prelude snapshot, from a recorder that writes Goccia.Snapshot's magic number and then its entries.
    snapshot = compiled("scripts/hooks/prelude-snapshot.pas")
    recorded = root / "recorded.json"
    include = root / "build/snapshots/runner/Goccia.PreludeSnapshot.inc"
    recorder = script(root / "recorder", f"""
import json, os, pathlib, struct, sys
seen = [os.listdir({str(include.parent)!r}), os.path.dirname(os.environ['GOCCIA_SNAPSHOT_OUT'])]
pathlib.Path({str(recorded)!r}).write_text(json.dumps([sys.argv[1:], os.environ['GOCCIA_NO_SNAPSHOT'], seen]))
data = struct.pack('<I', 0x33533247)
for name in ['<goccia:vitest>'] + (['<goccia:sandbox>'] if '--sandbox' in sys.argv else []):
    data += struct.pack('<i', len(name)) + name.encode('utf-16-le') + struct.pack('<Qi', 0, 2) + b'ab'
pathlib.Path(os.environ['GOCCIA_SNAPSHOT_OUT']).write_bytes(data)
pathlib.Path(sys.argv[-1]).with_suffix('.gbc').write_bytes(b'as the bundler does')
""")
    required = ["--require=<goccia:sandbox>", "--require=<goccia:vitest>"]
    run(snapshot, recorder, include.parent, "--sandbox", *required)
    arguments, without_snapshot, seen = json.loads(recorded.read_text())
    assert arguments[0] == "--sandbox" and len(arguments) == 2 and without_snapshot == "1", arguments
    assert "GocciaPreludeSnapshotSize = " in include.read_text()
    assert [entry.name for entry in include.parent.iterdir()] == [include.name]
    os.utime(include, (1, 1))
    run(snapshot, recorder, include.parent, "--sandbox", *required)
    assert include.stat().st_mtime == 1
    # The directory never holds a file but the include: a program built beside this one, with the same snapshot, has every
    # file in it as an input, and lwpt refuses a build whose inputs change (#3770).
    for listed, beside in (seen, json.loads(recorded.read_text())[2]):
        assert set(listed) <= {include.name} and Path(beside).resolve() == include.parent.parent.resolve(), (listed, beside)
    assert [entry.name for entry in include.parent.parent.iterdir()] == [include.parent.name]
    shared = {}
    for name, entry in tomllib.loads((REPO / "lwpt.toml").read_text(encoding="utf-8"))["build"].items():
        # source/generated is an input of every entry, so what writes there runs before all of them, in [prebuild]
        assert set(entry.get("prebuild", {})) <= {"snapshot"}, (name, entry["prebuild"])
        if "snapshot" in entry.get("prebuild", {}):
            _, program, directory, *options = entry["prebuild"]["snapshot"]["args"]
            assert not any(directory in option for option in options), (name, "writes into its snapshot", options)
            # nor does the include change under a program: all that write it run one recorder with the same options
            assert shared.setdefault(directory, (program, options)) == (program, options), (name, shared[directory])
    assert len(shared) > 1
    # A prelude it must hold and does not stops the build (#2860), as does a recorder that fails.
    assert "has no <goccia:sandbox> entry" in run(snapshot, recorder, include.parent, *required, success=False).stderr
    failing = script(root / "failing", "import sys\nsys.exit(3)\n")
    assert "failed (exit 3)" in run(snapshot, failing, include.parent, success=False).stderr
    assert [entry.name for entry in include.parent.parent.iterdir()] == [include.parent.name]
    # Hooks of several programs start at once and make the same parent directories (#3035).
    for attempt in range(20):
        started = [subprocess.Popen([str(snapshot), str(recorder), f"race-{attempt}/snapshots/{number}"], cwd=root,
                                    stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
                   for number in range(8)]
        for process in started:
            output, _ = process.communicate(timeout=60)
            assert process.returncode == 0, output

    # A linked WebAssembly module goes through wasm-opt in a release build.
    finish = compiled("scripts/hooks/finish-program.pas")
    module = root / "module"
    module.write_bytes(b"linked")
    optimized = root / "wasm-opt.json"
    optimizer = script(root / "wasm-opt", f"""
import json, pathlib, sys
pathlib.Path({str(optimized)!r}).write_text(json.dumps(sys.argv[1:]))
pathlib.Path(sys.argv[sys.argv.index('-o') + 1]).write_bytes(b'optimized')
""")
    wasm = {"LWPT_BUILD_OUTPUT": module, "LWPT_BUILD_TARGET_ARCHITECTURE": "wasm32",
            "LWPT_BUILD_TARGET_OS": "wasip1", "LWPT_BUILD_MODE": "release", "LWPT_BUILD_OBJECT_DIR": root}
    run(finish, "--engine", GOCCIA_WASM_OPT="0", **wasm)
    run(finish, "--engine", GOCCIA_WASM_OPT=optimizer, **dict(wasm, LWPT_BUILD_MODE="dev"))
    assert module.read_bytes() == b"linked" and not optimized.exists()
    for missing, path in (("1", str(root / "empty")), (str(root / "missing"), os.environ["PATH"])):
        result = run(finish, "--engine", success=False, GOCCIA_WASM_OPT=missing, PATH=path, **wasm)
        assert "wasm-opt" in result.stderr, result.stderr
    run(finish, "--engine", GOCCIA_WASM_OPT=optimizer, **wasm)
    arguments = json.loads(optimized.read_text())
    for argument in ("-O3", "--one-caller-inline-max-function-size=100", "--strip-target-features"):
        assert argument in arguments, arguments
    assert module.read_bytes() == b"optimized"
    refusing = script(root / "refusing", "import sys\nprint('synthetic failure', file=sys.stderr)\nsys.exit(1)\n")
    assert "synthetic failure" in run(finish, "--engine", success=False, GOCCIA_WASM_OPT=refusing, **wasm).stderr


    # The shared library: what it exports is what the header lists, its name has the interface's number, and its code
    # needs no change when it is loaded. An ELF library from the C compiler stands in for it.
    if sys.platform == "linux" and shutil.which("cc"):
        library = compiled("scripts/hooks/finish-library.pas")
        (root / "source/library").mkdir(parents=True)
        (root / "source/library/goccia.h").write_text(
            "#define GOCCIA_INTERFACE_VERSION 3\n#define GOCCIA_FUNCTIONS(X) \\\n  X(goccia_one) \\\n  X(goccia_two)\n")
        linked = root / "linked.so"

        def finish(source, *flags, name="libgoccia.so.3", **expected):
            subprocess.run(["cc", "-shared", "-nostdlib", "-x", "c", "-", "-o", str(linked), *flags], input=source,
                           text=True, check=True, capture_output=True)
            return run(library, LWPT_BUILD_OUTPUT=linked, LWPT_BUILD_PUBLIC_OUTPUT=root / name, **expected)
        both = "int goccia_one(void) { return 1; } int goccia_two(void) { return 2; }"
        assert "exports the 2 functions" in finish(both, "-fPIC").stdout
        assert "does not export: goccia_two" in finish("int goccia_one(void) { return 1; }", "-fPIC", success=False).stderr
        assert "does not list: other" in finish(both + " int other(void) { return 3; }", "-fPIC", success=False).stderr
        assert "set interface-version" in finish(both, "-fPIC", name="libgoccia.so.2", success=False).stderr
        if os.uname().machine == "x86_64":
            fixed = "static int number; int *goccia_one(void) { return &number; } int goccia_two(void) { return 2; }"
            flags = ("-fno-pic", "-mcmodel=large", "-Wl,-z,notext")
            assert "text relocations" in finish(fixed, *flags, success=False).stderr

print("the build hooks behave as expected")
