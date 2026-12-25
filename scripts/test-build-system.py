#!/usr/bin/env python3
"""Exercise build.pas against real FPC programs in a disposable checkout.

Run on a Unix FPC host: python3 scripts/test-build-system.py
The compiler wrapper records process lifetimes, then invokes the real compiler.
"""
import json
import os
import resource
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import tempfile

REPO = Path(__file__).resolve().parents[1]
FPC = shutil.which("fpc")
if not FPC:
    raise SystemExit("fpc is required")

with tempfile.TemporaryDirectory(prefix="goccia-build-check-") as directory:
    root = Path(directory)
    tool_source = root / "build-tool.pas"
    tool_source.write_text((REPO / "build.pas").read_text().replace("#!/", "//#!/", 1))
    subprocess.run([FPC, "-Fu./source/shared", f"-FU{root}", f"-FE{root}",
                    str(tool_source)], cwd=REPO, check=True, capture_output=True)
    tool = root / "build-tool"
    for folder in ("source/shared", "source/units", "source/app", "trace", "bin"):
        (root / folder).mkdir(parents=True, exist_ok=True)
    (root / "config.cfg").write_text("-FEbuild\n-FUbuild/compiled\n")
    for name in ("Alpha", "Beta", "Other"):
        (root / f"source/shared/{name}.Test.pas").write_text(
            f"program {name}; begin WriteLn('ran {name}'); end.\n")
    wrapper = root / "bin/fpc"
    # build.pas asks fpc for its target (-iTP -iTO) before every compile and
    # for its identity (-iWD) to stamp each unit directory; only compiles are
    # traced and delayed.
    wrapper.write_text("#!/usr/bin/env python3\n" +
        "import json, os, pathlib, subprocess, sys, time\n" +
        "if sys.argv[1:] == ['-iV'] and os.environ.get('GOCCIA_BUILD_CHECK_FPC_VERSION'):\n" +
        "    print(os.environ['GOCCIA_BUILD_CHECK_FPC_VERSION']); sys.exit(0)\n" +
        "if '-Pwasm32' in sys.argv[1:] and '-iTP' in sys.argv[1:]:\n" +
        "    print('wasm32 wasip1'); sys.exit(0)\n" +
        f"if any(a.startswith('-i') for a in sys.argv[1:]): os.execv({FPC!r}, [{FPC!r}] + sys.argv[1:])\n" +
        f"trace = pathlib.Path({str(root / 'trace')!r}) / str(os.getpid())\n" +
        "start = time.monotonic()\n" +
        "time.sleep(float(os.environ.get('GOCCIA_BUILD_CHECK_DELAY', '0')))\n" +
        f"result = subprocess.run([{FPC!r}] + sys.argv[1:])\n" +
        "trace.write_text(json.dumps({'start': start, 'end': time.monotonic(), 'args': sys.argv[1:]}))\n" +
        "sys.exit(result.returncode)\n")
    wrapper.chmod(0o755)
    # No fpc-toolchain build of the host's is found: the root is empty.
    env = dict(os.environ, PATH=str(root / "bin") + os.pathsep + os.environ["PATH"],
               FPC_TOOLCHAIN_ROOT=str(root / "no-toolchains"))

    def run(*args, success=True):
        result = subprocess.run([str(tool), *args], cwd=root, env=env,
                                capture_output=True, text=True, timeout=60)
        output = result.stdout + result.stderr
        assert (result.returncode == 0) == success, (args, result.returncode, output)
        return output

    def traces():
        return [json.loads(path.read_text()) for path in (root / "trace").iterdir()]

    def clear_trace():
        for path in (root / "trace").iterdir():
            path.unlink()

    output = run("tests", "--test=ALPHA.TEST.PAS", "--run-tests")
    assert "ran Alpha" in output and "ran Beta" not in output
    assert len(traces()) == 1
    clear_trace()
    # Hold each compile open so overlap does not depend on two trivial
    # compiles happening to coincide on a loaded host.
    env["GOCCIA_BUILD_CHECK_DELAY"] = "1"
    try:
        output = run("tests", "--test=alpha", "--test=beta", "--jobs=2", "--run-tests")
    finally:
        del env["GOCCIA_BUILD_CHECK_DELAY"]
    assert "ran Alpha" in output and "ran Beta" in output and "ran Other" not in output
    records = traces()
    assert len(records) == 2
    unit_dirs = [next(arg for arg in record["args"] if arg.startswith("-FU")) for record in records]
    assert len(set(unit_dirs)) == 2, unit_dirs
    if (os.cpu_count() or 1) >= 2:
        assert "jobs=2" in output, output
        assert max(r["start"] for r in records) < min(r["end"] for r in records), records
    clear_trace()
    run("tests", "--jobs=1")
    records = sorted(traces(), key=lambda record: record["start"])
    assert len(records) == 3
    assert all(a["end"] <= b["start"] for a, b in zip(records, records[1:]))

    clear_trace()
    output = run("tests", "--jobs=2147483647")
    jobs = int(output.split("jobs=", 1)[1].split(".", 1)[0])
    assert 1 <= jobs <= min(3, os.cpu_count() or 1), output

    # Account CPU rather than wall time: a loaded CI host may take longer,
    # but waiting for a quiet compiler must not burn a core for two seconds.
    before = resource.getrusage(resource.RUSAGE_CHILDREN)
    env["GOCCIA_BUILD_CHECK_DELAY"] = "2"
    try:
        run("tests", "--test=Alpha", "--jobs=1")
    finally:
        del env["GOCCIA_BUILD_CHECK_DELAY"]
    after = resource.getrusage(resource.RUSAGE_CHILDREN)
    cpu = after.ru_utime + after.ru_stime - before.ru_utime - before.ru_stime
    assert cpu < 1, f"quiet compiler wait consumed {cpu:.2f}s CPU"

    # toolchain.lock pins a build: build.pas compiles with that build's own
    # driver when fpc-toolchain has it installed, whatever fpc is first on
    # PATH, and reads a release tag (-b1) as its build (+1).
    toolchains = root / "toolchains-root"
    pinned = toolchains / "toolchains/9.9.9+1/bin/fpc"
    pinned.parent.mkdir(parents=True)
    # It runs with -n and only its own fpc.cfg, as fpc-toolchain's front-end
    # runs it; the stub drops both before it runs the host's compiler.
    pinned_cfg = toolchains / "toolchains/9.9.9+1/etc/fpc.cfg"
    pinned.write_text("#!/usr/bin/env python3\nimport os, pathlib, sys\n" +
        f"assert sys.argv[1:3] == ['-n', '@' + {str(pinned_cfg)!r}], sys.argv\n" +
        f"pathlib.Path({str(root / 'pinned-ran')!r}).touch()\n" +
        f"os.execv({FPC!r}, [{FPC!r}] + sys.argv[3:])\n")
    pinned.chmod(0o755)
    lock = root / "toolchain.lock"
    lock.write_text("# a comment = not the identity\nrepo = frostney/fpc-toolchain\nidentity = 9.9.9-b1\n")
    env["FPC_TOOLCHAIN_ROOT"] = str(toolchains)
    clear_trace()
    output = run("tests", "--test=Alpha", "--run-tests")
    assert "Compiler: FPC " in output and f"({pinned})" in output, output
    assert (root / "pinned-ran").exists() and not traces(), output
    assert "not installed" not in output, output
    # Each unit directory records that command for the scripts that compile
    # against its units (scripts/engine/unit-fpc.sh).
    recorded = (root / "build/compiled/tests/source/shared/Alpha.Test-dev/compiler-command.txt").read_text().splitlines()
    assert recorded == [str(pinned), "-n", f"@{pinned_cfg}"], recorded
    # A pinned build that is not installed leaves the fpc on PATH building,
    # with a line that says how to install the pinned one.
    lock.write_text("identity = 9.9.9+2\n")
    output = run("tests", "--test=Alpha", "--run-tests")
    assert "(fpc)" in output and traces(), output
    assert f"pins FPC 9.9.9+2, which is not installed in {toolchains}" in output, output
    assert "install.sh --lock toolchain.lock" in output, output
    recorded = (root / "build/compiled/tests/source/shared/Alpha.Test-dev/compiler-command.txt").read_text().splitlines()
    assert recorded == ["fpc"], recorded
    lock.unlink()
    env["FPC_TOOLCHAIN_ROOT"] = str(root / "no-toolchains")

    # A build in the other mode compiles the units again: FPC does not for new options, so a development build after a
    # production one would test units without its checks.
    (root / "source/shared/Mode.pas").write_text(
        "unit Mode; interface const Name = {$IFOPT R+}'checked'{$ELSE}'unchecked'{$ENDIF}; implementation end.\n")
    (root / "source/shared/Mode.Test.pas").write_text(
        "program ModeTest; uses Mode; begin WriteLn('mode ', Name); end.\n")
    for option, name in (("--prod", "unchecked"), ("--dev", "checked"), ("--prod", "unchecked"), ("--dev", "checked")):
        output = run(option, "tests", "--test=Mode.Test", "--run-tests")
        assert f"mode {name}\n" in output, (option, output)
    (root / "source/shared/Mode.Test.pas").unlink()

    # Unselected targets, tests and legacy caches survive clean.
    sentinels = ["targets/runner", "targets/tomlcompliancerunner",
                 "tests/source/shared/Beta.Test", ""]
    for folder in sentinels:
        cache = root / "build/compiled" / folder
        cache.mkdir(parents=True, exist_ok=True)
        (cache / "keep.ppu").write_text("sentinel")
    # Clean removes the units of both modes, whichever mode it builds.
    selected = [root / f"build/compiled/{folder}/remove.ppu" for folder in (
        "tests/source/shared/Alpha.Test", "tests/source/shared/Alpha.Test-dev")]
    for unit in selected:
        unit.parent.mkdir(parents=True, exist_ok=True)
        unit.write_text("sentinel")
    run("--clean", "tests", "--test=Alpha")
    assert not any(unit.exists() for unit in selected)
    assert all((root / "build/compiled" / folder / "keep.ppu").exists() for folder in sentinels)
    # The TOML compliance runner is the one application build.pas compiles as
    # a plain FPC program; the other apps need the engine's preludes and snapshot.
    compliance = root / "source/app/compliance/GocciaTOMLComplianceRunner.dpr"
    compliance.parent.mkdir(parents=True, exist_ok=True)
    compliance.write_text("program App; begin end.\n")
    run("--clean", "tomlcompliancerunner")
    assert not (root / "build/compiled/targets/tomlcompliancerunner/keep.ppu").exists()
    assert (root / "build/compiled/targets/runner/keep.ppu").exists()
    # It, too, compiles its units again in the other mode.
    shutil.copy(root / "source/shared/Mode.pas", compliance.parent)
    compliance.write_text("program App; uses Mode; begin WriteLn('mode ', Name); end.\n")
    for option, name in (("--prod", "unchecked"), ("--dev", "checked")):
        run(option, "tomlcompliancerunner")
        output = subprocess.check_output([root / "build/GocciaTOMLComplianceRunner"], text=True)
        assert output == f"mode {name}\n", (option, output)
    # The old engine's stress and layout builds are gone with it.
    for option in ("--gc-stress", "--layout-probe"):
        output = run(option, "tomlcompliancerunner", success=False)
        assert "old engine" in output, output

    clear_trace()
    for args in [("--clean", "tests", "--test=absent"),
                 ("--clean", "tomlcompliancerunner", "--test=Alpha"),
                 ("tests", "--test="), ("tests", "--jobs=0"),
                 ("tests", "--jobs=invalid"), ("--clean", "unknown")]:
        run(*args, success=False)
    assert not traces()
    assert (root / "build/compiled/targets/runner/keep.ppu").exists()

    # Genuine compile failures are reported after active compilers finish.
    (root / "source/shared/Alpha.Test.pas").write_text("program Bad; begin invalid syntax end.\n")
    output = run("tests", "--jobs=2", "--run-tests", success=False)
    assert "Test build failed:" in output and "Running build" not in output
    assert "retrying once" not in output
    # A stale signature still retries once and propagates the second failure.
    (root / "source/shared/Alpha.Test.pas").write_text("program Bad; {$FATAL Internal error planted} begin end.\n")
    clear_trace()
    output = run("tests", "--test=Alpha", success=False)
    assert len(traces()) == 2 and output.count("retrying once") == 1
    # Running is optional, and a test failure is a build-tool failure.
    # Its stderr reaches the log, so the cause shows.
    (root / "source/shared/Alpha.Test.pas").write_text(
        "program Bad; begin WriteLn(StdErr, 'alpha wrote this to stderr'); Halt(7); end.\n")
    run("tests", "--test=Alpha")
    output = run("tests", "--test=Alpha", "--run-tests", success=False)
    assert "Test program failed:" in output and "alpha wrote this to stderr" in output, output
    # Each program runs with an empty temp folder of its own, which goes after
    # it; one that leaves anything there fails, and the output names it.
    outer_temp = root / "outer-temp"
    outer_temp.mkdir()
    saved_env = dict(env)
    env.update(TEMP=str(outer_temp), TMP=str(outer_temp), TMPDIR=str(outer_temp))
    (root / "source/shared/Alpha.Test.pas").write_text(
        "program Clean; uses SysUtils; var D: string; begin "
        "D := GetTempDir(False) + 'made'; CreateDir(D); WriteLn('temp ', D); RemoveDir(D); end.\n")
    output = run("tests", "--test=Alpha", "--run-tests")
    assert f"temp {outer_temp}{os.sep}goccia-ut-" in output, output
    assert not list(outer_temp.iterdir()), list(outer_temp.iterdir())
    (root / "source/shared/Alpha.Test.pas").write_text(
        "program Leaves; uses SysUtils; begin "
        "CreateDir(GetTempDir(False) + 'left-behind'); end.\n")
    output = run("tests", "--test=Alpha", "--run-tests", success=False)
    assert "left this in its temp folder: left-behind" in output, output
    assert "Test program failed:" in output and "Alpha.Test.pas" in output, output
    assert not list(outer_temp.iterdir()), list(outer_temp.iterdir())

    # scripts/run-unit-tests.sh, which CI runs, makes the same check on the
    # folder the program was given: the entry is found there, not in the temp
    # folder the script itself was started with.
    def run_script(success):
        result = subprocess.run(["bash", str(REPO / "scripts/run-unit-tests.sh"), "build/Alpha.Test"],
                                cwd=root, env=env, capture_output=True, text=True, timeout=60)
        output = result.stdout + result.stderr
        assert (result.returncode == 0) == success, (result.returncode, output)
        assert not list(outer_temp.iterdir()), list(outer_temp.iterdir())
        return output

    output = run_script(success=False)
    assert "build/Alpha.Test left 1 entries in its temp folder: ./left-behind" in output, output
    assert "1 unit test programs run; 0 failed; 1 left something in the temp folder" in output, output
    # A link whose target is gone is left behind as well: a listing that
    # reads each entry through its link would leave it out.
    (root / "source/shared/Alpha.Test.pas").write_text(
        "program LeavesLink; uses SysUtils, BaseUnix; var L: AnsiString; begin "
        "L := GetTempDir(False) + 'dangling'; fpSymlink(PAnsiChar('gone'), PAnsiChar(L)); end.\n")
    output = run("tests", "--test=Alpha", "--run-tests", success=False)
    assert "left this in its temp folder: dangling" in output, output
    assert not list(outer_temp.iterdir()), list(outer_temp.iterdir())
    output = run_script(success=False)
    assert "build/Alpha.Test left 1 entries in its temp folder: ./dangling" in output, output
    # A program that removes the folder it was given, or takes its permissions
    # away, leaves a folder that cannot be shown empty: both runners fail it.
    (root / "source/shared/Alpha.Test.pas").write_text(
        "program Removes; uses SysUtils; begin "
        "RemoveDir(ExcludeTrailingPathDelimiter(GetTempDir(False))); end.\n")
    output = run("tests", "--test=Alpha", "--run-tests", success=False)
    assert "removed its temp folder or took its permissions away" in output, output
    assert not list(outer_temp.iterdir()), list(outer_temp.iterdir())
    output = run_script(success=False)
    assert "build/Alpha.Test removed its temp folder or took its permissions away" in output, output
    # (root lists a directory whatever its mode, so there this case has nothing to show)
    if os.geteuid() != 0:
        (root / "source/shared/Alpha.Test.pas").write_text(
            "program Locks; uses SysUtils, BaseUnix; begin "
            "fpChmod(ExcludeTrailingPathDelimiter(GetTempDir(False)), 0); end.\n")
        output = run("tests", "--test=Alpha", "--run-tests", success=False)
        assert "removed its temp folder or took its permissions away" in output, output
        assert not list(outer_temp.iterdir()), list(outer_temp.iterdir())
        output = run_script(success=False)
        assert "build/Alpha.Test removed its temp folder or took its permissions away" in output, output
    # A program that exits with a status other than 0 fails the script's run
    # as well, with nothing left behind.
    (root / "source/shared/Alpha.Test.pas").write_text("program Fails; begin Halt(3); end.\n")
    run("tests", "--test=Alpha")
    output = run_script(success=False)
    assert "build/Alpha.Test exited with status 3" in output, output
    assert "1 unit test programs run; 1 failed; 0 left something in the temp folder" in output, output
    # The program gets the caller's whole environment, its last variable
    # included, with all three temp variables naming its own folder (a child
    # process that is not a Free Pascal program reads TMPDIR alone), and both
    # runners pass a clean program.
    env.pop("GOCCIA_BUILD_CHECK_LAST", None)
    env["GOCCIA_BUILD_CHECK_LAST"] = "reached"
    assert list(env)[-1] == "GOCCIA_BUILD_CHECK_LAST"
    (root / "source/shared/Alpha.Test.pas").write_text(
        "program Reads; uses SysUtils; begin "
        "WriteLn('last variable ', GetEnvironmentVariable('GOCCIA_BUILD_CHECK_LAST')); "
        "WriteLn('TEMP ', GetEnvironmentVariable('TEMP')); WriteLn('TMP ', GetEnvironmentVariable('TMP')); "
        "WriteLn('TMPDIR ', GetEnvironmentVariable('TMPDIR')); "
        "WriteLn('GOCCIA_UNIT_TEST_TEMP ', GetEnvironmentVariable('GOCCIA_UNIT_TEST_TEMP')); end.\n")
    output = run("tests", "--test=Alpha", "--run-tests")
    assert "last variable reached" in output, output
    for name in ("TEMP", "TMP", "TMPDIR", "GOCCIA_UNIT_TEST_TEMP"):
        assert f"{name} {outer_temp}{os.sep}goccia-ut-" in output, (name, output)
    output = run_script(success=True)
    for name in ("TEMP", "TMP", "TMPDIR", "GOCCIA_UNIT_TEST_TEMP"):
        assert f"{name} {outer_temp}{os.sep}goccia-ut." in output, (name, output)
    assert "1 unit test programs run; 0 failed; 0 left something in the temp folder" in output, output
    env.clear()
    env.update(saved_env)

    # A prelude is UTF-8 text: build.pas writes it as a Pascal constant that
    # holds its UTF-16 code units, which a delphiunicode program compiles to
    # the same text. The engine's sources are absent here, so the build fails
    # after the preludes are written; only the include and the refusal matter.
    # The engine targets first check for FPC 3.3.1, which the wrapper reports
    # here, so the check also runs on a host with FPC 3.2.
    env["GOCCIA_BUILD_CHECK_FPC_VERSION"] = "3.3.1"
    prelude_dir = root / "source/engine/prelude"
    shutil.copytree(REPO / "source/engine/prelude", prelude_dir)
    (root / "source/generated").mkdir()
    text = "// URL Standard \u00a74.5\r\nG.p = '\u00a7\u00e9\u20ac\U0001F600\\'';\n\n"
    (prelude_dir / "url.js").write_bytes(text.encode("utf-8"))
    clear_trace()
    output = run("engine", success=False)
    # Every prelude was written, so the build went on to compile the engine
    assert "Building build/engine/goccia" in output and traces(), output
    # Earlier builds wrote these includes into build/engine/gen, so a checkout
    # can still hold old ones there: the committed ones come first.
    includes = [arg for arg in traces()[0]["args"] if arg.startswith("-Fi")]
    gen = "-Fi" + os.path.join("build", "engine", "gen")
    assert includes.index("-Fisource/generated") < includes.index(gen), includes
    probe = root / "PreludeProbe.pas"
    probe.write_text("program PreludeProbe;\n{$mode delphiunicode}{$H+}\n"
                     "{$I source/generated/Goccia.UrlPrelude.inc}\n"
                     "var I: Integer;\nbegin\n"
                     "  for I := 1 to Length(UrlSrc) do Write(Ord(UrlSrc[I]), ' ');\n"
                     "end.\n")
    subprocess.run([FPC, f"-FE{root}", f"-FU{root}", str(probe)], cwd=root,
                   check=True, capture_output=True)
    units = subprocess.run(
        [str(root / "PreludeProbe")], check=True, capture_output=True, text=True).stdout.split()
    expected = text.replace("\r\n", "\n").rstrip("\n") + "\n"
    expected_units = [int.from_bytes(expected.encode("utf-16-le")[i:i + 2], "little")
                      for i in range(0, len(expected.encode("utf-16-le")), 2)]
    assert [int(unit) for unit in units] == expected_units, (units, expected_units)
    # Text that is not UTF-8 stops the build before any compile, with its
    # file, line and column on standard error only.
    (prelude_dir / "url.js").write_bytes(b"void 0;\n// \xa74.5\n")
    clear_trace()
    result = subprocess.run([str(tool), "engine"], cwd=root, env=env,
                            capture_output=True, text=True, timeout=60)
    refusal = "source/engine/prelude/url.js(2,4) Error: not valid UTF-8"
    assert result.returncode == 1, (result.returncode, result.stdout, result.stderr)
    assert refusal in result.stderr and refusal not in result.stdout, (result.stdout, result.stderr)
    assert not traces()
    del env["GOCCIA_BUILD_CHECK_FPC_VERSION"]

    # wasm32-wasip1 --prod builds validate GOCCIA_WASM_OPT up front, pass
    # wasm-ld compaction flags (plus target_features only when wasm-opt runs),
    # and clean up on wasm-opt failure without leaving an unoptimized artifact.
    (prelude_dir / "url.js").write_bytes(b"void 0;\n")
    (root / "source/app/GocciaRunner.dpr").write_text("program GocciaRunner; begin end.\n")
    wasm_env = dict(env,
                    GOCCIA_BUILD_CHECK_FPC_VERSION="3.3.1",
                    FPC_TARGET_CPU="wasm32",
                    FPC_TARGET_OS="wasip1")
    # Fake cross-compile mode in the fpc wrapper when -Pwasm32 is passed:
    # write a dummy output file instead of invoking real wasm32 cross-compile.
    wasm_wrapper = root / "bin/fpc"
    snap_args_file = root / "snapshot-args.json"
    # the stub host leaves the prelude this file names out of its snapshot
    no_entry_file = root / "no-entry"
    # Stub host binary: records its arguments and writes a snapshot (Goccia.Snapshot's magic number, then entries)
    # that names <goccia:vitest>, and <goccia:sandbox> under --sandbox.
    stub_host = (f"#!{sys.executable}\n"
        "import json, os, pathlib, struct, sys\n"
        f"pathlib.Path({str(snap_args_file)!r}).write_text(json.dumps(sys.argv[1:]))\n"
        "snap = struct.pack('<I', 0x33533247)\n"
        f"left_out = pathlib.Path({str(no_entry_file)!r})\n"
        "left_out = left_out.read_text() if left_out.exists() else ''\n"
        "names = ['<goccia:vitest>'] + (['<goccia:sandbox>'] if '--sandbox' in sys.argv[1:] else [])\n"
        "for name in names:\n"
        "    if name == left_out: continue\n"
        "    snap += struct.pack('<i', len(name)) + name.encode('utf-16-le') + struct.pack('<Qi', 0, 0)\n"
        "s = os.environ.get('GOCCIA_SNAPSHOT_OUT')\n"
        "if s: pathlib.Path(s).write_bytes(snap)\n")
    wasm_wrapper.write_text(f"#!{sys.executable}\n" +
        "import json, os, pathlib, subprocess, sys, time\n" +
        "if sys.argv[1:] == ['-iV'] and os.environ.get('GOCCIA_BUILD_CHECK_FPC_VERSION'):\n" +
        "    print(os.environ['GOCCIA_BUILD_CHECK_FPC_VERSION']); sys.exit(0)\n" +
        "if '-Pwasm32' in sys.argv[1:] and '-iTP' in sys.argv[1:]:\n" +
        "    print('wasm32 wasip1'); sys.exit(0)\n" +
        f"if any(a.startswith('-i') for a in sys.argv[1:]): os.execv({FPC!r}, [{FPC!r}] + sys.argv[1:])\n" +
        f"trace = pathlib.Path({str(root / 'trace')!r}) / f'{{os.getpid()}}-{{time.monotonic_ns()}}'\n" +
        "trace.write_text(json.dumps({'args': sys.argv[1:]}))\n" +
        "if '-Pwasm32' in sys.argv[1:]:\n" +
        "    out = next(a[2:] for a in sys.argv[1:] if a.startswith('-o'))\n" +
        "    pathlib.Path(out).parent.mkdir(parents=True, exist_ok=True)\n" +
        "    pathlib.Path(out).write_bytes(b'raw-wasm-bytes')\n" +
        "    sys.exit(0)\n" +
        "out = next((a[2:] for a in sys.argv[1:] if a.startswith('-o')), None)\n" +
        "if out and 'build/engine/host/' in out:\n" +
        "    p = pathlib.Path(out); p.parent.mkdir(parents=True, exist_ok=True)\n" +
        f"    p.write_text({stub_host!r})\n" +
        "    p.chmod(0o755); sys.exit(0)\n" +
        f"sys.exit(subprocess.run([{FPC!r}] + sys.argv[1:]).returncode)\n")
    wasm_wrapper.chmod(0o755)

    def run_wasm(*args, extra_env=None, success=True):
        run_env = dict(wasm_env, **(extra_env or {}))
        result = subprocess.run([str(tool), *args], cwd=root, env=run_env,
                                capture_output=True, text=True, timeout=60)
        output = result.stdout + result.stderr
        assert (result.returncode == 0) == success, (args, result.returncode, output)
        return output

    # 1. GOCCIA_WASM_OPT=1 with no wasm-opt on PATH fails before compiling.
    clear_trace()
    out = run_wasm("--prod", "runner",
                   extra_env={"GOCCIA_WASM_OPT": "1", "PATH": str(root / "bin")},
                   success=False)
    assert "GOCCIA_WASM_OPT requires wasm-opt" in out and not traces(), out

    # 2. Missing explicit path fails before compiling (does not search PATH).
    clear_trace()
    out = run_wasm("--prod", "runner",
                   extra_env={"GOCCIA_WASM_OPT": str(root / "no/such/wasm-opt")},
                   success=False)
    assert "GOCCIA_WASM_OPT requires wasm-opt" in out and not traces(), out

    # 3. GOCCIA_WASM_OPT=0 skips wasm-opt and omits target_features retention.
    clear_trace()
    out = run_wasm("--prod", "runner", extra_env={"GOCCIA_WASM_OPT": "0"})
    snap_args = json.loads(snap_args_file.read_text())
    assert "--sandbox" in snap_args, snap_args
    wasm_args = [r["args"] for r in traces() if "-Pwasm32" in r["args"]][0]
    assert "-k--compress-relocations" in wasm_args and "-k-O2" in wasm_args, wasm_args
    assert "-k--keep-section=target_features" not in wasm_args, wasm_args
    assert (root / "build/GocciaRunner").read_bytes() == b"raw-wasm-bytes"

    # 3b. A runner snapshot without a prelude it must hold stops the build before the target is compiled (#2860).
    for missing in ("<goccia:sandbox>", "<goccia:vitest>"):
        clear_trace()
        no_entry_file.write_text(missing)
        out = run_wasm("--prod", "runner", extra_env={"GOCCIA_WASM_OPT": "0"}, success=False)
        no_entry_file.unlink()
        assert f"holds no {missing} entry" in out, out
        assert not [r for r in traces() if "-Pwasm32" in r["args"]], traces()

    # 4. Working wasm-opt keeps target_features, runs with capped single-caller
    #    inlining, and replaces the linked output cleanly.
    opt_log = root / "wasm-opt-args.json"
    stub_ok = root / "wasm-opt-ok"
    stub_ok.write_text(f"#!{sys.executable}\nimport json, pathlib, sys\n"
        f"pathlib.Path({str(opt_log)!r}).write_text(json.dumps(sys.argv[1:]))\n"
        "o = sys.argv[sys.argv.index('-o') + 1]\n"
        "pathlib.Path(o).write_bytes(b'opt-wasm')\n")
    stub_ok.chmod(0o755)
    clear_trace()
    out = run_wasm("--prod", "runner", extra_env={"GOCCIA_WASM_OPT": str(stub_ok)})
    wasm_args = [r["args"] for r in traces() if "-Pwasm32" in r["args"]][0]
    assert "-k--keep-section=target_features" in wasm_args, wasm_args
    opt_args = json.loads(opt_log.read_text())
    assert "-O3" in opt_args and "--one-caller-inline-max-function-size=100" in opt_args, opt_args
    assert "--strip-target-features" in opt_args, opt_args
    assert (root / "build/GocciaRunner").read_bytes() == b"opt-wasm"
    assert not (root / "build/GocciaRunner.wasm-opt.tmp").exists()

    # 5. Failing wasm-opt deletes both temp and unoptimized output and prints
    #    no stale-FPC hint even if wasm-opt reports "internal error".
    stub_fail = root / "wasm-opt-fail"
    stub_fail.write_text(f"#!{sys.executable}\nimport sys\n"
        "print('internal error: synthetic failure', file=sys.stderr)\nsys.exit(1)\n")
    stub_fail.chmod(0o755)
    clear_trace()
    out = run_wasm("--prod", "runner",
                   extra_env={"GOCCIA_WASM_OPT": str(stub_fail)},
                   success=False)
    assert "wasm-opt failed for build/GocciaRunner" in out, out
    assert "stale FPC build state" not in out, out
    assert not (root / "build/GocciaRunner").exists()
    assert not (root / "build/GocciaRunner.wasm-opt.tmp").exists()

    # Several build.pas runs start at once in a checkout with no build/compiled yet, each into a unit directory of its
    # own under parents none of them has made, as CI's two compiles of the applications do (#3035). SysUtils's
    # ForceDirectories gave up at a parent another run made first, so the run's unit directory was never made and
    # writing its compiler stamp stopped it with EFOpenError: 41 of 320 runs (40 rounds of 8) before the fix.
    RACE_ROUNDS, RACE_RUNS = 10, 8
    for race_round in range(RACE_ROUNDS):
        race_root = root / f"race-{race_round}"
        for folder in ("source/shared", "source/units", "source/app"):
            (race_root / folder).mkdir(parents=True)
        (race_root / "config.cfg").write_text("-FEbuild\n-FUbuild/compiled\n")
        for run_index in range(RACE_RUNS):
            (race_root / f"source/shared/Race{run_index}.Test.pas").write_text(
                f"program Race{run_index}; begin end.\n")
        launches = []
        try:
            for run_index in range(RACE_RUNS):
                # its own process group, so cleanup also reaches the compiler it started
                launches.append(subprocess.Popen(
                    [str(tool), "tests", f"--test=Race{run_index}"], cwd=race_root, env=env,
                    stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, start_new_session=True))
            outputs = [launch.communicate(timeout=120)[0] for launch in launches]
        finally:
            # a launch, wait or timeout that failed leaves no run writing into the fixture while it is removed
            for launch in launches:
                try:
                    os.killpg(launch.pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
                launch.wait()
        for run_index, (launch, output) in enumerate(zip(launches, outputs)):
            assert launch.returncode == 0, (race_round, run_index, output)
            assert (race_root / f"build/compiled/tests/source/shared/Race{run_index}.Test-dev/compiler-identity.txt"
                    ).exists(), (race_round, run_index, output)
        shutil.rmtree(race_root)
    clear_trace()

# Two checkouts launch the real ./build.pas, shebang and all, at the same
# moment. instantfpc caches a compiled script under its file name, so a cache
# the checkouts shared made one run fail before build.pas started, or compile
# and run the other checkout's script. The second checkout's path has an
# apostrophe, which instantfpc's compiler command line survives only because
# the cache directory's name has a space, so instantfpc quotes it. Both share
# one disposable INSTANTFPCCACHE, the cache a shebang without --set-cache
# would use, so a regression fails here without touching the user's cache.
if not shutil.which("instantfpc"):
    raise SystemExit("instantfpc is required")
with tempfile.TemporaryDirectory(prefix="goccia-build-cache-") as directory:
    checkouts = [Path(directory) / "plain", Path(directory) / "O'Brien" / "marked"]
    cache_env = dict(os.environ, INSTANTFPCCACHE=str(Path(directory) / "shared-cache"))
    for checkout in checkouts:
        (checkout / "source/units").mkdir(parents=True)
        (checkout / "source/shared").symlink_to(REPO / "source/shared")
        script = (REPO / "build.pas").read_text()
        if checkout.name == "marked":
            head, _, tail = script.rpartition("\nbegin\n")
            script = head + "\nbegin\n  WriteLn('marked checkout');\n" + tail
        (checkout / "build.pas").write_text(script)
        (checkout / "build.pas").chmod(0o755)
    launches = []
    try:
        for checkout in checkouts:
            # Each launch leads its own process group, so cleanup reaches the
            # compiler instantfpc starts as well as instantfpc itself.
            launches.append(subprocess.Popen(
                ["./build.pas", "nosuchtarget"], cwd=checkout, env=cache_env,
                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
                start_new_session=True))
        outputs = [launch.communicate(timeout=600)[0] for launch in launches]
    finally:
        # A launch or wait that failed leaves no process writing into the
        # fixture while it is removed.
        for launch in launches:
            if launch.poll() is None:
                try:
                    os.killpg(launch.pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
                launch.wait()
    for checkout, output in zip(checkouts, outputs):
        assert "Unknown build target: nosuchtarget" in output, (checkout, output)
        assert (checkout / "build/instantfpc cache/build").exists(), checkout
    assert "marked checkout" not in outputs[0], outputs[0]
    assert "marked checkout" in outputs[1], outputs[1]

print("Build-system checks passed (real FPC selection, parallel isolation, clean, failures and per-checkout script caches)")
