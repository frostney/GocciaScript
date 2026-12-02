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
    recorded = (root / "build/compiled/tests/source/shared/Alpha.Test/compiler-command.txt").read_text().splitlines()
    assert recorded == [str(pinned), "-n", f"@{pinned_cfg}"], recorded
    # A pinned build that is not installed leaves the fpc on PATH building,
    # with a line that says how to install the pinned one.
    lock.write_text("identity = 9.9.9+2\n")
    output = run("tests", "--test=Alpha", "--run-tests")
    assert "(fpc)" in output and traces(), output
    assert f"pins FPC 9.9.9+2, which is not installed in {toolchains}" in output, output
    assert "install.sh --lock toolchain.lock" in output, output
    recorded = (root / "build/compiled/tests/source/shared/Alpha.Test/compiler-command.txt").read_text().splitlines()
    assert recorded == ["fpc"], recorded
    lock.unlink()
    env["FPC_TOOLCHAIN_ROOT"] = str(root / "no-toolchains")

    # Unselected targets, tests and legacy caches survive clean.
    sentinels = ["targets/runner", "targets/tomlcompliancerunner",
                 "tests/source/shared/Beta.Test", ""]
    for folder in sentinels:
        cache = root / "build/compiled" / folder
        cache.mkdir(parents=True, exist_ok=True)
        (cache / "keep.ppu").write_text("sentinel")
    selected = root / "build/compiled/tests/source/shared/Alpha.Test/remove.ppu"
    selected.write_text("sentinel")
    run("--clean", "tests", "--test=Alpha")
    assert not selected.exists()
    assert all((root / "build/compiled" / folder / "keep.ppu").exists() for folder in sentinels)
    # The TOML compliance runner is the one application build.pas compiles as
    # a plain FPC program; the other apps need the engine's preludes and snapshot.
    compliance = root / "source/app/compliance/GocciaTOMLComplianceRunner.dpr"
    compliance.parent.mkdir(parents=True, exist_ok=True)
    compliance.write_text("program App; begin end.\n")
    run("--clean", "tomlcompliancerunner")
    assert not (root / "build/compiled/targets/tomlcompliancerunner/keep.ppu").exists()
    assert (root / "build/compiled/targets/runner/keep.ppu").exists()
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
    (root / "source/shared/Alpha.Test.pas").write_text("program Bad; begin Halt(7); end.\n")
    run("tests", "--test=Alpha")
    output = run("tests", "--test=Alpha", "--run-tests", success=False)
    assert "Test program failed:" in output

    # A prelude is UTF-8 text: build.pas writes it as a Pascal constant that
    # holds its UTF-16 code units, which a delphiunicode program compiles to
    # the same text. The engine's sources are absent here, so the build fails
    # after the preludes are written; only the include and the refusal matter.
    # The engine targets first check for FPC 3.3.1, which the wrapper reports
    # here, so the check also runs on a host with FPC 3.2.
    env["GOCCIA_BUILD_CHECK_FPC_VERSION"] = "3.3.1"
    prelude_dir = root / "source/engine/prelude"
    shutil.copytree(REPO / "source/engine/prelude", prelude_dir)
    text = "// URL Standard \u00a74.5\r\nG.p = '\u00a7\u00e9\u20ac\U0001F600\\'';\n\n"
    (prelude_dir / "url.js").write_bytes(text.encode("utf-8"))
    clear_trace()
    output = run("engine", success=False)
    # Every prelude was written, so the build went on to compile the engine
    assert "Building build/engine/goccia" in output and traces(), output
    probe = root / "PreludeProbe.pas"
    probe.write_text("program PreludeProbe;\n{$mode delphiunicode}{$H+}\n"
                     "{$I build/engine/gen/Goccia.UrlPrelude.inc}\n"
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
