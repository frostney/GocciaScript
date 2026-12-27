#!/usr/bin/env python3
"""Exercise the CI compiler scheduler through its command-line interface."""

import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

SCRIPT = Path(__file__).with_name("compile-programs.py")
COMPILER = r'''#!/usr/bin/env python3
import json, os, pathlib, sys, time
# as instantfpc, given build.pas: record the options and "compile" it, a copy,
# into the cache's program "build"
script = [k for k, a in enumerate(sys.argv) if k and pathlib.Path(a).name == "build.pas"]
if script:
    options = sys.argv[1:script[0]]
    pathlib.Path(os.environ["RECORDS"], "instantfpc.options").write_text(json.dumps(options))
    pathlib.Path(os.environ["RECORDS"], "instantfpc.env").write_text(json.dumps(
        {"INSTANTFPCOPTIONS": os.environ.get("INSTANTFPCOPTIONS")}))
    if os.environ.get("FAIL_TOOL"):
        print("deliberate build.pas compile failure")
        sys.exit(1)
    program = pathlib.Path(next(a.split("=", 1)[1] for a in options if a.startswith("--set-cache=")), "build")
    program.parent.mkdir(parents=True, exist_ok=True)
    program.write_text(pathlib.Path(sys.argv[script[0]]).read_text())
    program.chmod(0o755)
    sys.exit(0)
source = pathlib.Path(sys.argv[-1])
start = time.monotonic()
include = pathlib.Path(os.environ["RECORDS"]).parent / "source/units/Goccia.Version.Generated.inc"
seen = include.read_text(encoding="utf-8") if include.is_file() else None
time.sleep(0.2)
record = {"source": str(source), "args": sys.argv[1:], "cwd": os.getcwd(),
          "start": start, "end": time.monotonic(), "include": seen}
pathlib.Path(os.environ["RECORDS"], source.stem + ".json").write_text(json.dumps(record))
if source.stem == "safeseh":
    output = pathlib.Path(next(a.split("=", 1)[1] for a in sys.argv if a.startswith("--set-cache="))) / "safeseh"
    output.write_text("#!/usr/bin/env python3\nimport json, os, pathlib, sys\n"
                      "p = pathlib.Path(sys.argv[2])\n"
                      "pathlib.Path(os.environ['RECORDS'], p.stem + '.postlink').write_text(json.dumps(sys.argv[1:]))\n"
                      "sys.exit(9 if p.stem == os.environ.get('FAIL_POSTLINK') else 0)\n")
    output.chmod(0o755)
else:
    output = pathlib.Path(next(a[3:] for a in sys.argv if a.startswith("-FE")))
    (output / (source.stem + ".exe")).write_text("fixture image")
    (output / (source.stem + ".map")).write_text("fixture map")
print("123 lines compiled, 0.2 sec")
if source.stem == os.environ.get("FAIL_PROGRAM"):
    print("deliberate compiler failure")
    sys.exit(7)
'''
BUILD_SCRIPT = r'''#!/usr/bin/env python3
import json, os, pathlib, sys, time
start = time.monotonic()
include = pathlib.Path("source/units/Goccia.Version.Generated.inc")
variant = os.environ.get("GOCCIA_VARIANT", "").lower()
suffix = "-" + variant if variant else ""
target = sys.argv[2]
seen = include.read_text(encoding="utf-8") if include.is_file() else None
# as build.pas: every run writes the version include, with its build date,
# unless the file holds that text already
text = f"const\n  BAKED_BUILD_DATE = '{os.environ.get('GOCCIA_BUILD_DATE', 'today')}';\n"
if seen != text:
    temp = include.with_name(f"{include.name}.{os.getpid()}.tmp")
    temp.write_text(text, encoding="utf-8")
    os.replace(temp, include)
# the unit directories build.pas compiles into: a cross build's target ones end
# in the target, a Darwin build here is native
cpu, target_os = os.environ["FPC_TARGET_CPU"], os.environ["FPC_TARGET_OS"]
tail = "" if target_os == "darwin" else f"-{cpu}-{target_os}"
if target == "generate":
    pathlib.Path("build/engine/gen").mkdir(parents=True, exist_ok=True)
    pathlib.Path("build/engine/gen/Prelude.inc").write_text("generated")
elif not (variant and os.environ.get("SKIP_SECOND") == target):
    if not pathlib.Path("build/engine/gen/Prelude.inc").is_file():
        print("no generated sources")
        sys.exit(6)
    units = pathlib.Path("build/compiled/targets", target + suffix + tail)
    units.mkdir(parents=True, exist_ok=True)
    (units / "Goccia.VM.o").write_bytes(
        b"vm" + (b"!" if variant and os.environ.get("DIFFER_OBJECT") == target else b""))
    (units / "Shared.o").write_bytes(b"shared")
    if tail:
        host = pathlib.Path("build/compiled/targets", target + suffix + "-host")
        host.mkdir(parents=True, exist_ok=True)
        (host / "Goccia.VM.o").write_bytes(b"host" + suffix.encode())
    time.sleep(0.2)
pathlib.Path(os.environ["RECORDS"], f"build.pas-{target}{suffix}.args").write_text(json.dumps({
    "args": sys.argv[1:], "cwd": os.getcwd(), "include": seen, "wrote": seen != text,
    "start": start, "end": time.monotonic(),
    "env": {k: os.environ.get(k) for k in ("FPC_TARGET_CPU", "FPC_TARGET_OS", "GOCCIA_FPC_FLAGS",
                                           "INSTANTFPCOPTIONS", "GOCCIA_VARIANT")}}))
print("build.pas fixture")
sys.exit(5 if os.environ.get("FAIL_BUILD_PAS") == target else 0)
'''


class CompileProgramsTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="ci build ")
        self.addCleanup(self.temp.cleanup)
        # compile-programs.py names every file from its working directory, which the system gives
        # with each symbolic link resolved, so the paths expected here are resolved too. The fixture
        # is reached through a link of its own, so a case that compares against an unresolved path
        # fails on every host, not only where TMPDIR holds a link (macOS's /var).
        fixture = Path(self.temp.name, "fixture")
        fixture.mkdir()
        link = Path(self.temp.name, "link")
        link.symlink_to(fixture, target_is_directory=True)
        self.root = link.resolve()
        self.apps = ["source/app/GocciaFirst.dpr", "source/app/GocciaScriptLoaderBare.dpr"]
        self.sources = [
            "source/units/Unit.Test.pas", "source/shared/Shared.Test.pas",
            "source/app/cli/CLI.Test.pas", "source/app/compliance/Compliance.dpr",
        ]
        for name in self.apps + self.sources:
            path = self.root / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text("program Fixture; begin end.\n")
        build_script = self.root / "build.pas"
        build_script.write_text(BUILD_SCRIPT)
        build_script.chmod(0o755)
        compiler = self.root / "bin/fpc"
        compiler.parent.mkdir()
        compiler.write_text(COMPILER)
        compiler.chmod(0o755)
        instant = compiler.with_name("instantfpc")
        instant.write_text(COMPILER)
        instant.chmod(0o755)
        self.records = self.root / "records"
        self.records.mkdir()
        self.env = dict(os.environ, PATH=f"{compiler.parent}{os.pathsep}{os.environ['PATH']}",
                        RECORDS=str(self.records), GIT_CEILING_DIRECTORIES=str(self.root.parent))

    def run_build(self, jobs=2, cpu="x86_64", os_name="linux", options=()):
        return subprocess.run(
            [sys.executable, str(SCRIPT), "--jobs", str(jobs), *options, cpu, os_name, "--", "-Xd"],
            cwd=self.root, env=self.env, capture_output=True, text=True,
        )

    def build_records(self):
        """What each build.pas process recorded, by its file's name (build.pas-<target>[-<variant>])."""
        return {path.stem: json.loads(path.read_text()) for path in self.records.glob("build.pas-*.args")}

    def peak(self, records):
        events = sorted([(r["start"], 1) for r in records] + [(r["end"], -1) for r in records])
        active = peak = 0
        for _, delta in events:
            active += delta
            peak = max(peak, active)
        return peak

    def test_builds_every_program_with_bounded_concurrency_and_private_units(self):
        result = self.run_build()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        records = [json.loads(path.read_text()) for path in self.records.glob("*.json")]
        self.assertEqual({str(Path(r["source"]).relative_to(self.root)) for r in records},
                         set(self.sources))
        self.assertEqual(len({r["cwd"] for r in records}), len(self.sources))
        for record in records:
            for flag in ["-Px86_64", "-Tlinux", "-O4", "-dPRODUCTION", "-Xs", "-CX", "-XX", "-B", "-Xd"]:
                self.assertIn(flag, record["args"])
            self.assertIn("-FU" + record["cwd"], record["args"])
            self.assertNotIn("-Xm", record["args"])
        self.assertEqual(list(self.records.glob("*.postlink")), [])
        # build.pas compiled once, with its shebang's options, into its own cache
        self.assertEqual(json.loads((self.records / "instantfpc.options").read_text()),
                         ["-B", f"--set-cache={self.root / 'build/instantfpc cache'}", "--skip-run",
                          f"-Fu{self.root / 'source/shared'}"])
        # one build.pas process for the generated sources, then one for each
        # application and each of its two compiles, the second as the variant Repro
        builds = self.build_records()
        self.assertEqual(set(builds), {"build.pas-generate", "build.pas-first", "build.pas-first-repro",
                                       "build.pas-loaderbare", "build.pas-loaderbare-repro"})
        plain = {"FPC_TARGET_CPU": "x86_64", "FPC_TARGET_OS": "linux", "GOCCIA_FPC_FLAGS": "-Xd",
                 "INSTANTFPCOPTIONS": None, "GOCCIA_VARIANT": None}
        for name, build in builds.items():
            target = name.split("-")[1]
            self.assertEqual(build["args"], ["--prod", target])
            self.assertEqual(Path(build["cwd"]), self.root)
            self.assertEqual(build["env"], dict(plain, GOCCIA_VARIANT="Repro") if name.endswith("-repro") else plain)
        # the sources the builds share are written before any of them starts
        generated = builds.pop("build.pas-generate")
        self.assertLessEqual(generated["end"], min(build["start"] for build in builds.values()))
        # the compilers and the build.pas processes share the --jobs bound, and fill it
        self.assertEqual(self.peak(records + list(builds.values())), 2)
        self.assertIn("Both compiles of the 2 applications made the same 4 object files", result.stdout)
        self.assertIn("6 programs", result.stdout)
        self.assertIn("0 failed", result.stdout)
        self.assertEqual(list((self.root / "build/ci-compiled").iterdir()), [])

    def test_one_build_date_and_the_version_include_written_before_any_compiler_starts(self):
        result = self.run_build()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        text = (self.root / "source/units/Goccia.Version.Generated.inc").read_text(encoding="utf-8")
        self.assertRegex(text, r"^const\n  BAKED_BUILD_DATE = '\d{4}-\d{2}-\d{2}';\n$")
        builds = self.build_records()
        # every build.pas run of the step got the same date, so only generate,
        # the first, wrote the include, and every compiler found it in place
        self.assertEqual([name for name, build in builds.items() if build["wrote"]], ["build.pas-generate"])
        self.assertEqual({build["include"] for name, build in builds.items() if name != "build.pas-generate"},
                         {text})
        records = [json.loads(path.read_text()) for path in self.records.glob("*.json")]
        self.assertEqual(len(records), len(self.sources))
        self.assertEqual({record["include"] for record in records}, {text})
        self.assertEqual(list((self.root / "source/units").glob("*.tmp")), [])

    def test_keeps_a_build_date_the_environment_gives(self):
        self.env["GOCCIA_BUILD_DATE"] = "2026-12-31"
        result = self.run_build(options=("--variant", "FaultInjection"))
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual((self.root / "source/units/Goccia.Version.Generated.inc").read_text(encoding="utf-8"),
                         "const\n  BAKED_BUILD_DATE = '2026-12-31';\n")
        self.assertEqual([name for name, build in self.build_records().items() if build["wrote"]],
                         ["build.pas-generate"])

    def test_darwin_passes_the_sdk_flags_to_the_build_script_compile(self):
        self.env.pop("INSTANTFPCOPTIONS", None)
        result = self.run_build(cpu="aarch64", os_name="darwin")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        # instantfpc's compile of build.pas, and each run of it after
        self.assertEqual(json.loads((self.records / "instantfpc.env").read_text()), {"INSTANTFPCOPTIONS": "-Xd"})
        for build in self.build_records().values():
            self.assertEqual(build["env"]["INSTANTFPCOPTIONS"], "-Xd")
            self.assertEqual(build["env"]["GOCCIA_FPC_FLAGS"], "-Xd")

    def test_applications_compiled_differently_fail_the_build(self):
        self.env["DIFFER_OBJECT"] = "loaderbare"
        result = self.run_build()
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn("The two compiles of the applications differ", result.stdout)
        targets = self.root / "build/compiled/targets"
        self.assertIn(f"{targets / 'loaderbare-x86_64-linux' / 'Goccia.VM.o'} differs from "
                      f"{targets / 'loaderbare-repro-x86_64-linux' / 'Goccia.VM.o'}", result.stdout)
        self.assertNotIn("first-x86_64-linux", result.stdout)
        self.assertIn("1 failed", result.stdout)

    def test_a_missing_second_compile_fails_the_build(self):
        self.env["SKIP_SECOND"] = "first"
        result = self.run_build()
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn("expected 2 application unit directories from the Repro build", result.stdout)

    def test_a_native_build_compares_its_unit_directories_too(self):
        result = self.run_build(cpu="aarch64", os_name="darwin")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("Both compiles of the 2 applications made the same 4 object files", result.stdout)
        self.env["DIFFER_OBJECT"] = "first"
        result = self.run_build(cpu="aarch64", os_name="darwin")
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn(f"{self.root / 'build/compiled/targets/first/Goccia.VM.o'} differs", result.stdout)

    def test_compiler_failure_is_fatal_and_preserves_diagnostics(self):
        self.env["FAIL_PROGRAM"] = "Compliance"
        result = self.run_build()
        self.assertEqual(result.returncode, 1)
        self.assertIn("deliberate compiler failure", result.stdout)
        self.assertIn("1 failed", result.stdout)
        self.assertEqual(len(list(self.records.glob("*.json"))), len(self.sources))
        self.assertIn("deliberate compiler failure",
                      (self.root / "build/ci-logs/Compliance.log").read_text())

    def test_application_build_failure_is_fatal_and_shows_its_log(self):
        self.env["FAIL_BUILD_PAS"] = "loaderbare"
        result = self.run_build()
        self.assertEqual(result.returncode, 1)
        self.assertIn("build.pas fixture", result.stdout)
        # both builds of that application failed, and nothing was compared
        self.assertIn("GocciaScriptLoaderBare.dpr through build.pas: ", result.stdout)
        self.assertIn("GocciaScriptLoaderBare.dpr through build.pas (Repro): ", result.stdout)
        self.assertIn("2 failed", result.stdout)
        self.assertNotIn("compiles of the", result.stdout)

    def test_build_script_compile_failure_is_fatal_before_any_build(self):
        self.env["FAIL_TOOL"] = "1"
        result = self.run_build()
        self.assertEqual(result.returncode, 1)
        self.assertIn("deliberate build.pas compile failure", result.stdout)
        self.assertEqual(self.build_records(), {})
        self.assertEqual(list(self.records.glob("*.json")), [])

    def test_generate_failure_is_fatal_before_any_build(self):
        self.env["FAIL_BUILD_PAS"] = "generate"
        result = self.run_build()
        self.assertEqual(result.returncode, 1)
        self.assertIn("generated sources", result.stdout)
        self.assertEqual(set(self.build_records()), {"build.pas-generate"})
        self.assertEqual(list(self.records.glob("*.json")), [])

    def test_a_variant_builds_the_applications_and_compliance_runners_once(self):
        result = self.run_build(cpu="aarch64", os_name="darwin",
                                options=("--variant", "FaultInjection", "--variant-flags=-dHOOK -dMORE"))
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        builds = self.build_records()
        self.assertEqual(set(builds), {"build.pas-generate", "build.pas-first-faultinjection",
                                       "build.pas-loaderbare-faultinjection",
                                       "build.pas-compliance-faultinjection"})
        generated = builds.pop("build.pas-generate")
        self.assertIsNone(generated["env"]["GOCCIA_VARIANT"])
        for name, build in builds.items():
            self.assertEqual(build["args"], ["--prod", name.split("-")[1]])
            self.assertEqual(build["env"], {"FPC_TARGET_CPU": "aarch64", "FPC_TARGET_OS": "darwin",
                                            "GOCCIA_FPC_FLAGS": "-Xd -dHOOK -dMORE",
                                            # the build.pas compile gets the flags, not the variant's
                                            "INSTANTFPCOPTIONS": "-Xd", "GOCCIA_VARIANT": "FaultInjection"})
            self.assertLessEqual(generated["end"], build["start"])
        self.assertEqual(self.peak(list(builds.values())), 2)
        # no compiler of its own, no second compile and no comparison
        self.assertEqual(list(self.records.glob("*.json")), [])
        self.assertNotIn("compiles of the", result.stdout)
        self.assertIn("Built 3 programs", result.stdout)
        self.assertIn("0 failed", result.stdout)

    def test_a_variant_build_failure_is_fatal(self):
        self.env["FAIL_BUILD_PAS"] = "first"
        result = self.run_build(options=("--variant", "FaultInjection"))
        self.assertEqual(result.returncode, 1)
        self.assertIn("GocciaFirst.dpr through build.pas (FaultInjection): ", result.stdout)
        self.assertIn("build.pas fixture", result.stdout)
        self.assertIn("1 failed", result.stdout)

    def test_win32_finalizes_every_output_and_deletes_rejected_images(self):
        result = self.run_build(cpu="i386", os_name="win32")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        expected = {Path(p).stem for p in self.sources}
        self.assertEqual({p.stem for p in self.records.glob("*.postlink")}, expected)
        for name in expected:
            record = json.loads((self.records / f"{name}.json").read_text())
            self.assertIn("-Xm", record["args"])
            postlink = json.loads((self.records / f"{name}.postlink").read_text())
            self.assertEqual(postlink, ["--apply", str(self.root / f"build/{name}.exe"),
                                       str(self.root / f"build/{name}.map"), record["cwd"]])
        self.env["FAIL_POSTLINK"] = "Compliance"
        result = self.run_build(cpu="i386", os_name="win32")
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertFalse((self.root / "build/Compliance.exe").exists())
        self.assertTrue((self.root / "build/Shared.Test.exe").exists())

    def test_refuses_missing_program_groups_and_colliding_output_names(self):
        for jobs in [0, -1]:
            self.assertNotEqual(self.run_build(jobs).returncode, 0)
        self.assertIn("--variant-flags needs --variant", self.run_build(options=("--variant-flags=-dX",)).stderr)
        self.assertIn("second compile", self.run_build(options=("--variant", "repro")).stderr)
        collision = self.root / "source/app/compliance/GocciaFirst.dpr"
        collision.write_text("program GocciaFirst; begin end.\n")
        self.assertIn("basenames must be unique", self.run_build().stderr)
        collision.unlink()
        (self.root / "source/app/compliance/Compliance.dpr").unlink()
        self.assertIn("expected application entrypoints", self.run_build().stderr)
        self.assertEqual(list(self.records.glob("*.json")), [])


if __name__ == "__main__":
    unittest.main()
