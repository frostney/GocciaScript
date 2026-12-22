#!/usr/bin/env python3
"""Build every full-CI program with bounded concurrency and isolated FPC units.

The applications (source/app/*.dpr) run on the engine, which embeds its compiled
preludes: only build.pas builds them, one build.pas process for each
application, in unit directories and a prelude snapshot of its own. build.pas
is compiled once, and its `generate` target writes the sources they share,
the version include among them, before any of them starts; with one build date
for the step, none of them rewrites one while another's compiler reads it. The
same pool of --jobs processes runs those builds and compiles the Pascal tests
and compliance runners: the applications, the longest programs, first, so the
short ones fill the cores at the end (#3172).

Each application is built twice, the second time as the variant Repro in unit
directories of its own, and every object file the two compile for an
application must be the same: one compile of FPC on a CI runner once dropped an
instruction that seven other compiles of the same unit in that job kept, and no
compile of the same source elsewhere reproduced it (#3027). A build whose two
compiles differ fails here, before anything is uploaded. The two match only
when both start from the same state, as in CI's fresh checkout: a prelude
snapshot an earlier local build left makes one of them skip the second compile
the other does, and the case of unit names in its RTTI then differs.

With --variant, it builds only the applications and the compliance runners,
once each, as that build.pas variant with --variant-flags added to their
compiler options (ci.yml's fault-injection build)."""

import os

import argparse
from concurrent.futures import ThreadPoolExecutor
from contextlib import contextmanager
from datetime import datetime, timezone
from pathlib import Path
import subprocess
import sys
import tempfile
import time

# The second compile of the applications: build.pas's GOCCIA_VARIANT, which
# gives it its own unit directories ("runner-x86_64-win64-repro"), prelude
# snapshot and executables (GocciaRunnerRepro); nothing stages those
# executables.
REPRO_VARIANT = "Repro"

# build.pas's shebang compiles it into this cache; compile-programs.py compiles
# it there once and runs the program it makes for every build.pas process
BUILD_TOOL_CACHE = "instantfpc cache"


def build_target(source):
    """build.pas's target for an application: its name without the Goccia
    prefix, lower-cased (GocciaTestRunner: testrunner)."""
    name = source.stem.removeprefix("Goccia").lower()
    return {"scriptloaderbare": "loaderbare"}.get(name, name)


@contextmanager
def cancel_queued_on_error(pool):
    """On an exception or Ctrl-C, starts none of the pool's queued programs:
    leaving the pool waits for what runs, not for what is still queued."""
    try:
        yield
    except BaseException:
        pool.shutdown(cancel_futures=True)
        raise


def compare_compiles(targets, variant, count):
    """Pairs each target unit directory the variant's build compiled with the
    plain build's ("runner-x86_64-win64-repro" with "runner-x86_64-win64") and
    returns a line for each object file the two do not have alike. The host
    builds of a cross build ("-host") only make its prelude snapshot, which
    reaches the target's objects, so only the target directories count."""
    token = "-" + variant.lower()
    problems, compared = [], 0
    pairs = [(d.with_name(d.name.replace(token, "", 1)), d)
             for d in sorted(targets.iterdir() if targets.is_dir() else [])
             if token in d.name and not d.name.endswith("-host")]
    if len(pairs) != count:
        problems.append(f"expected {count} application unit directories from the {variant} build "
                        f"in {targets}, found {len(pairs)}")
    for plain, repro in pairs:
        first = {f.name: f for f in plain.glob("*.o")} if plain.is_dir() else {}
        second = {f.name: f for f in repro.glob("*.o")}
        if not second:
            problems.append(f"{repro} holds no object files")
        for name in sorted(first.keys() | second.keys()):
            if name not in first or name not in second:
                problems.append(f"{name} is in only one of {plain} and {repro}")
            elif first[name].read_bytes() != second[name].read_bytes():
                problems.append(f"{plain / name} differs from {repro / name}")
            else:
                compared += 1
    return problems, compared


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--jobs", type=int, required=True)
    parser.add_argument("--variant", default="",
                        help="build only the applications and compliance runners, as this build.pas variant")
    parser.add_argument("--variant-flags", default="",
                        help="compiler options the variant adds to the flags, space-separated")
    parser.add_argument("cpu")
    parser.add_argument("os")
    parser.add_argument("flags", nargs=argparse.REMAINDER)
    args = parser.parse_args()
    if args.jobs < 1:
        parser.error("--jobs must be positive")
    if args.variant_flags and not args.variant:
        parser.error("--variant-flags needs --variant")
    if args.variant.lower() == REPRO_VARIANT.lower():
        parser.error(f"{REPRO_VARIANT} is the second compile of the full build")

    root = Path.cwd()
    entrypoints = sorted(root.glob("source/app/*.dpr"))
    tests = sorted(
        path
        for tree in ("source/units", "source/shared", "source/app")
        for path in root.joinpath(tree).rglob("*.Test.pas")
    )
    compliance = sorted(root.glob("source/app/compliance/*.dpr"))
    if not entrypoints or not tests or not compliance:
        parser.error("expected application entrypoints, Pascal tests and compliance runners")
    sources = tests + compliance
    names = [source.stem for source in entrypoints + sources]
    if len(set(names)) != len(names):
        parser.error("program basenames must be unique in the build output directory")

    build = root / "build"
    logs = build / "ci-logs"
    logs.mkdir(parents=True, exist_ok=True)
    scratch = build / "ci-compiled"
    scratch.mkdir(exist_ok=True)
    flags = args.flags[1:] if args.flags[:1] == ["--"] else args.flags
    common = [
        "fpc", f"-P{args.cpu}", f"-T{args.os}",
        "-O4", "-dPRODUCTION", "-Xs", "-CX", "-XX", "-B",
        *[f"-Fu{root / path}" for path in (
            "source/units", "source/generated", "source/shared", "source/app",
            "souffle",
        )],
        *[f"-Fi{root / path}" for path in (
            "source/units", "source/shared", "souffle",
        )],
        f"-FE{build}", *flags,
    ]

    safeseh = None
    if (args.cpu, args.os) == ("i386", "win32") and not args.variant:
        # Build once for the host. Every cross-linked executable uses the same
        # Pascal post-link implementation as build.pas, before its units expire.
        tool_dir = build / "tools"
        tool_units = tool_dir / "compiled"
        tool_units.mkdir(parents=True, exist_ok=True)
        subprocess.run([
            "instantfpc", f"--set-cache={tool_dir}", "--skip-run", "-B",
            f"-Fu{root / 'source/shared'}", f"-FU{tool_units}",
            str(root / "safeseh.pas"),
        ], check=True)
        safeseh = tool_dir / ("safeseh.exe" if sys.platform == "win32" else "safeseh")
        common.append("-Xm")

    def compile_program(source):
        # FPC's PPUs, resource lists and linker scratch files must not be shared
        # between programs, even when the compiler options are identical.
        started = time.monotonic()
        log = logs / f"{source.stem}.log"
        # These units cannot be reused by another program. Release their disk
        # space after linking, including when the compiler fails.
        with tempfile.TemporaryDirectory(prefix=source.stem + "-", dir=scratch) as units:
            command = common + [f"-FU{units}"]
            if source in compliance:
                command.append(f"-Fu{source.parent}")
            command.append(str(source))
            with log.open("w") as output:
                result = subprocess.run(command, cwd=units, stdout=output, stderr=subprocess.STDOUT)
                if result.returncode == 0 and safeseh:
                    executable = build / f"{source.stem}.exe"
                    result = subprocess.run([
                        str(safeseh), "--apply", str(executable),
                        str(build / f"{source.stem}.map"), units,
                    ], cwd=root, stdout=output, stderr=subprocess.STDOUT)
                    if result.returncode:
                        executable.unlink(missing_ok=True)
        elapsed = time.monotonic() - started
        # Keep compiler output off the runner's live log pipe: a full build can
        # emit hundreds of thousands of repeated diagnostics. On failure retain
        # the complete diagnostic, and on success report the compiler's totals.
        output = log.read_text(errors="replace")
        totals = [line for line in output.splitlines() if "lines compiled," in line]
        message = f"{source.relative_to(root)}: {elapsed:.1f}s, exit {result.returncode}"
        if result.returncode:
            message += "\n" + output
        elif totals:
            message += "\n" + "\n".join(totals)
        print(message, flush=True)
        return result.returncode

    # one build date for every build.pas run of the step: they start minutes
    # apart, and two dates across midnight would make an application's two
    # compiles differ (#3027) and rewrite the version include while other
    # compilers read it (#3028). The generate run writes that include before
    # any compiler starts.
    env = dict(os.environ, FPC_TARGET_CPU=args.cpu, FPC_TARGET_OS=args.os,
               GOCCIA_FPC_FLAGS=" ".join([*flags, *args.variant_flags.split()]),
               GOCCIA_BUILD_DATE=os.environ.get("GOCCIA_BUILD_DATE")
               or datetime.now(timezone.utc).strftime("%Y-%m-%d"))
    if args.os == "darwin":
        # instantfpc compiles build.pas itself for the host; on a macOS runner
        # whose linker finds no libc outside the SDK (macOS 26), that compile
        # needs the SDK paths the targets get.
        env["INSTANTFPCOPTIONS"] = " ".join(
            part for part in (os.environ.get("INSTANTFPCOPTIONS", ""), *flags) if part)
    tool = build / BUILD_TOOL_CACHE / ("build.exe" if sys.platform == "win32" else "build")

    def run_build_tool(label, log, arguments, variant=""):
        """Runs the compiled build.pas with arguments, its output in log; prints
        label's time and, when it fails, the log."""
        started = time.monotonic()
        with log.open("w") as output:
            result = subprocess.run([str(tool), *arguments], cwd=root,
                                    env=dict(env, GOCCIA_VARIANT=variant) if variant else env,
                                    stdout=output, stderr=subprocess.STDOUT)
        message = f"{label}: {time.monotonic() - started:.1f}s, exit {result.returncode}"
        if result.returncode:
            message += "\n" + log.read_text(errors="replace")
        print(message, flush=True)
        return result.returncode

    def build_application(source, variant=""):
        target = build_target(source)
        return run_build_tool(f"{source.relative_to(root)} through build.pas{f' ({variant})' if variant else ''}",
                              logs / f"{source.stem}{'-' + variant.lower() if variant else ''}.build.log",
                              ["--prod", target], variant)

    # build.pas, compiled once (its shebang's options), then its shared sources
    started = time.monotonic()
    with (logs / "build-tool.log").open("w") as output:
        result = subprocess.run(["instantfpc", "-B", f"--set-cache={build / BUILD_TOOL_CACHE}", "--skip-run",
                                 f"-Fu{root / 'source/shared'}", str(root / "build.pas")],
                                cwd=root, env=env, stdout=output, stderr=subprocess.STDOUT)
    if result.returncode or not tool.is_file():
        print(f"build.pas did not compile (exit {result.returncode}):\n"
              + (logs / "build-tool.log").read_text(errors="replace"), flush=True)
        return 1
    print(f"build.pas compiled: {time.monotonic() - started:.1f}s", flush=True)
    if run_build_tool("The engine programs' generated sources", logs / "generate.log", ["--prod", "generate"]):
        return 1

    if args.variant:
        programs = entrypoints + compliance
        print(f"Building {len(programs)} applications and compliance runners as the variant {args.variant} "
              f"with {args.jobs} processes at a time", flush=True)
        started = time.monotonic()
        with ThreadPoolExecutor(max_workers=args.jobs) as pool, cancel_queued_on_error(pool):
            results = list(pool.map(lambda source: build_application(source, args.variant), programs))
        failures = sum(result != 0 for result in results)
        print(f"Built {len(programs)} programs in {time.monotonic() - started:.1f}s; {failures} failed", flush=True)
        return int(failures != 0)

    print(f"Building {len(entrypoints)} applications twice, {len(tests)} Pascal tests and "
          f"{len(compliance)} compliance runners with {args.jobs} processes at a time", flush=True)
    started = time.monotonic()
    # the applications first, each with its second compile beside it: they are
    # the longest programs, so the short ones fill the cores at the end
    applications = [(source, variant) for source in entrypoints for variant in ("", REPRO_VARIANT)]
    with ThreadPoolExecutor(max_workers=args.jobs) as pool, cancel_queued_on_error(pool):
        built = [pool.submit(build_application, source, variant) for source, variant in applications]
        results = list(pool.map(compile_program, sources))
        application_results = [future.result() for future in built]
    results += application_results
    if not any(application_results):
        problems, compared = compare_compiles(build / "compiled/targets", REPRO_VARIANT, len(entrypoints))
        if problems:
            print("The two compiles of the applications differ, so FPC compiled the same source with the same "
                  "options to different code in one of them (#3027); rerun the build:\n  "
                  + "\n  ".join(problems), flush=True)
            results.append(1)
        else:
            print(f"Both compiles of the {len(entrypoints)} applications made the same {compared} "
                  f"object files", flush=True)
    failures = sum(result != 0 for result in results)
    print(f"Built {len(entrypoints) + len(sources)} programs in {time.monotonic() - started:.1f}s; "
          f"{failures} failed", flush=True)
    return int(failures != 0)


if __name__ == "__main__":
    sys.exit(main())
