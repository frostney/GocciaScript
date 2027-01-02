#!/usr/bin/env python3
"""Checks the pages about libgoccia, docs/libgoccia-tutorial.md and docs/libgoccia.md.

guide-test.py --code
    Every block of C, Rust, Nim and C# has to stand word for word in a program of examples/libgoccia, which other tests
    compile and run. A block may be indented less than its program.

guide-test.py <the unpacked package of the library> [--without <tool>]...
    Follows the pages as a reader does: in an empty directory, with the package as "libgoccia" in it, one shell runs
    the commands of a page from top to bottom. Each has to end well, or with status 1 when the page shows the error that
    it prints ("RangeError: ..."). Before a `text` block it has to print what stands there, and nothing else but what a
    build prints before it.
    The commands that download the library are left out, and on Windows so are those for other systems.
    --without leaves out the commands of a compiler that this machine does not have. On Windows, a `gcc` block runs only
    when CC is gcc, and Microsoft's compiler does not run then.
"""

import os
import re
import shutil
import subprocess
import sys
import tempfile
import textwrap
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PAGES = [ROOT / "docs" / "libgoccia-tutorial.md", ROOT / "docs" / "libgoccia.md"]
PROGRAMS = ROOT / "examples" / "libgoccia"
SUFFIXES = {"c": ".c", "rust": ".rs", "nim": ".nim", "csharp": ".cs"}
COMMANDS = {"sh", "bat"}
SHOWN = {"mermaid"}  # nothing to run or to compare
BUILDS = {"cargo", "cl", "dotnet", "nim"}  # they print something of their own
WINDOWS = os.name == "nt"
MARK = "@@guide-test@@"


def blocks(page):
    """The page's code blocks: (line, language, text)."""
    found = []
    fence = None
    for number, line in enumerate(page.read_text(encoding="utf-8").split("\n"), 1):
        if fence is None:
            opening = re.fullmatch(r"( *)```(\S*)", line)
            if opening:
                fence = (number, len(opening[1]), opening[2], [])
        elif line.strip() == "```":
            found.append((fence[0], fence[2], "\n".join(fence[3])))
            fence = None
        else:
            fence[3].append(line[fence[1]:])
    return found


def dedent(lines):
    return textwrap.dedent("\n".join(lines)).rstrip()


def stands_in(code, program):
    """Whether the lines of `code` follow each other in `program`, all indented by the same number of spaces more."""
    wanted = code.rstrip().split("\n")
    lines = program.split("\n")
    return any(dedent(lines[at:at + len(wanted)]) == dedent(wanted) for at in range(len(lines) - len(wanted) + 1))


def check_code():
    failures = 0
    for page in PAGES:
        checked = 0
        for line, language, code in blocks(page):
            if language not in SUFFIXES:
                continue
            checked += 1
            programs = [path for path in PROGRAMS.rglob("*" + SUFFIXES[language])
                        if not {"bin", "obj", "target"} & set(path.relative_to(PROGRAMS).parts)]
            if not any(stands_in(code, path.read_text(encoding="utf-8")) for path in programs):
                failures += 1
                print(f"{page.relative_to(ROOT)}:{line}: this code stands in no program of examples/libgoccia")
        if checked == 0:
            failures += 1
            print(f"{page.relative_to(ROOT)}: no code was found")
        print(f"{page.relative_to(ROOT)}: {checked} blocks of code")
    return failures


def left_out(language, command, without):
    first = command.split()[0]
    if first in without or "curl " in command:
        return True
    if not WINDOWS:
        return language == "bat"
    if language == "bat":
        return first in ("cl", "gcc") and (first == "gcc") != (os.environ.get("CC") == "gcc")
    # what a reader on Windows types too
    return first not in ("cargo", "dotnet", "nim") and not first.startswith("./")


def fails(expected):
    """Whether the page shows a program that ends with an error of the script's, and with its place."""
    return expected is not None and re.search(r"^\w*Error: .*\n    at ", expected, re.MULTILINE) is not None


def prints(said, text, expected):
    """Whether `text` printed the expected lines, after those of a build. In what order does not count: here a program's
    standard error comes before its standard output, and in a terminal it does not."""
    wanted = expected.rstrip().split("\n")
    lines = said.split("\n")
    if any(command.split()[0] in BUILDS for command in text.split("\n") if command.strip()):
        lines = lines[-len(wanted):]
    return sorted(lines) == sorted(wanted)


def follow(page, package, without):
    """The number of failures, or None when this machine can run none of the page's commands."""
    steps = []  # line, command, what it prints
    unknown = 0
    before = None
    for line, language, text in blocks(page):
        if language in COMMANDS:
            steps.append([line, language, text, None, left_out(language, text, without)])
        elif language == "text" and before in COMMANDS:
            steps[-1][3] = text
        elif language not in SUFFIXES and language not in SHOWN:
            unknown += 1
            print(f"{page.relative_to(ROOT)}:{line}: a block in `{language}` that nothing checks. A command stands in "
                  "`sh` or `bat`, what it prints in the `text` block after it, and code in " + ", ".join(SUFFIXES))
        before = language
    if unknown:
        return unknown
    if not any(step[3] for step in steps):
        print(f"{page.relative_to(ROOT)}: no command with its output was found")
        return 1
    done = [step for step in steps if not step[4]]
    if not any(step[3] for step in done):
        print(f"{page.relative_to(ROOT)}: all of its commands are left out")
        return None

    # Windows does not remove a directory that a running process is in, and a compiler can leave one behind for a while
    with tempfile.TemporaryDirectory(prefix="goccia-guide-", ignore_cleanup_errors=WINDOWS) as directory:
        directory = Path(directory)
        shutil.copytree(package, directory / "libgoccia", symlinks=True)
        # the program that the page tells you to save
        for _, language, text in blocks(page):
            if language == "c" and "int main(" in text:
                (directory / "hello.c").write_text(text + "\n", encoding="utf-8")
        # the first command that fails ends the script with its status
        script = ["@echo off" if WINDOWS else "set -eo pipefail"]
        if WINDOWS:
            if os.environ.get("CC") != "gcc":
                script.append(
                    'for /f "usebackq delims=" %%i in (`"%SystemDrive%\\Program Files (x86)\\Microsoft Visual Studio'
                    '\\Installer\\vswhere.exe" -latest -products * -property installationPath`) do '
                    'call "%%i\\VC\\Auxiliary\\Build\\vcvars64.bat"')
        for number, (_, language, text, expected, _) in enumerate(done):
            script.append(f"echo {MARK}{number}")
            if WINDOWS:
                for command in text.split("\n"):
                    script.append(command.replace("./", "", 1) if command.startswith("./") else command)
                    if not fails(expected):
                        script.append("if not %errorlevel%==0 exit /b %errorlevel%")
                script += [f"echo {MARK}%errorlevel%", "ver > nul"]
            else:
                # `set -e` goes on after the left side of an && fails
                script += ["status=0", text + (" || status=$?" if fails(expected) else "\nstatus=$?"),
                           f'echo "{MARK}$status"']
        environment = {**os.environ, "DOTNET_CLI_TELEMETRY_OPTOUT": "1", "DOTNET_NOLOGO": "1"}
        environment.pop("GOCCIA_DIR", None)
        if page != PAGES[0]:
            # the guide has it from the tutorial
            environment["GOCCIA_DIR"] = str(directory / "libgoccia")
        path = directory / ("follow.bat" if WINDOWS else "follow.sh")
        path.write_text("\n".join(script) + "\n", encoding="utf-8", newline="\r\n" if WINDOWS else "\n")
        followed = subprocess.run(
            ["cmd", "/d", "/c", str(path)] if WINDOWS else ["bash", str(path)], cwd=directory, timeout=900,
            stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            env=environment,
        )
        ended = followed.returncode
        printed = followed.stdout.decode("utf-8", "replace").replace("\r\n", "\n")

    failures = 0
    parts = printed.split(MARK)
    for number, (line, _, text, expected, _) in enumerate(done):
        name = f"{page.relative_to(ROOT)}:{line}"
        said = parts[2 * number + 1].partition("\n")[2].rstrip() if len(parts) > 2 * number + 1 else printed
        if len(parts) < 2 * number + 3:
            print(f"{name}: a command of `{text}` failed with status {ended}, and no later one ran. It printed\n{said}")
            return failures + 1
        status = parts[2 * number + 2].split("\n")[0].strip()
        if status != ("1" if fails(expected) else "0"):
            failures += 1
            print(f"{name}: `{text}` ended with status {status} and printed\n{said}")
        elif expected is not None and not prints(said, text, expected):
            failures += 1
            print(f"{name}: `{text}` has to print\n{expected}\nand printed\n{said}")
        else:
            print(f"{name}: {text.splitlines()[-1]}")
    for line, _, text, _, out in steps:
        if out:
            print(f"{page.relative_to(ROOT)}:{line}: left out: {text.splitlines()[0]}")
    return failures


def main():
    arguments = sys.argv[1:]
    if arguments == ["--code"]:
        sys.exit(1 if check_code() else 0)
    without = set()
    while len(arguments) >= 3 and arguments[-2] == "--without":
        without.add(arguments.pop())
        arguments.pop()
    if len(arguments) != 1 or not Path(arguments[0], "include", "goccia.h").is_file():
        sys.exit(__doc__)
    followed = [follow(page, Path(arguments[0]), without) for page in PAGES]
    # a run without one command has checked nothing
    sys.exit(0 if any(failures == 0 for failures in followed) and not any(followed) else 1)


if __name__ == "__main__":
    main()
