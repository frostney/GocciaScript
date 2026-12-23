#!/usr/bin/env python3
"""Point the Homebrew formula at a release's archives.

    update-homebrew-formula.py <formula> <version> <archive directory>

homebrew.yml runs this on frostney/homebrew-tap's Formula/gocciascript.rb after
each release. It sets the version in the four archive URLs, each archive's
SHA-256, and the list of installed programs, which it reads from the archives:
a release that adds or drops a program would otherwise leave a formula that
cannot install. A formula already at a newer version is left as it is.
"""

import hashlib
from pathlib import Path
import re
import sys
import tarfile
import zipfile

# Programs the archives carry that the formula does not install: the crash
# harness only serves the engine's own fuzzing (fuzz.yml).
NOT_INSTALLED = {"GocciaFuzzHarness"}

ARCHIVE_URL = re.compile(
    r'(?P<url>url "https://github\.com/frostney/GocciaScript/releases/download/)'
    r'(?P<tag>[^/"]+)/gocciascript-(?P=tag)-(?P<platform>[^"]+)"'
    r'(?P<sha>\s+sha256 ")[0-9a-f]{64}"')
EXECUTABLES = re.compile(r"(executables = %w\[\n)(.*?)(\n\s*\])", re.S)


def fail(message):
    sys.exit(f"update-homebrew-formula.py: {message}")


def version_key(version):
    if not re.fullmatch(r"\d+\.\d+\.\d+", version):
        fail(f"{version!r} is not a MAJOR.MINOR.PATCH version")
    return tuple(int(part) for part in version.split("."))


def programs(archive):
    """The program names in an archive's gocciascript-<version>-<platform>/."""
    if archive.suffix == ".zip":
        with zipfile.ZipFile(archive) as opened:
            names = [info.filename for info in opened.infolist() if not info.is_dir()]
    else:
        with tarfile.open(archive) as opened:
            names = [member.name for member in opened if member.isfile()]
    top_level = {name.split("/")[1] for name in names if name.count("/") == 1}
    return sorted(name for name in top_level if re.fullmatch(r"Goccia\w+", name))


def update(formula, version, directory):
    """The formula's text for the version, or None when it is at a newer one."""
    urls = list(ARCHIVE_URL.finditer(formula))
    platforms = [match["platform"] for match in urls]
    if len(set(platforms)) != 4:
        fail(f"expected four release archives with checksums, found {platforms}")
    if any(version_key(match["tag"]) > version_key(version) for match in urls):
        return None

    archives = {name: directory / f"gocciascript-{version}-{name}" for name in platforms}
    missing = [path.name for path in archives.values() if not path.is_file()]
    if missing:
        fail(f"no such archive: {', '.join(missing)}")

    contents = {name: programs(path) for name, path in archives.items()}
    listed = contents[platforms[0]]
    if any(found != listed for found in contents.values()):
        fail(f"the archives hold different programs: {contents}")
    installed = [name for name in listed if name not in NOT_INSTALLED]
    if not installed:
        fail("the archives hold no program to install")

    def archive(match):
        name = match["platform"]
        digest = hashlib.sha256(archives[name].read_bytes()).hexdigest()
        return (f'{match["url"]}{version}/gocciascript-{version}-{name}"'
                f'{match["sha"]}{digest}"')

    if len(EXECUTABLES.findall(formula)) != 1:
        fail("expected one `executables = %w[...]` list")
    formula = EXECUTABLES.sub(
        lambda match: match[1] + "\n".join(f"      {name}" for name in installed) + match[3],
        formula)
    return ARCHIVE_URL.sub(archive, formula)


def main(arguments):
    if len(arguments) != 3:
        fail("usage: update-homebrew-formula.py <formula> <version> <archive directory>")
    path = Path(arguments[0])
    before = path.read_text(encoding="utf-8")
    after = update(before, arguments[1], Path(arguments[2]))
    if after is None:
        print(f"{path.name} is already at a newer version than {arguments[1]}")
    elif after == before:
        print(f"{path.name} is already at {arguments[1]}")
    else:
        path.write_text(after, encoding="utf-8")
        print(f"{path.name} updated to {arguments[1]}")


if __name__ == "__main__":
    main(sys.argv[1:])
