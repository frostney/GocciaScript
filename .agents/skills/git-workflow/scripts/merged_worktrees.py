#!/usr/bin/env python3
"""Find merged Git worktrees that are safe to remove, and remove them with --remove.

Applies ../references/merged-worktrees.md, which states every rule and option,
to each worktree and prints its outcome: removed (would-remove in a dry run)
or kept with its reasons. Without --remove it changes no worktree, branch or
lock. It asks GitHub only about worktrees no local reason keeps (the reference
names the local checks that come after GitHub's answer), spends no
more of the REST core budget than one delivery-wait wait, and saves GitHub's
answers across runs in the user's cache directory.

Each PATH is the top of a checkout or a bare repository's directory: a linked
worktree judges that worktree alone; a main worktree or a bare repository
judges every linked worktree of the repository, and with --include-clone the
main worktree itself as a standalone clone. A PATH whose .git links to another
checkout's Git directory or worktree entry is kept, and nothing else is judged.
Git cannot tell a --separate-git-dir checkout from another folder linking to
its Git directory; the reference says how the helper judges each.

Standard library only; needs git and an authenticated gh. Exits 0 after it ran,
whatever it kept, 3 when GitHub's REST budget ran low before it checked every
worktree, and 2 on an error; it still reports every worktree, keeping each one
it could not judge.
"""
from __future__ import annotations

import argparse
from dataclasses import dataclass, field
import json
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import sys
import time
from urllib.parse import quote

sys.dont_write_bytecode = True  # Keep installed skill trees free of __pycache__.

LOCK_REASON = "merged_worktrees.py: checkout missing; locked so git gc cannot prune it"
RECENT_SECONDS = 24 * 60 * 60

# Ignored paths a project regenerates: anything under one of these directories.
# Dependency trees are reinstalled whole, so every file in them counts.
DEPENDENCY_DIRS = frozenset({"node_modules", "bower_components", ".venv", "venv", ".tox", "dbt_packages"})
# Build output and tool caches: every file in them counts unless SECRET_FILE matches a part of its path,
# such as a .env file someone put in build/, or SECRET_NAME does and it is not GENERATED_CODE.
OUTPUT_DIRS = frozenset({
    "build", "dist", "out", "target", "coverage", ".nyc_output", ".next", ".nuxt", ".svelte-kit",
    ".turbo", ".parcel-cache", ".vite", ".angular", ".expo", ".dart_tool", "__pycache__",
    ".pytest_cache", ".mypy_cache", ".ruff_cache", ".hypothesis",
})
OUTPUT_FILE = re.compile(r"(?:.*\.tsbuildinfo|next-env\.d\.ts|.*\.py[co]|\.DS_Store|\.eslintcache)")
# Checked against every part of an ignored path outside a dependency directory: a file of a kind that holds a
# secret or local data.
SECRET_FILE = re.compile(
    r"(?i:^\.env|^\.(?:npmrc|netrc|pgpass|htpasswd|pypirc)$|^id_(?:rsa|dsa|ecdsa|ed25519)"
    r"|\.(?:pem|key|crt|cer|der|p8|p12|pfx|jks|keystore|kdbx|keytab|gpg|asc|ovpn|token|tfstate)$"
    r"|\.tfstate\.|\.(?:sqlite3?|db)(?:-wal|-shm|-journal)?$)")
# Checked the same way: a name that says it holds a secret. Bundlers and compilers name generated code after
# the module it holds, such as a chunk of a credential provider, so in build output and a declared path such a
# name does not keep generated code.
SECRET_NAME = re.compile(r"(?i:secret|credential)")
GENERATED_CODE = re.compile(r"(?i:.*\.(?:[cm]?js|d\.[cm]?ts|map))")
# delivery-wait's own resumable state: <kind>-<digest>.json, its .lock, and the
# temporary file it writes before replacing the state.
WAIT_STATE = re.compile(r"[a-z0-9]+(?:-[a-z0-9]+)*-[0-9a-f]{12}\.json(?:\.lock)?|wait\.[^/]*\.tmp")
# A repository's own lists of ignored paths it regenerates, read from the checkout's HEAD commit:
# {"regenerable": ["dir/", "file"], "dependencies": ["dir/"]}, each relative to the repository's top.
# A "dependencies" directory counts whole, as DEPENDENCY_DIRS do.
REGENERABLE_CONFIG = ".github/merged-worktrees.json"
# What an unfinished am, rebase, merge, cherry-pick, revert or bisect keeps in a Git admin directory.
IN_PROGRESS = ("rebase-merge", "rebase-apply", "MERGE_HEAD", "CHERRY_PICK_HEAD", "REVERT_HEAD", "sequencer",
               "BISECT_LOG")
# Homebrew unlinks gh before it links the new version, so gh can be missing from PATH
# for a few seconds; a program still missing after MISSING_GRACE seconds is absent.
MISSING_GRACE = 60
# The files Git rewrites in a worktree's admin directory while someone works in it.
ADMIN_FILES = ("HEAD", "index", "ORIG_HEAD", "logs/HEAD")
# GitHub's REST core budget is shared with delivery-wait, which leaves CORE_RESERVE requests (or RESERVE_SHARE
# of a smaller limit) for other work and spends at most CORE_SHARE of what is above that before the reset. The
# helper spends like one more wait: delivery-wait/scripts/kgr_github.py holds the same values.
CORE_RESERVE = 1000
RESERVE_SHARE = 0.2
CORE_SHARE = 0.25
# A rate-limit refusal stops every request until its Retry-After, the reset, or else SECONDARY_BACKOFF seconds.
SECONDARY_BACKOFF = 60
RATE_LIMIT_MARKERS = ("rate limit", "rate-limit", "quota")
# GitHub's answers about a worktree's HEAD, saved across runs. An answer that keeps a worktree is reused for
# KEEP_ANSWER_SECONDS; one that would remove it is asked again before the removal. Older answers are dropped.
CACHE_FILE = Path("known-good-route", "merged-worktrees.json")
KEEP_ANSWER_SECONDS = 60 * 60
CACHE_SECONDS = 7 * 24 * 60 * 60


class HelperError(Exception):
    pass


class BudgetLow(HelperError):
    """GitHub's REST budget is too low to ask it more in this run."""


def environment() -> dict[str, str]:
    env = dict(os.environ)
    # A dry run changes no worktree: no index refresh by git status, no prompts.
    env.update(GIT_OPTIONAL_LOCKS="0", GIT_TERMINAL_PROMPT="0", LC_ALL="C")
    env.pop("GIT_DIR", None)
    env.pop("GIT_WORK_TREE", None)
    env.pop("GIT_INDEX_FILE", None)
    return env


def run(command: list[str], cwd: str | Path | None = None, extra: dict[str, str] | None = None,
        ok: tuple[int, ...] = (0,), stdin: bytes | None = None) -> subprocess.CompletedProcess[bytes]:
    env = environment()
    env.update(extra or {})
    give_up, found = time.monotonic() + MISSING_GRACE, False
    while True:
        try:
            result = subprocess.run(command, cwd=cwd, env=env, capture_output=True,
                                    **({"input": stdin} if stdin is not None else {"stdin": subprocess.DEVNULL}))
            break
        except FileNotFoundError as error:
            # Wait out an upgrade that relinks the program; a second failure with it on PATH is
            # something else missing, such as the working directory.
            on_path = shutil.which(command[0]) is not None
            if (on_path and found) or (not on_path and time.monotonic() >= give_up):
                raise HelperError(f"cannot run {command[0]}: {error}") from error
            found = on_path
            if not on_path:
                time.sleep(1)
    if result.returncode not in ok:
        detail = result.stderr.decode(errors="replace").strip() or result.stdout.decode(errors="replace").strip()
        raise HelperError(f"`{' '.join(command)}` failed ({result.returncode}): {detail}")
    return result


def git(cwd: str | Path, *args: str, ok: tuple[int, ...] = (0,)) -> subprocess.CompletedProcess[bytes]:
    return run(["git", "-c", "core.quotepath=off", *args], cwd=cwd, ok=ok)


def git_text(cwd: str | Path, *args: str) -> str:
    return git(cwd, *args).stdout.decode().strip()


def git_config(cwd: str | Path, key: str) -> str | None:
    result = git(cwd, "config", "--get", key, ok=(0, 1))
    return result.stdout.decode().strip() if result.returncode == 0 else None


def real(path: str | Path) -> str:
    return os.path.realpath(path)


def inside(path: str, top: str) -> bool:
    return path == top or path.startswith(top.rstrip("/") + "/")


# ---------------------------------------------------------------- GitHub


GITHUB_URL = re.compile(
    r"^(?:(?:https?|ssh|git)://(?:[^@/]+@)?(?:www\.|ssh\.)?github\.com(?::\d+)?/|(?:[^@/]+@)?github\.com:)"
    r"(?P<owner>[A-Za-z0-9-]+)/(?P<name>[A-Za-z0-9._-]+?)(?:\.git)?/?$")


def missing_on_github(error: HelperError) -> bool:
    return "HTTP 422" in str(error) or "HTTP 404" in str(error)


def parse_included(stdout: str) -> tuple[int | None, dict[str, str], str]:
    """The status, lower-cased headers and body of `gh api --include` output."""
    lines = stdout.split("\n")
    match = re.match(r"HTTP/\S+\s+(\d{3})", lines[0]) if lines else None
    if not match:
        return None, {}, stdout
    headers: dict[str, str] = {}
    for index, line in enumerate(lines[1:], 1):
        line = line.rstrip("\r")
        if not line:
            return int(match.group(1)), headers, "\n".join(lines[index + 1:])
        name, _, value = line.partition(":")
        headers[name.strip().lower()] = value.strip()
    return int(match.group(1)), headers, ""


def clock(epoch: float) -> str:
    return time.strftime("%H:%M UTC", time.gmtime(epoch))


class GitHub:
    """Answers through `gh api`, remembers each answer for the run, and spends no more of the REST core budget
    than one delivery-wait wait would."""

    def __init__(self) -> None:
        self.cache: dict[str, object] = {}
        self.core: tuple[int, float] | None = None  # (remaining, reset epoch)
        self.limit: int | None = None  # the hourly budget GitHub last reported
        self.allowance: float | None = None  # CORE_SHARE of the budget above the reserve, when first seen
        self.spent = 0
        self.refused: tuple[BudgetLow, float] | None = None  # GitHub's rate-limit refusal, and until when

    def kept(self) -> int:
        return CORE_RESERVE if self.limit is None else min(CORE_RESERVE, int(self.limit * RESERVE_SHARE))

    def note(self, remaining: int, limit: int | None, reset: float, spent: int = 0) -> None:
        """The core budget GitHub reports; SPENT counts the request that reported it against the window."""
        if self.core is not None and self.core[1] != reset:
            self.allowance, self.spent = None, 0  # a new window
        if limit is not None:
            self.limit = limit
        self.core = (remaining, reset)
        if self.allowance is None:
            # Counts the request that reported the window, so the allowance is what was left before it.
            self.allowance = max(0, remaining + spent - self.kept()) * CORE_SHARE
        self.spent += spent

    def note_headers(self, headers: dict[str, str]) -> None:
        """Count one response against the window, with the core budget its headers report, as delivery-wait does."""
        try:
            if headers.get("x-ratelimit-resource", "core") != "core":
                raise KeyError("x-ratelimit-resource")
            remaining, reset = int(headers["x-ratelimit-remaining"]), float(headers["x-ratelimit-reset"])
        except (KeyError, ValueError):
            self.spent += 1  # a response that reports no core budget still counts against this run's share
            return
        try:
            limit: int | None = int(headers["x-ratelimit-limit"])
        except (KeyError, ValueError):
            limit = None  # keeps the limit GitHub last reported
        self.note(remaining, limit, reset, spent=1)

    def budget(self) -> None:
        """Raise BudgetLow before a request that would take the budget under the reserve or past this run's share."""
        if self.refused is not None and time.time() < self.refused[1]:
            raise self.refused[0]  # no request until the time GitHub's refusal gave
        if self.core is None or time.time() >= self.core[1]:
            # The rate_limit endpoint does not count against the budget.
            result = run(["gh", "api", "rate_limit"])
            try:
                core = json.loads(result.stdout)["resources"]["core"]
                self.note(int(core["remaining"]), int(core["limit"]), float(core["reset"]))
            except (json.JSONDecodeError, KeyError, TypeError, ValueError) as error:
                raise HelperError(f"gh api rate_limit answered no core budget: {error}") from error
        assert self.core is not None and self.allowance is not None
        remaining, reset = self.core
        if remaining < self.kept():
            raise BudgetLow(f"GitHub's REST budget has {remaining} requests left, under the {self.kept()} kept "
                            f"for delivery waits, until {clock(reset)}")
        if self.spent >= self.allowance:
            raise BudgetLow(f"this run spent its share of GitHub's REST budget ({self.spent} requests) "
                            f"until {clock(reset)}")

    def get(self, path: str) -> object:
        if path not in self.cache:
            self.budget()
            result = run(["gh", "api", "--include", path], ok=(0, 1))
            status, headers, body = parse_included(result.stdout.decode(errors="replace"))
            if status is not None:
                self.note_headers(headers)
            detail = result.stderr.decode(errors="replace").strip() or body.strip()
            if status == 429 or (status == 403 and (headers.get("x-ratelimit-remaining") == "0"
                                                    or any(m in detail.lower() for m in RATE_LIMIT_MARKERS))):
                try:
                    until = time.time() + float(headers["retry-after"])
                except (KeyError, ValueError):
                    exhausted = self.core and headers.get("x-ratelimit-remaining") == "0"
                    until = self.core[1] if exhausted else time.time() + SECONDARY_BACKOFF
                refused = BudgetLow(f"GitHub refused `gh api {path}` for its rate limit ({status}) until {clock(until)}")
                self.refused = (refused, until)
                raise refused
            if result.returncode != 0 or status is None or not 200 <= status < 300:
                raise HelperError(f"`gh api {path}` failed ({result.returncode}): {detail}")
            try:
                self.cache[path] = json.loads(body)
            except json.JSONDecodeError as error:
                raise HelperError(f"gh api {path} answered no JSON: {error}") from error
        return self.cache[path]

    def repository(self, full_name: str) -> dict:
        found = self.get(f"repos/{full_name}")
        if not isinstance(found, dict) or not found.get("default_branch"):
            raise HelperError(f"gh api repos/{full_name} named no default branch")
        return found

    def pulls_from(self, full_name: str, head_owner: str, branch: str) -> list[dict]:
        path = f"repos/{full_name}/pulls?state=all&per_page=100&head={quote(f'{head_owner}:{branch}', safe='')}"
        return self.page(path)

    def page(self, path: str) -> list[dict]:
        found = self.get(path)
        if not isinstance(found, list):
            raise HelperError(f"gh api {path} answered no list")
        if len(found) >= 100:  # a second page may hold an open pull request
            raise HelperError(f"gh api {path} listed 100 pull requests or more; judge this branch by hand")
        return found

    def contains(self, full_name: str, base: str, head: str) -> bool | None:
        """Whether GitHub's BASE contains HEAD; None when GitHub has either commit or ref not."""
        try:
            found = self.get(f"repos/{full_name}/compare/{quote(base, safe='')}...{quote(head, safe='')}?per_page=1")
        except HelperError as error:
            if missing_on_github(error):
                return None
            raise
        status = found.get("status") if isinstance(found, dict) else None
        return status in ("identical", "behind")

    def pulls_with(self, full_name: str, sha: str) -> list[dict]:
        try:
            return self.page(f"repos/{full_name}/commits/{sha}/pulls?per_page=100")
        except HelperError as error:
            if missing_on_github(error):
                return []  # GitHub has no such commit: it was never pushed there
            raise


# ---------------------------------------------------------------- worktrees


@dataclass
class Entry:
    path: str
    head: str | None = None
    branch: str | None = None  # short name
    bare: bool = False
    locked: str | None = None  # reason, "" when locked without one
    prunable: bool = False


def list_worktrees(repo: str | Path) -> list[Entry]:
    entries: list[Entry] = []
    current: Entry | None = None
    for token in git(repo, "worktree", "list", "--porcelain", "-z").stdout.decode().split("\0"):
        if token == "":
            current = None
            continue
        key, _, value = token.partition(" ")
        if key == "worktree":
            current = Entry(value)
            entries.append(current)
        elif current is None:
            continue
        elif key == "HEAD":
            current.head = value
        elif key == "branch":
            current.branch = value.removeprefix("refs/heads/")
        elif key == "bare":
            current.bare = True
        elif key == "locked":
            current.locked = value
        elif key == "prunable":
            current.prunable = True
    return entries


def admin_dir(worktree: str) -> str | None:
    try:
        text = Path(worktree, ".git").read_text(encoding="utf-8")
    except OSError:
        return None
    if not text.startswith("gitdir: "):
        return None
    found = Path(text[len("gitdir: "):].strip())
    return str(found if found.is_absolute() else Path(worktree, found))


def backlink(admin: str | Path) -> str | None:
    """The real path of the checkout a worktree entry's gitdir file names, or None when it names none.

    Git writes that file absolute, or relative to the entry with worktree.useRelativePaths."""
    try:
        gitdir = Path(admin, "gitdir").read_text(encoding="utf-8").strip()
    except OSError:
        return None
    return real(os.path.dirname(os.path.join(admin, gitdir))) if gitdir else None


def foreign_entry(common: str, top: str) -> str | None:
    """Why TOP's .git does not name a worktree entry of this repository that names TOP back, or None.

    Git lists a linked worktree by its entry's gitdir file, so a copy of a checkout, or one moved with its
    drive, can name an entry that git lists for another checkout; removing it would take that entry."""
    admin = admin_dir(top)
    if admin is None:
        return "its .git is not a file that names a worktree entry"
    if os.path.dirname(real(admin)) != real(os.path.join(common, "worktrees")):
        return f"its .git names {admin}, which is not a worktree entry of {common}"
    named = backlink(admin)
    if named != real(top):
        return f"its .git names the worktree entry of {named or 'no checkout'}, not this checkout"
    return None


def named_checkout(admin: str | Path) -> str | None:
    """The checkout path a worktree entry's gitdir file names, as written there, without resolving symlinks."""
    try:
        gitdir = Path(admin, "gitdir").read_text(encoding="utf-8").strip()
    except OSError:
        return None
    return os.path.normpath(os.path.dirname(os.path.join(admin, gitdir))) if gitdir else None


def admin_dir_of_missing(common: str, entry: Entry) -> str | None:
    """The admin directory whose gitdir file names this entry's checkout, or None when none or several do.

    The path as written decides first; the resolved path only when one entry alone resolves to it."""
    base = Path(common, "worktrees")
    if not base.is_dir():
        return None
    candidates = sorted(base.iterdir())
    found = [str(c) for c in candidates if named_checkout(c) == os.path.normpath(entry.path)]
    if not found:
        found = [str(c) for c in candidates if backlink(c) == real(entry.path)]
    return found[0] if len(found) == 1 else None


def missing(entry: Entry) -> bool:
    return entry.prunable or not os.path.lexists(os.path.join(entry.path, ".git"))


# ---------------------------------------------------------------- checks


def status_listings(worktree: str) -> tuple[bytes, bytes]:
    common = ("status", "--porcelain=v1", "-z", "--untracked-files=all", "--ignore-submodules=none")
    plain = git(worktree, *common).stdout
    ignored = git(worktree, *common, "--ignored").stdout
    return plain, ignored


def ignored_paths(listing: bytes) -> list[str]:
    paths, tokens = [], listing.decode(errors="surrogateescape").split("\0")
    skip = False
    for token in tokens:
        if skip:
            skip = False
            continue
        if len(token) < 4:
            continue
        code, path = token[:2], token[3:]
        if code[0] in "RC":
            skip = True  # the next token is the rename's source
        if code == "!!":
            paths.append(path)
    return paths


def hidden_work(top: str, admin: str) -> list[str]:
    """Work that neither status listing shows but removal deletes."""
    reasons = []
    tags = git(top, "ls-files", "-v", "-z").stdout.decode(errors="replace").split("\0")
    hidden = [t[2:] for t in tags if len(t) > 2 and (t[0].islower() or t[0] == "S")]
    if hidden:
        reasons.append(f"tracked files hidden from status (skip-worktree or assume-unchanged): {', '.join(hidden[:3])}")
    stages = git(top, "ls-files", "-s", "-z").stdout.decode(errors="surrogateescape").split("\0")
    gitlinks = [e.split("\t", 1)[1] for e in stages if e.startswith("160000 ") and "\t" in e]
    filled = [g for g in gitlinks if os.path.isdir(os.path.join(top, g)) and os.listdir(os.path.join(top, g))]
    if filled:
        reasons.append(f"submodule paths hold files that status does not show: {', '.join(filled[:3])}")
    return reasons + admin_work(top, admin)


def admin_work(cwd: str, admin: str) -> list[str]:
    """Work kept in a worktree's Git admin directory, which removal deletes with it."""
    reasons = []
    refs = git(cwd, "--git-dir", admin, "for-each-ref", "--format=%(refname)",
               "refs/worktree", "refs/bisect").stdout.decode().split()
    if refs:
        reasons.append(f"refs of its own: {', '.join(refs[:3])}")
    modules = os.path.join(admin, "modules")
    if os.path.isdir(modules) and os.listdir(modules):
        reasons.append("it has submodule repositories, whose commits this check does not see")
    busy = [name for name in IN_PROGRESS if os.path.lexists(os.path.join(admin, name))]
    if busy:
        reasons.append(f"an unfinished Git operation: {', '.join(busy)}")
    return reasons


def same_bytes(first: str, second: str) -> bool:
    try:
        a, b = os.lstat(first), os.lstat(second)
    except OSError:
        return False
    if not (stat.S_ISREG(a.st_mode) and stat.S_ISREG(b.st_mode)) or a.st_size != b.st_size:
        return False
    try:
        with open(first, "rb") as left, open(second, "rb") as right:
            while True:
                chunk = left.read(1 << 16)
                if chunk != right.read(1 << 16):
                    return False
                if not chunk:
                    return True
    except OSError:
        return False


@dataclass(frozen=True)
class Declared:
    """The paths REGENERABLE_CONFIG declares: regenerable paths and dependency directories."""
    regenerable: tuple[str, ...] = ()
    dependencies: tuple[str, ...] = ()


def declared_regenerable(top: str) -> tuple[Declared, str | None]:
    """The paths REGENERABLE_CONFIG at TOP's HEAD declares, and why it is unusable when it is."""
    found = git(top, "show", f"HEAD:{REGENERABLE_CONFIG}", ok=(0, 128))
    if found.returncode != 0:
        return Declared(), None
    try:
        config = json.loads(found.stdout)
        if not isinstance(config, dict) or not {"regenerable", "dependencies"} & config.keys():
            raise ValueError('it needs a "regenerable" or "dependencies" list')
        lists = {key: config.get(key, []) for key in ("regenerable", "dependencies")}
        for key, entries in lists.items():
            if not isinstance(entries, list) or not all(isinstance(e, str) and e for e in entries):
                raise ValueError(f'"{key}" must be a list of paths')
    except ValueError as error:
        return Declared(), f"its {REGENERABLE_CONFIG} is not usable: {error}"
    for key, entries in lists.items():
        for entry in entries:
            parts = entry.rstrip("/").split("/")
            if entry.startswith("/") or ".." in parts or "" in parts or "." in parts or parts[0] == ".agent":
                return Declared(), (f"its {REGENERABLE_CONFIG} names {entry}, "
                                    "which is not a relative path outside .agent/")
            if key == "dependencies" and not entry.endswith("/"):
                return Declared(), (f"its {REGENERABLE_CONFIG} names {entry} as dependencies "
                                    "without the / that marks a directory")
    return Declared(tuple(lists["regenerable"]), tuple(lists["dependencies"])), None


def ignored_reason(relative: str, worktree: str, main: str | None, declared: Declared = Declared()) -> str | None:
    """None when losing this ignored path loses nothing, else why it keeps the worktree."""
    directory = relative.endswith("/")
    parts = relative.rstrip("/").split("/")
    if ".agent" in parts:
        # Before delivery-wait put its state at the checkout's top, it wrote it below the directory a wait ran in.
        if not directory and parts[-3:-1] == [".agent", "waits"] and WAIT_STATE.fullmatch(parts[-1]):
            return None
        return f"ignored {relative} is an agent's note"
    if directory:
        return f"ignored {relative} hides its contents, such as a nested repository"
    if any(part in DEPENDENCY_DIRS for part in parts[:-1]) or any(
            relative.startswith(d) for d in declared.dependencies):
        return None
    output = any(part in OUTPUT_DIRS for part in parts[:-1]) or any(
        relative == d or (d.endswith("/") and relative.startswith(d)) for d in declared.regenerable)
    secret = any(SECRET_FILE.search(part) for part in parts) or (
        any(SECRET_NAME.search(part) for part in parts) and not (output and GENERATED_CODE.fullmatch(parts[-1])))
    if not secret and (output or OUTPUT_FILE.fullmatch(parts[-1])):
        return None
    if main is not None:
        copy = os.path.join(main, relative)
        target = real(copy)
        if inside(target, real(main)) and not inside(target, real(worktree)) and same_bytes(
                os.path.join(worktree, relative), copy):
            return None
    return f"ignored {relative} is not build output or a copy of the main worktree's file"


def recent_change(top: str, admin: str | None, since: float, skip_git_dir: bool) -> str | None:
    """The first path under TOP, or Git admin file, changed since SINCE."""
    for name in ADMIN_FILES if admin else ():
        try:
            if os.lstat(os.path.join(admin, name)).st_mtime >= since:
                return f"{name} in its Git admin directory"
        except OSError:
            continue
    problems: list[str] = []
    for directory, dirs, files in os.walk(top, onerror=lambda error: problems.append(str(error))):
        if skip_git_dir and directory == top and ".git" in dirs:
            dirs.remove(".git")
        for name in [*dirs, *files, ""]:
            path = os.path.join(directory, name) if name else directory
            try:
                if os.lstat(path).st_mtime >= since:
                    return os.path.relpath(path, top)
            except OSError as error:
                problems.append(str(error))
        if problems:
            break
    return f"cannot read all of it ({problems[0]})" if problems else None


def open_paths() -> list[tuple[int, str, str]]:
    """(pid, use, path) for every file a process of this user has as its cwd, executable, mapping or open file."""
    me, found = os.getpid(), []
    if os.path.isdir("/proc/self/fd"):
        for pid_text in os.listdir("/proc"):
            if not pid_text.isdigit() or int(pid_text) == me:
                continue
            base = f"/proc/{pid_text}"
            for use in ("cwd", "exe", "root"):
                try:
                    found.append((int(pid_text), use, os.readlink(f"{base}/{use}")))
                except OSError:
                    pass
            try:
                for fd in os.listdir(f"{base}/fd"):
                    try:
                        found.append((int(pid_text), "open file", os.readlink(f"{base}/fd/{fd}")))
                    except OSError:
                        pass
            except OSError:
                pass
            try:
                with open(f"{base}/maps", encoding="utf-8", errors="surrogateescape") as maps:
                    for line in maps:
                        fields = line.split(None, 5)
                        if len(fields) == 6 and fields[5].startswith("/"):
                            found.append((int(pid_text), "mapped file", fields[5].rstrip("\n")))
            except OSError:
                pass
        return found
    if shutil.which("lsof") is None:
        raise HelperError("cannot list running processes: no /proc and no lsof")
    result = run(["lsof", "-n", "-P", "-w", "-F", "pfn"], ok=(0, 1))
    pid, use = 0, "open file"
    for line in result.stdout.decode(errors="surrogateescape").splitlines():
        if line.startswith("p"):
            pid = int(line[1:])
        elif line.startswith("f"):
            use = {"cwd": "cwd", "txt": "exe", "rtd": "root"}.get(line[1:], "open file")
        elif line.startswith("n") and pid != me and line[1:].startswith("/"):
            found.append((pid, use, line[1:]))
    return found


def process_using(top: str, processes: list[tuple[int, str, str]]) -> str | None:
    resolved = real(top)
    for pid, use, path in processes:
        path = path.removesuffix(" (deleted)")
        if inside(path, top) or inside(path, resolved):
            return f"process {pid} uses it ({use} {path})"
    return None


def is_ancestor(repo: str, older: str, newer: str) -> bool | None:
    if older == newer:
        return True
    code = git(repo, "merge-base", "--is-ancestor", older, newer, ok=(0, 1, 128)).returncode
    return {0: True, 1: False}.get(code)


# ---------------------------------------------------------------- merged


@dataclass
class Merge:
    merged: bool | None
    reason: str | None = None
    pull_request: int | None = None
    landed: bool = False  # its pull request was closed unmerged, and the default branch holds its change
    cached: bool = False  # from an earlier run's answer
    local: bool = False  # rests on a local remote-tracking branch, which a fetch can change: never saved


def holds_change(repo: str, tip: str, head: str) -> bool | str:
    """Whether merging HEAD into TIP changes nothing, so TIP holds every change HEAD makes.

    The merge ignores merge attributes, since a driver such as `ours` resolves a conflict to TIP's version and
    would make a change TIP lacks look held. Returns the reason git could not tell instead, such as merge
    attributes in the Git directory's info/attributes, which nothing turns off, or a merge.default driver, which
    applies to every path with no merge attribute."""
    info = Path(git_text(repo, "rev-parse", "--git-path", "info/attributes"))
    info = info if info.is_absolute() else Path(repo) / info
    try:
        if re.search(r"(^|\s)[-!]?merge\b", info.read_text(encoding="utf-8", errors="replace"), re.MULTILINE):
            return f"{info} sets a merge attribute"
    except OSError:
        pass  # no info/attributes
    driver = git(repo, "config", "--get", "merge.default", ok=(0, 1)).stdout.decode().strip()
    if driver:
        return f"merge.default names the merge driver {driver}"
    empty = git_text(repo, "hash-object", "-t", "tree", os.devnull)
    result = run(["git", f"--attr-source={empty}", "-c", f"core.attributesFile={os.devnull}", "merge-tree",
                  "--write-tree", "--no-messages", tip, head], cwd=repo, extra={"GIT_ATTR_NOSYSTEM": "1"},
                 ok=(0, 1, 128, 129))
    if result.returncode == 1:  # a conflict: TIP does not hold the change
        return False
    if result.returncode == 129:
        return "git merge-tree --write-tree with --attr-source needs git 2.42 or newer"
    if result.returncode != 0:
        return (result.stderr.decode(errors="replace").strip().splitlines() or ["git merge-tree failed"])[0]
    return result.stdout.decode().split("\n", 1)[0].strip() == git_text(repo, "rev-parse", f"{tip}^{{tree}}")


def choose_remote(repo: str, branch: str | None) -> str | None:
    for key in ([f"branch.{branch}.pushRemote"] if branch else []) + ["remote.pushDefault"] + (
            [f"branch.{branch}.remote"] if branch else []):
        value = git_config(repo, key)
        if value and value != ".":
            return value
    remotes = git_text(repo, "remote").split()
    if "origin" in remotes:
        return "origin"
    return remotes[0] if len(remotes) == 1 else None


def closed_landed(repo: str, head: str, pulls: list[dict], remote: str, full_name: str, default: str,
                  github: GitHub) -> Merge | None:
    """Whether the first pull request closed unmerged whose head contains HEAD landed its change on the default
    branch; None when no closed pull request's head contains HEAD."""
    for pull in sorted((p for p in pulls if p.get("state") == "closed" and not p.get("merged_at")),
                       key=lambda p: p["number"]):
        contained = is_ancestor(repo, head, pull["head"]["sha"])
        if contained is None:
            contained = github.contains(full_name, pull["head"]["sha"], head)
        if not contained:
            continue
        ref = f"refs/remotes/{remote}/{default}"
        tip = git(repo, "rev-parse", "--verify", "-q", f"{ref}^{{commit}}", ok=(0, 1)).stdout.decode().strip()
        closed_unmerged = f"pull request #{pull['number']} was closed unmerged, and {remote}/{default} here"
        if not tip:
            return Merge(False, f"{closed_unmerged} is missing", local=True)
        holds = holds_change(repo, tip, head)
        if isinstance(holds, str):
            return Merge(False, f"{closed_unmerged} could not be merged with HEAD to see whether it holds its change "
                                f"({holds})", local=True)
        if not holds:
            return Merge(False, f"{closed_unmerged} does not hold its change", local=True)
        # The tip here must be one GitHub's default branch has: a fetch from before a force-push says nothing.
        if not github.contains(full_name, default, tip):
            return Merge(False, f"{closed_unmerged} holds its change, but GitHub's {default} does not contain "
                                f"that tip {tip[:12]}", local=True)
        return Merge(True, pull_request=pull["number"], landed=True, local=True)
    return None


def merge_state(repo: str, entry: Entry, github: GitHub) -> Merge:
    head, branch = entry.head, entry.branch
    if not head:
        return Merge(False, "it has no commit")
    remote = choose_remote(repo, branch)
    if remote is None:
        return Merge(False, "it has no remote to check its pull requests on")
    # The configured URL first, then the one insteadOf rewrites it to.
    urls = [git_config(repo, f"remote.{remote}.url") or "",
            run(["git", "ls-remote", "--get-url", remote], cwd=repo).stdout.decode().strip()]
    match = next((m for m in map(GITHUB_URL.match, urls) if m), None)
    if not match:
        return Merge(False, f"its remote {remote} is not a GitHub repository")
    owner, name = match["owner"], match["name"]
    info = github.repository(f"{owner}/{name}")
    full_name, default = info.get("full_name") or f"{owner}/{name}", info["default_branch"]
    owner = full_name.split("/")[0]
    if branch is None:
        # The local remote-tracking ref first; GitHub's own branch when that is missing or behind.
        ref = f"refs/remotes/{remote}/{default}"
        if git(repo, "rev-parse", "--verify", "-q", ref, ok=(0, 1)).returncode == 0 and is_ancestor(repo, head, ref):
            return Merge(True)
        if github.contains(full_name, default, head):
            return Merge(True)
        return Merge(False, f"it is detached at {head[:12]}, which {remote}/{default} does not contain", local=True)
    if branch == default:
        return Merge(False, "it is on the default branch")
    # A pull request's head is the branch's own name, or the upstream it pushes to; a branch
    # started from the default branch often tracks it, and its pull request is still its own name.
    merge_ref = git_config(repo, f"branch.{branch}.merge")
    upstream = merge_ref.removeprefix("refs/heads/") if merge_ref and git_config(
        repo, f"branch.{branch}.remote") == remote else None
    names = [branch]
    bases = [full_name] + ([info["parent"]["full_name"]] if isinstance(info.get("parent"), dict) else [])

    def own(pull: dict) -> bool:
        repository = (pull.get("head") or {}).get("repo") or {}
        return str(repository.get("full_name", "")).lower() == full_name.lower()

    def from_branch(name: str) -> list[dict]:
        return [p for base in bases for p in github.pulls_from(base, owner, name)
                if own(p) and p["head"].get("ref") == name]

    pulls = from_branch(branch)
    if not pulls and upstream and upstream not in (branch, default):
        names.append(upstream)  # pushed under its upstream's name
        pulls = from_branch(upstream)
    opened = sorted((p["number"], p["head"]["ref"]) for p in pulls if p.get("state") == "open")
    if opened:
        return Merge(False, f"open pull request #{opened[0][0]} from {opened[0][1]}")
    merged = [p for p in pulls if p.get("merged_at")]
    if not merged:
        found = [p for base in bases for p in github.pulls_with(base, head) if own(p)]
        merged = [p for p in found if p.get("merged_at")]
        # A fork and its parent number pull requests apart; each answer's URL names its repository.
        seen = {(q.get("url"), q["number"]) for q in pulls}
        pulls += [p for p in found if (p.get("url"), p["number"]) not in seen]
    unknown = []
    for pull in sorted(merged, key=lambda p: p["number"]):
        contained = is_ancestor(repo, head, pull["head"]["sha"])
        if contained is None:  # the pull request's head is not here: ask GitHub, which keeps it
            contained = github.contains(full_name, pull["head"]["sha"], head)
        if contained:
            return Merge(True, pull_request=pull["number"])
        if contained is None:
            unknown.append(pull["number"])
    if unknown:
        return Merge(False, f"neither this repository nor GitHub shows pull request #{unknown[0]}'s head "
                            f"containing HEAD {head[:12]}")
    # A pull request closed unmerged whose change is already on the default branch, such as one closed after a
    # squash merge answered an error but landed its commit, counts as merged, even on a branch name an earlier
    # merged pull request used.
    landed = closed_landed(repo, head, pulls, remote, full_name, default, github)
    if landed is not None and landed.merged:
        return landed
    if merged:
        numbers = ", ".join(f"#{p['number']}" for p in merged)
        return Merge(False, f"HEAD {head[:12]} has commits merged pull request {numbers} does not contain",
                     local=landed is not None)
    if landed is not None:
        return landed
    return Merge(False, f"no merged pull request from {' or '.join(names)}")


# ---------------------------------------------------------------- outcome


@dataclass
class Outcome:
    path: str
    repository: str
    kind: str  # linked, main or clone
    branch: str | None
    head: str | None
    merged: bool | None = None  # None when GitHub was not asked: a local reason kept it first
    pull_request: int | None = None
    landed: bool = False
    outcome: str = "kept"  # removed, would-remove or kept
    reasons: list[str] = field(default_factory=list)
    branch_outcome: str | None = None
    lock: str | None = None

    def as_json(self) -> dict:
        return {"path": self.path, "repository": self.repository, "kind": self.kind, "branch": self.branch,
                "head": self.head, "merged": self.merged, "pullRequest": self.pull_request, "landed": self.landed,
                "outcome": self.outcome, "reasons": self.reasons, "branchOutcome": self.branch_outcome,
                "lock": self.lock}

    def line(self) -> str:
        detail = "; ".join(self.reasons)
        if self.outcome != "kept":
            how = "landed" if self.landed else "merged"
            detail = f"{how}{f' in #{self.pull_request}' if self.pull_request else ''}"
        extra = "; ".join(x for x in (self.lock, self.branch_outcome) if x)
        return f"{self.outcome.replace('-', ' ')}: {self.path} ({detail}{'; ' + extra if extra else ''})"


@dataclass
class Snapshot:
    status: bytes
    ignored: bytes
    head: str
    branch_sha: str | None


class Answers:
    """GitHub's answers about worktree HEADs, kept across runs in the user's cache directory."""

    def __init__(self) -> None:
        base = os.environ.get("XDG_CACHE_HOME") or os.path.join(os.path.expanduser("~"), ".cache")
        self.file = Path(base) / CACHE_FILE
        self.saved = self.read()
        self.new: dict[str, dict] = {}

    def read(self) -> dict[str, dict]:
        try:
            found = json.loads(self.file.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            return {}
        answers = found.get("answers") if isinstance(found, dict) and found.get("schemaVersion") == 1 else None
        return {k: v for k, v in answers.items() if isinstance(v, dict)} if isinstance(answers, dict) else {}

    @staticmethod
    def key(common: str, entry: Entry) -> str:
        return json.dumps([real(common), entry.branch, entry.head])

    def get(self, common: str, entry: Entry) -> Merge | None:
        found = self.new.get(self.key(common, entry)) or self.saved.get(self.key(common, entry))
        try:
            if found is None or time.time() - float(found["at"]) > KEEP_ANSWER_SECONDS and not found["merged"]:
                return None
            return Merge(bool(found["merged"]), found.get("reason"), found.get("pullRequest"),
                         bool(found.get("landed")), cached=True)
        except (KeyError, TypeError, ValueError):
            return None

    def put(self, common: str, entry: Entry, merge: Merge) -> None:
        self.new[self.key(common, entry)] = {"merged": bool(merge.merged), "reason": merge.reason,
                                             "pullRequest": merge.pull_request, "landed": merge.landed,
                                             "at": time.time()}

    def save(self) -> None:
        """Merge this run's answers into the file, which other runs may have written since it was read."""
        if not self.new:
            return
        now = time.time()
        answers = {k: v for k, v in {**self.read(), **self.new}.items()
                   if isinstance(v.get("at"), (int, float)) and now - v["at"] <= CACHE_SECONDS}
        try:
            self.file.parent.mkdir(parents=True, exist_ok=True)
            temporary = self.file.with_name(f".{self.file.name}.{os.getpid()}.tmp")
            temporary.write_text(json.dumps({"schemaVersion": 1, "answers": answers}), encoding="utf-8")
            os.replace(temporary, self.file)
        except OSError:
            pass  # A cache that cannot be written costs the next run its GitHub requests only.


class Run:
    def __init__(self, remove: bool, include_clone: bool, just_merged: list[str], deleted: list[str]) -> None:
        self.remove, self.include_clone = remove, include_clone
        self.just_merged = {real(p) for p in just_merged}
        self.deleted = list(dict.fromkeys(deleted))
        # What each --checkout-deleted path selects, from select_deleted: one (repository, registered path), or
        # None when it matches several missing worktrees and so says nothing about which checkout was deleted.
        self.selection: dict[str, tuple[str, str] | None] = {}
        self.deleted_seen: set[str] = set()
        self.github = GitHub()
        self.answers = Answers()
        self.budget_low: str | None = None
        self.outcomes: list[Outcome] = []
        self.errors: list[str] = []
        # Paths kept whole, and linked entries by repository and path: two repositories can each register a
        # missing worktree at one path.
        self.seen: set[str | tuple[str, str]] = set()
        self.here = real(os.getcwd())
        self._processes: list[tuple[int, str, str]] | None = None

    def processes(self, fresh: bool = False) -> list[tuple[int, str, str]]:
        if fresh or self._processes is None:
            self._processes = open_paths()
        return self._processes

    # -- entry points

    def path(self, given: str) -> None:
        path = os.path.abspath(given)
        if not os.path.isdir(path):
            raise HelperError(f"{given} is not a directory")
        gitdir = admin_dir(path)
        if os.path.isfile(os.path.join(path, ".git")) and (gitdir is None or not os.path.isdir(gitdir)):
            # A linked worktree whose repository is gone: nothing can show it merged.
            self.keep(path, gitdir or "", "linked",
                      f"its .git file points to {gitdir or 'nothing'}, which is not a directory")
            return
        bare = git_text(path, "rev-parse", "--is-bare-repository") == "true"
        common = git_text(path, "rev-parse", "--path-format=absolute", "--git-common-dir")
        git_dir = git_text(path, "rev-parse", "--path-format=absolute", "--git-dir")
        if bare:
            if real(git_dir) != real(path):
                raise HelperError(f"{given} is inside a bare repository; name the repository's directory")
            self.repository(common, None, list_worktrees(path)[1:], clone=False)
            return
        top = git(path, "rev-parse", "--show-toplevel", ok=(0, 128))
        if top.returncode != 0 or real(top.stdout.decode().strip()) != real(path):
            raise HelperError(f"{given} is not the top of a checkout or a bare repository")
        entries = list_worktrees(path)
        main = entries[0] if entries and not entries[0].bare else None
        # Only PATH is judged: a .git that links to another checkout's makes git list that checkout instead.
        if real(git_dir) != real(common):
            mine = [e for e in entries if real(e.path) == real(path)]
            if not mine:
                self.keep(path, common, "linked", foreign_entry(common, path) or "git worktree list does not list it")
                return
            self.repository(common, main, mine, clone=False)
            return
        listed = entries[0].path if entries else None
        # Git lists the common directory itself as the main worktree when its name does not end in /.git,
        # as for git clone --separate-git-dir: PATH is then that repository's checkout, not a link to another.
        if listed is None or real(listed) not in (real(path), real(common)):
            self.keep(path, common, "main", f"its repository's main checkout is elsewhere: {listed or 'none listed'}")
            return
        self.repository(common, main, entries[1:], clone=self.include_clone)

    def keep(self, path: str, repository: str, kind: str, reason: str) -> None:
        """Report PATH kept for REASON, judging nothing else."""
        self.seen.add(os.path.normpath(path))
        outcome = Outcome(path, repository, kind, None, None)
        outcome.reasons.append(reason)
        self.outcomes.append(outcome)

    def select_deleted(self, paths: list[str]) -> None:
        """Resolve each --checkout-deleted path against every nominated repository's missing worktrees, before
        any is judged, so one path names at most one of them.

        The path as git registered it decides first; else its resolved form, so a path given through a symlink,
        such as /tmp or /var on macOS, names the same checkout. A path that matches several selects none."""
        found: set[tuple[str, str]] = set()
        for given in paths:
            try:
                top = os.path.abspath(given)
                common = real(git_text(top, "rev-parse", "--path-format=absolute", "--git-common-dir"))
                found |= {(common, os.path.normpath(e.path)) for e in list_worktrees(top) if not e.bare and missing(e)}
            except Exception:  # judging the path reports it
                continue
        for given in self.deleted:
            exact = os.path.normpath(os.path.abspath(given))
            matches = [m for m in found if m[1] == exact] or [m for m in found if real(m[1]) == real(given)]
            if matches:
                self.selection[given] = matches[0] if len(matches) == 1 else None

    def repository(self, common: str, main: Entry | None, entries: list[Entry], clone: bool) -> None:
        main_path = main.path if main else None
        # A worktree this run merged comes first, so the budget left for the run reaches it.
        for entry in sorted(entries, key=lambda e: real(e.path) not in self.just_merged):
            key = (real(common), os.path.normpath(entry.path))
            if key in self.seen or key[1] in self.seen:
                continue
            self.seen.add(key)
            outcome = Outcome(entry.path, common, "linked", entry.branch, entry.head)
            self.outcomes.append(outcome)
            try:
                if missing(entry):
                    self.missing(common, entry, outcome)
                else:
                    self.linked(common, entry, main_path, outcome)
            except BudgetLow as error:
                self.unasked(outcome, error)
            except Exception as error:  # report it and judge the rest
                self.failed(outcome, error)
        if clone and main is not None:
            key = os.path.normpath(main.path)
            if key not in self.seen:
                self.seen.add(key)
                outcome = Outcome(main.path, common, "clone", main.branch, main.head)
                self.outcomes.append(outcome)
                try:
                    self.clone(common, main, outcome)
                except BudgetLow as error:
                    self.unasked(outcome, error)
                except Exception as error:  # report it and judge the rest
                    self.failed(outcome, error)

    def unasked(self, outcome: Outcome, error: BudgetLow) -> None:
        """Keep a worktree GitHub was not asked about because its budget is low; this is no error."""
        self.budget_low = self.budget_low or str(error)
        outcome.outcome = "kept"
        outcome.reasons.append(f"not checked on GitHub: {error}; run the helper again then")

    def failed(self, outcome: Outcome, error: Exception) -> None:
        """Record an error; a worktree already removed stays reported as removed."""
        text = str(error) if isinstance(error, HelperError) else f"{type(error).__name__}: {error}"
        self.errors.append(f"{outcome.path}: {text}")
        if outcome.outcome == "removed":
            outcome.branch_outcome = f"{outcome.branch_outcome or 'after removing it'}; then failed: {text}"
        else:
            outcome.outcome = "kept"
            outcome.reasons.append(f"could not check it: {text}")

    # -- judging

    def merge(self, common: str, entry: Entry, top: str, fresh: bool = False) -> Merge:
        """Whether ENTRY is merged: an earlier run's answer unless FRESH or this run just merged it."""
        if not fresh and real(top) not in self.just_merged:
            found = self.answers.get(common, entry)
            if found is not None:
                return found
        found = merge_state(common, entry, self.github)
        if not found.local:
            self.answers.put(common, entry, found)
        return found

    def judge(self, top: str, entry: Entry, common: str, main: str | None, admin: str | None,
              kind: str, outcome: Outcome) -> tuple[list[str], Snapshot | None]:
        """The reasons to keep a present checkout, and the snapshot its removal re-checks.

        Local reasons come first, and a checkout kept for one is not asked about on GitHub; the
        no-change-in-a-day rule and a clone's checks apply once GitHub calls it merged."""
        reasons: list[str] = []
        own_lock = entry.locked == LOCK_REASON
        if entry.locked is not None and not own_lock:
            reasons.append(f"locked{f' ({entry.locked})' if entry.locked else ''}")
        if inside(self.here, real(top)):
            reasons.append("this helper runs inside it")
        plain, ignored = status_listings(top)
        reasons += hidden_work(top, admin or os.path.join(top, ".git"))
        declared, unusable = declared_regenerable(top)
        if unusable:
            reasons.append(unusable)
        if plain:
            changed = [t[3:] for t in plain.decode(errors="replace").split("\0") if len(t) > 3][:3]
            reasons.append(f"changes or untracked files: {', '.join(changed)}")
        kept = [why for why in (ignored_reason(p, top, main, declared) for p in ignored_paths(ignored)) if why]
        reasons += kept[:3] + ([f"{len(kept) - 3} more ignored paths like these"] if len(kept) > 3 else [])
        used = process_using(top, self.processes())
        if used:
            reasons.append(used)
        if reasons:
            return reasons, None
        merge = self.merge(common, entry, top)
        if merge.merged and real(top) not in self.just_merged:  # the costly walk only decides a removal
            changed_path = recent_change(top, admin, time.time() - RECENT_SECONDS, skip_git_dir=kind == "clone")
            if changed_path:
                reasons.append(f"changed in the last day: {changed_path}")
        if merge.merged and merge.cached and not reasons:
            merge = self.merge(common, entry, top, fresh=True)  # an earlier run's answer never decides a removal
        outcome.merged, outcome.pull_request, outcome.landed = merge.merged, merge.pull_request, merge.landed
        if not merge.merged:
            return [merge.reason or "not merged"], None
        return reasons, Snapshot(plain, ignored, entry.head or "", self.branch_sha(common, entry.branch))

    def branch_sha(self, common: str, branch: str | None) -> str | None:
        if branch is None:
            return None
        result = git(common, "rev-parse", "--verify", "-q", f"refs/heads/{branch}^{{commit}}", ok=(0, 1))
        return result.stdout.decode().strip() or None

    def recheck(self, top: str, common: str, main: str | None, admin: str | None, kind: str,
                before: Snapshot, branch: str | None) -> str | None:
        """Why the checkout no longer matches its check, or None."""
        entries = {os.path.normpath(e.path): e for e in list_worktrees(common)}
        entry = entries.get(os.path.normpath(top))
        if entry is None or missing(entry):
            return "it is no longer a registered, present worktree"
        if entry.locked is not None and entry.locked != LOCK_REASON:
            return "it was locked"
        foreign = foreign_entry(common, top) if kind == "linked" else None
        if foreign:
            return foreign
        if entry.head != before.head or entry.branch != branch:
            return "its HEAD or branch moved"
        if self.branch_sha(common, branch) != before.branch_sha:
            return "its branch moved"
        if status_listings(top) != (before.status, before.ignored):
            return "its status changed"
        hidden = hidden_work(top, admin or os.path.join(top, ".git"))
        if hidden:
            return hidden[0]
        declared, unusable = declared_regenerable(top)
        if unusable:
            return unusable
        for relative in ignored_paths(before.ignored):
            if ignored_reason(relative, top, main, declared):
                return f"its ignored {relative} changed"
        used = process_using(top, self.processes(fresh=True))
        if used:
            return used
        if real(top) not in self.just_merged:
            changed = recent_change(top, admin, time.time() - RECENT_SECONDS, skip_git_dir=kind == "clone")
            if changed:
                return f"it changed: {changed}"
        return None

    def lift_own_lock(self, common: str, entry: Entry, outcome: Outcome) -> None:
        if entry.locked != LOCK_REASON:
            return
        if self.remove:
            git(common, "worktree", "unlock", entry.path)
            outcome.lock = "unlocked: its checkout is back"
        else:
            outcome.lock = "would unlock: its checkout is back"

    def linked(self, common: str, entry: Entry, main: str | None, outcome: Outcome) -> None:
        foreign = foreign_entry(common, entry.path)
        if foreign:
            outcome.reasons.append(foreign)
            return
        self.lift_own_lock(common, entry, outcome)
        admin = admin_dir(entry.path)
        reasons, snapshot = self.judge(entry.path, entry, common, main, admin, "linked", outcome)
        if reasons or snapshot is None:
            outcome.reasons = reasons
            return
        if not self.remove:
            outcome.outcome = "would-remove"
            if entry.branch:
                outcome.branch_outcome = f"would delete branch {entry.branch} if it still points at {snapshot.head[:12]}"
            return
        changed = self.recheck(entry.path, common, main, admin, "linked", snapshot, entry.branch)
        if changed:
            outcome.reasons = [f"changed after its check: {changed}"]
            return
        git(common, "-c", "status.showUntrackedFiles=all", "worktree", "remove", entry.path)
        outcome.outcome = "removed"
        if entry.branch:
            outcome.branch_outcome = delete_branch_if_unmoved(common, entry.branch, snapshot.head)

    def missing(self, common: str, entry: Entry, outcome: Outcome) -> None:
        me = (real(common), os.path.normpath(entry.path))
        chosen = [given for given, selected in self.selection.items() if selected == me]
        unclear = [given for given, selected in self.selection.items() if selected is None and
                   (os.path.normpath(os.path.abspath(given)) == me[1] or real(given) == real(entry.path))]
        self.deleted_seen.update(chosen + unclear)
        if chosen:
            try:
                self.deleted_checkout(common, entry, outcome)
            finally:
                # Kept, with its checkout still missing, whatever stopped its check: it stays locked like any
                # other missing entry.
                if outcome.outcome not in ("removed", "would-remove") and missing(entry):
                    self.lock_missing(common, entry, outcome)
            return
        if unclear:
            outcome.reasons.append(f"another missing worktree matches {unclear[0]} too, so it does not say "
                                   "which checkout was deleted")
        outcome.reasons.append("its checkout is missing, with no evidence that it was deleted")
        self.lock_missing(common, entry, outcome)

    def lock_missing(self, common: str, entry: Entry, outcome: Outcome) -> None:
        """Lock a kept missing entry under --remove, so git gc cannot prune it and its saved index."""
        if entry.locked is not None:
            outcome.lock = f"locked{f' ({entry.locked})' if entry.locked else ''}"
        elif self.remove:
            git(common, "worktree", "lock", "--reason", LOCK_REASON, entry.path)
            outcome.lock = "locked it so git gc cannot prune it"
        else:
            outcome.lock = "would lock it so git gc cannot prune it"

    def deleted_checkout(self, common: str, entry: Entry, outcome: Outcome) -> None:
        if entry.locked is not None and entry.locked != LOCK_REASON:
            outcome.reasons.append(f"its checkout is missing and it is locked ({entry.locked})")
            return
        admin = admin_dir_of_missing(common, entry)
        index = os.path.join(admin, "index") if admin else None
        if index is None or not os.path.isfile(index):
            outcome.reasons.append("its saved index is missing, so what it staged is unknown")
            return
        staged = run(["git", "diff-index", "--cached", "--quiet", entry.head or "HEAD"], cwd=common,
                     extra={"GIT_INDEX_FILE": index}, ok=(0, 1)).returncode
        if staged != 0:
            outcome.reasons.append("its saved index holds staged changes")
            return
        kept = admin_work(common, admin)
        if kept:
            outcome.reasons += kept
            return
        # Its entry is removed on this answer, so an earlier run's answer does not count.
        merge = self.merge(common, entry, entry.path, fresh=True)
        outcome.merged, outcome.pull_request, outcome.landed = merge.merged, merge.pull_request, merge.landed
        if not merge.merged:
            outcome.reasons.append(merge.reason or "not merged")
            return
        if not self.remove:
            outcome.outcome = "would-remove"
            if entry.locked == LOCK_REASON:
                outcome.lock = "would unlock it first"
            return
        fresh = {os.path.normpath(e.path): e for e in list_worktrees(common)}.get(os.path.normpath(entry.path))
        if fresh is None or not missing(fresh) or fresh.head != entry.head or fresh.locked != entry.locked:
            outcome.reasons.append("it changed after its check: its checkout is back, or its entry moved")
            return
        if entry.locked == LOCK_REASON:
            git(common, "worktree", "unlock", entry.path)
            outcome.lock = "unlocked it first"
        git(common, "worktree", "remove", entry.path)
        outcome.outcome = "removed"
        if entry.branch:
            outcome.branch_outcome = delete_branch_if_unmoved(common, entry.branch, entry.head or "")

    def clone_shape(self, common: str, top: str) -> str | None:
        """Why the clone cannot be deleted whole: worktrees that hang off it, or a Git directory elsewhere."""
        others = [e.path for e in list_worktrees(common)[1:]]
        if others:
            return f"other worktrees hang off it: {', '.join(others[:3])}"
        if real(common) != real(os.path.join(top, ".git")):
            return "its Git directory is outside it"
        return None

    def clone(self, common: str, main: Entry, outcome: Outcome) -> None:
        top = main.path
        shape = self.clone_shape(common, top)
        if shape:
            outcome.reasons.append(shape)
            return
        reasons, snapshot = self.judge(top, main, common, None, common, "clone", outcome)
        if snapshot is not None:
            reasons += self.clone_reasons(common, top, outcome)
        if reasons or snapshot is None:
            outcome.reasons = reasons
            return
        if not self.remove:
            outcome.outcome = "would-remove"
            return
        changed = self.clone_shape(common, top) or self.recheck(
            top, common, None, common, "clone", snapshot, main.branch) or (
            "; ".join(self.clone_reasons(common, top, outcome)) or None)
        if changed:
            outcome.reasons = [f"changed after its check: {changed}"]
            return
        parked = os.path.join(os.path.dirname(top), f".{os.path.basename(top)}.removing-{os.getpid()}")
        os.rename(top, parked)  # it disappears whole, or not at all
        try:
            shutil.rmtree(parked)
        except OSError as error:
            outcome.reasons = [f"moved it to {parked}, but deleting that failed: {error}"]
            self.errors.append(f"{top}: moved to {parked}, but deleting it failed: {error}")
            return
        outcome.outcome = "removed"

    def clone_reasons(self, common: str, top: str, outcome: Outcome) -> list[str]:
        """What a standalone clone would lose: commits no remote or merged pull request has, or its users."""
        safe: list[str] = []
        for remote in git_text(common, "remote").split():
            url = run(["git", "ls-remote", "--get-url", remote], cwd=common).stdout.decode().strip()
            if is_local_url(url) and real(os.path.join(top, url.removeprefix("file://"))) in self.clone_paths(top):
                continue  # a remote that is this clone itself vouches for nothing
            listing = git(common, "ls-remote", "--heads", remote).stdout.decode().splitlines()
            for line in listing:
                sha = line.split("\t", 1)[0]
                if git(common, "cat-file", "-e", f"{sha}^{{commit}}", ok=(0, 1, 128)).returncode == 0:
                    safe.append(sha)
        if outcome.head:
            safe.append(outcome.head)  # merged: its pull request's head contains it
        refs = git(common, "for-each-ref", "--format=%(refname)%00%(objectname)%00%(objecttype)%00%(*objecttype)")
        local: list[tuple[str, str]] = []
        for line in refs.stdout.decode().splitlines():
            name, sha, kind, peeled = line.split("\0")
            if name.startswith("refs/remotes/"):
                continue
            if (peeled or kind) != "commit":
                return [f"{name} points at a {(peeled or kind)}, not a commit"]
            local.append((name, sha))
        reasons = []
        for name, sha in local:
            # --not on the command line does not reach revisions read from stdin, so each is ^-prefixed.
            spare = run(["git", "rev-list", "--max-count=1", sha, "--stdin"], cwd=common,
                        stdin="".join(f"^{tip}\n" for tip in safe).encode())
            if spare.stdout.strip():
                reasons.append(f"{name} has commits that no remote branch or merged pull request has")
                break
        users = self.remote_users(top)
        if users:
            reasons.append(f"{users[0]} uses it as a remote")
        return reasons

    @staticmethod
    def clone_paths(top: str) -> set[str]:
        return {real(top), real(os.path.join(top, ".git"))}

    def remote_users(self, top: str) -> list[str]:
        """Repositories beside TOP, bare ones included, whose remotes, push URLs or object alternates point into it."""
        targets, users = self.clone_paths(top), []
        parent = os.path.dirname(os.path.normpath(top))
        try:
            siblings = sorted(os.listdir(parent))
        except OSError:
            return []
        for name in siblings:
            candidate = os.path.join(parent, name)
            if real(candidate) == real(top) or not os.path.isdir(candidate):
                continue
            found = git(candidate, "rev-parse", "--path-format=absolute", "--git-common-dir", ok=(0, 128))
            if found.returncode != 0:
                continue
            common = found.stdout.decode().strip()
            if inside(real(common), real(top)):
                continue  # a directory inside the clone itself
            result = git(candidate, "config", "--get-regexp", r"^remote\..*\.(push)?url$", ok=(0, 1))
            urls = [line.split(" ", 1)[-1] for line in result.stdout.decode().splitlines()]
            try:
                lines = Path(common, "objects/info/alternates").read_text().splitlines()
            except OSError:
                lines = []
            # Git reads a relative alternate against the borrowing repository's objects directory.
            alternates = [real(os.path.join(common, "objects", a.strip())) for a in lines if a.strip()]
            if any(real(os.path.join(candidate, u.removeprefix("file://"))) in targets for u in urls if is_local_url(u)) \
                    or any(inside(a, real(os.path.join(top, ".git"))) for a in alternates):
                users.append(candidate)
        return users


def is_local_url(url: str) -> bool:
    return url.startswith("file://") or ("://" not in url and not re.match(r"^[^/]+:", url))


def delete_branch_if_unmoved(repo: str, branch: str, proven: str) -> str:
    """Delete BRANCH only while it still points at PROVEN, the HEAD the pull request check proved merged."""
    found = git(repo, "rev-parse", "--verify", "-q", f"refs/heads/{branch}^{{commit}}", ok=(0, 1))
    now = found.stdout.decode().strip()
    if not now:
        return f"branch {branch} is already gone"
    if now != proven:
        return f"kept branch {branch}: it moved to {now[:12]} after the check"
    if any(e.branch == branch for e in list_worktrees(repo)):
        return f"kept branch {branch}: a worktree has it checked out"
    # update-ref with the old value refuses a branch that moved since the line above.
    result = git(repo, "update-ref", "-d", f"refs/heads/{branch}", proven, ok=(0, 1, 128))
    if result.returncode != 0:
        return f"kept branch {branch}: {result.stderr.decode(errors='replace').strip()}"
    git(repo, "config", "--remove-section", f"branch.{branch}", ok=(0, 1, 128))
    return f"deleted branch {branch}"


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Remove merged Git worktrees that are safe to remove; without --remove, a dry run.",
        epilog="Exits 0 after it ran, whatever it kept, 3 when GitHub's REST budget ran low before it checked "
               "every worktree, and 2 on an error.")
    parser.add_argument("paths", nargs="+", metavar="PATH",
                        help="a linked worktree (judge it alone), or a main worktree or bare repository "
                             "(judge every linked worktree)")
    parser.add_argument("--remove", action="store_true",
                        help="remove what is safe; otherwise change no worktree, branch or lock")
    parser.add_argument("--json", action="store_true", help="print one JSON document")
    parser.add_argument("--include-clone", action="store_true",
                        help="also judge a main worktree PATH as a standalone clone and remove it whole")
    parser.add_argument("--just-merged", action="append", default=[], metavar="WORKTREE",
                        help="a worktree this run just merged: exempt from the no-change-in-a-day rule")
    parser.add_argument("--checkout-deleted", action="append", default=[], metavar="WORKTREE",
                        help="a registered worktree whose checkout the caller knows was deleted")
    args = parser.parse_args(argv)
    for stream in (sys.stdout, sys.stderr):
        # A path that is not valid UTF-8 must not stop the report of what was already removed.
        if hasattr(stream, "reconfigure"):
            stream.reconfigure(errors="backslashreplace")
    job = Run(args.remove, args.include_clone, args.just_merged, args.checkout_deleted)
    job.select_deleted(args.paths)
    for given in args.paths:
        try:
            job.path(given)
        except Exception as error:  # report it and judge the other paths
            job.errors.append(f"{given}: {error if isinstance(error, HelperError) else f'{type(error).__name__}: {error}'}")
    for given in sorted(set(job.deleted) - job.deleted_seen):
        job.errors.append(f"--checkout-deleted {given}: no registered worktree with a missing checkout there")
    job.answers.save()
    if args.json:
        print(json.dumps({"dryRun": not args.remove, "worktrees": [o.as_json() for o in job.outcomes],
                          "errors": job.errors, "budgetLow": job.budget_low}, indent=2))
    else:
        for outcome in job.outcomes:
            print(outcome.line())
        if not job.outcomes and not job.errors:
            print("no worktrees to judge")
        for error in job.errors:
            print(f"error: {error}", file=sys.stderr)
        if job.budget_low:
            print(f"budget low: {job.budget_low}; worktrees not checked on GitHub were kept, run it again then",
                  file=sys.stderr)
    return 2 if job.errors else 3 if job.budget_low else 0


if __name__ == "__main__":
    sys.exit(main())
