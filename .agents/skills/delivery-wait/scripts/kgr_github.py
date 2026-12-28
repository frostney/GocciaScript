#!/usr/bin/env python3
"""Shared deterministic GitHub observation mechanics for known-good-route."""

from __future__ import annotations

import contextlib
import copy
import hashlib
import json
import math
import os
import re
import shutil
import signal
import subprocess
import tempfile
import time
from dataclasses import dataclass
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Callable, Iterator
from urllib.parse import quote


class WaitError(RuntimeError):
    """An actionable invocation or GitHub transport failure.

    DETAIL is what went wrong, STATUS the HTTP status GitHub answered with, if
    any, and REQUEST the request that failed, such as `GET repos/o/r/actions/runs/1`,
    which the message names after DETAIL.
    """

    def __init__(self, message: Any = "", *, status: int | None = None, request: str | None = None) -> None:
        self.detail = str(message)
        self.status = status
        self.request = request
        super().__init__(f"{message} ({request})" if request else message)


def not_found(error: WaitError) -> bool:
    """Whether GitHub answered ERROR's request that what it names does not exist.

    A rate limit, a REST hold or a transient failure is never that answer,
    whatever its message says. Otherwise the status decides; an error without
    one counts only when its text says "not found", never for the digits 404,
    which a hold's end time can contain.
    """
    if isinstance(error, (RateLimited, TransientError)):
        return False
    if getattr(error, "status", None) is not None:
        return error.status == 404
    return "not found" in str(getattr(error, "detail", error)).lower()


class RateLimited(WaitError):
    """GitHub rate-limited the request, or a REST hold kept it from being sent."""


class LockHeld(WaitError):
    """Another live process holds a checkpoint's lock.

    CANCELLED: a signal stopped the wait for it.
    """

    def __init__(self, pid: int | None, path: Path, cancelled: bool = False) -> None:
        self.pid = pid
        self.path = path
        self.cancelled = cancelled
        holder = f"process {pid}" if pid is not None else "another process"
        super().__init__(f"checkpoint is already owned by {holder}: {path}")


class TransientError(WaitError):
    """A temporary transport failure that may recover before the deadline."""


class _DeadlineReached(WaitError):
    """The wait's deadline or stop signal ended the active observation's budget."""


# REST core requests a wait leaves unspent for the account's other work: the
# publication guard, reviews and people. Below it, a wait observes nothing
# more until the budget resets.
CORE_RESERVE = 1000
# A smaller budget, such as a GitHub Actions token's 1,000 an hour, keeps
# this share of its limit instead, so a wait can still read in each window.
RESERVE_SHARE = 0.2
# A wait paces itself to spend at most this share of the core budget left above
# the reserve before the reset, so several waits on one account fit together.
CORE_SHARE = 0.25
# GitHub asks a client that hit a secondary limit without a Retry-After to
# wait at least a minute.
SECONDARY_BACKOFF = 60
# A retry for a follow-up read that is already due waits this long first.
FOLLOW_UP_RETRY = 5
# Homebrew unlinks a formula's old version before it links the new one, so
# while `brew upgrade` replaces gh, gh is missing from PATH for a few seconds.
# A program still missing after MISSING_GRACE seconds is taken to be absent.
MISSING_GRACE = 60
MISSING_POLL = 1
NEXT_LINK = re.compile(r'<([^>]+)>\s*;\s*rel="next"')
# A commit's full object ID: SHA-1, or SHA-256 in a repository that uses it.
FULL_SHA = re.compile(r"[0-9a-f]{40}|[0-9a-f]{64}")


def commit_sha(value: str, flag: str = "--head") -> str:
    """VALUE as GitHub names a commit: its full object ID, in lowercase.

    GitHub lists workflow runs only by a commit's full SHA: a short one
    matches no run and gets no error, so a wait would see a commit with
    no CI. It also reports a pull request's, run's or tag's commit in full
    and lowercase, which a short or uppercase SHA never equals. Git accepts
    either case, so an uppercase full SHA is the same commit; anything
    shorter is refused here, before GitHub is asked.
    """
    if not value.strip():
        # An empty variable must not turn an optional check into no check.
        raise WaitError(f"{flag} is empty: pass the commit SHA, or leave {flag} out where it is optional")
    if not FULL_SHA.fullmatch(value.lower()):
        raise WaitError(
            f"{flag} {value!r} is not a full commit SHA: GitHub matches commits by their full 40-character "
            f"SHA (64 in a SHA-256 repository), and a short one matches no workflow run; pass the full SHA, "
            f"such as `git rev-parse {value}` prints"
        )
    return value.lower()


def utc_now() -> str:
    return datetime.now(timezone.utc).isoformat().replace("+00:00", "Z")


def parse_time(value: str) -> float:
    try:
        parsed = datetime.fromisoformat(value.replace("Z", "+00:00"))
    except ValueError as error:
        raise WaitError(f"invalid RFC 3339 timestamp: {value}") from error
    if parsed.tzinfo is None or parsed.utcoffset() is None:
        raise WaitError(f"RFC 3339 timestamp needs an explicit timezone: {value}")
    return parsed.timestamp()


DURATION_UNITS = {"s": 1, "m": 60, "h": 3600, "d": 86400}


def parse_deadline(value: str, now: float | None = None) -> float:
    """A `--deadline`: an absolute ISO 8601 time with a timezone, or a duration from now such as 45m, 2h or 1h30m."""
    text = value.strip()
    if re.fullmatch(r"(?:\d+(?:\.\d+)?[smhd])+", text):
        seconds = sum(
            float(amount) * DURATION_UNITS[unit] for amount, unit in re.findall(r"(\d+(?:\.\d+)?)([smhd])", text)
        )
        if seconds <= 0:
            raise WaitError(f"--deadline must be a duration longer than zero: {value}")
        deadline = (time.time() if now is None else now) + seconds
        if not representable(deadline):
            raise WaitError(f"--deadline is a duration too long to name a time: {value}")
        return deadline
    try:
        deadline = parse_time(text)
    except WaitError as error:
        raise WaitError(
            "--deadline must be an absolute ISO 8601 time with a timezone, such as 2026-12-04T12:00:00Z, "
            f"or a duration from now, such as 45m, 2h or 1h30m: {value}"
        ) from error
    if not representable(deadline):
        raise WaitError(f"--deadline is too late to name as a timestamp: {value}")
    return deadline


def representable(moment: float) -> bool:
    """Whether MOMENT, in seconds since the epoch, converts back to a time."""
    try:
        if not math.isfinite(moment):
            return False
        datetime.fromtimestamp(moment, timezone.utc)
    except (OverflowError, OSError, ValueError):
        return False
    return True


DEADLINE_HELP = "absolute ISO 8601 time with a timezone, such as 2026-12-04T12:00:00Z, or a duration from now, such as 45m, 2h or 1h30m"


def positive_interval(value: float) -> float:
    if not math.isfinite(value) or value <= 0:
        raise WaitError("poll interval must be a positive finite number")
    return value


@dataclass
class Metrics:
    started: float
    observations: int = 0
    api_requests: int = 0
    retries: int = 0
    rate_limit_fallbacks: int = 0
    not_modified: int = 0

    def result(self) -> dict[str, int]:
        return {
            "durationMilliseconds": round((time.monotonic() - self.started) * 1000),
            "observations": self.observations,
            "apiRequests": self.api_requests,
            "retries": self.retries,
            "rateLimitFallbacks": self.rate_limit_fallbacks,
            "notModified": self.not_modified,
        }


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


def run_present(
    command: list[str], halt: Callable[[], bool] | None = None, **options: Any
) -> subprocess.CompletedProcess[str]:
    """subprocess.run(COMMAND), waiting up to MISSING_GRACE seconds while its program is missing from PATH.

    Raises FileNotFoundError once that time has passed, or when a second
    start in a row fails with the program on PATH: something else is
    missing, such as the working directory or a script's interpreter.
    HALT, checked before each look again, gives up early, even when the
    program is back.
    """
    give_up = time.monotonic() + MISSING_GRACE
    found = False
    while True:
        try:
            return subprocess.run(command, **options)
        except FileNotFoundError:
            if halt is not None and halt():
                raise
            if shutil.which(command[0]) is not None:
                # It may have been linked just after the failed start.
                if found:
                    raise
                found = True
                continue
            found = False
            left = give_up - time.monotonic()
            if left <= 0:
                raise
            time.sleep(min(MISSING_POLL, left))
            if halt is not None and halt():
                raise


class Gh:
    """`gh` calls that spend as little of the account's REST core budget as they can.

    A GET repeats its last ETag, and GitHub answers an unchanged resource with
    304 Not Modified, which its primary rate limit does not count. Each REST
    answer reports the core budget left, which `pace` uses to slow a wait down.
    A wait sets `reserve`: with less than that left, a REST read raises
    RateLimited without asking GitHub. A wait wraps each observation in
    `observation(deadline, stop)` to give its requests one deadline budget; a
    caller outside `observation()` can set `halt` to end a look for a missing
    `gh` on PATH at its deadline.
    """

    def __init__(self, metrics: Metrics, timeout: int = 30, reserve: int | None = None) -> None:
        self.metrics = metrics
        self.timeout = timeout
        self.reserve = reserve
        self.cached: dict[str, tuple[str, Any, str | None]] = {}
        self.core: tuple[int, float] | None = None  # (remaining, reset epoch)
        self.limit: int | None = None  # The hourly budget GitHub reports.
        # This window's allowance, CORE_SHARE of the budget above the reserve
        # when this client first saw the window, and what it has spent of it.
        self.window: dict[str, float] = {}
        self.retry_at: float | None = None  # From a Retry-After header.
        self.spent = 0  # REST requests GitHub counted against the core budget
        self.paced_spent = 0
        self.halt: Callable[[], bool] | None = None
        self._stop: Callable[[], bool] | None = None
        self.deadline: float | None = None
        self._allowance_exhausted = False

    def observation_deadline(self, deadline: float, now: float | None = None) -> float:
        """One observation's time budget: the wait deadline, or one transport timeout when already past."""
        now = time.time() if now is None else now
        return deadline if now < deadline else now + self.timeout

    @contextlib.contextmanager
    def observation(
        self,
        deadline: float | None = None,
        stop: Callable[[], bool] | None = None,
        now: float | None = None,
    ) -> Iterator[None]:
        """Bind one observation to a single deadline budget, stop predicate, and allowance snapshot."""
        now = time.time() if now is None else now
        prev_deadline = self.deadline
        prev_stop = self._stop
        prev_halt = self.halt
        prev_exhausted = self._allowance_exhausted
        self.deadline = deadline
        self._stop = stop
        self._allowance_exhausted = self._allowance_spent(now)
        self.halt = lambda: (
            (stop is not None and stop())
            or (deadline is not None and time.time() >= deadline)
            or (prev_halt is not None and prev_halt())
        )
        try:
            yield
        finally:
            self.deadline = prev_deadline
            self._stop = prev_stop
            self.halt = prev_halt
            self._allowance_exhausted = prev_exhausted

    def _allowance_spent(self, now: float) -> bool:
        return (
            self.core is not None
            and now < self.core[1]
            and self.window.get("allowance", 0) <= self.window.get("spent", 0)
        )

    def _rest_holds(
        self,
        now: float,
        *,
        include_reserve: bool = True,
        include_allowance: bool = True,
    ) -> list[tuple[float, str]]:
        """Active REST holds as (until_epoch, reason) pairs."""
        holds: list[tuple[float, str]] = []
        if self.retry_at is not None and self.retry_at > now:
            holds.append((self.retry_at, f"GitHub REST retry-after holds requests until {timestamp(self.retry_at)}"))
        if include_reserve and self.core is not None and now < self.core[1]:
            reset_at = self.core[1] + 1
            if self.below_reserve(now):
                holds.append((
                    reset_at,
                    f"{self.core[0]} REST requests left, under the {self.kept()} kept for other work, "
                    "until the budget resets",
                ))
            elif include_allowance and self._allowance_spent(now):
                holds.append((reset_at, "this wait has spent its REST allowance until the budget resets"))
        return holds

    def rest_hold_reason(self, now: float | None = None) -> str | None:
        """Why a REST read must wait before calling GitHub, or None when it may go."""
        now = time.time() if now is None else now
        holds = self._rest_holds(
            now,
            include_reserve=self.reserve is not None,
            include_allowance=self._allowance_exhausted,
        )
        return holds[0][1] if holds else None

    def pacing(self, rest_primary: bool) -> tuple[Callable[[float], float], Callable[[], float | None] | None]:
        """The (pace, not_before) pair for a wait: REST-primary waits honour REST holds between observations."""
        if rest_primary:
            return self.pace, self.not_before
        return (lambda delay: self.pace(delay, hold_on_exhaustion=False)), None

    def call(self, args: list[str], stdin: str | None = None) -> subprocess.CompletedProcess[str]:
        if self._stop is not None and self._stop():
            raise _DeadlineReached("wait stopped before request")
        timeout: float = self.timeout
        if self.deadline is not None:
            remaining = self.deadline - time.time()
            if remaining <= 0:
                raise _DeadlineReached("wait deadline reached before request")
            timeout = min(timeout, remaining)
        self.metrics.api_requests += 1
        try:
            return run_present(
                ["gh", *args],
                halt=self.halt,
                input=stdin,
                text=True,
                capture_output=True,
                timeout=timeout,
                check=False,
            )
        except FileNotFoundError as error:
            if self.halt is not None and self.halt():
                # The caller ends on its own terms: cancelled or at its deadline.
                raise TransientError("gh is not on PATH") from error
            if shutil.which("gh") is not None:
                raise WaitError(f"gh could not run: {error}") from error
            raise WaitError(f"gh is not installed or not on PATH: still missing after {MISSING_GRACE}s") from error
        except subprocess.TimeoutExpired as error:
            if self.deadline is not None and time.time() >= self.deadline:
                raise _DeadlineReached("wait deadline reached during request") from error
            duration = f"{timeout:.1f}s" if timeout != self.timeout else f"{self.timeout}s"
            raise TransientError(f"gh request timed out after {duration}") from error

    HTTP_STATUS_RE = re.compile(r"\bHTTP (\d{3})\b", re.IGNORECASE)
    RATE_LIMIT_MARKERS = ("rate limit", "rate-limit", "quota")
    GRAPHQL_BACKEND_MARKERS = (
        "something went wrong while executing your query",
        "timed out",
    )
    TIMEOUT_MARKERS = (
        "timed out",
        "i/o timeout",
        "tls handshake timeout",
        "context deadline exceeded",
        "timeout awaiting response headers",
        "client.timeout exceeded",
    )
    # Transport, HTTP/2 stream, truncated-stream, and gateway drop markers.
    TRANSIENT_MARKERS = (
        *TIMEOUT_MARKERS,
        "something went wrong while executing your query",
        "connection reset",
        "temporary failure",
        "could not resolve host",
        "bad gateway",
        "service unavailable",
        "gateway timeout",
        "unexpected end of json input",
        "unexpected eof",
        "stream error: stream id",
        "http2: transport:",
        "http2: client connection",
        "http2: server sent goaway",
        "network is unreachable",
        "broken pipe",
    )

    @classmethod
    def _is_rate_limited_text(cls, lowered: str) -> bool:
        return any(marker in lowered for marker in cls.RATE_LIMIT_MARKERS)

    @classmethod
    def _is_transient_text(cls, lowered: str) -> bool:
        if any(marker in lowered for marker in cls.TRANSIENT_MARKERS):
            return True
        if lowered.endswith(": eof"):
            return True
        if "error connecting to " in lowered and "check your internet connection" in lowered:
            return True
        return False

    @classmethod
    def _classify_graphql_errors(cls, errors: Any) -> None:
        message = json.dumps(errors, sort_keys=True)
        lowered = message.lower()
        if cls._is_rate_limited_text(lowered):
            raise RateLimited(message)
        if isinstance(errors, list) and errors and all(
            isinstance(err, dict)
            and str(err.get("type") or "").upper() != "NOT_FOUND"
            and any(
                marker in str(err.get("message") or "").lower()
                for marker in cls.GRAPHQL_BACKEND_MARKERS
            )
            for err in errors
        ):
            raise TransientError(f"GitHub GraphQL transient error: {message}")
        raise WaitError(f"GitHub GraphQL error: {message}")

    @staticmethod
    def fail(
        completed: subprocess.CompletedProcess[str],
        body: str | None = None,
        status: int | None = None,
        request: str | None = None,
    ) -> None:
        message = (completed.stderr or (completed.stdout if body is None else body)).strip()
        lowered = message.lower()
        if status is None:
            match = Gh.HTTP_STATUS_RE.search(message)
            if match:
                status = int(match.group(1))
        if status == 429 or Gh._is_rate_limited_text(lowered):
            raise RateLimited(message or "GitHub API rate limit exceeded", status=status, request=request)
        client_error = status is not None and 400 <= status < 500 and status != 408
        if status in (408, 502, 503, 504) or (not client_error and Gh._is_transient_text(lowered)):
            raise TransientError(
                message or (f"temporary GitHub HTTP {status} failure" if status else "temporary GitHub transport failure"),
                status=status, request=request,
            )
        raise WaitError(message or f"gh exited {completed.returncode}", status=status, request=request)

    @staticmethod
    def decode(text: str) -> Any:
        try:
            payload = json.loads(text)
        except json.JSONDecodeError as error:
            raise WaitError("gh returned malformed JSON") from error
        if isinstance(payload, dict) and payload.get("errors"):
            Gh._classify_graphql_errors(payload["errors"])
        return payload

    def run(self, args: list[str], stdin: str | None = None, request: str | None = None) -> Any:
        completed = self.call(args, stdin)
        if completed.returncode != 0:
            match = self.HTTP_STATUS_RE.search(completed.stderr or "")
            status = int(match.group(1)) if match else None
            if status is None or status < 400:
                # Real `gh api graphql` exits 1 with HTTP 200 when the response
                # contains `errors`, printing the JSON payload (with `type`) on stdout.
                text = completed.stdout.strip()
                if text.startswith("{"):
                    try:
                        payload = json.loads(text)
                    except json.JSONDecodeError:
                        payload = None
                    if isinstance(payload, dict) and payload.get("errors"):
                        self._classify_graphql_errors(payload["errors"])
            self.fail(completed, status=status, request=request)
        return self.decode(completed.stdout)

    def note_rate(self, headers: dict[str, str], spent: bool = True) -> None:
        """The budget and retry time HEADERS report; SPENT counts the response against the window."""
        try:
            self.retry_at = time.time() + float(headers["retry-after"])
        except (KeyError, ValueError):
            pass
        if headers.get("x-ratelimit-resource", "core") != "core":
            return
        try:
            remaining, reset = int(headers["x-ratelimit-remaining"]), float(headers["x-ratelimit-reset"])
        except (KeyError, ValueError):
            return
        try:
            self.limit = int(headers["x-ratelimit-limit"])
        except (KeyError, ValueError):
            pass
        self.core = (remaining, reset)
        if self.window.get("reset") != reset:
            # Counts the request that reported the window, so the allowance is what is left.
            allowance = max(0, remaining + spent - self.kept()) * CORE_SHARE
            self.window = {"reset": reset, "allowance": allowance, "spent": 0}
        self.window["spent"] += spent

    def not_before(self, now: float | None = None) -> float | None:
        """The earliest time GitHub's limits let this client's next REST read go, or None for now."""
        now = time.time() if now is None else now
        holds = self._rest_holds(now, include_allowance=True)
        return max(until for until, _ in holds) if holds else None

    def below_reserve(self, now: float | None = None) -> bool:
        now = time.time() if now is None else now
        return self.core is not None and now < self.core[1] and self.core[0] < self.kept()

    def kept(self) -> int:
        """The REST requests a wait leaves for other work: CORE_RESERVE, or less of a smaller budget."""
        return CORE_RESERVE if self.limit is None else min(CORE_RESERVE, int(self.limit * RESERVE_SHARE))

    def export(self) -> dict[str, Any]:
        """The budget state a resumed wait needs, so it neither reads too soon nor gets a fresh allowance."""
        return {"core": list(self.core) if self.core else None, "limit": self.limit,
                "window": dict(self.window), "retryAt": self.retry_at}

    def restore(self, saved: Any) -> None:
        if not isinstance(saved, dict):
            return
        try:
            if saved.get("core"):
                self.core = (int(saved["core"][0]), float(saved["core"][1]))
            if saved.get("limit") is not None:
                self.limit = int(saved["limit"])
            if isinstance(saved.get("window"), dict):
                self.window = {key: float(value) for key, value in saved["window"].items()}
            if saved.get("retryAt") is not None:
                self.retry_at = float(saved["retryAt"])
        except (TypeError, ValueError, IndexError, KeyError):
            pass  # A damaged record only costs the resumed wait its first paced read.

    def get(self, endpoint: str) -> tuple[Any, str | None]:
        """One REST page and the URL of the next, revalidated against its last ETag."""
        hold = self.rest_hold_reason()
        if hold is not None:
            raise RateLimited(hold)
        cached = self.cached.get(endpoint)
        args = ["api", "--include", endpoint]
        if cached:
            args[1:1] = ["--header", f"If-None-Match: {cached[0]}"]
        completed = self.call(args)
        status, headers, body = parse_included(completed.stdout)
        if status == 304 and cached:
            self.metrics.not_modified += 1
            self.note_rate(headers, spent=False)
            following = cached[2]
            if "link" in headers:
                # A Link replaces the cached one, and one without a next page ends the list.
                link = NEXT_LINK.search(headers["link"])
                following = link.group(1) if link else None
                self.cached[endpoint] = (cached[0], cached[1], following)
            return copy.deepcopy(cached[1]), following
        if status is not None:
            self.spent += 1
            self.note_rate(headers)
            if status in (403, 429) and "retry-after" not in headers and headers.get("x-ratelimit-remaining") != "0":
                if status == 429 or self._is_rate_limited_text((completed.stderr + body).lower()):
                    self.retry_at = max(self.retry_at or 0.0, time.time() + SECONDARY_BACKOFF)
        if completed.returncode != 0 or status is None or not 200 <= status < 300:
            self.fail(completed, body, status=status, request=f"GET {endpoint}")
        payload = self.decode(body)
        link = NEXT_LINK.search(headers.get("link", ""))
        following = link.group(1) if link else None
        if headers.get("etag"):
            self.cached[endpoint] = (headers["etag"], copy.deepcopy(payload), following)
        return payload, following

    def graphql(self, query: str, variables: dict[str, str | int]) -> dict[str, Any]:
        args = ["api", "graphql", "--input", "-"]
        payload = self.run(args, json.dumps({"query": query, "variables": variables}), request="POST graphql")
        if not isinstance(payload, dict) or not isinstance(payload.get("data"), dict):
            raise WaitError("GitHub GraphQL response is missing data")
        return payload["data"]

    def rest(self, endpoint: str, method: str = "GET", fields: dict[str, str] | None = None) -> Any:
        if method == "GET" and not fields:
            return self.get(endpoint)[0]
        args = ["api", "--method", method, endpoint]
        for key, value in (fields or {}).items():
            args.extend(["--raw-field", f"{key}={value}"])
        return self.run(args, request=f"{method} {endpoint}")

    def rest_pages(self, endpoint: str) -> list[Any]:
        """Every page of a REST list, following GitHub's next links."""
        pages: list[Any] = []
        following: str | None = endpoint
        while following:
            if len(pages) >= 1000:
                raise WaitError(f"more than 1000 pages of {endpoint}")
            page, following = self.get(following)
            pages.append(page)
        return pages

    def pace(self, interval: float, now: float | None = None, *, hold_on_exhaustion: bool = True) -> float:
        """The pause before the next observation, stretched while the core budget runs low.

        A window's allowance is CORE_SHARE of the budget above the reserve
        when this client first saw it. After an observation that spent some
        budget, the pause spreads what is left of the allowance evenly up to
        the reset, at that observation's cost. When HOLD_ON_EXHAUSTION is true
        (REST-primary waits), an exhausted allowance, a budget below reserve, or
        a Retry-After delays the next observation until the hold clears.
        GraphQL-primary waits pass hold_on_exhaustion=False so they still pace
        when an observation spends REST without stalling GraphQL on REST holds.
        """
        now = time.time() if now is None else now
        cost = self.spent - self.paced_spent
        self.paced_spent = self.spent
        wake = interval
        if hold_on_exhaustion:
            for until, _ in self._rest_holds(now, include_allowance=False):
                wake = max(wake, until - now)
        if self.core is None or now >= self.core[1] or not cost:
            return wake
        until_reset = self.core[1] - now + 1
        left = self.window.get("allowance", 0) - self.window.get("spent", 0)
        if left < cost:
            return max(wake, until_reset) if hold_on_exhaustion else wake
        return max(wake, min(until_reset, until_reset * cost / left))


def stable_digest(value: Any) -> str:
    encoded = json.dumps(value, sort_keys=True, separators=(",", ":")).encode()
    return hashlib.sha256(encoded).hexdigest()


# What git rev-parse says outside a working tree, such as in a bare repository or its .git directory.
NO_WORK_TREE = ("not a git repository", "must be run in a work tree")


def git_environment() -> dict[str, str]:
    """The environment for a Git command on the current directory's repository, not one a caller such as a hook names.

    Git and ssh ask nobody for a credential: not on a terminal, and not in a dialog.
    """
    env = {key: value for key, value in os.environ.items() if key not in ("GIT_DIR", "GIT_WORK_TREE")}
    env.update({"LC_ALL": "C", "GIT_TERMINAL_PROMPT": "0", "GIT_ASKPASS": "", "SSH_ASKPASS_REQUIRE": "never"})
    return env


def checkout_top() -> Path:
    """The top of the working tree the current directory is in, or the current directory outside one.

    Raises WaitError when Git cannot tell, so a retry never picks another checkpoint than the one it wrote.
    """
    try:
        found = run_present(
            ["git", "rev-parse", "--show-toplevel"], capture_output=True, env=git_environment(), timeout=30)
    except (OSError, subprocess.SubprocessError) as error:
        raise WaitError(f"cannot find the checkout's top for the default --state path: {error}") from error
    if found.returncode != 0:
        message = os.fsdecode(found.stderr).strip()
        here = Path.cwd()
        # Git also says so inside a checkout it cannot read, such as one whose object directory is missing.
        if any(marker in message for marker in NO_WORK_TREE) and not any(
                (directory / ".git").exists() for directory in (here, *here.parents)):
            return here
        raise WaitError(f"cannot find the checkout's top for the default --state path: {message}")
    # Only Git's own newline ends the path: a directory name can end in whitespace or be no valid UTF-8.
    return Path(os.fsdecode(found.stdout[:-1] if found.stdout.endswith(b"\n") else found.stdout))


def default_state_path(kind: str, identity: dict[str, Any]) -> Path:
    """The state file for KIND and IDENTITY in .agent/waits/ at the top of the checkout, whatever the directory.

    Earlier versions wrote it below the current directory. A file left there, or the lock an earlier version
    holds there before it writes one, with no file at the top yet, is still the one to use from that
    directory: it can hold a reply's posting receipt that keeps a retry from posting it twice. From another
    directory, pass it with --state.
    """
    name = f"{kind}-{stable_digest(identity)[:12]}.json"
    current = checkout_top() / ".agent" / "waits" / name
    earlier = Path.cwd() / ".agent" / "waits" / name
    left = earlier.exists() or Path(f"{earlier}.lock").exists()
    return earlier if left and not current.exists() else current


def load_state(path: Path | None) -> dict[str, Any] | None:
    if path is None or not path.exists():
        return None
    try:
        value = json.loads(path.read_text())
    except (OSError, json.JSONDecodeError) as error:
        raise WaitError(f"cannot read checkpoint {path}: {error}") from error
    if value.get("schemaVersion") != 1:
        raise WaitError(f"unsupported checkpoint schema in {path}")
    return value


def write_state(path: Path | None, value: dict[str, Any]) -> None:
    if path is None:
        return
    path.parent.mkdir(parents=True, exist_ok=True)
    handle, temporary = tempfile.mkstemp(prefix="wait.", suffix=".tmp", dir=path.parent)
    try:
        with os.fdopen(handle, "w") as stream:
            json.dump(value, stream, sort_keys=True)
            stream.write("\n")
            stream.flush()
            os.fsync(stream.fileno())
        os.replace(temporary, path)
    finally:
        if os.path.exists(temporary):
            os.unlink(temporary)


# How often a wait that found its checkpoint held looks again.
LOCK_POLL = 1.0
# How long an empty lock file may be an older helper's, which creates the
# file and only then writes its process id into it.
LEGACY_WRITE_GRACE = 2.0
# Marks a lock file written under flock: once its flock is free, its process
# id says nothing, even if a live process has since been given that id.
FLOCK_MARK = "flock "


class StateLock:
    """Holds a checkpoint for one process at a time.

    On POSIX the lock is an `flock` on `<state>.lock`, which the system
    releases when its process ends however it ends, so neither a killed wait
    nor a reused process id can keep it. The holder removes the file before
    it lets go, so a process that locked the file in the meantime finds it
    gone and opens the new one. On Windows the lock is the file itself,
    holding its owner's process id.

    With UNTIL, a wait's deadline, a checkpoint another process holds is
    waited for until then, and SIGINT or SIGTERM stops that wait; without
    UNTIL, or past it, or once stopped, the holder is reported as LockHeld.
    """

    def __init__(self, state: Path | None, until: float | None = None) -> None:
        self.path = Path(f"{state}.lock") if state else None
        self.owner = f"{os.getpid()}:{time.time_ns()}"
        self.until = until
        self.descriptor: int | None = None
        self.stopped = False
        # Whether this process waited for another holder, and the holder it
        # last waited on, named when the deadline or a signal ends the wait.
        self.queued = False
        self.waited_on: int | None = None

    @staticmethod
    def _process_exists(pid: int) -> bool:
        if os.name == "nt":
            import ctypes

            process_query_limited_information = 0x1000
            kernel32 = ctypes.windll.kernel32
            kernel32.OpenProcess.restype = ctypes.c_void_p
            handle = kernel32.OpenProcess(
                process_query_limited_information, False, pid
            )
            if not handle:
                return False
            kernel32.CloseHandle(handle)
            return True
        try:
            os.kill(pid, 0)
        except ProcessLookupError:
            return False
        except PermissionError:
            return True
        return True

    @staticmethod
    def _holder(text: str) -> int | None:
        try:
            return int(text.strip().removeprefix(FLOCK_MARK).split(":", 1)[0])
        except ValueError:
            return None

    def _held(self, pid: int | None) -> None:
        """Wait a moment while the deadline allows, or report the holder.

        It never returns once the deadline has passed or a signal stopped the
        wait, so a queued wait cannot take the checkpoint after either.
        """
        assert self.path is not None
        self.queued = True
        self.waited_on = pid
        if self.until is None or self.stopped or time.time() >= self.until:
            raise LockHeld(pid, self.path, cancelled=self.stopped)
        end = min(time.time() + LOCK_POLL, self.until)
        while not self.stopped and time.time() < end:
            time.sleep(max(0.0, min(0.1, end - time.time())))
        if self.stopped or time.time() >= self.until:
            raise LockHeld(pid, self.path, cancelled=self.stopped)

    def _stop(self, _signum: int, _frame: Any) -> None:
        self.stopped = True

    def __enter__(self) -> "StateLock":
        if not self.path:
            return self
        self.path.parent.mkdir(parents=True, exist_ok=True)
        # While it waits for another holder, a signal ends the wait with a
        # result rather than killing it; the wait installs its own handlers
        # once it holds the checkpoint.
        previous: dict[int, Any] = {}
        if self.until is not None:
            try:
                previous = {number: signal.signal(number, self._stop) for number in (signal.SIGINT, signal.SIGTERM)}
            except ValueError:
                previous = {}
        try:
            if os.name == "nt":
                self._enter_exclusive()
            else:
                self._enter_flock()
        finally:
            for number, handler in previous.items():
                signal.signal(number, handler)
        # A wait that queued and got the checkpoint only after its deadline,
        # such as after the scheduler paused it, gives it straight back.
        late = self.queued and self.until is not None and time.time() >= self.until
        if self.stopped or late:
            self.__exit__()
            raise LockHeld(self.waited_on, self.path, cancelled=self.stopped)
        return self

    def _open(self) -> tuple[int, bool]:
        """The lock file's descriptor, and whether this process created the file."""
        assert self.path is not None
        while True:
            try:
                return os.open(self.path, os.O_CREAT | os.O_EXCL | os.O_RDWR, 0o600), True
            except FileExistsError:
                pass
            try:
                return os.open(self.path, os.O_RDWR), False
            except FileNotFoundError:
                continue

    def _enter_flock(self) -> None:
        assert self.path is not None
        import fcntl

        descriptor, created = self._open()
        try:
            while True:
                try:
                    fcntl.flock(descriptor, fcntl.LOCK_EX | fcntl.LOCK_NB)
                except BlockingIOError:
                    try:
                        found = self.path.read_text()
                    except FileNotFoundError:
                        found = ""
                    self._held(self._holder(found))
                    continue
                # A helper from before the flock writes its process id into
                # the file after creating it and holds no flock; while that
                # process lives, it holds the checkpoint. A file a flock holder
                # wrote is free once its flock is, however that holder ended.
                found = os.pread(descriptor, 64, 0).decode(errors="replace")
                if not found and not created and time.time() - os.fstat(descriptor).st_mtime < LEGACY_WRITE_GRACE:
                    fcntl.flock(descriptor, fcntl.LOCK_UN)
                    self._held(None)
                    continue
                earlier = None if found.startswith(FLOCK_MARK) else self._holder(found)
                if earlier is not None and earlier != os.getpid() and self._process_exists(earlier):
                    fcntl.flock(descriptor, fcntl.LOCK_UN)
                    self._held(earlier)
                    continue
                # The holder before removed the file as it let go, an older
                # helper included, which may have done so during the checks
                # above: this descriptor locks a file nobody else opens any
                # more. Checked last, so nothing can remove it after.
                if not self._current(descriptor):
                    fcntl.flock(descriptor, fcntl.LOCK_UN)
                    os.close(descriptor)
                    descriptor = -1
                    descriptor, created = self._open()
                    continue
                break
            os.ftruncate(descriptor, 0)
            os.pwrite(descriptor, f"{FLOCK_MARK}{self.owner}\n".encode(), 0)
        except BaseException:
            if descriptor >= 0:
                os.close(descriptor)
            raise
        self.descriptor = descriptor

    def _current(self, descriptor: int) -> bool:
        """Whether DESCRIPTOR is still the file at the lock path."""
        assert self.path is not None
        try:
            named = os.stat(self.path)
        except FileNotFoundError:
            return False
        opened = os.fstat(descriptor)
        return (named.st_dev, named.st_ino) == (opened.st_dev, opened.st_ino)

    def _enter_exclusive(self) -> None:
        assert self.path is not None
        while True:
            try:
                descriptor = os.open(
                    self.path, os.O_CREAT | os.O_EXCL | os.O_WRONLY, 0o600
                )
                with os.fdopen(descriptor, "w") as stream:
                    stream.write(self.owner)
                    stream.write("\n")
                return
            except FileExistsError as error:
                try:
                    existing = self.path.read_text().strip()
                except FileNotFoundError:
                    # The holder removed it as it let go: try again.
                    continue
                try:
                    pid = int(existing.split(":", 1)[0])
                except ValueError:
                    raise WaitError(
                        f"checkpoint lock is unreadable: {self.path}"
                    ) from error
                if self._process_exists(pid):
                    self._held(pid)
                    continue
                try:
                    if self.path.read_text().strip() == existing:
                        self.path.unlink()
                except FileNotFoundError:
                    pass

    def __exit__(self, *_: Any) -> None:
        if not self.path:
            return
        if self.descriptor is not None:
            import fcntl

            # Only the file this process locked: never a successor's.
            if self._current(self.descriptor):
                try:
                    self.path.unlink()
                except FileNotFoundError:
                    pass
            fcntl.flock(self.descriptor, fcntl.LOCK_UN)
            os.close(self.descriptor)
            self.descriptor = None
            return
        try:
            if self.path.read_text().strip() == self.owner:
                self.path.unlink()
        except FileNotFoundError:
            pass


# How long a wait keeps going while GitHub still reports a pull request head
# that may be the one before a push, counted from the first such observation.
HEAD_GRACE = 300

# How an observed head relates to the expected one, from GitHub's comparison
# of the two. Only the relations a push can leave behind are lagging.
HEAD_RELATIONS = {
    "ahead": "ancestor",
    "behind": "descendant",
    "diverged": "diverged",
    "identical": "identical",
}
LAGGING_HEADS = {
    "ancestor": "an ancestor of the expected commit",
    "diverged": "a commit the expected one diverged from, as after a force-push",
    "missing": "while GitHub does not yet know the expected commit",
}
DIFFERENT_HEADS = {
    "descendant": "a later commit than the expected one",
    "identical": "the same commit under another name; pass the full SHA",
    "replaced": "after this wait had seen the expected head",
}


class ExpectedHead:
    """Tell a pull request head GitHub has not yet moved to a pushed commit from a different head.

    GitHub moves a pull request's head to a pushed commit some seconds after
    `git push` returns, so a wait armed at once can still see the head before
    the push: an ancestor of the expected commit, or after a force-push a
    commit it diverged from. Until the wait has seen the expected head, such
    a head is recorded as `headLag` and the wait keeps going for HEAD_GRACE
    seconds from the first lagging observation, across resumed runs. A head
    that descends from the expected commit is a later push and has no lag;
    neither has any head once the expected one was seen. The checkpoint
    keeps this state under `expectedHead`.
    """

    def __init__(self, gh: Gh, repo: str, expected: str, clock: Callable[[], float] = time.time) -> None:
        self.gh = gh
        self.repo = repo
        self.expected = expected
        self.clock = clock
        self.seen = False
        self.since: float | None = None
        self.relation = "missing"  # The last lagging relation GitHub reported.

    def resume(self, state_path: Path | None, kind: str, identity: dict[str, Any]) -> None:
        """Take over what this wait's checkpoint knows of the head, under the caller's StateLock.

        A checkpoint without `expectedHead`, such as an earlier helper's,
        counts the expected head as seen when it observed it. A digest it
        saved of another head, such as when that helper invalidated, is no
        baseline for the expected one. Another wait's checkpoint is left to
        wait_for_transition, which invalidates it.
        """
        prior = load_state(state_path)
        if not prior or prior.get("kind") != kind or prior.get("identity") != identity:
            return
        observed = (prior.get("observation") or {}).get("head")
        self.seen = self.seen or observed == self.expected
        if observed != self.expected and prior.get("digest") is not None:
            write_state(state_path, {**prior, "digest": None})

    def export(self) -> dict[str, Any]:
        """What the checkpoint keeps, so a resumed wait neither forgets the expected head nor restarts the grace."""
        return {"seen": self.seen, "since": None if self.since is None else timestamp(self.since), "relation": self.relation}

    def restore(self, saved: Any) -> None:
        if not isinstance(saved, dict):
            return
        self.seen = self.seen or saved.get("seen") is True
        if saved.get("relation") in LAGGING_HEADS:
            self.relation = saved["relation"]
        try:
            self.since = parse_time(str(saved["since"])) if saved.get("since") else self.since
        except WaitError:
            pass

    def note(self, observed: Any) -> None:
        """Record a head GitHub reported, before anything else read with it can fail."""
        if observed == self.expected:
            self.seen = True

    def compare(self, observed: str) -> str:
        try:
            compared = self.gh.rest(
                f"repos/{self.repo}/compare/{quote(observed, safe='')}...{quote(self.expected, safe='')}?per_page=1"
            )
        except (RateLimited, TransientError):
            raise
        except WaitError as error:
            if not_found(error):
                return "missing"
            raise
        status = compared.get("status") if isinstance(compared, dict) else None
        if status not in HEAD_RELATIONS:
            raise WaitError(f"GitHub compared {observed} with {self.expected} as {status!r}")
        return HEAD_RELATIONS[status]

    def annotate(self, observation: dict[str, Any], fresh: bool = False) -> dict[str, Any]:
        """Record how the observed head relates to the expected one; FRESH asks GitHub even after the grace."""
        observed = observation.get("head")
        self.note(observed)
        if observed == self.expected or not isinstance(observed, str) or not observed:
            return observation
        if self.seen:
            observation["headLag"] = {"relation": "replaced"}
            return observation
        # The head was read just now; the grace is judged at that time, not
        # after a comparison that can take long. Once the grace has passed,
        # the head is judged without asking GitHub again.
        read = self.clock()
        expired = self.since is not None and read >= self.since + HEAD_GRACE
        relation = self.relation if expired and not fresh else self.compare(observed)
        lag: dict[str, Any] = {"relation": relation}
        if relation in LAGGING_HEADS:
            self.relation = relation
            self.since = read if self.since is None else self.since
            lag["since"] = timestamp(self.since)
            lag["until"] = timestamp(self.since + HEAD_GRACE)
            lag["readAt"] = timestamp(read)
        observation["headLag"] = lag
        return observation

    def grace_end(self) -> float | None:
        """When the grace of a lagging head ends, or None while no head lags."""
        return None if self.seen or self.since is None else self.since + HEAD_GRACE

    @staticmethod
    def due(observation: dict[str, Any]) -> float | None:
        """When a lagging head's grace ends, so the wait reads the head again then; None otherwise.

        A head read before the grace ended keeps the wait waiting even when
        the comparison finished after it, so a time already past asks for a
        prompt fresh read.
        """
        lag = observation.get("headLag") or {}
        if lag.get("relation") not in LAGGING_HEADS:
            return None
        return parse_time(str(lag.get("until")))


def timestamp(value: float) -> str:
    return datetime.fromtimestamp(value, timezone.utc).isoformat().replace("+00:00", "Z")


def classify_head(expected_head: str, observation: dict[str, Any]) -> tuple[str, str] | None:
    """The result for an observed head other than the expected one; None for the expected head."""
    observed = observation.get("head")
    if observed == expected_head:
        return None
    mismatch = f"expected head {expected_head}, observed {observed}"
    lag = observation.get("headLag") or {}
    relation = lag.get("relation")
    if relation in DIFFERENT_HEADS:
        return "invalidated", f"{mismatch}, {DIFFERENT_HEADS[relation]}"
    if relation == "unverified":
        return "invalidated", f"{mismatch}; GitHub could not compare them: {lag.get('error')}"
    if relation not in LAGGING_HEADS:
        return "invalidated", mismatch
    read = parse_time(str(lag["readAt"])) if lag.get("readAt") else time.time()
    if read >= parse_time(str(lag.get("until"))):
        return "invalidated", (
            f"{mismatch}: GitHub still reported a head other than the expected one "
            f"{HEAD_GRACE} seconds after the wait first saw it; check that the push reached the pull request's branch"
        )
    return "waiting", (
        f"GitHub still reports head {observed}, {LAGGING_HEADS[relation]}; "
        f"waiting until {lag.get('until')} for it to move to {expected_head}"
    )


def result_envelope(
    kind: str,
    state: str,
    identity: dict[str, Any],
    observation: dict[str, Any],
    metrics: Metrics,
    reason: str,
) -> dict[str, Any]:
    return {
        "state": state,
        "reason": reason,
        "kind": kind,
        "timestamp": utc_now(),
        "schemaVersion": 1,
        "identity": identity,
        "metrics": metrics.result(),
        "observation": observation,
    }


def wait_for_transition(
    *,
    kind: str,
    identity: dict[str, Any],
    observe: Callable[[], dict[str, Any]],
    classify: Callable[[dict[str, Any]], tuple[str, str]],
    state_path: Path | None,
    deadline: float,
    interval: float,
    metrics: Metrics,
    transition_key: Callable[[dict[str, Any]], Any] | None = None,
    deadline_result: tuple[str, str] = ("timed-out", "deadline reached"),
    change_precedes_terminal: bool = False,
    pace: Callable[[float], float] | None = None,
    not_before: Callable[[], float | None] | None = None,
    limits: Any = None,
    wake_by: Callable[[dict[str, Any]], float | None] | None = None,
    keep: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Observe until a transition, sleeping `pace(interval)`, or `interval`, between observations.

    `wake_by` can name an earlier time an observation must be followed up,
    such as the end of a grace period; GitHub's earliest permitted read
    still comes first. Each object in `keep` saves its state in the
    checkpoint under its key through `export` and `restore`, like `limits`.

    When pacing or `not_before`, GitHub's earliest permitted read, holds the
    next observation past the deadline, the wait ends at the deadline
    without making it. `limits`, such as the Gh client, keeps its budget
    state in the checkpoint through `export` and `restore`, so a resumed wait
    honours a hold an earlier run learned.
    """
    stopped = False
    held: float | None = None  # When the read the deadline cut off could have gone.

    def stop(_signum: int, _frame: Any) -> None:
        nonlocal stopped
        stopped = True

    def save(path: Path | None, value: dict[str, Any]) -> None:
        extra = {key: item.export() for key, item in (keep or {}).items()}
        if limits:
            extra["githubLimits"] = limits.export()
        write_state(path, {**value, **extra})

    def follow_up(observation: dict[str, Any], delay: float, retry: bool = False) -> float:
        """DELAY, shortened to an earlier time `wake_by` names for OBSERVATION.

        A time already past means at once, or for a RETRY after
        FOLLOW_UP_RETRY seconds, so a read that keeps failing cannot spin.
        """
        nonlocal held
        due = wake_by(observation) if wake_by else None
        if due is None:
            return delay
        if due <= time.time():
            due = time.time() + (min(interval, FOLLOW_UP_RETRY) if retry else 0.0)
        blocked = not_before() if not_before else None
        due = max(due, blocked or 0.0)
        if due < time.time() + delay:
            delay = max(0.0, due - time.time())
            if due < deadline:
                held = None
        return delay

    def nap(seconds: float) -> None:
        """Sleep, waking early once a signal asks the wait to stop."""
        end = time.time() + seconds
        while not stopped and end > time.time():
            time.sleep(max(0.0, min(0.5, end - time.time())))

    def pause() -> float:
        nonlocal held
        delay = pace(interval) if pace else interval
        blocked = not_before() if not_before else None
        if blocked is not None:
            delay = max(delay, blocked - time.time())
        now = time.time()
        held = None
        if now + delay >= deadline and (delay > interval or (blocked is not None and blocked >= deadline)):
            held = blocked if blocked is not None else now + delay
        return delay

    previous_handlers = {
        number: signal.signal(number, stop) for number in (signal.SIGINT, signal.SIGTERM)
    }
    try:
        prior = load_state(state_path)
        if prior and (
            prior.get("kind") != kind or prior.get("identity") != identity
        ):
            observation = prior.get("observation", {})
            return result_envelope(
                kind,
                "invalidated",
                identity,
                observation,
                metrics,
                "checkpoint identity does not match the requested proof target",
            )
        if limits and prior:
            limits.restore(prior.get("githubLimits"))
        for key, item in (keep or {}).items():
            if prior:
                item.restore(prior.get(key))
        # What the latest observation still waited for, kept in the checkpoint,
        # so a deadline that ends the wait unmet can say it even when the
        # last read failed or never happened in this run.
        last_reason = prior.get("reason") if prior else None

        def unmet(*notes: str) -> str:
            """The deadline result's reason: what the wait still waited for, then why it read no more."""
            parts = [deadline_result[1]]
            if deadline_result[0] != "satisfied" and last_reason:
                parts.append(last_reason)
            return "; ".join(parts + list(notes))

        blocked = not_before() if not_before else None
        if blocked is not None:
            # A hold an earlier run learned comes before this run's first read.
            if blocked >= deadline:
                held = blocked
            nap(min(blocked, deadline) - time.time())
        last_error: str | None = None

        def base_checkpoint(**extra: Any) -> dict[str, Any]:
            return {
                "schemaVersion": 1,
                "kind": kind,
                "identity": identity,
                "observation": prior.get("observation", {}) if prior else {},
                "digest": prior.get("digest") if prior else None,
                "reason": last_reason,
                "updatedAt": utc_now(),
                **extra,
            }

        def end_at_deadline(note: str | None = None, *, error: str | None = None) -> dict[str, Any]:
            observation = prior.get("observation", {}) if prior else {}
            result = result_envelope(
                kind,
                deadline_result[0],
                identity,
                observation,
                metrics,
                unmet(note) if note else unmet(),
            )
            extra: dict[str, Any] = {"terminalResult": result}
            if error:
                extra["connectivity"] = {"state": "unavailable", "error": error}
            save(state_path, base_checkpoint(**extra))
            return result

        while True:
            if stopped:
                observation = prior.get("observation", {}) if prior else {}
                result = result_envelope(kind, "cancelled", identity, observation, metrics, "interrupted")
                save(state_path, base_checkpoint(terminalResult=result))
                return result
            if held is not None and time.time() >= deadline:
                at = datetime.fromtimestamp(held, timezone.utc).isoformat().replace("+00:00", "Z")
                return end_at_deadline(f"the GitHub REST budget held the next observation until {at}")
            now = time.time()
            try:
                if isinstance(limits, Gh):
                    with limits.observation(limits.observation_deadline(deadline, now), stop=lambda: stopped, now=now):
                        observation = observe()
                else:
                    observation = observe()
            except _DeadlineReached:
                if stopped:
                    continue
                if time.time() >= deadline:
                    note = (
                        f"the last read failed: {last_error}"
                        if last_error
                        else ("the deadline passed before an observation completed" if not prior or not prior.get("observation") else None)
                    )
                    return end_at_deadline(note, error=last_error)
                # Guards against wall-clock steps backwards between the raise and this check.
                nap(min(interval, max(0.0, deadline - time.time())))
                continue
            except (RateLimited, TransientError) as error:
                if stopped:
                    continue
                last_error = str(error)
                metrics.retries += 1
                if time.time() >= deadline:
                    return end_at_deadline(f"the last read failed: {last_error}", error=last_error)
                # A retry still looks again when the last observation asked to.
                delay = follow_up(prior.get("observation") or {} if prior else {}, pause(), retry=True)
                retry_at = min(deadline, time.time() + delay)
                save(
                    state_path,
                    base_checkpoint(
                        connectivity={"state": "retrying", "error": str(error)},
                        nextAttemptAt=datetime.fromtimestamp(retry_at, timezone.utc).isoformat().replace("+00:00", "Z"),
                    ),
                )
                nap(min(delay, max(0.0, deadline - time.time())))
                continue
            except WaitError:
                # What `keep` learned before the error, such as a head GitHub
                # reported, outlives it; the observation and digest stay.
                base = prior or {"schemaVersion": 1, "kind": kind, "identity": identity, "observation": {}, "digest": None}
                save(state_path, {**base, "updatedAt": utc_now()})
                raise
            last_error = None
            metrics.observations += 1
            delay = pause()
            terminal, reason = classify(observation)
            if terminal == "waiting":
                delay = follow_up(observation, delay)
                last_reason = reason
            key = transition_key(observation) if transition_key else observation
            # A key of None marks an observation with nothing to compare, such
            # as a pull request head GitHub has not moved to the pushed commit
            # yet. It is no baseline and no change either: the next comparable
            # observation sets one, and the head alone decides this one.
            digest = None if key is None else stable_digest(key)
            checkpoint = {
                "schemaVersion": 1,
                "kind": kind,
                "identity": identity,
                "observation": observation,
                "digest": digest,
                "reason": reason,
                "updatedAt": utc_now(),
                "nextAttemptAt": datetime.fromtimestamp(
                    min(deadline, time.time() + delay), timezone.utc
                ).isoformat().replace("+00:00", "Z"),
                "connectivity": {"state": "connected", "error": None},
            }
            save(state_path, checkpoint)
            prior_digest = prior.get("digest") if prior else None
            changed = prior_digest is not None and digest is not None and prior_digest != digest
            if change_precedes_terminal and changed:
                result = result_envelope(kind, "changed", identity, observation, metrics, "authoritative state changed")
                checkpoint["terminalResult"] = result
                save(state_path, checkpoint)
                return result
            if terminal != "waiting":
                result = result_envelope(kind, terminal, identity, observation, metrics, reason)
                checkpoint["terminalResult"] = result
                save(state_path, checkpoint)
                return result
            if changed:
                result = result_envelope(kind, "changed", identity, observation, metrics, "authoritative state changed")
                checkpoint["terminalResult"] = result
                save(state_path, checkpoint)
                return result
            if time.time() >= deadline:
                result = result_envelope(
                    kind,
                    deadline_result[0],
                    identity,
                    observation,
                    metrics,
                    unmet(),
                )
                checkpoint["terminalResult"] = result
                save(state_path, checkpoint)
                return result
            prior = checkpoint
            nap(min(delay, max(0.0, deadline - time.time())))
    finally:
        for number, handler in previous_handlers.items():
            signal.signal(number, handler)


def held_result(
    kind: str, identity: dict[str, Any], metrics: Metrics, error: LockHeld, state_path: Path | None,
    state: str = "timed-out",
) -> dict[str, Any]:
    """The result of a wait whose deadline passed, or that a signal stopped, while another wait held its checkpoint.

    It carries what that checkpoint last observed and, at the deadline, what it still waited for.
    """
    prior = load_state(state_path) or {}
    same = prior.get("kind") == kind and prior.get("identity") == identity
    holder = f"process {error.pid}" if error.pid is not None else "another process"
    if error.cancelled:
        # Interrupted while queued: the checkpoint is the holder's, so it is left as it is.
        return result_envelope(
            kind, "cancelled", identity, prior.get("observation", {}) if same else {}, metrics,
            f"interrupted while waiting for this checkpoint, which another wait, {holder}, held, so this one made no observation",
        )
    reason = "; ".join(part for part in (
        "deadline reached",
        prior.get("reason") if same else None,
        f"another wait, {holder}, held this checkpoint until the deadline, so this one made no observation; "
        "that wait reports its own result when it ends",
    ) if part)
    return result_envelope(kind, state, identity, prior.get("observation", {}) if same else {}, metrics, reason)


def _sort_nested(value: Any) -> Any:
    if isinstance(value, dict):
        return {key: _sort_nested(value[key]) for key in sorted(value)}
    if isinstance(value, (list, tuple)):
        return [_sort_nested(item) for item in value]
    return value


def emit(result: dict[str, Any], as_json: bool) -> None:
    if as_json:
        # Keep top-level envelope key order (state and reason first) so truncated
        # single-line reads still show the verdict, while sorting nested values.
        ordered = {key: _sort_nested(value) for key, value in result.items()}
        print(json.dumps(ordered, separators=(",", ":")))
    else:
        print(f"{result['state']}: {result['reason']}")
