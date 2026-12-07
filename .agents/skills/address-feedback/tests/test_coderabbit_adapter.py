#!/usr/bin/env python3
"""Behavioral tests for the CodeRabbit adapter, replayed from recorded public pull requests.

Each test names the recorded case it replays. "Synthetic" marks a change to a
recorded case that the history does not show.
"""

from __future__ import annotations

import copy
import importlib.util
import io
import json
import os
import pwd
import re
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from typing import Any, Callable
from unittest import mock


ROOT = Path(__file__).resolve().parents[2]
MODULE_PATH = ROOT / "address-feedback" / "scripts" / "coderabbit_adapter.py"
SPEC = importlib.util.spec_from_file_location(
    "coderabbit_replay", Path(__file__).resolve().parent / "coderabbit_replay.py"
)
assert SPEC and SPEC.loader
REPLAY = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(REPLAY)
ADAPTER = REPLAY.ADAPTER

CORPUS = {f"{pull['repo'].split('/')[1]}#{pull['number']}": pull for pull in REPLAY.load()}
REVIEW_NOTICE = re.compile(r"\*\*Next review available in:\*\* \*\*(\d+) minutes\*\*")
at, iso = REPLAY.at, REPLAY.iso


class Replay(REPLAY.RecordedGitHub):
    """The named recorded pull requests as GitHub showed them at `now`."""

    def __init__(self, *refs: str, now: str) -> None:
        super().__init__([copy.deepcopy(CORPUS[ref]) for ref in refs], now)
        self.refs = {ref: (CORPUS[ref]["repo"], CORPUS[ref]["number"]) for ref in refs}

    def case(self, ref: str) -> dict[str, Any]:
        return self.pulls[self.refs[ref]]

    def head(self, ref: str) -> str:
        return self.head_at(*self.refs[ref])

    def comment(self, ref: str, identifier: int) -> dict[str, Any]:
        return next(item for item in self.case(ref)["comments"] if item["id"] == identifier)

    def summary(self, ref: str) -> dict[str, Any]:
        return next(
            item for item in self.case(ref)["comments"]
            if ADAPTER.is_summary({"user": item["user"], "body": item["versions"][0][1]})
        )

    def add_status(self, ref: str, description: str, when: str, state: str = "success") -> None:
        self.next_id += 1
        self.case(ref)["heads"][self.head(ref)]["statuses"].append(
            {
                "id": self.next_id,
                "state": state,
                "description": description,
                "context": "CodeRabbit",
                "created_at": when,
                "creator": {"login": "coderabbitai[bot]"},
            }
        )

    def add_comment(self, ref: str, body: str, when: str, login: str = "maintainer") -> int:
        self.next_id += 1
        self.case(ref)["comments"].append(
            {"id": self.next_id, "user": {"login": login}, "created_at": when, "versions": [[when, body]]}
        )
        return self.next_id

    def add_version(self, ref: str, identifier: int, body: str, when: str) -> None:
        self.comment(ref, identifier)["versions"].append([when, body])
        self.comment(ref, identifier)["versions"].sort()

    def move_version(self, ref: str, identifier: int, old: str, new: str) -> None:
        versions = self.comment(ref, identifier)["versions"]
        next(version for version in versions if version[0] == old)[0] = new
        versions.sort()

    def add_event(self, ref: str, kind: str, when: str) -> None:
        self.case(ref)["events"].append({"type": kind, "at": when})
        self.case(ref)["events"].sort(key=lambda event: event["at"])

    def truncate(self, ref: str, after: str) -> None:
        """Drop everything recorded after `after`, so synthetic answers replace it."""
        case = self.case(ref)
        for item in case["comments"]:
            item["versions"] = [version for version in item["versions"] if version[0] <= after]
        case["comments"] = [item for item in case["comments"] if item["versions"]]
        case["reviews"] = [item for item in case["reviews"] if item["submitted_at"] <= after]
        for head in case["heads"].values():
            head["statuses"] = [item for item in head["statuses"] if item["created_at"] <= after]
            runs = [run for run in head.get("checkRuns", []) if run["started_at"] <= after]
            head["checkRuns"] = [
                run if (run.get("completed_at") or "") <= after
                else run | {"status": "in_progress", "conclusion": None, "completed_at": None,
                            "output": {"title": "Review in progress", "summary": ""}}
                for run in runs
            ]

    def remove_comment(self, ref: str, identifier: int) -> None:
        self.case(ref)["comments"].remove(self.comment(ref, identifier))


def owned(ref: str, owner: str, now: str) -> REPLAY.RecordedGitHub:
    """The recorded pull request under an invented owner."""
    case = copy.deepcopy(CORPUS[ref])
    case["repo"] = f"{owner}/{case['repo'].split('/', 1)[1]}"
    return REPLAY.RecordedGitHub([case], now)


def observe(gh: Replay, ref: str, head: str | None = None, **options: Any) -> dict[str, Any]:
    repo, number = gh.refs[ref]
    expected = head or gh.head(ref)
    return ADAPTER.observation(gh, repo, [number], {number: expected}, gh.now, **options)["pullRequests"][0]


def state(ref: str, now: str, *others: str) -> dict[str, Any]:
    return observe(Replay(ref, *others, now=now), ref)


def observed_at(gh: Replay, ref: str, now: str) -> dict[str, Any]:
    gh.now = at(now)
    return observe(gh, ref)


def run(
    gh: Replay, ref: str, deadline: str, interval: float = 60, head: str | None = None
) -> tuple[str, str, dict[str, Any]]:
    sleeps = [0]

    def sleep(seconds: float) -> None:
        sleeps[0] += 1
        if sleeps[0] > 1000:
            raise AssertionError("run_review kept polling without the clock reaching the deadline")
        gh.now += seconds

    repo, number = gh.refs[ref]
    return ADAPTER.run_review(
        gh, repo, number, head or gh.head(ref), at(deadline), interval, clock=lambda: gh.now, sleeper=sleep
    )


def answering(gh: Replay, ref: str, *answers: Callable[[float], None], listed: bool = True) -> None:
    """GitHub lists each posted trigger unless `listed` is false; CodeRabbit gives the next answer."""
    pending = list(answers)

    def post(_endpoint: str, fields: dict[str, str]) -> int:
        if listed:
            identifier = gh.add_comment(ref, fields["body"], iso(gh.now))
        else:
            gh.next_id += 1
            identifier = gh.next_id
        if pending:
            pending.pop(0)(gh.now)
        return identifier

    gh.on_post = post


def posts(gh: Replay) -> list[tuple[str, str]]:
    return [(fields["body"], iso(when)) for _endpoint, fields, when in gh.posts]


def lock_loss(gh: Replay, ref: str) -> Callable[[float], None]:
    """CodeRabbit starts the triggered review and stops it after lock loss."""

    def answer(posted: float) -> None:
        gh.add_status(ref, "Review in progress", iso(posted + 5), state="pending")
        gh.add_status(ref, "Review stopped after lock loss", iso(posted + 10), state="failure")

    return answer


GITHUB_API, ENTERPRISE_API = "https://api.github.com", "https://ghe.example.com/api/v3"


def main(
    gh: REPLAY.RecordedGitHub,
    *argv: str,
    root: str | None = GITHUB_API,
    while_waiting: Callable[[], None] | None = None,
) -> tuple[int, dict[str, Any]]:
    """The adapter's CLI against `gh` from `gh.now`, with gh's API root at `root`.

    `gh api /` fails when `root` is None; `gh.root_reads` counts its calls. A
    `run` polls on `gh`'s clock and calls `while_waiting` at each wait.
    """
    output: list[str] = []
    read, review = gh.rest, ADAPTER.run_review
    gh.root_reads = 0

    def rest(endpoint: str, *args: Any) -> Any:
        if endpoint != "/":
            return read(endpoint, *args)
        gh.root_reads += 1
        if root is None:
            raise ADAPTER.WaitError("gh: Bad Gateway (HTTP 502)")
        return {"current_user_url": f"{root}/user", "repository_url": f"{root}/repos/{{owner}}/{{repo}}"}

    def wait(seconds: float) -> None:
        if while_waiting:
            while_waiting()
        gh.now += seconds

    def run_review(*args: Any) -> Any:
        return review(*args, clock=lambda: gh.now, sleeper=wait)

    gh.rest = rest
    with mock.patch.object(ADAPTER, "Gh", lambda _metrics: gh), mock.patch.object(
        ADAPTER, "run_review", run_review
    ), mock.patch.object(ADAPTER.time, "time", lambda: gh.now), mock.patch.object(
        ADAPTER.sys, "argv", ["coderabbit_adapter.py", *argv]
    ), mock.patch("builtins.print", output.append):
        code = ADAPTER.main()
    gh.rest = read
    return code, json.loads(output[0])


class HeadStatusTest(unittest.TestCase):
    """Each status CodeRabbit posted on a recorded head reaches its state."""

    def test_draft_skip_on_a_draft_waits_for_it_to_be_ready(self) -> None:
        # GocciaScript#1162 opened as a draft; CodeRabbit skipped f824e3ec at 09:55:11.
        result = state("GocciaScript#1162", "2026-08-15T09:58:00Z")
        self.assertEqual(result["status"]["description"], "Review skipped: draft pull request")
        self.assertEqual((result["state"], result["nextMode"]), ("draft", None))

    def test_review_in_progress_is_waited_on_for_an_hour(self) -> None:
        result = state("GocciaScript#1212", "2026-08-23T00:55:00Z")
        self.assertEqual(result["status"]["description"], "Review in progress")
        self.assertEqual((result["state"], result["since"], result["boundAt"]), (
            "in-progress", "2026-08-23T00:53:38Z", "2026-08-23T01:53:38Z"
        ))
        self.assertIsNone(result["nextMode"])

    def test_review_queued_is_pending(self) -> None:
        # GocciaScript#1212 was marked ready at 23:12:10; CodeRabbit queued its review at 23:12:14.
        result = state("GocciaScript#1212", "2026-08-22T23:12:20Z")
        self.assertEqual(result["status"]["description"], "Review queued")
        self.assertEqual((result["state"], result["boundAt"]), ("in-progress", "2026-08-23T00:12:14Z"))

    def test_rate_limit_waits_for_the_stated_wait_edited_in_before_it(self) -> None:
        # GocciaScript#1162: "Next review available in: 57 minutes" edited in 2 s before the status.
        result = state("GocciaScript#1162", "2026-08-15T17:00:00Z")
        self.assertEqual((result["status"]["state"], result["status"]["description"]), ("success", "Review rate limited"))
        self.assertEqual(result["rateLimit"]["wait"]["editedAt"], "2026-08-15T16:49:30Z")
        self.assertEqual(result["rateLimit"]["wait"]["statedSeconds"], 57 * 60)
        self.assertEqual((result["state"], result["retryAt"], result["nextMode"]), (
            "waiting", "2026-08-15T17:47:30Z", "incremental"
        ))

    def test_a_rate_limit_with_state_failure_waits_the_same_way(self) -> None:
        # Synthetic: GocciaScript#1162's refusal posted with state failure, as CodeRabbit did
        # on lwpt#94 in July, before the recorded window.
        gh = Replay("GocciaScript#1162", now="2026-08-15T17:00:00Z")
        refusal = gh.case("GocciaScript#1162")["heads"][gh.head("GocciaScript#1162")]["statuses"]
        next(item for item in refusal if item["description"] == "Review rate limited")["state"] = "failure"
        result = observe(gh, "GocciaScript#1162")
        self.assertEqual((result["status"]["state"], result["status"]["kind"]), ("failure", "rate-limited"))
        self.assertEqual((result["state"], result["retryAt"]), ("waiting", "2026-08-15T17:47:30Z"))

    def test_a_wait_stated_in_seconds(self) -> None:
        # duetto#27: "Next review available in: 58 seconds", edited in at 09:54:41.
        result = state("duetto#27", "2026-08-09T09:55:00Z")
        self.assertEqual(result["rateLimit"]["wait"]["statedSeconds"], 58)
        self.assertEqual((result["state"], result["retryAt"]), ("waiting", "2026-08-09T09:56:39Z"))
        self.assertEqual(state("duetto#27", "2026-08-09T09:56:39Z")["state"], "trigger-incremental")

    def test_the_included_review_wording_states_the_same_wait(self) -> None:
        # Synthetic: GocciaScript#1162's notice in CodeRabbit's other wording.
        gh = Replay("GocciaScript#1162", now="2026-08-15T17:00:00Z")
        versions = gh.summary("GocciaScript#1162")["versions"]
        for version in versions:
            version[1] = REVIEW_NOTICE.sub(r"Next included review available in \1 minutes.", version[1])
        self.assertTrue(any("Next included review available in 57 minutes." in body for _at, body in versions))
        result = observe(gh, "GocciaScript#1162")
        self.assertEqual((result["state"], result["retryAt"]), ("waiting", "2026-08-15T17:47:30Z"))

    def test_a_skip_is_terminal(self) -> None:
        cases = {
            "GocciaScript#1237": ("2026-09-14T12:05:00Z", "Review skipped: bot user not eligible for review"),
            "GocciaScript#1286": ("2026-09-28T16:18:20Z", "Review skipped"),
        }
        for ref, (now, description) in cases.items():
            with self.subTest(ref=ref):
                result = state(ref, now)
                self.assertEqual(result["status"]["description"], description)
                self.assertEqual((result["state"], result["nextMode"]), ("skipped", None))

    def test_the_rate_limited_block_alone_is_not_a_refusal(self) -> None:
        # A file-limit skip also carries this block. Synthetic: it on GocciaScript#1237's summary.
        self.assertNotIn("rate limited by coderabbit.ai", MODULE_PATH.read_text())
        gh = Replay("GocciaScript#1237", now="2026-09-14T12:05:00Z")
        block = (
            "<!-- This is an auto-generated comment: rate limited by coderabbit.ai -->\n"
            "<!-- end of auto-generated comment: rate limited by coderabbit.ai -->"
        )
        for version in gh.summary("GocciaScript#1237")["versions"]:
            version[1] = f"{version[1]}\n{block}"
        result = observe(gh, "GocciaScript#1237")
        self.assertEqual((result["state"], result["rateLimit"]), ("skipped", None))

    def test_a_paused_review_needs_a_person(self) -> None:
        # duetto#60: CodeRabbit paused reviews of 7828195a at 06:28:42, before it reviewed it.
        result = state("duetto#60", "2026-09-26T06:28:43Z")
        self.assertEqual(result["status"]["description"], "Review paused")
        self.assertEqual((result["state"], result["nextMode"]), ("paused", None))
        self.assertIn("paused", ADAPTER.BLOCKED_STATES)

    def test_a_pause_after_the_head_was_reviewed_leaves_it_complete(self) -> None:
        # duetto#60: CodeRabbit completed a clean pass of 5e681fec at 06:24:26 and paused at 06:28:25.
        result = state("duetto#60", "2026-09-26T06:28:26Z")
        self.assertEqual(result["status"]["description"], "Review paused")
        self.assertEqual(result["state"], "clean-complete")

    def test_a_review_stopped_after_lock_loss_is_triggered_again(self) -> None:
        # GocciaScript#1113: "Review stopped after lock loss" (failure) at 17:42:57 on ba711c3f.
        result = state("GocciaScript#1113", "2026-08-09T17:45:00Z")
        self.assertEqual((result["status"]["state"], result["status"]["description"]), (
            "failure", "Review stopped after lock loss"
        ))
        self.assertEqual((result["state"], result["nextMode"]), ("trigger-incremental", "incremental"))

    def test_a_second_lock_loss_blocks_after_one_retry(self) -> None:
        # GocciaScript#1113 from 17:43. Synthetic: CodeRabbit stops every triggered review after
        # lock loss.
        ref = "GocciaScript#1113"
        gh = Replay(ref, now="2026-08-09T17:43:00Z")
        gh.truncate(ref, "2026-08-09T17:43:00Z")
        answering(gh, ref, *[lock_loss(gh, ref)] * 5)
        final, _reason, _value = run(gh, ref, "2026-08-09T18:40:00Z")
        self.assertEqual(posts(gh), [("@coderabbitai review", "2026-08-09T17:43:00Z")])
        self.assertEqual(final, "blocked-lock-loss")
        self.assertIn("blocked-lock-loss", ADAPTER.BLOCKED_STATES)

    def test_lock_loss_retries_a_full_review_as_a_full_review(self) -> None:
        # GocciaScript#1216 at 14:47:03 needs a full review. Synthetic: CodeRabbit stops it after
        # lock loss, then completes the retry without a review or coverage marker.
        ref = "GocciaScript#1216"
        gh = Replay(ref, now="2026-08-26T14:47:03Z")
        gh.truncate(ref, "2026-08-26T14:47:03Z")

        def completes(posted: float) -> None:
            gh.add_status(ref, "Review in progress", iso(posted + 5), state="pending")
            gh.add_status(ref, "Review completed", iso(posted + 60))

        answering(gh, ref, lock_loss(gh, ref), completes)
        final, _reason, _value = run(gh, ref, "2026-08-26T15:30:00Z")
        self.assertEqual(posts(gh), [
            ("@coderabbitai full review", "2026-08-26T14:47:03Z"),
            ("@coderabbitai full review", "2026-08-26T14:48:03Z"),
        ])
        self.assertEqual(final, "blocked-unconfirmed")

    def test_a_findings_review_of_the_head_completes_it(self) -> None:
        # duetto#55: CodeRabbit reviewed 4bccca05 with one actionable comment.
        result = state("duetto#55", "2026-09-26T06:40:00Z")
        self.assertEqual((result["state"], result["findingsReview"]["actionable"]), ("review-complete", 1))

    def test_a_coverage_marker_for_the_head_completes_a_clean_pass(self) -> None:
        # duetto#55: the summary marks 1ca17f50 reviewed with no actionable comments.
        result = state("duetto#55", "2026-09-25T19:50:00Z")
        self.assertEqual(result["state"], "clean-complete")
        self.assertEqual(result["cleanReview"]["coveredCommitId"][:8], "1ca17f50")

    def test_a_completed_status_without_evidence_waits_for_a_second_pass_then_escalates_once(self) -> None:
        # GocciaScript#1216: a triggered review of a8af1719 completed at 14:45:03 with no
        # coverage marker or findings review.
        waiting = state("GocciaScript#1216", "2026-08-26T14:45:10Z")
        self.assertEqual((waiting["state"], waiting["boundAt"]), ("awaiting-automatic", "2026-08-26T14:47:03Z"))
        result = state("GocciaScript#1216", "2026-08-26T14:47:03Z")
        self.assertIsNone(result["findingsReview"])
        self.assertIsNone(result["cleanReview"])
        self.assertEqual((result["state"], result["nextMode"]), ("trigger-full", "full"))

    def test_unrecognized_status_is_terminal(self) -> None:
        # Synthetic: a status CodeRabbit never posted on the recorded heads.
        gh = Replay("GocciaScript#1162", now="2026-08-15T17:00:00Z")
        gh.add_status("GocciaScript#1162", "Review failed", "2026-08-15T16:59:00Z", state="error")
        self.assertEqual(observe(gh, "GocciaScript#1162")["state"], "unrecognized-status")

    def test_a_merged_pull_request_is_closed(self) -> None:
        self.assertEqual(state("duetto#55", "2026-09-26T06:47:00Z")["state"], "closed")

    def test_only_coderabbits_own_statuses_decide(self) -> None:
        gh = Replay("GocciaScript#1162", now="2026-08-15T17:00:00Z")
        case = gh.case("GocciaScript#1162")
        case["heads"][gh.head("GocciaScript#1162")]["statuses"].append(
            {
                "id": 1,
                "state": "success",
                "description": "Review completed",
                "context": "CodeRabbit",
                "created_at": "2026-08-15T16:59:00Z",
                "creator": {"login": "maintainer"},
            }
        )
        self.assertEqual(observe(gh, "GocciaScript#1162")["status"]["description"], "Review rate limited")


# duetto#57: merge commit 422c3f66 completed at 06:41:55 while the summary marked its first parent.
MERGE_PARENT_CASE = ("duetto#57", "422c3f66", "2026-09-26T06:42:00Z")


class MergeHeadTest(unittest.TestCase):
    """A merge commit's completed review counts with the marker on it or its first parent."""

    def test_a_marker_naming_the_first_parent_completes_a_merge_head(self) -> None:
        ref, sha, now = MERGE_PARENT_CASE
        gh = Replay(ref, now=now)
        result = observe(gh, ref)
        self.assertEqual(gh.head(ref)[:8], sha)
        parents = gh.case(ref)["heads"][gh.head(ref)]["parents"]
        self.assertEqual(len(parents), 2)
        self.assertEqual(result["cleanReview"]["coveredCommitId"], parents[0])
        self.assertEqual(result["state"], "clean-complete")

    def test_a_marker_naming_the_second_parent_does_not(self) -> None:
        ref, _sha, now = MERGE_PARENT_CASE
        gh = Replay(ref, now=now)
        parents = gh.case(ref)["heads"][gh.head(ref)]["parents"]
        gh.case(ref)["heads"][gh.head(ref)]["parents"] = [parents[1], parents[0]]
        self.assertNotIn(observe(gh, ref)["state"], ADAPTER.COMPLETE_STATES)

    def test_a_first_parent_marker_does_not_complete_an_ordinary_head(self) -> None:
        # duetto#55 39a6ab08 has one parent, 4bccca05, whose clean marker is shown at 06:41:25.
        result = state("duetto#55", "2026-09-26T06:41:30Z")
        self.assertIsNone(result["cleanReview"])
        self.assertNotIn(result["state"], ADAPTER.COMPLETE_STATES)


class AutomaticReviewTest(unittest.TestCase):
    """CodeRabbit's own review of a new or ready head is awaited before any trigger."""

    def test_a_push_waits_120_s_for_the_automatic_review(self) -> None:
        # GocciaScript#1212: d4c66c7f pushed at 23:56:32, review queued at 23:56:57.
        result = state("GocciaScript#1212", "2026-08-22T23:56:40Z")
        self.assertEqual(result["automaticReview"], {"from": "2026-08-22T23:56:32Z", "source": "head-check-suite"})
        self.assertEqual((result["state"], result["boundAt"]), ("awaiting-automatic", "2026-08-22T23:58:32Z"))
        self.assertEqual(state("GocciaScript#1212", "2026-08-22T23:56:57Z")["state"], "in-progress")

    def test_a_ready_event_after_a_draft_skip_waits_120_s(self) -> None:
        # GocciaScript#1212: draft skip at 23:11:57, marked ready at 23:12:10.
        result = state("GocciaScript#1212", "2026-08-22T23:12:12Z")
        self.assertEqual(result["status"]["kind"], "draft-skip")
        self.assertEqual(result["automaticReview"], {"from": "2026-08-22T23:12:10Z", "source": "ready-for-review"})
        self.assertEqual((result["state"], result["boundAt"]), ("awaiting-automatic", "2026-08-22T23:14:10Z"))

    def test_a_push_during_the_review_of_an_earlier_head_waits_for_that_review_to_end(self) -> None:
        # GocciaScript#1265: 43621f9d pushed at 09:22:36 while 6bddc38d was reviewed; that review
        # ended at 09:25:32 and CodeRabbit's own review of 43621f9d started at 09:26:34.
        running = state("GocciaScript#1265", "2026-09-27T09:24:36Z")
        self.assertEqual(running["earlierReview"]["endedAt"], None)
        self.assertEqual((running["state"], running["boundAt"]), ("awaiting-automatic", "2026-09-27T10:22:36Z"))
        ended = state("GocciaScript#1265", "2026-09-27T09:25:32Z")
        self.assertEqual(ended["earlierReview"]["endedAt"], "2026-09-27T09:25:32Z")
        self.assertEqual((ended["state"], ended["boundAt"]), ("awaiting-automatic", "2026-09-27T09:27:32Z"))
        self.assertEqual(state("GocciaScript#1265", "2026-09-27T09:26:34Z")["state"], "in-progress")

    def test_an_unreadable_history_never_reads_as_no_earlier_review(self) -> None:
        # GocciaScript#1265 at 09:24:36: CodeRabbit is still reviewing 6bddc38d. Synthetic: the
        # summary's edit history cannot be read.
        gh = Replay("GocciaScript#1265", now="2026-09-27T09:23:00Z")
        gh.unreadable_histories.add(gh.summary("GocciaScript#1265")["id"])
        answering(gh, "GocciaScript#1265")
        with self.assertRaisesRegex(ADAPTER.WaitError, "edit history unavailable"):
            run(gh, "GocciaScript#1265", "2026-09-27T09:30:00Z", interval=5)
        self.assertEqual(gh.posts, [])

    def test_a_refused_github_read_is_an_operational_error(self) -> None:
        # Synthetic: GitHub answers 403 for the head's check suites or associated pull requests.
        for source in ("check-suites", "pulls"):
            with self.subTest(source=source):
                gh = Replay("GocciaScript#1212", now="2026-08-22T23:56:40Z")
                read = gh.rest_pages

                def refusing(endpoint: str, read: Callable[[str], list[Any]] = read, source: str = source) -> list[Any]:
                    if f"/{source}?" in endpoint:
                        raise ADAPTER.WaitError(f"gh: Resource not accessible (HTTP 403) {endpoint}")
                    return read(endpoint)

                gh.rest_pages = refusing  # type: ignore[method-assign]
                with self.assertRaisesRegex(ADAPTER.WaitError, "HTTP 403"):
                    observe(gh, "GocciaScript#1212")

    def test_another_pull_requests_running_review_does_not_hold_this_head(self) -> None:
        # GocciaScript#1265 at 09:24:36 waits on its review of 6bddc38d. Synthetic: another open
        # pull request with the same branch and head, whose summary never showed a review running.
        gh = Replay("GocciaScript#1265", now="2026-09-27T09:24:36Z")
        twin = copy.deepcopy(gh.case("GocciaScript#1265"))
        twin["number"] = 99999
        for item in twin["comments"]:
            item["id"] += 10**12
            item["versions"] = [[edited, body.replace(ADAPTER.REVIEWING_BLOCK, "")] for edited, body in item["versions"]]
        gh.pulls[(twin["repo"], 99999)] = twin
        gh.timelines[(twin["repo"], 99999)] = REPLAY.head_timeline(twin)
        gh.refs["twin"] = (twin["repo"], 99999)
        self.assertEqual(observe(gh, "GocciaScript#1265")["state"], "awaiting-automatic")
        result = observe(gh, "twin")
        self.assertEqual((result["sharedWith"], result["earlierReview"]), ([1265], None))
        self.assertEqual(result["state"], "trigger-incremental")

    def test_a_second_pass_after_a_completed_status_is_awaited(self) -> None:
        # GocciaScript#1256: fd3eec03 completed at 11:07:39; CodeRabbit started again at 11:07:52.
        first = state("GocciaScript#1256", "2026-09-26T11:07:39Z")
        self.assertEqual((first["state"], first["boundAt"]), ("awaiting-automatic", "2026-09-26T11:09:39Z"))
        self.assertEqual(state("GocciaScript#1256", "2026-09-26T11:07:52Z")["state"], "in-progress")


class CycleTest(unittest.TestCase):
    """The latest trigger or push, open or ready event starts the cycle; an open or ready event
    leaves an existing review of the head standing."""

    def test_a_newer_ready_event_ends_an_unanswered_trigger(self) -> None:
        # duetto#65: the trigger at 16:38:17 got no answer. Synthetic: marked ready again at 16:40.
        gh = Replay("duetto#65", now="2026-09-26T16:40:30Z")
        self.assertEqual(observe(gh, "duetto#65")["state"], "triggered")
        gh.add_event("duetto#65", "ready", "2026-09-26T16:40:00Z")
        self.assertEqual(observe(gh, "duetto#65")["state"], "awaiting-automatic")
        # The bot-user skip before the ready event stands once no new status follows it.
        later = observed_at(gh, "duetto#65", "2026-09-26T16:49:00Z")
        self.assertEqual(later["state"], "skipped")

    def test_a_newer_ready_event_restarts_the_bound_of_a_pending_review(self) -> None:
        # GocciaScript#1172: in progress since 13:33:10 with no completed status.
        # Synthetic: marked ready again at 14:00. CodeRabbit can still start a review queued
        # before a ready event, as on todomcp#11 in June, before the recorded window.
        gh = Replay("GocciaScript#1172", now="2026-08-17T14:33:10Z")
        self.assertEqual(observe(gh, "GocciaScript#1172")["state"], "blocked-stalled")
        gh.add_event("GocciaScript#1172", "ready", "2026-08-17T14:00:00Z")
        result = observe(gh, "GocciaScript#1172")
        self.assertEqual((result["state"], result["since"], result["boundAt"]), (
            "in-progress", "2026-08-17T14:00:00Z", "2026-08-17T15:00:00Z"
        ))

    def test_a_trigger_this_run_posted_counts_before_any_listing_shows_it(self) -> None:
        # duetto#55: clean pass of 1ca17f50 at 19:47:10. Synthetic: a run posted a full review
        # at 22:34:00 that no listing shows yet (the recorded one at 22:34:56 is removed).
        gh = Replay("duetto#55", now="2026-09-25T22:34:30Z")
        recorded = next(
            item for item in gh.case("duetto#55")["comments"]
            if item["versions"][0][1].startswith("@coderabbitai full review\n")
        )
        gh.remove_comment("duetto#55", recorded["id"])
        self.assertEqual(observe(gh, "duetto#55")["state"], "clean-complete")
        posted = [{"commentId": 1, "mode": "full", "postedAt": "2026-09-25T22:34:00Z", "at": at("2026-09-25T22:34:00Z")}]
        result = observe(gh, "duetto#55", posted=posted)
        self.assertEqual((result["state"], result["since"]), ("triggered", "2026-09-25T22:34:00Z"))
        self.assertEqual(result["triggers"][-1]["mode"], "full")


    def test_a_trigger_after_a_pending_status_awaits_its_answer(self) -> None:
        # GocciaScript#1172: in progress since 13:33:10. Synthetic: a review trigger at 14:33:30.
        gh = Replay("GocciaScript#1172", now="2026-08-17T14:34:00Z")
        gh.add_comment("GocciaScript#1172", "@coderabbitai review", "2026-08-17T14:33:30Z")
        result = observe(gh, "GocciaScript#1172")
        self.assertEqual((result["state"], result["since"], result["boundAt"]), (
            "triggered", "2026-08-17T14:33:30Z", "2026-08-17T14:43:30Z"
        ))

    def test_a_findings_review_after_a_pending_status_completes_the_head(self) -> None:
        # GocciaScript#1067: in progress since 23:09:39; the findings review of 19371184 came at
        # 23:13:50, three seconds before CodeRabbit's completed status.
        result = state("GocciaScript#1067", "2026-08-04T23:13:51Z")
        self.assertEqual(result["status"]["description"], "Review in progress")
        self.assertEqual((result["state"], result["findingsReview"]["actionable"]), ("review-complete", 2))
        self.assertEqual(state("GocciaScript#1067", "2026-08-04T23:13:49Z")["state"], "in-progress")

    def test_a_status_in_the_same_second_as_a_trigger_predates_it(self) -> None:
        # GocciaScript#1162 was rate limited at 16:49:32. Synthetic: a trigger in that second.
        gh = Replay("GocciaScript#1162", now="2026-08-15T16:50:00Z")
        gh.add_comment("GocciaScript#1162", "@coderabbitai review", "2026-08-15T16:49:32Z")
        result = observe(gh, "GocciaScript#1162")
        self.assertEqual((result["state"], result["since"]), ("triggered", "2026-08-15T16:49:32Z"))

    def test_a_ready_event_after_a_clean_pass_leaves_it_complete(self) -> None:
        # duetto#55: clean pass of 1ca17f50 at 19:47:10. Synthetic: marked ready at 19:49:00, and
        # CodeRabbit starts another pass at 19:49:30.
        gh = Replay("duetto#55", now="2026-09-25T19:49:20Z")
        gh.add_event("duetto#55", "ready", "2026-09-25T19:49:00Z")
        self.assertEqual(observe(gh, "duetto#55")["state"], "clean-complete")
        gh.add_status("duetto#55", "Review in progress", "2026-09-25T19:49:30Z", state="pending")
        self.assertEqual(observed_at(gh, "duetto#55", "2026-09-25T19:50:00Z")["state"], "in-progress")

    def test_a_status_in_the_same_second_as_a_pending_one_can_end_it(self) -> None:
        # lwpt#141: the findings review of 90d02cb8 came at 00:52:54, and CodeRabbit posted a
        # pending and a completed status at 00:52:59, then completed again at 00:53:47.
        result = state("lwpt#141", "2026-08-03T00:53:06Z")
        self.assertEqual((result["state"], result["findingsReview"]["actionable"]), ("review-complete", 6))

    def test_a_ready_event_after_a_findings_review_leaves_it_complete(self) -> None:
        # GocciaScript#1200: a triggered review of the draft's head 052f1b8a stated three findings
        # at 23:16:14; the pull request was marked ready on 2026-08-24 at 06:44:16.
        for now in ("2026-08-24T06:44:16Z", "2026-08-24T06:46:16Z"):
            with self.subTest(now=now):
                result = state("GocciaScript#1200", now)
                self.assertEqual(result["automaticReview"]["source"], "ready-for-review")
                self.assertEqual((result["state"], result["findingsReview"]["actionable"]), ("review-complete", 3))


class TriggerCommentTest(unittest.TestCase):
    """A line that is exactly a review command is a trigger, whatever else the comment says."""

    def test_a_command_line_followed_by_an_explanation_is_a_trigger(self) -> None:
        # duetto#55: clean pass of 1ca17f50 at 19:47:10; at 22:34:56 a comment requested a full
        # review on its first line and explained why below. CodeRabbit started at 22:35:09.
        gh = Replay("duetto#55", now="2026-09-25T22:34:56Z")
        self.assertEqual(gh.comment("duetto#55", 5840595432)["versions"][0][1], "@coderabbitai full review\n\n[text]")
        result = observe(gh, "duetto#55")
        self.assertEqual(result["state"], "triggered")
        self.assertEqual((result["since"], result["triggers"][-1]["mode"]), ("2026-09-25T22:34:56Z", "full"))
        self.assertEqual(observed_at(gh, "duetto#55", "2026-09-25T22:35:09Z")["state"], "in-progress")
        self.assertEqual(observed_at(gh, "duetto#55", "2026-09-25T22:40:53Z")["state"], "clean-complete")

    def test_a_command_quoted_inside_a_sentence_is_not_a_trigger(self) -> None:
        # duetto#65: a full review was requested at 17:08:58; the comment at 17:10:48 quotes
        # `@coderabbitai review` inside a sentence.
        result = state("duetto#65", "2026-09-26T17:10:50Z")
        self.assertEqual([trigger["createdAt"] for trigger in result["triggers"]], [
            "2026-09-26T16:38:17Z", "2026-09-26T17:08:58Z"
        ])
        self.assertEqual((result["state"], result["since"]), ("triggered", "2026-09-26T17:08:58Z"))

    def test_a_command_line_in_a_coderabbit_comment_is_not_a_trigger(self) -> None:
        # duetto#55: clean pass of 1ca17f50 at 19:47:10. Synthetic: CodeRabbit quotes a command
        # on its own line at 19:48.
        gh = Replay("duetto#55", now="2026-09-25T19:50:00Z")
        gh.add_comment("duetto#55", "To review again, comment:\n@coderabbitai full review", "2026-09-25T19:48:00Z", login="coderabbitai[bot]")
        result = observe(gh, "duetto#55")
        self.assertEqual((result["state"], len(result["triggers"])), ("clean-complete", 1))

    def test_the_mode_is_read_from_the_command_line(self) -> None:
        self.assertEqual(ADAPTER.trigger_mode("@coderabbitai full review\n\nThe last pass missed a file."), "full")
        self.assertEqual(ADAPTER.trigger_mode("Please look again.\n  @CodeRabbitAI   review  "), "incremental")
        self.assertIsNone(ADAPTER.trigger_mode("CodeRabbit ignored `@coderabbitai review` twice."))
        self.assertIsNone(ADAPTER.trigger_mode("@coderabbitai configuration"))


class SharedHeadTest(unittest.TestCase):
    """Open pull requests sharing a head share its evidence."""

    @staticmethod
    def shared() -> Replay:
        # duetto#34's head b340d5ca was reviewed there with two findings at 06:13:09.
        # Synthetic: the same commit pushed to duetto#58's branch at 06:04:30.
        gh = Replay("duetto#58", "duetto#34", now="2026-09-26T06:14:00Z")
        sha = gh.head("duetto#34")
        commit = copy.deepcopy(gh.case("duetto#34")["heads"][sha])
        commit["checkSuites"] = [{"created_at": "2026-09-26T06:04:30Z", "head_branch": gh.case("duetto#58")["ref"]}]
        gh.case("duetto#58")["heads"][sha] = commit
        gh.timelines = {key: REPLAY.head_timeline(pull) for key, pull in gh.pulls.items()}
        return gh

    def test_a_review_posted_on_another_pull_request_of_the_same_head_completes_it(self) -> None:
        gh = self.shared()
        self.assertEqual(gh.head("duetto#58"), gh.head("duetto#34"))
        result = observe(gh, "duetto#58")
        self.assertEqual(result["sharedWith"], [34])
        self.assertEqual((result["state"], result["findingsReview"]["actionable"]), ("review-complete", 2))
        del gh.pulls[gh.refs["duetto#34"]]
        self.assertNotIn(observe(gh, "duetto#58")["state"], ADAPTER.COMPLETE_STATES)

    def test_the_latest_retry_among_the_shared_summaries_holds(self) -> None:
        # Synthetic: a trigger on #58 at 06:14:50 refused at 06:15, with a 30-minute wait stated
        # on #34 and a 5-minute one on #58.
        gh = self.shared()
        gh.add_comment("duetto#58", "@coderabbitai review", "2026-09-26T06:14:50Z")
        for ref, minutes in (("duetto#34", 30), ("duetto#58", 5)):
            notice = f"{ADAPTER.SUMMARY_MARKER}\n> **Next review available in:** **{minutes} minutes**"
            gh.add_version(ref, gh.summary(ref)["id"], notice, "2026-09-26T06:14:59Z")
        gh.case("duetto#34")["heads"][gh.head("duetto#34")]["statuses"].append(
            {"id": 1, "state": "success", "description": "Review rate limited", "context": "CodeRabbit",
             "created_at": "2026-09-26T06:15:00Z", "creator": {"login": "coderabbitai[bot]"}}
        )
        result = observed_at(gh, "duetto#58", "2026-09-26T06:15:05Z")
        self.assertEqual((result["state"], result["retryAt"]), ("waiting", "2026-09-26T06:45:59Z"))

    def test_another_pull_requests_events_and_triggers_do_not_start_this_heads_cycle(self) -> None:
        # Synthetic: duetto#58 opened on #34's reviewed head at 06:13:20, with a trigger, and
        # CodeRabbit skipped it there because its base branch has reviews disabled.
        gh = Replay("duetto#58", "duetto#34", now="2026-09-26T06:14:00Z")
        sha = gh.head("duetto#34")
        commit = copy.deepcopy(gh.case("duetto#34")["heads"][sha])
        commit["checkSuites"] = [{"created_at": "2026-09-26T06:13:20Z", "head_branch": gh.case("duetto#58")["ref"]}]
        gh.case("duetto#58")["heads"][sha] = commit
        gh.case("duetto#58")["createdAt"] = "2026-09-26T06:13:20Z"
        gh.timelines = {key: REPLAY.head_timeline(pull) for key, pull in gh.pulls.items()}
        gh.add_comment("duetto#58", "@coderabbitai full review", "2026-09-26T06:13:30Z")
        gh.add_status("duetto#34", "Review skipped: reviews are disabled for this base branch", "2026-09-26T06:13:40Z")
        # 06:15:21 is past the 120 s that #58's opening would otherwise have started.
        for now in ("2026-09-26T06:14:00Z", "2026-09-26T06:15:21Z"):
            with self.subTest(now=now):
                result = observed_at(gh, "duetto#34", now)
                self.assertEqual(result["sharedWith"], [58])
                self.assertEqual(result["automaticReview"]["from"], "2026-09-26T06:04:27Z")
                self.assertEqual([trigger["createdAt"] for trigger in result["triggers"]], ["2026-09-26T06:07:32Z"])
                self.assertEqual((result["state"], result["findingsReview"]["actionable"]), ("review-complete", 2))


# Invented pull requests: an invented owner and repository, invented commits, and only the
# markers and generic sentences CodeRabbit writes. Times are offsets from an invented push.
INVENTED_REPO = "tallyworks/ledger-kit"
PUSHED = at("2026-09-30T08:00:00Z")
SKIPPED_BASE = "Review skipped: reviews are disabled for this base branch"
SKIP_SUMMARY = (
    f"{ADAPTER.SUMMARY_MARKER}\n<!-- This is an auto-generated comment: skip review by coderabbit.ai -->\n"
    "<!-- end of auto-generated comment: skip review by coderabbit.ai -->"
)
REVIEWING_SUMMARY = (
    f"{ADAPTER.SUMMARY_MARKER}\n{ADAPTER.REVIEWING_BLOCK}\n"
    "<!-- end of auto-generated comment: review in progress by coderabbit.ai -->"
)


def offset(seconds: int) -> str:
    return iso(PUSHED + seconds)


def coverage_summary(sha: str, clean: bool) -> str:
    marker = json.dumps({"sourceCommitId": sha, "coveredCommitId": sha, "kind": "reviewed"}, separators=(",", ":"))
    recent = f"{ADAPTER.NO_ACTIONABLE} in the recent review.\n" if clean else ""
    return f"{ADAPTER.SUMMARY_MARKER}\n{recent}<!-- final_review_risk_coverage:{marker} -->"


def invented_pull(number: int, opened: int, head: str, branch: str, **fields: Any) -> dict[str, Any]:
    """A recorded pull request on `head`, opened `opened` seconds after the push."""
    return {
        "repo": INVENTED_REPO,
        "number": number,
        "createdAt": offset(opened),
        "ref": branch,
        "base": "main",
        "head": head,
        "state": "OPEN",
        "initialDraft": fields.get("draft", False),
        "user": fields.get("user"),
        "events": fields.get("events", []),
        "heads": {head: fields["commit"]},
        "comments": fields.get("comments", []),
        "reviews": fields.get("reviews", []),
    }


def invented_commit(*statuses: tuple[int, str, str], branch: str) -> dict[str, Any]:
    """One commit pushed to `branch`, with CodeRabbit's statuses on it as (seconds, state, description)."""
    return {
        "parents": ["0a1b2c3d" * 5],
        "checkSuites": [{"created_at": offset(0), "head_branch": branch}],
        "statuses": [
            {"id": 7000 + index, "state": state, "description": description, "context": "CodeRabbit",
             "created_at": offset(seconds), "creator": {"login": "coderabbitai[bot]"}}
            for index, (seconds, state, description) in enumerate(statuses)
        ],
    }


def summary_comment(identifier: int, *versions: tuple[int, str]) -> dict[str, Any]:
    return {
        "id": identifier,
        "user": {"login": "coderabbitai[bot]"},
        "created_at": offset(versions[0][0]),
        "versions": [[offset(seconds), body] for seconds, body in versions],
    }


class Invented(Replay):
    """Invented pull requests, named by the keys of `pulls`, as GitHub showed them at `now`."""

    def __init__(self, pulls: dict[str, dict[str, Any]], now: str) -> None:
        REPLAY.RecordedGitHub.__init__(self, list(pulls.values()), now)
        self.refs = {ref: (pull["repo"], pull["number"]) for ref, pull in pulls.items()}


class BotSkipTest(unittest.TestCase):
    """Synthetic PRs using the REST author fields and bot-ineligible status observed on GitHub."""

    HEAD = "1b2c3d4e" * 5
    DESCRIPTION = "Review skipped: bot user not eligible for review"

    def pull(self, user: dict[str, Any] | None, description: str = DESCRIPTION, **fields: Any) -> dict[str, Any]:
        return invented_pull(1, 5, self.HEAD, "bot-update", user=user, commit=invented_commit(
            (10, "pending", "Review queued"), (15, "success", description), branch="bot-update",
        ), **fields)

    def test_bot_ineligible_skip_is_terminal_without_triggers(self) -> None:
        for user in ({"login": "automation", "type": "Bot"},
                     {"login": "github-actions[bot]"}, {"login": "app/github-actions"}):
            for draft in (False, True):
                with self.subTest(user=user, draft=draft):
                    gh = Invented({"bot": self.pull(user, draft=draft)}, now=offset(20))
                    result = observe(gh, "bot")
                    self.assertEqual((result["state"], result["status"]["kind"]), ("bot-skip", "bot-skip"))
                    self.assertEqual(result["statusHistory"][-1]["kind"], "bot-skip")
                    self.assertIsNone(result["nextMode"])
                    self.assertEqual(ADAPTER.aggregate_status({"pullRequests": [result]})[0], "satisfied")
                    self.assertEqual(run(gh, "bot", offset(200))[0], "bot-skip")
                    self.assertEqual(gh.now, at(offset(20)))
                    self.assertEqual(gh.posts, [])

    def test_human_or_unknown_author_keeps_bot_ineligible_skip_blocked(self) -> None:
        for user in ({"login": "maintainer", "type": "User"}, {"login": "robot-maintainer"}, {}, None):
            with self.subTest(user=user):
                gh = Invented({"human": self.pull(user)}, now=offset(20))
                result = observe(gh, "human")
                self.assertEqual((result["state"], result["status"]["kind"]), ("skipped", "skipped"))
                self.assertEqual(ADAPTER.aggregate_status({"pullRequests": [result]})[0], "blocked")

    def test_bot_author_does_not_excuse_other_skip_reasons(self) -> None:
        for description in (SKIPPED_BASE, "Review skipped: bot user not eligible for another reason",
                            self.DESCRIPTION + " because reviews are disabled"):
            with self.subTest(description=description):
                gh = Invented({"bot": self.pull({"login": "github-actions[bot]", "type": "Bot"}, description)}, now=offset(20))
                self.assertEqual(run(gh, "bot", offset(200))[0], "skipped")
                self.assertEqual(gh.posts, [])

    def test_shared_head_does_not_exempt_a_human_pr(self) -> None:
        bot = self.pull({"login": "github-actions[bot]", "type": "Bot"})
        human = self.pull({"login": "maintainer", "type": "User"}) | {"number": 2}
        for pull in (bot, human):
            pull["heads"][self.HEAD]["statuses"] = pull["heads"][self.HEAD]["statuses"][1:]
        gh = Invented({"bot": bot, "human": human}, now=offset(20))
        results = [observe(gh, ref) for ref in ("bot", "human")]
        self.assertEqual([result["state"] for result in results], ["bot-skip", "skipped"])
        self.assertEqual(ADAPTER.aggregate_status({"pullRequests": results})[0], "blocked")

    def test_shared_head_preserves_a_humans_pending_review(self) -> None:
        bot = self.pull({"type": "Bot"})
        human = self.pull({"type": "User"}) | {"number": 2}
        gh = Invented({"bot": bot, "human": human}, now=offset(20))
        self.assertEqual(observe(gh, "bot")["state"], "bot-skip")
        self.assertEqual(observe(gh, "human")["state"], "in-progress")

    def test_new_pending_status_supersedes_bot_skip(self) -> None:
        gh = Invented({"bot": self.pull({"type": "Bot"})}, now=offset(25))
        gh.add_status("bot", "Review in progress", offset(24), state="pending")
        self.assertEqual(observe(gh, "bot")["state"], "in-progress")

    def test_head_and_closed_guards_still_apply(self) -> None:
        gh = Invented({"bot": self.pull({"type": "Bot"}, events=[{"type": "closed", "at": offset(25)}])}, now=offset(30))
        gh.comparisons[f"{self.HEAD}...different"] = "behind"
        self.assertEqual(observe(gh, "bot", head="different")["state"], "invalidated")
        # A push no longer moves a closed pull request's head, so it is not waited for.
        self.assertEqual(observe(gh, "bot", head="unknown")["state"], "closed")
        self.assertEqual(observe(gh, "bot")["state"], "closed")


class CommitEvidenceTest(unittest.TestCase):
    """A review completes the commit for every pull request on it; a later skip leaves it complete."""

    HEAD = "1b2c3d4e" * 5
    BRANCH = "shared-totals"

    def findings_then_skip(self) -> dict[str, dict[str, Any]]:
        # Mirrors an observed lab sequence: pull request A was reviewed with one finding, then B
        # opened on the same commit with a base CodeRabbit does not review, and was skipped.
        commit = invented_commit(
            (61, "pending", "Review in progress"), (378, "success", "Review completed"),
            (410, "success", SKIPPED_BASE), branch=self.BRANCH,
        )
        review = {"id": 8001, "user": {"login": "coderabbitai[bot]"}, "commit_id": self.HEAD,
                  "submitted_at": offset(372), "body": "**Actionable comments posted: 1**"}
        return {
            "A": invented_pull(1, 53, self.HEAD, self.BRANCH, commit=commit, reviews=[review], comments=[
                summary_comment(9001, (66, REVIEWING_SUMMARY), (369, coverage_summary(self.HEAD, clean=False))),
            ]),
            "B": invented_pull(2, 403, self.HEAD, self.BRANCH, commit=commit, comments=[
                summary_comment(9002, (409, SKIP_SUMMARY)),
            ]),
        }

    def skip_clean_skip(self) -> dict[str, dict[str, Any]]:
        # Mirrors an observed lab sequence: C opened with a base CodeRabbit does not review and was
        # skipped, D opened on the same commit and got a clean pass, then E opened like C and was
        # skipped after the pass.
        commit = invented_commit(
            (438, "success", SKIPPED_BASE), (480, "pending", "Review in progress"),
            (610, "success", "Review completed"), (654, "success", SKIPPED_BASE), branch=self.BRANCH,
        )
        return {
            "C": invented_pull(3, 430, self.HEAD, self.BRANCH, commit=commit, comments=[
                summary_comment(9003, (437, SKIP_SUMMARY)),
            ]),
            "D": invented_pull(4, 474, self.HEAD, self.BRANCH, commit=commit, comments=[
                summary_comment(9004, (486, REVIEWING_SUMMARY), (607, coverage_summary(self.HEAD, clean=True))),
            ]),
            "E": invented_pull(5, 645, self.HEAD, self.BRANCH, commit=commit, comments=[
                summary_comment(9005, (653, SKIP_SUMMARY)),
            ]),
        }

    def test_a_skip_for_another_pull_request_leaves_a_findings_review_complete(self) -> None:
        gh = Invented(self.findings_then_skip(), offset(420))
        result = observe(gh, "A")
        self.assertEqual((result["sharedWith"], result["status"]["description"]), ([2], SKIPPED_BASE))
        self.assertEqual((result["state"], result["findingsReview"]["actionable"]), ("review-complete", 1))

    def test_a_pull_request_opened_after_the_review_is_complete(self) -> None:
        gh = Invented(self.findings_then_skip(), offset(420))
        result = observe(gh, "B")
        self.assertEqual(result["status"]["description"], SKIPPED_BASE)
        self.assertEqual((result["state"], result["findingsReview"]["actionable"]), ("review-complete", 1))
        gh = Invented(self.skip_clean_skip(), offset(660))
        self.assertEqual(observe(gh, "E")["state"], "clean-complete")

    def test_a_trigger_on_the_later_pull_request_starts_a_new_cycle(self) -> None:
        # Synthetic: a review trigger on B after A's review.
        gh = Invented(self.findings_then_skip(), offset(420))
        gh.add_comment("B", "@coderabbitai review", offset(415))
        self.assertEqual((observe(gh, "B")["state"], observe(gh, "A")["state"]), ("triggered", "review-complete"))

    def test_a_push_of_the_reviewed_commit_starts_a_new_cycle(self) -> None:
        # Synthetic: the reviewed commit pushed to B's own branch after A's review.
        pulls = self.findings_then_skip()
        pulls["B"]["ref"] = "totals-copy"
        pulls["B"]["heads"] = {self.HEAD: copy.deepcopy(pulls["B"]["heads"][self.HEAD])}
        pulls["B"]["heads"][self.HEAD]["checkSuites"] = [{"created_at": offset(400), "head_branch": "totals-copy"}]
        gh = Invented(pulls, offset(420))
        result = observe(gh, "B")
        self.assertEqual((result["headArrival"]["at"], result["state"]), (offset(400), "skipped"))
        reviewed = {"state": "review-complete"}
        self.assertEqual(REPLAY.History(list(pulls.values())).violations(pulls["B"], self.HEAD, PUSHED + 420, reviewed), ["completion"])

    def test_a_clean_pass_completes_the_pull_request_skipped_before_it(self) -> None:
        gh = Invented(self.skip_clean_skip(), offset(610))
        for ref in ("C", "D"):
            with self.subTest(ref=ref):
                result = observe(gh, ref)
                self.assertEqual(result["cleanReview"]["coveredCommitId"], self.HEAD)
                self.assertEqual(result["state"], "clean-complete")

    def test_a_later_skip_on_the_commit_leaves_a_clean_pass_complete(self) -> None:
        gh = Invented(self.skip_clean_skip(), offset(660))
        for ref in ("C", "D"):
            with self.subTest(ref=ref):
                result = observe(gh, ref)
                self.assertEqual(result["status"]["description"], SKIPPED_BASE)
                self.assertEqual(result["state"], "clean-complete")

    def test_a_later_pending_status_still_decides(self) -> None:
        # Synthetic: CodeRabbit starts another pass of the commit after the clean one.
        gh = Invented(self.skip_clean_skip(), offset(670))
        gh.add_status("D", "Review in progress", offset(665), state="pending")
        self.assertEqual(observe(gh, "D")["state"], "in-progress")

    def test_a_newer_review_of_the_head_is_never_completed_by_the_older_one(self) -> None:
        # Synthetic: after D's clean pass at +610 and E's skip at +654, CodeRabbit reviews the
        # commit again from +665 while D's summary shows it reviewing and keeps the old marker,
        # and then posts a skip, a lock loss or a rate limit at +680.
        answers = {
            "skip": ((SKIPPED_BASE, "success"), "in-progress"),
            "lock loss": (("Review stopped after lock loss", "failure"), "trigger-incremental"),
            "rate limit": (("Review rate limited", "success"), "rate-limited-unknown-wait"),
        }
        for name, ((description, outcome), expected) in answers.items():
            with self.subTest(answer=name):
                pulls = self.skip_clean_skip()
                gh = Invented(pulls, offset(690))
                gh.add_status("D", "Review in progress", offset(665), state="pending")
                reviewing = f"{coverage_summary(self.HEAD, clean=True)}\n{REVIEWING_SUMMARY.split(chr(10), 1)[1]}"
                gh.add_version("D", 9004, reviewing, offset(670))
                gh.add_status("D", description, offset(680), state=outcome)
                result = observe(gh, "D")
                self.assertEqual(result["cleanReview"]["coveredCommitId"], self.HEAD)
                self.assertEqual(result["state"], expected)
                self.assertNotIn(observe(gh, "C")["state"], ADAPTER.COMPLETE_STATES)
                clean = {"state": "clean-complete"}
                history = REPLAY.History(list(pulls.values()))
                self.assertEqual(history.violations(pulls["D"], self.HEAD, PUSHED + 690, clean), ["completion"])
        # Once CodeRabbit completes the newer review, its marker and status complete the head again.
        pulls = self.skip_clean_skip()
        gh = Invented(pulls, offset(760))
        gh.add_status("D", "Review in progress", offset(665), state="pending")
        gh.add_version("D", 9004, coverage_summary(self.HEAD, clean=True), offset(745))
        gh.add_status("D", "Review completed", offset(750))
        self.assertEqual(observe(gh, "D")["state"], "clean-complete")
        self.assertEqual(REPLAY.replay(list(pulls.values()))[0], [])

    def test_a_status_in_the_same_second_is_ordered_by_its_id(self) -> None:
        # Synthetic: after D's clean pass, a completed and a pending status in the same second at
        # +700, in either id order, then a lock loss at +710.
        orders = {
            "completed first": ((("Review completed", "success"), ("Review in progress", "pending")), "trigger-incremental", ["completion"]),
            "pending first": ((("Review in progress", "pending"), ("Review completed", "success")), "clean-complete", []),
        }
        for name, (statuses, expected, found) in orders.items():
            with self.subTest(order=name):
                pulls = self.skip_clean_skip()
                gh = Invented(pulls, offset(720))
                for description, outcome in statuses:
                    gh.add_status("D", description, offset(700), state=outcome)
                gh.add_status("D", "Review stopped after lock loss", offset(710), state="failure")
                self.assertEqual(observe(gh, "D")["state"], expected)
                history = REPLAY.History(list(pulls.values()))
                self.assertEqual(history.violations(pulls["D"], self.HEAD, PUSHED + 720, {"state": "clean-complete"}), found)

    def test_a_newer_review_that_is_paused_or_skipped_leaves_the_earlier_one_standing(self) -> None:
        # Evidence belongs to the commit: a newer review of the same head that this pull request
        # did not ask for by a trigger or push, and that CodeRabbit then pauses or skips, does not
        # make the earlier finished review stale. Synthetic: D alone on the head, a pending status
        # at +665 and a pause or skip at +680.
        for description in ("Review paused", SKIPPED_BASE, "Review skipped: draft pull request"):
            with self.subTest(description=description):
                pulls = {"D": self.skip_clean_skip()["D"]}
                gh = Invented(pulls, offset(690))
                gh.add_status("D", "Review in progress", offset(665), state="pending")
                gh.add_status("D", description, offset(680))
                self.assertEqual(observe(gh, "D")["state"], "clean-complete")
                history = REPLAY.History(list(pulls.values()))
                self.assertEqual(history.violations(pulls["D"], self.HEAD, PUSHED + 690, {"state": "clean-complete"}), [])

    def returned(self, events: list[dict[str, Any]], *heads: tuple[str, int]) -> dict[str, dict[str, Any]]:
        """D alone, with more commits pushed to its branch at the given seconds, and `events`."""
        pulls = {"D": self.skip_clean_skip()["D"]}
        for sha, seconds in heads:
            pulls["D"]["heads"][sha] = {
                "parents": ["0a1b2c3d" * 5], "checkSuites": [{"created_at": offset(seconds), "head_branch": self.BRANCH}],
                "statuses": [],
            }
        pulls["D"]["events"] = events
        return pulls

    def test_a_branch_that_returns_to_the_head_starts_a_new_cycle(self) -> None:
        # Synthetic: CodeRabbit skips the head at +654 after D's branch came back to it, either by
        # a force push from another commit at +650, or by an ordinary push after a force push left
        # the head for its parent at +630.
        other, parent = "9e8d7c6b" * 5, "4d3c2b1a" * 5
        cases = {
            "force push back": (
                [{"type": "force-pushed", "at": offset(650), "from": other, "head": self.HEAD}], [(other, 630)],
                {"at": offset(650), "source": "force-push"},
            ),
            "ordinary push back": (
                [{"type": "force-pushed", "at": offset(630), "from": self.HEAD, "head": parent}], [(parent, -60)],
                {"at": offset(630), "source": "force-push-away"},
            ),
        }
        clean = {"state": "clean-complete"}
        for name, (events, heads, arrival) in cases.items():
            with self.subTest(case=name):
                pulls = self.returned(events, *heads)
                result = observe(Invented(pulls, offset(660)), "D")
                self.assertEqual((result["headArrival"], result["state"]), (arrival, "skipped"))
                self.assertEqual(REPLAY.History(list(pulls.values())).violations(pulls["D"], self.HEAD, PUSHED + 660, clean), ["completion"])
                self.assertEqual(REPLAY.replay(list(pulls.values()))[0], [])
        self.assertEqual(observe(Invented(self.returned([]), offset(660)), "D")["state"], "clean-complete")

    def corrupted(self, change: Callable[[dict[str, Any]], None]) -> Invented:
        """D after a force push back at +650, with each force-push page changed by `change`."""
        pulls = self.returned([{"type": "force-pushed", "at": offset(650), "from": "9e8d7c6b" * 5, "head": self.HEAD}])
        gh = Invented(pulls, offset(660))
        read = gh.graphql

        def changed(query: str, variables: dict[str, Any]) -> dict[str, Any]:
            data = read(query, variables)
            if "HEAD_REF_FORCE_PUSHED_EVENT" in query:
                change(data["repository"]["pullRequest"]["timelineItems"])
            return data

        gh.graphql = changed  # type: ignore[method-assign]
        return gh

    def test_an_incomplete_force_push_history_is_an_operational_error(self) -> None:
        def without_commits(items: dict[str, Any]) -> None:
            for node in items["nodes"]:
                node["beforeCommit"] = None

        def without_cursor(items: dict[str, Any]) -> None:
            items["nodes"] = []
            items["pageInfo"] = {"hasPreviousPage": True, "startCursor": None}

        cases = {
            "missing its commits": without_commits,
            "no page information": lambda items: items.pop("pageInfo"),
            "no cursor": without_cursor,
        }
        for message, change in cases.items():
            with self.subTest(message=message):
                with self.assertRaisesRegex(ADAPTER.WaitError, message):
                    observe(self.corrupted(change), "D")

    def test_a_force_push_leaving_the_head_is_found_past_the_latest_page(self) -> None:
        # Synthetic: the branch leaves the head for its parent at +620, is force-pushed between two
        # other commits 150 times, and comes back to the head by a plain push; CodeRabbit skips at +654.
        parent, other = "4d3c2b1a" * 5, "9e8d7c6b" * 5
        events = [{"type": "force-pushed", "at": offset(620), "from": self.HEAD, "head": parent}]
        events += [
            {"type": "force-pushed", "at": iso(PUSHED + 621 + index * 0.1), "from": (parent, other)[index % 2], "head": (other, parent)[index % 2]}
            for index in range(150)
        ]
        pulls = self.returned(events, (parent, -60), (other, 600))
        gh = Invented(pulls, offset(660))
        result = observe(gh, "D")
        self.assertEqual((result["headArrival"], result["state"]), ({"at": offset(620), "source": "force-push-away"}, "skipped"))
        with mock.patch.object(ADAPTER, "FORCE_PUSH_PAGES", 1):
            with self.assertRaisesRegex(ADAPTER.WaitError, "not read to its start within 1 pages"):
                observe(Invented(pulls, offset(660)), "D")

    def test_the_replay_lists_force_pushes_a_page_at_a_time(self) -> None:
        events = [{"type": "force-pushed", "at": offset(600 + index), "from": "9e8d7c6b" * 5, "head": self.HEAD} for index in range(3)]
        gh = Invented(self.returned(events), offset(660))
        query = ADAPTER.FORCE_PUSH_QUERY.replace("timelineItems(last: 100", "timelineItems(last: 2")
        variables = {"owner": "tallyworks", "name": "ledger-kit", "number": 4, "cursor": None}
        newest = gh.graphql(query, variables)["repository"]["pullRequest"]["timelineItems"]
        self.assertEqual([node["createdAt"] for node in newest["nodes"]], [offset(601), offset(602)])
        self.assertEqual(newest["pageInfo"]["hasPreviousPage"], True)
        oldest = gh.graphql(query, variables | {"cursor": newest["pageInfo"]["startCursor"]})["repository"]["pullRequest"]["timelineItems"]
        self.assertEqual(([node["createdAt"] for node in oldest["nodes"]], oldest["pageInfo"]["hasPreviousPage"]), ([offset(600)], False))

    def test_the_recorder_keeps_each_force_push_with_its_heads(self) -> None:
        items = [
            {"__typename": "ReadyForReviewEvent", "createdAt": offset(20)},
            {"__typename": "HeadRefForcePushedEvent", "createdAt": offset(650),
             "beforeCommit": {"oid": "9e8d7c6b" * 5}, "afterCommit": {"oid": self.HEAD}},
            {"__typename": "PullRequestCommit", "commit": {"oid": self.HEAD}},
        ]
        self.assertEqual(recorder_module().pull_events(items), [
            {"type": "ready", "at": offset(20)},
            {"type": "force-pushed", "at": offset(650), "from": "9e8d7c6b" * 5, "head": self.HEAD},
        ])

    def test_the_replay_judges_completion_by_the_commit(self) -> None:
        for scenario in (self.findings_then_skip(), self.skip_clean_skip()):
            pulls = list(scenario.values())
            violations, checked = REPLAY.replay(pulls)
            self.assertEqual(violations, [])
            self.assertGreater(checked["review-complete"] + checked["clean-complete"], 0)
        pulls = self.skip_clean_skip()
        history = REPLAY.History(list(pulls.values()))
        clean = {"state": "clean-complete"}
        for ref, now in (("C", 610), ("E", 660)):
            with self.subTest(ref=ref):
                self.assertEqual(history.violations(pulls[ref], self.HEAD, PUSHED + now, clean), [])
                alone = REPLAY.History([pulls[ref]])
                self.assertEqual(alone.violations(pulls[ref], self.HEAD, PUSHED + now, clean), ["completion"])
        pulls = self.findings_then_skip()
        reviewed = {"state": "review-complete"}
        self.assertEqual(REPLAY.History(list(pulls.values())).violations(pulls["B"], self.HEAD, PUSHED + 420, reviewed), [])
        self.assertEqual(REPLAY.History([pulls["B"]]).violations(pulls["B"], self.HEAD, PUSHED + 420, reviewed), ["completion"])


def recorder_module() -> Any:
    spec = importlib.util.spec_from_file_location(
        "record_coderabbit", Path(__file__).resolve().parent / "record_coderabbit.py"
    )
    assert spec and spec.loader
    recorder = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(recorder)
    return recorder


# CodeRabbit's notice line when every seat is assigned, with only its generic wording.
CAPACITY_LINE = (
    "> This review ran on the free tier because every seat on this organization's plan is already "
    "assigned. Waiting won't change this — ask an organization admin to free a seat, or add seats in "
    "Billing, then retry."
)
ORDINARY_LINE = "> Limit details are below."


def limit_notice(line: str = CAPACITY_LINE, wait: str = "**Next included review available in 58 minutes.**", extra: str = "") -> str:
    """CodeRabbit's limit notice with `line` before its stated wait, and `extra` after the notice."""
    return (
        f"{ADAPTER.SUMMARY_MARKER}\n<!-- This is an auto-generated comment: rate limited by coderabbit.ai -->\n\n"
        f"> ## Review limit reached\n>\n{line}\n>\n> {wait}\n\n"
        f"<!-- end of auto-generated comment: rate limited by coderabbit.ai -->\n\n{extra}"
    )


# The line as observed, with a straight or a curly apostrophe.
ACCEPTED = (limit_notice(), limit_notice(CAPACITY_LINE.replace("won't", "won’t")))
# Ordinary waits: quoted and conditional wording, the words in another paragraph, the line
# unquoted or indented, and the line beside a wait in another wording.
REJECTED = (
    limit_notice('> The documentation says "In this case, waiting won\'t change this."'),
    limit_notice("> If waiting won't change this, consider tuning the cache."),
    limit_notice(ORDINARY_LINE, extra="No actionable comments were generated. Waiting won't change this — the cache is warm.\n"),
    limit_notice(CAPACITY_LINE.removeprefix("> ")),
    limit_notice("    " + CAPACITY_LINE),
    limit_notice(wait="**Next review available in:** **58 minutes**"),
)


class NoCapacityTest(unittest.TestCase):
    """CodeRabbit's notice that waiting won't change its stated wait blocks for a person."""

    HEAD = "5f6e7d8c" * 5
    BRANCH = "nightly-export"

    def refused(self, *versions: tuple[int, str]) -> Invented:
        # Mirrors an observed sequence: opened as a draft, marked ready, then refused with a stated
        # wait in the same notice that says waiting won't change it, because every seat is assigned.
        commit = invented_commit(
            (14, "success", "Review skipped: draft pull request"), (51, "success", "Review skipped: draft pull request"),
            (94, "pending", "Review in progress"), (99, "success", "Review rate limited"), branch=self.BRANCH,
        )
        pull = invented_pull(6, 0, self.HEAD, self.BRANCH, commit=commit, draft=True,
                             events=[{"type": "ready", "at": offset(30)}],
                             comments=[summary_comment(9006, (13, SKIP_SUMMARY), *versions)])
        return Invented({"F": pull}, offset(100))

    def test_the_notice_line_blocks_at_once(self) -> None:
        for body in ACCEPTED:
            with self.subTest(body=body):
                result = observe(self.refused((99, body)), "F")
                self.assertEqual(result["rateLimit"]["wait"]["statedSeconds"], 58 * 60)
                self.assertTrue(result["rateLimit"]["wait"]["noCapacity"])
                self.assertEqual((result["state"], result["nextMode"], result["retryAt"]), ("blocked-no-capacity", None, None))
        self.assertIn("blocked-no-capacity", ADAPTER.BLOCKED_STATES)

    def test_any_other_wording_is_an_ordinary_wait(self) -> None:
        for body in REJECTED:
            with self.subTest(body=body):
                result = observe(self.refused((99, body)), "F")
                self.assertFalse(result["rateLimit"]["wait"]["noCapacity"])
                self.assertEqual(result["state"], "waiting")

    def test_the_newest_paired_notice_decides_whatever_retry_time_is_latest(self) -> None:
        # Synthetic: an ordinary 58-minute notice at +98, then a 57-minute one at +99 that says
        # waiting won't change it; and the same two notices the other way round.
        ordinary = limit_notice(ORDINARY_LINE)
        blocked = self.refused((98, ordinary), (99, limit_notice(wait="**Next included review available in 57 minutes.**")))
        self.assertEqual(observe(blocked, "F")["state"], "blocked-no-capacity")
        waiting = self.refused((98, limit_notice()), (99, limit_notice(ORDINARY_LINE, wait="**Next included review available in 57 minutes.**")))
        result = observe(waiting, "F")
        self.assertEqual((result["state"], result["retryAt"]), ("waiting", offset(98 + 58 * 60 + 60)))

    def test_the_current_body_wins_over_a_version_of_the_same_second(self) -> None:
        # Synthetic: the summary's history holds another version edited in the same second as its
        # current body, in either direction.
        later = PUSHED + 99 + 58 * 60 + 120
        for current, other, state, found in (
            (limit_notice(), limit_notice(ORDINARY_LINE), "blocked-no-capacity", ["no-capacity"]),
            (limit_notice(ORDINARY_LINE), limit_notice(), "waiting", []),
        ):
            with self.subTest(state=state):
                gh = self.refused((99, other), (99, current))
                self.assertEqual(observe(gh, "F")["state"], state)
                pull = gh.case("F")
                self.assertEqual(REPLAY.History([pull]).violations(pull, self.HEAD, later, {"state": "trigger-incremental"}), found)

    def test_between_comments_the_first_listed_wins_a_tie(self) -> None:
        # Synthetic: a second summary comment edited in the same second as the first.
        later = PUSHED + 99 + 58 * 60 + 120
        for first, second, state in ((limit_notice(), limit_notice(ORDINARY_LINE), "blocked-no-capacity"),
                                     (limit_notice(ORDINARY_LINE), limit_notice(), "waiting")):
            with self.subTest(state=state):
                gh = self.refused((99, first))
                gh.case("F")["comments"].append(summary_comment(9007, (99, second)))
                self.assertEqual(observe(gh, "F")["state"], state)
                pull = gh.case("F")
                found = ["no-capacity"] if state == "blocked-no-capacity" else []
                self.assertEqual(REPLAY.History([pull]).violations(pull, self.HEAD, later, {"state": "trigger-incremental"}), found)

    def test_a_current_body_without_a_wait_wins_its_second(self) -> None:
        # Synthetic: in the second of the refusal the summary showed the notice and then, as its
        # current body, no wait at all.
        plain = f"{ADAPTER.SUMMARY_MARKER}\n<!-- walkthrough_start -->"
        gh = self.refused((99, limit_notice()), (99, plain))
        result = observe(gh, "F")
        self.assertEqual((result["state"], result["rateLimit"]["wait"]), ("rate-limited-unknown-wait", None))
        pull = gh.case("F")
        later = PUSHED + 99 + 58 * 60 + 120
        self.assertEqual(REPLAY.History([pull]).violations(pull, self.HEAD, later, {"state": "trigger-incremental"}), [])

    def test_a_later_edit_leaves_an_earlier_tie_as_the_comment_showed_it(self) -> None:
        # Synthetic: the notice and then an ordinary wait in the second of the refusal, and an
        # unrelated summary at +101.
        later = 99 + 58 * 60 + 120
        gh = self.refused((99, limit_notice()), (99, limit_notice(ORDINARY_LINE)), (101, f"{ADAPTER.SUMMARY_MARKER}\n<!-- walkthrough_start -->"))
        self.assertEqual(observed_at(gh, "F", offset(later))["state"], "trigger-incremental")
        pull = gh.case("F")
        self.assertEqual(REPLAY.History([pull]).violations(pull, self.HEAD, PUSHED + later, {"state": "trigger-incremental"}), [])

    def test_the_recorder_keeps_the_rest_body_as_the_current_version(self) -> None:
        # Synthetic: GitHub's edit history, newest first, holds two versions of the same second;
        # the REST body is the newer one.
        recorder = recorder_module()
        tied = offset(99)
        for current, older in ((limit_notice(ORDINARY_LINE), limit_notice()), (limit_notice(), limit_notice(ORDINARY_LINE))):
            with self.subTest(current_blocks=ADAPTER.no_capacity(current)):
                item = {"id": 1, "node_id": "IC_1", "body": current, "created_at": offset(13), "updated_at": tied}
                edits = {"node": {"userContentEdits": {"pageInfo": {"hasNextPage": False}, "nodes": [
                    {"editedAt": tied, "diff": current}, {"editedAt": tied, "diff": older}, {"editedAt": offset(13), "diff": SKIP_SUMMARY},
                ]}}}
                with mock.patch.object(recorder, "graphql", return_value=edits):
                    versions, complete = recorder.comment_versions(item, set())
                self.assertTrue(complete)
                self.assertEqual(versions[-1], [tied, recorder.reduce_body(current)])
                recorded = observe(self.refused(*((at(edited) - PUSHED, body) for edited, body in versions)), "F")
                live = observe(self.refused((99, older), (99, current)), "F")
                self.assertEqual(recorded["state"], live["state"])

    def test_the_recorder_keeps_lines_exactly_as_they_are(self) -> None:
        recorder = recorder_module()
        body = limit_notice("    " + CAPACITY_LINE, wait="**Next included review available in 58 minutes.**")
        indented = "    > **Next included review available in 58 minutes.**"
        reduced = recorder.reduce_body(body.replace("> **Next included", "    > **Next included"))
        self.assertIn(indented, reduced.splitlines())
        # The adapter does not read the indented notice line, so the recorder drops it.
        self.assertNotIn("    " + CAPACITY_LINE, reduced.splitlines())
        self.assertFalse(ADAPTER.no_capacity(reduced))

    def test_a_run_stops_without_a_trigger(self) -> None:
        gh = self.refused((98, limit_notice(ORDINARY_LINE)), (99, limit_notice()))
        answering(gh, "F")
        final, _reason, _value = run(gh, "F", offset(99 + 2 * 3600))
        self.assertEqual((final, gh.posts), ("blocked-no-capacity", []))

    def test_the_replay_flags_a_trigger_after_the_notice(self) -> None:
        later, trigger = PUSHED + 99 + 58 * 60 + 120, {"state": "trigger-incremental"}
        for body, found in ((limit_notice(), ["no-capacity"]), (limit_notice(ORDINARY_LINE), [])):
            with self.subTest(found=found):
                pull = self.refused((99, body)).case("F")
                self.assertEqual(REPLAY.History([pull]).violations(pull, self.HEAD, later, trigger), found)

    def test_a_recorded_notice_reads_the_same_as_the_live_one(self) -> None:
        recorder = recorder_module()
        for body in ACCEPTED + REJECTED:
            with self.subTest(body=body):
                reduced = recorder.reduce_body(body)
                self.assertEqual(recorder.reduce_body(reduced), reduced)
                self.assertEqual(ADAPTER.no_capacity(reduced), ADAPTER.no_capacity(body))
                self.assertEqual(ADAPTER.stated_seconds(reduced), ADAPTER.stated_seconds(body))
                live = observe(self.refused((99, body)), "F")
                recorded = observe(self.refused((99, reduced)), "F")
                self.assertEqual((recorded["state"], recorded["retryAt"]), (live["state"], live["retryAt"]))
        self.assertIn(CAPACITY_LINE, recorder.reduce_body(ACCEPTED[0]).splitlines())

    def test_the_recorder_keeps_a_blank_line_between_the_blocks_it_keeps(self) -> None:
        recorder = recorder_module()
        body = "> **Next included review available in 58 minutes.**\n> dropped\n\nprose\n\nNo actionable comments were generated."
        reduced = recorder.reduce_body(body)
        self.assertEqual(reduced, "> **Next included review available in 58 minutes.**\n\nNo actionable comments were generated.")
        self.assertEqual(recorder.reduce_body(reduced), reduced)


class BoundTest(unittest.TestCase):
    """Every state that waits on CodeRabbit becomes blocked after its bound."""

    def test_an_unanswered_trigger_blocks_after_ten_minutes(self) -> None:
        # duetto#65: the trigger at 16:38:17 got no status.
        waiting = state("duetto#65", "2026-09-26T16:48:16Z")
        self.assertEqual((waiting["state"], waiting["boundAt"]), ("triggered", "2026-09-26T16:48:17Z"))
        blocked = state("duetto#65", "2026-09-26T16:48:17Z")
        self.assertEqual((blocked["state"], blocked["since"]), ("blocked-unanswered", "2026-09-26T16:38:17Z"))
        self.assertIsNone(blocked["nextMode"])

    def test_a_review_in_progress_for_an_hour_blocks_as_stalled(self) -> None:
        # GocciaScript#1172: in progress since 13:33:10 and never completed.
        self.assertEqual(state("GocciaScript#1172", "2026-08-17T14:33:09Z")["state"], "in-progress")
        blocked = state("GocciaScript#1172", "2026-08-17T14:33:10Z")
        self.assertEqual((blocked["state"], blocked["since"]), ("blocked-stalled", "2026-08-17T13:33:10Z"))

    def test_a_refusal_without_a_paired_wait_triggers_after_fifteen_minutes(self) -> None:
        # pascal-mcp-sdk#48: the notice for 7b39784a was edited in at 10:21:04, 64 s before the
        # refusal at 10:22:08, so no stated wait pairs with it.
        unknown = state("pascal-mcp-sdk#48", "2026-08-10T10:37:07Z")
        self.assertEqual(unknown["status"]["description"], "Review rate limited")
        self.assertIsNone(unknown["rateLimit"]["wait"])
        self.assertEqual(
            (unknown["state"], unknown["since"], unknown["retryAt"], unknown["refusals"]),
            ("rate-limited-unknown-wait", "2026-08-10T10:22:08Z", "2026-08-10T10:37:08Z", 1),
        )
        permitted = state("pascal-mcp-sdk#48", "2026-08-10T10:37:08Z")
        self.assertEqual((permitted["state"], permitted["nextMode"]), ("trigger-incremental", "incremental"))


def trigger_comment(identifier: int, seconds: int, body: str = "@coderabbitai review") -> dict[str, Any]:
    return {"id": identifier, "user": {"login": "maintainer"}, "created_at": offset(seconds),
            "versions": [[offset(seconds), body]]}


class UnknownWaitBackoffTest(unittest.TestCase):
    """A refusal without a readable wait backs off 15, 30 then 60 minutes per refusal of the cycle.

    Synthetic pull requests: the summary carries no stated wait, so no refusal has one.
    """

    HEAD = "6a7b8c9d" * 5
    BRANCH = "ledger-rounding"
    LIMITED = "Review rate limited"

    def pull(self, number: int, statuses: list[tuple[int, str, str]], comments: list[dict[str, Any]] = (),
             events: list[dict[str, Any]] = ()) -> dict[str, Any]:
        commit = invented_commit(*statuses, branch=self.BRANCH)
        summary = summary_comment(9100 + number, (12, f"{ADAPTER.SUMMARY_MARKER}\n<!-- walkthrough_start -->"))
        return invented_pull(number, 0, self.HEAD, self.BRANCH, commit=commit, events=list(events),
                             comments=[summary, *comments])

    def test_two_statuses_for_one_refusal_count_once(self) -> None:
        # CodeRabbit posted two refusal statuses about 3 s apart for one event in lwpt#140, lwpt#149,
        # lwpt#155 and pascal-mcp-sdk#39.
        statuses = [(10, "pending", "Review in progress"), (60, "success", self.LIMITED),
                    (61, "pending", "Review in progress"), (63, "success", self.LIMITED)]
        gh = Invented({"A": self.pull(1, statuses)}, now=offset(100))
        first = observe(gh, "A")
        self.assertEqual((first["state"], first["refusals"], first["retryAt"]),
                         ("rate-limited-unknown-wait", 1, offset(63 + 15 * 60)))
        statuses += [(1000, "success", self.LIMITED), (1003, "success", self.LIMITED)]
        gh = Invented({"A": self.pull(1, statuses, [trigger_comment(5001, 980)])}, now=offset(1100))
        second = observe(gh, "A")
        self.assertEqual((second["state"], second["refusals"], second["retryAt"]),
                         ("rate-limited-unknown-wait", 2, offset(1003 + 30 * 60)))

    def test_refusals_before_the_cycle_start_do_not_count(self) -> None:
        # Three refusals, one per attempt, then the pull request is marked ready and refused again.
        statuses = [(60, "success", self.LIMITED), (1005, "success", self.LIMITED),
                    (3005, "success", self.LIMITED), (4010, "success", self.LIMITED)]
        comments = [trigger_comment(5001, 1000), trigger_comment(5002, 3000)]
        pull = self.pull(1, statuses, comments, [{"type": "ready", "at": offset(4000)}])
        result = observe(Invented({"A": pull}, now=offset(4200)), "A")
        self.assertEqual((result["state"], result["refusals"], result["retryAt"]),
                         ("rate-limited-unknown-wait", 1, offset(4010 + 15 * 60)))

    def test_a_refusal_from_before_the_cycle_start_holds_as_the_first(self) -> None:
        # Refused at +60, then marked ready at +200 with no review since.
        pull = self.pull(1, [(60, "success", self.LIMITED)], events=[{"type": "ready", "at": offset(200)}])
        gh = Invented({"A": pull}, now=offset(330))
        result = observe(gh, "A")
        self.assertEqual((result["state"], result["refusals"], result["retryAt"]),
                         ("rate-limited-unknown-wait", 1, offset(60 + 15 * 60)))
        self.assertEqual(observed_at(gh, "A", offset(60 + 15 * 60))["state"], "trigger-incremental")
        # The trigger's refusal is the cycle's first: the refusal before the cycle start is not counted.
        gh.case("A")["comments"].append(trigger_comment(5003, 960))
        gh.case("A")["heads"][self.HEAD]["statuses"].append(
            {"id": 7998, "state": "success", "description": self.LIMITED, "context": "CodeRabbit",
             "created_at": offset(965), "creator": {"login": "coderabbitai[bot]"}})
        refused = observed_at(gh, "A", offset(1000))
        self.assertEqual((refused["state"], refused["refusals"], refused["retryAt"]),
                         ("rate-limited-unknown-wait", 1, offset(965 + 15 * 60)))

    def test_a_trigger_on_another_pull_request_of_the_head_holds_this_one(self) -> None:
        # Two open pull requests on one head, refused at +60; B triggered when its back-off ended.
        statuses = [(60, "success", self.LIMITED)]
        a = self.pull(1, statuses)
        b = self.pull(2, statuses, [trigger_comment(5002, 960)])
        gh = Invented({"A": a, "B": b}, now=offset(990))
        held = observe(gh, "A")
        self.assertEqual((held["state"], held["boundAt"], held["nextMode"]),
                         ("triggered", offset(960 + 10 * 60), None))
        self.assertEqual([item["id"] for item in held["sharedTriggers"]], [5002])
        self.assertEqual(observed_at(gh, "A", offset(960 + 10 * 60))["state"], "trigger-incremental")
        # A refusal answering B's trigger is the second refusal for both.
        gh.case("A")["heads"][self.HEAD]["statuses"].append(
            {"id": 7999, "state": "success", "description": self.LIMITED, "context": "CodeRabbit",
             "created_at": offset(965), "creator": {"login": "coderabbitai[bot]"}})
        answered = observed_at(gh, "A", offset(990))
        self.assertEqual((answered["state"], answered["refusals"], answered["retryAt"]),
                         ("rate-limited-unknown-wait", 2, offset(965 + 30 * 60)))


class CheckRunTest(unittest.TestCase):
    """CodeRabbit's check runs count as its commit statuses.

    Since about 2026-10-27T01:00Z CodeRabbit reports on GocciaScript through a
    check run named CodeRabbit, one per attempt, updated in place, instead of
    commit statuses. GocciaScript#1911: on 2e8467f9 a "Review skipped" run at
    01:02:14 while a draft, marked ready at 01:02:40, a "Review rate limited" run
    at 01:02:53, the trigger at 01:11:59 refused by a run at 01:12:16, and the
    summary edited at 01:12:15 to "Next included review available in 49 minutes."
    Reading statuses alone, the adapter reported the trigger blocked-unanswered.
    GocciaScript#1922: 8d202749's statuses until 00:07:42, then a run from
    01:02:06 to "Finished" at 01:07:07.
    """

    def test_a_refused_trigger_waits_out_the_stated_wait_then_triggers_once(self) -> None:
        result = state("GocciaScript#1911", "2026-10-27T01:21:59Z")
        self.assertEqual(result["status"]["description"], "Review rate limited")
        self.assertEqual(result["status"]["createdAt"], "2026-10-27T01:12:16Z")
        self.assertEqual(result["rateLimit"]["wait"]["editedAt"], "2026-10-27T01:12:15Z")
        self.assertEqual((result["state"], result["retryAt"]), ("waiting", "2026-10-27T02:02:15Z"))
        self.assertEqual(state("GocciaScript#1911", "2026-10-27T02:02:14Z")["state"], "waiting")
        self.assertEqual(state("GocciaScript#1911", "2026-10-27T02:02:15Z")["state"], "trigger-incremental")

    def test_a_run_triggers_once_when_the_wait_ends(self) -> None:
        ref = "GocciaScript#1911"
        gh = Replay(ref, now="2026-10-27T01:30:00Z")
        gh.truncate(ref, "2026-10-27T01:30:00Z")
        head = gh.case(ref)["heads"][gh.head(ref)]

        def answer(posted: float) -> None:
            head["checkRuns"].append({"id": 1, "name": "CodeRabbit", "app": {"slug": "coderabbitai"}, "status": "completed",
                                      "conclusion": "success", "started_at": iso(posted + 5), "completed_at": iso(posted + 3600),
                                      "output": {"title": "Finished", "summary": "Result: Success - Review completed"}})

        answering(gh, ref, answer)
        final, _reason, _value = run(gh, ref, "2026-10-27T02:10:00Z")
        self.assertEqual(posts(gh), [("@coderabbitai review", "2026-10-27T02:02:15Z")])
        self.assertEqual(final, "in-progress")

    def test_a_bare_skip_from_a_draft_is_the_draft_skip(self) -> None:
        result = state("GocciaScript#1911", "2026-10-27T01:02:30Z")
        self.assertEqual((result["state"], result["status"]["kind"]), ("draft", "draft-skip"))
        later = state("GocciaScript#1911", "2026-10-27T01:05:00Z")
        self.assertEqual([item["kind"] for item in later["statusHistory"]], ["draft-skip", "rate-limited"])

    def test_a_running_check_run_is_in_progress_and_its_completion_completes_the_head(self) -> None:
        running = state("GocciaScript#1922", "2026-10-27T01:04:00Z")
        self.assertEqual((running["state"], running["status"]["description"]), ("in-progress", "Review in progress"))
        self.assertEqual(state("GocciaScript#1922", "2026-10-27T01:08:00Z")["state"], "clean-complete")

    def test_a_check_run_stands_for_the_statuses_it_replaced(self) -> None:
        def check(**fields: Any) -> dict[str, Any]:
            return {"id": 5, "name": "CodeRabbit", "app": {"slug": "coderabbitai"}, "status": "completed",
                    "conclusion": "neutral", "started_at": "2026-10-27T01:00:00Z", "completed_at": "2026-10-27T01:00:00Z",
                    "output": {"title": "Review rate limited", "summary": "Result: Rate limited - Review rate limited\nRun ID: x"}} | fields

        def shown(run: dict[str, Any], draft: bool = False) -> list[tuple[str, str, str]]:
            return [(item["state"], item["description"], ADAPTER.status_kind(item))
                    for item in ADAPTER.check_run_statuses(run, None, draft)]

        self.assertEqual(shown(check()), [("success", "Review rate limited", "rate-limited")])
        self.assertEqual(shown(check(status="in_progress", conclusion=None, completed_at=None,
                                     output={"title": "Reviewing", "summary": ""})),
                         [("pending", "Reviewing", "in-progress")])
        self.assertEqual(shown(check(conclusion="success", completed_at="2026-10-27T01:05:00Z",
                                     output={"title": "Finished", "summary": "Result: Success - Review completed"})),
                         [("pending", "Review in progress", "in-progress"), ("success", "Review completed", "completed")])
        self.assertEqual(shown(check(conclusion="failure", output={"title": "Review stopped after lock loss", "summary": ""})),
                         [("failure", "Review stopped after lock loss", "lock-loss")])
        skipped = check(conclusion="skipped", output={"title": "Review skipped", "summary": "Result: Skipped - Review skipped"})
        self.assertEqual(shown(skipped), [("success", "Review skipped", "skipped")])
        self.assertEqual(shown(skipped, draft=True), [("success", "Review skipped: draft pull request", "draft-skip")])
        self.assertFalse(ADAPTER.is_coderabbit_run(check(app={"slug": "github-actions"})))
        self.assertFalse(ADAPTER.is_coderabbit_run(check(name="build")))

    def test_a_bare_skip_on_a_bot_authored_pull_request_is_the_bot_skip_its_summary_states(self) -> None:
        # Synthetic, after homebrew-tap#24 (2026-08): CodeRabbit wrote "Review skipped / Bot user
        # detected." into its summary a second before its bot-skip status. Here the skip is a bare
        # check run, as CodeRabbit reports since 2026-10-27.
        notice = (f"{ADAPTER.SUMMARY_MARKER}\n<!-- This is an auto-generated comment: skip review by coderabbit.ai -->\n"
                  "> [!IMPORTANT]\n> ## Review skipped\n>\n> Bot user detected.\n"
                  "<!-- end of auto-generated comment: skip review by coderabbit.ai -->")
        plain = f"{ADAPTER.SUMMARY_MARKER}\n<!-- walkthrough_start -->"
        run_ = {"id": 4242, "name": "CodeRabbit", "app": {"slug": "coderabbitai"}, "status": "completed", "conclusion": "skipped",
                "started_at": offset(15), "completed_at": offset(15),
                "output": {"title": "Review skipped", "summary": "Result: Skipped - Review skipped"}}

        def observed(user: dict[str, Any], summary: str, edited: int = 14) -> tuple[Invented, dict[str, Any]]:
            commit = invented_commit(branch="deps") | {"checkRuns": [run_]}
            versions = [(edited, summary)] if edited <= 14 else [(14, plain), (edited, summary)]
            pull = invented_pull(7, 5, "8e9f0a1b" * 5, "deps", user=user, commit=commit,
                                 comments=[summary_comment(9707, *versions)])
            gh = Invented({"B": pull}, now=offset(20))
            return gh, observe(gh, "B")

        reduced = recorder_module().reduce_body(notice)
        self.assertRegex(reduced, ADAPTER.BOT_SKIP_NOTICE)
        bot = {"login": "renovate[bot]", "type": "Bot"}
        gh, result = observed(bot, notice)
        self.assertEqual((result["state"], result["status"]["shown"]), ("bot-skip", "Review skipped"))
        self.assertEqual(ADAPTER.aggregate_status({"pullRequests": [result]})[0], "satisfied")
        self.assertEqual((run(gh, "B", offset(300))[0], gh.posts), ("bot-skip", []))
        self.assertEqual(observed(bot, notice, 15 - 60)[1]["state"], "bot-skip")
        # A notice from more than 60 s before the skip, or set after it, explains another skip.
        for user, summary, edited in ((bot, plain, 14), ({"login": "frostney", "type": "User"}, notice, 14),
                                      (bot, notice, 15 - 61), (bot, notice, 16)):
            with self.subTest(user=user["login"], notice=summary == notice, edited=edited):
                self.assertEqual(observed(user, summary, edited)[1]["state"], "skipped")

    def test_a_check_run_reports_its_own_id_and_source(self) -> None:
        result = state("GocciaScript#1911", "2026-10-27T01:21:59Z")
        self.assertEqual((result["status"]["source"], result["status"]["checkRunId"]), ("check-run", 121948923139))
        self.assertEqual([item["checkRunId"] for item in result["statusHistory"]], [121945527953, 121945744063, 121948923139])
        older = state("GocciaScript#1162", "2026-08-15T17:00:00Z")
        self.assertEqual({item["source"] for item in older["statusHistory"]}, {"status"})

    def test_the_replay_flags_an_answered_trigger_reported_unanswered(self) -> None:
        pull = Replay("GocciaScript#1911", now="2026-10-27T01:21:59Z").case("GocciaScript#1911")
        sha = head(pull, "2e8467f9")
        history, now = REPLAY.History([pull]), at("2026-10-27T01:21:59Z")
        decision = {"state": "blocked-unanswered", "boundAt": "2026-10-27T01:21:59Z"}
        self.assertEqual(history.violations(pull, sha, now, decision), ["answered-trigger"])


class NotActiveTest(unittest.TestCase):
    """CodeRabbit is not triggered on a repository where nothing shows it is used.

    Mirrors a private repository's pull request on 2026-10-26: no review policy, no CodeRabbit
    configuration and no CodeRabbit comment or review on its latest merged pull requests. A run posted
    `@coderabbitai review` two minutes after the pull request opened, got no answer and blocked
    as blocked-unanswered.
    """

    HEAD = "7c8d9e0f" * 5
    BRANCH = "ops-key-rotation"

    def quiet(self, comments: list[dict[str, Any]] = ()) -> Invented:
        commit = invented_commit(branch=self.BRANCH)
        pull = invented_pull(281, 0, self.HEAD, self.BRANCH, commit=commit, comments=list(comments))
        gh = Invented({"Q": pull}, now=offset(60))
        gh.unconfigured.add(INVENTED_REPO)
        return gh

    def repository(self, gh: Invented, **fields: Any) -> None:
        """The repository's presence answer with `fields` replacing an unconfigured repository's."""
        read = gh.graphql

        def graphql(query: str, variables: dict[str, Any]) -> dict[str, Any]:
            value = read(query, variables)
            if "review-automations.json" in query:
                value["repository"] |= fields
            return value

        gh.graphql = graphql  # type: ignore[method-assign]

    def test_nothing_shows_coderabbit_so_it_is_not_active_and_never_triggered(self) -> None:
        gh = self.quiet()
        self.assertEqual(observe(gh, "Q")["state"], "awaiting-automatic")
        result = observed_at(gh, "Q", offset(120))
        self.assertEqual((result["state"], result["nextMode"]), ("not-active", None))
        self.assertEqual(result["presence"], {"active": False, "source": None})
        self.assertEqual(ADAPTER.aggregate_status({"pullRequests": [result]})[0], "satisfied")
        self.assertIn("not-active", ADAPTER.FINAL_STATES - ADAPTER.BLOCKED_STATES)
        gh.now = PUSHED + 30
        final, _reason, _value = run(gh, "Q", offset(3600))
        self.assertEqual((final, gh.posts), ("not-active", []))
        # The run wakes when CodeRabbit's own review would have started.
        self.assertEqual(iso(gh.now), offset(120))

    def test_a_trigger_nobody_answered_is_no_evidence(self) -> None:
        gh = self.quiet([trigger_comment(5281, 121)])
        result = observed_at(gh, "Q", offset(200))
        self.assertEqual(result["state"], "not-active")

    def test_any_repository_evidence_makes_coderabbit_a_gate(self) -> None:
        def policy(**automation: Any) -> dict[str, Any]:
            entry = {"id": "reviewer", "terminal_review_states": ["COMMENTED"]} | automation
            return {"text": json.dumps({"automations": [entry]})}

        def closed(*, comments: list[str] = (), late: list[str] = (), reviews: list[str] = (),
                   statuses: list[tuple[str, str]] = ()) -> dict[str, Any]:
            def nodes(logins: list[str]) -> dict[str, Any]:
                return {"nodes": [{"author": {"login": login}} for login in logins]}

            contexts = [{"context": context, "creator": {"login": login}} for context, login in statuses]
            return {"nodes": [{"first": nodes(["vercel", *comments]), "last": nodes(late), "reviews": nodes(reviews),
                               "commits": {"nodes": [{"commit": {"status": {"contexts": contexts}}}]}}]}

        def suites(runs: int) -> dict[str, Any]:
            nodes = [{"app": {"slug": "github-actions"}, "checkRuns": {"totalCount": 3}},
                     {"app": {"slug": "coderabbitai"}, "checkRuns": {"totalCount": runs}}]
            return {"nodes": [{"commits": {"nodes": [{"commit": {"status": None, "checkSuites": {"nodes": nodes}}}]}}]}

        cases = (
            ({"root": {"entries": [{"name": ".coderabbit.yml"}]}}, "config .coderabbit.yml"),
            ({"pullRequests": closed(comments=["coderabbitai"])}, "closed-pull-requests"),
            ({"pullRequests": closed(late=["coderabbitai"])}, "closed-pull-requests"),
            ({"pullRequests": closed(reviews=["coderabbitai"])}, "closed-pull-requests"),
            ({"pullRequests": closed(statuses=[("CodeRabbit", "coderabbitai")])}, "closed-pull-requests"),
            ({"pullRequests": suites(1)}, "closed-pull-requests"),
            # CodeRabbit's app installed on the repository leaves an empty check suite on every commit.
            ({"pullRequests": suites(0)}, None),
            ({"policy": policy(id="CodeRabbit")}, "policy"),
            ({"policy": policy(actors=["coderabbitai[bot]"])}, "policy"),
            # A broken policy waits for nothing when other evidence shows CodeRabbit.
            ({"policy": {"text": "{not json"}, "root": {"entries": [{"name": ".coderabbit.yaml"}]}}, "config .coderabbit.yaml"),
            ({"policy": policy(actors=["copilot-pull-request-reviewer"])}, None),
            ({"pullRequests": closed(comments=["github-actions"], statuses=[("CodeRabbit", "someone")])}, None),
        )
        for fields, source in cases:
            with self.subTest(fields=fields):
                gh = self.quiet()
                self.repository(gh, **fields)
                result = observed_at(gh, "Q", offset(120))
                expected = "trigger-incremental" if source else "not-active"
                self.assertEqual((result["state"], result["presence"]["source"]), (expected, source))

    def test_activity_on_the_pull_request_needs_no_repository_read(self) -> None:
        def status(gh: Invented) -> None:
            gh.case("Q")["heads"][self.HEAD]["statuses"].append(
                {"id": 7281, "state": "success", "description": "Review skipped: draft pull request",
                 "context": "CodeRabbit", "created_at": offset(20), "creator": {"login": "coderabbitai[bot]"}})

        def review(gh: Invented) -> None:
            gh.case("Q")["reviews"].append({"id": 8281, "user": {"login": "coderabbitai[bot]"}, "commit_id": "0" * 40,
                                           "submitted_at": offset(20), "body": ""})

        def comment(gh: Invented) -> None:
            gh.case("Q")["comments"].append(summary_comment(9281, (20, SKIP_SUMMARY)))

        def check_run(gh: Invented) -> None:
            gh.case("Q")["heads"][self.HEAD]["checkRuns"] = [
                {"id": 6281, "name": "CodeRabbit", "app": {"slug": "coderabbitai"}, "status": "completed",
                 "conclusion": "skipped", "started_at": offset(20), "completed_at": offset(20),
                 "output": {"title": "Review skipped", "summary": "Result: Skipped - Review skipped"}}]

        for add in (status, check_run, review, comment):
            with self.subTest(activity=add.__name__):
                gh = self.quiet()
                add(gh)
                read = gh.graphql

                def graphql(query: str, variables: dict[str, Any], read: Any = read) -> dict[str, Any]:
                    self.assertNotIn("review-automations.json", query)
                    return read(query, variables)

                gh.graphql = graphql  # type: ignore[method-assign]
                result = observed_at(gh, "Q", offset(120))
                self.assertEqual(result["presence"], {"active": True, "source": "pull-request"})

    def test_an_unreadable_policy_is_an_operational_error_when_nothing_else_shows_coderabbit(self) -> None:
        for text, error in (
            ("{not json", "cannot read review policy"),
            ('{"automations": ["coderabbit"]}', "has an invalid automation"),
            ('{"automations": [{"id": "x", "actors": 5, "terminal_review_states": ["COMMENTED"]}]}', "has an invalid actors"),
            ('{"automations": [{"id": "x", "actors": "coderabbitai", "terminal_review_states": ["COMMENTED"]}]}', "has an invalid actors"),
        ):
            with self.subTest(text=text):
                gh = self.quiet()
                self.repository(gh, policy={"text": text})
                with self.assertRaisesRegex(ADAPTER.WaitError, error):
                    observed_at(gh, "Q", offset(120))
                head = gh.head("Q")
                code, output = main(gh, "status", "--repo", INVENTED_REPO, "--pr", "281", "--head", f"281={head}", "--json")
                self.assertEqual((code, output["state"]), (2, "operational-error"))


class StatedWaitTest(unittest.TestCase):
    """A rate limit waits only on the wait CodeRabbit edited into its summary just before it."""

    REF = "GocciaScript#1162"
    EDITED = "2026-08-15T16:49:30Z"

    def moved(self, when: str) -> dict[str, Any]:
        gh = Replay(self.REF, now="2026-08-15T17:00:00Z")
        gh.move_version(self.REF, gh.summary(self.REF)["id"], self.EDITED, when)
        return observe(gh, self.REF)

    def test_the_trigger_is_permitted_at_retry_time_and_not_a_second_before(self) -> None:
        self.assertEqual(state(self.REF, "2026-08-15T17:47:29Z")["state"], "waiting")
        self.assertEqual(state(self.REF, "2026-08-15T17:47:30Z")["state"], "trigger-incremental")

    def test_an_edit_sixty_seconds_before_the_status_correlates(self) -> None:
        result = self.moved("2026-08-15T16:48:32Z")
        self.assertEqual((result["state"], result["retryAt"]), ("waiting", "2026-08-15T17:46:32Z"))

    def test_an_edit_sixty_one_seconds_before_the_status_leaves_the_wait_unknown(self) -> None:
        result = self.moved("2026-08-15T16:48:31Z")
        self.assertEqual((result["state"], result["since"]), ("rate-limited-unknown-wait", "2026-08-15T16:49:32Z"))

    def test_an_edit_after_the_status_does_not_correlate(self) -> None:
        self.assertEqual(self.moved("2026-08-15T16:49:33Z")["state"], "rate-limited-unknown-wait")

    def test_an_edit_older_than_sixty_seconds_does_not_correlate_after_a_later_edit(self) -> None:
        # Synthetic: the notice edited in five minutes before the refusal, and edited away at 16:55.
        gh = Replay(self.REF, now="2026-08-15T17:00:00Z")
        summary = gh.summary(self.REF)["id"]
        gh.move_version(self.REF, summary, self.EDITED, "2026-08-15T16:44:30Z")
        notice = [body for edited, body in gh.comment(self.REF, summary)["versions"] if edited <= "2026-08-15T16:44:30Z"][-1]
        gh.add_version(self.REF, summary, ADAPTER.STATED_WAIT.sub("", notice), "2026-08-15T16:55:00Z")
        result = observe(gh, self.REF)
        self.assertEqual((result["state"], result["rateLimit"]["wait"]), ("rate-limited-unknown-wait", None))

    def test_an_unreadable_edit_history_is_an_operational_error_not_a_refusal(self) -> None:
        gh = Replay(self.REF, now="2026-08-15T17:05:00Z")
        gh.unreadable_histories.add(gh.summary(self.REF)["id"])
        with self.assertRaisesRegex(ADAPTER.WaitError, "edit history unavailable"):
            observe(gh, self.REF)
        head = gh.head(self.REF)
        code, output = main(gh, "status", "--repo", gh.refs[self.REF][0], "--pr", "1162", "--head", f"1162={head}", "--json")
        self.assertEqual((code, output["state"]), (2, "operational-error"))

    def test_a_notice_gone_from_the_current_body_is_read_from_its_history(self) -> None:
        # GocciaScript#1067: the notice for bb43ced6's refusal was edited away by 23:47:23.
        gh = Replay("GocciaScript#1067", now="2026-08-04T23:47:23Z")
        current = gh.comment_view(*gh.refs["GocciaScript#1067"], gh.summary("GocciaScript#1067"))
        self.assertNotRegex(current["body"], ADAPTER.STATED_WAIT)
        result = observe(gh, "GocciaScript#1067")
        self.assertEqual((result["state"], result["retryAt"]), ("waiting", "2026-08-05T00:10:02Z"))

    def test_a_bot_reply_is_not_the_notice(self) -> None:
        gh = Replay(self.REF, now="2026-08-15T17:00:00Z")
        reply = "<!-- This is an auto-generated reply by CodeRabbit -->\n> **Next review available in:** **1 minutes**"
        gh.add_comment(self.REF, reply, "2026-08-15T16:49:31Z", login="coderabbitai[bot]")
        result = observe(gh, self.REF)
        self.assertEqual(result["rateLimit"]["wait"]["commentId"], gh.summary(self.REF)["id"])
        self.assertEqual((result["state"], result["retryAt"]), ("waiting", "2026-08-15T17:47:30Z"))

    def test_another_pull_requests_wait_does_not_hold_this_head(self) -> None:
        # pascal-mcp-sdk#45 was refused at 12:11:32 until 12:58:31, on the same account as
        # duetto#27, whose own wait had ended.
        other = state("pascal-mcp-sdk#45", "2026-08-09T12:29:52Z")
        self.assertEqual((other["state"], other["retryAt"]), ("waiting", "2026-08-09T12:59:31Z"))
        result = state("duetto#27", "2026-08-09T12:29:52Z")
        self.assertEqual((result["state"], result["retryAt"]), ("trigger-incremental", None))


class SummaryMarkerTest(unittest.TestCase):
    """CodeRabbit's summary is found by its marker among the HTML comments it opens with.

    Since about 2026-10-20 every version of the summary opens with
    "<!-- coderabbit-ai-generated:v1 -->" and a blank line before the marker.
    GocciaScript#1910: CodeRabbit refused d5d3aaa2 at 08:02:00. The summary's
    edit at 08:01:04 says "Next included review available in 54 minutes." and
    its edit at 08:02:16 removed the notice.
    """

    REF = "GocciaScript#1910"
    SUMMARY = 6404508436
    NEW_OPENING = "<!-- coderabbit-ai-generated:v1 -->"

    def test_every_version_of_the_new_summary_is_the_summary(self) -> None:
        summary = Replay(self.REF, now="2026-10-26T12:00:00Z").comment(self.REF, self.SUMMARY)
        self.assertEqual(len(summary["versions"]), 8)
        for edited, body in summary["versions"]:
            with self.subTest(edited=edited):
                self.assertTrue(body.startswith(f"{self.NEW_OPENING}\n\n{ADAPTER.SUMMARY_MARKER}\n"))
                self.assertTrue(ADAPTER.is_summary({"user": summary["user"], "body": body}))

    def test_the_old_opening_is_still_the_summary(self) -> None:
        old = Replay("GocciaScript#1162", now="2026-08-15T17:00:00Z").summary("GocciaScript#1162")
        self.assertTrue(old["versions"][0][1].startswith(ADAPTER.SUMMARY_MARKER))

    def test_only_a_bot_comment_opening_with_the_marker_is_the_summary(self) -> None:
        bot = {"login": "coderabbitai[bot]"}
        cases = {
            f"{ADAPTER.SUMMARY_MARKER}\nbody": True,
            f"  \n{self.NEW_OPENING}\n\n{ADAPTER.SUMMARY_MARKER}\nbody": True,
            f"<!-- a -->\n<!-- b\nspanning lines -->\n{ADAPTER.SUMMARY_MARKER}": True,
            f"<!-- This is an auto-generated reply by CodeRabbit -->\nQuoted:\n{ADAPTER.SUMMARY_MARKER}": False,
            f"Prose first.\n{ADAPTER.SUMMARY_MARKER}": False,
            f"{self.NEW_OPENING}\n<!-- This is an auto-generated reply by CodeRabbit -->": False,
            "": False,
        }
        for body, expected in cases.items():
            with self.subTest(body=body):
                self.assertEqual(ADAPTER.is_summary({"user": bot, "body": body}), expected)
        self.assertFalse(ADAPTER.is_summary({"user": {"login": "maintainer"}, "body": f"{ADAPTER.SUMMARY_MARKER}"}))

    def test_the_stated_wait_pairs_with_the_refusal(self) -> None:
        result = state(self.REF, "2026-10-26T08:02:00Z")
        self.assertEqual(result["status"]["description"], "Review rate limited")
        wait = result["rateLimit"]["wait"]
        self.assertEqual(
            (wait["commentId"], wait["editedAt"], wait["statedSeconds"], wait["noCapacity"]),
            (self.SUMMARY, "2026-10-26T08:01:04Z", 54 * 60, False),
        )
        self.assertEqual((result["state"], result["retryAt"]), ("waiting", "2026-10-26T08:56:04Z"))

    def test_a_wait_stated_only_in_the_edit_history_is_read(self) -> None:
        # From 08:02:16 the current body has no notice; only the 08:01:04 version in the edit
        # history states the wait. The adapter reported blocked-unknown-wait here.
        gh = Replay(self.REF, now="2026-10-26T08:17:00Z")
        current = gh.comment_view(*gh.refs[self.REF], gh.comment(self.REF, self.SUMMARY))
        self.assertEqual(current["updated_at"], "2026-10-26T08:02:16Z")
        self.assertIsNone(ADAPTER.stated_seconds(current["body"]))
        result = observe(gh, self.REF)
        self.assertEqual(result["rateLimit"]["wait"]["editedAt"], "2026-10-26T08:01:04Z")
        self.assertEqual((result["state"], result["retryAt"]), ("waiting", "2026-10-26T08:56:04Z"))
        self.assertEqual(state(self.REF, "2026-10-26T08:56:03Z")["state"], "waiting")
        self.assertEqual(state(self.REF, "2026-10-26T08:56:04Z")["state"], "trigger-incremental")

    def test_a_run_triggers_once_when_the_stated_wait_ends(self) -> None:
        gh = Replay(self.REF, now="2026-10-26T08:05:00Z")
        gh.truncate(self.REF, "2026-10-26T08:05:00Z")
        answering(gh, self.REF, lambda posted: gh.add_status(self.REF, "Review in progress", iso(posted + 5), state="pending"))
        final, _reason, _value = run(gh, self.REF, "2026-10-26T09:10:00Z")
        self.assertEqual(posts(gh), [("@coderabbitai review", "2026-10-26T08:56:04Z")])
        self.assertEqual(final, "in-progress")

    def test_the_replay_flags_an_unknown_wait_beside_a_stated_one(self) -> None:
        pull = Replay(self.REF, now="2026-10-26T08:17:00Z").case(self.REF)
        sha = head(pull, "d5d3aaa2")
        history, now = REPLAY.History([pull]), at("2026-10-26T08:17:00Z")
        for decision in ({"state": "blocked-unknown-wait", "boundAt": "2026-10-26T08:17:00Z"},
                         {"state": "rate-limited-unknown-wait", "boundAt": "2026-10-26T08:30:00Z"}):
            with self.subTest(state=decision["state"]):
                self.assertEqual(history.violations(pull, sha, now, decision), ["unread-wait"])
        waiting = {"state": "waiting", "retryAt": "2026-10-26T08:56:04Z"}
        self.assertEqual(history.violations(pull, sha, now, waiting), [])

    def test_an_earlier_review_is_read_from_the_new_summary(self) -> None:
        # 6d268e55's review: the summary carried the reviewing block from 23:28:45 to 23:35:36.
        gh = Replay(self.REF, now="2026-10-25T23:40:00Z")
        view = gh.comment_view(*gh.refs[self.REF], gh.comment(self.REF, self.SUMMARY))
        found = ADAPTER.earlier_review(gh, [view], at("2026-10-25T23:30:00Z"))
        self.assertEqual(found, {"commentId": self.SUMMARY, "endedAt": "2026-10-25T23:35:36Z"})


def head(pull: dict[str, Any], prefix: str) -> str:
    return next(sha for sha in pull["heads"] if sha.startswith(prefix))


class HeadScopeTest(unittest.TestCase):
    """Evidence about another head never completes the current one."""

    def test_a_later_push_invalidates_at_once(self) -> None:
        # duetto#55: 39a6ab08, pushed at 06:41:16, descends from 4bccca05.
        gh = Replay("duetto#55", now="2026-09-26T06:42:00Z")
        older = head(gh.case("duetto#55"), "4bccca05")
        result = observe(gh, "duetto#55", head=older)
        self.assertEqual(result["state"], "invalidated")
        self.assertIn("a later commit than the expected one", result["reason"])
        self.assertEqual(run(gh, "duetto#55", "2026-09-26T06:46:00Z", head=older)[0], "invalidated")
        self.assertEqual((gh.now, gh.posts), (at("2026-09-26T06:42:00Z"), []))


class PushedHeadTest(unittest.TestCase):
    """A run armed right after a push waits for GitHub to move the pull request's head.

    duetto#55: 39a6ab08 reached the branch at 06:41:16; until then GitHub
    reported 4bccca05, its parent.
    """

    REF = "duetto#55"
    PUSHED = "39a6ab0841192d9b791606b3af413acb0ba5dcd5"

    def test_a_head_github_has_not_moved_yet_is_waited_on_and_never_triggered(self) -> None:
        gh = Replay(self.REF, now="2026-09-26T06:41:00Z")
        result = observe(gh, self.REF, head=self.PUSHED)
        self.assertEqual(result["state"], "waiting")
        self.assertIn("an ancestor of the expected commit", result["reason"])
        self.assertEqual(result["headLag"]["relation"], "ancestor")
        self.assertEqual(result["boundAt"], result["headLag"]["until"])
        self.assertEqual(ADAPTER.aggregate_status({"pullRequests": [result]})[0], "pending")
        # Run from the same moment: it keeps reading until the head arrives, then judges that head.
        final, _reason, value = run(gh, self.REF, "2026-09-26T06:42:30Z", interval=10, head=self.PUSHED)
        self.assertNotEqual(final, "invalidated")
        self.assertEqual(value["pullRequests"][0]["head"], self.PUSHED)
        self.assertNotIn("headLag", value["pullRequests"][0])
        self.assertEqual(gh.posts, [])

    def test_a_force_pushed_head_is_waited_on_too(self) -> None:
        gh = Replay(self.REF, now="2026-09-26T06:41:00Z")
        gh.comparisons[f"{gh.head(self.REF)}...{'f' * 40}"] = "diverged"
        result = observe(gh, self.REF, head="f" * 40)
        self.assertEqual((result["state"], result["headLag"]["relation"]), ("waiting", "diverged"))

    def test_a_head_that_never_moves_invalidates_when_the_grace_ends(self) -> None:
        # Synthetic: GitHub never learns the expected commit, as when the push went to another branch.
        gh = Replay(self.REF, now="2026-09-26T06:35:00Z")
        final, reason, _value = run(gh, self.REF, "2026-09-26T06:45:00Z", interval=60, head="0" * 40)
        self.assertEqual(final, "invalidated")
        self.assertIn("check that the push reached", reason)
        # The run read again as the grace ended, not at its next interval after it.
        self.assertEqual(gh.now, at("2026-09-26T06:40:00Z"))
        self.assertEqual(gh.posts, [])

    def test_a_retry_after_a_failed_comparison_still_reads_when_the_grace_ends(self) -> None:
        # Synthetic: GitHub's comparison fails once, at the second read, 200 s in.
        gh = Replay(self.REF, now="2026-09-26T06:35:00Z")
        read, compared = gh.rest, []

        def rest(endpoint: str, *args: Any) -> Any:
            if "/compare/" in endpoint:
                compared.append(gh.now)
                if len(compared) == 2:
                    raise ADAPTER.TransientError("gh: Bad Gateway (HTTP 502)")
            return read(endpoint, *args)

        gh.rest = rest
        final, reason, _value = run(gh, self.REF, "2026-09-26T06:50:00Z", interval=200, head="0" * 40)
        self.assertEqual(final, "invalidated", reason)
        self.assertEqual(gh.now, at("2026-09-26T06:40:00Z"))

    def test_a_closed_pull_request_is_closed_whatever_its_lagging_head(self) -> None:
        # duetto#55 merged at 06:47 with 39a6ab08 as its head.
        gh = Replay(self.REF, now="2026-09-26T06:44:00Z")
        final, _reason, _value = run(gh, self.REF, "2026-09-26T06:58:00Z", interval=60, head="0" * 40)
        self.assertEqual(final, "closed")
        # A comparison GitHub refuses does not hide the closure either.
        gh = Replay(self.REF, now="2026-09-26T06:48:00Z")
        read = gh.rest

        def rest(endpoint: str, *args: Any) -> Any:
            if "/compare/" in endpoint:
                raise ADAPTER.RateLimited("API rate limit exceeded")
            return read(endpoint, *args)

        gh.rest = rest
        self.assertEqual(observe(gh, self.REF, head="0" * 40)["state"], "closed")

        def refused(endpoint: str, *args: Any) -> Any:
            if "/compare/" in endpoint:
                raise ADAPTER.WaitError("gh: Resource not accessible by integration (HTTP 403)")
            return read(endpoint, *args)

        gh.rest = refused
        self.assertEqual(observe(gh, self.REF, head="0" * 40)["state"], "closed")
        # A later push still invalidates.
        gh.rest = read
        self.assertEqual(observe(gh, self.REF, head=head(gh.case(self.REF), "4bccca05"))["state"], "invalidated")

    def test_status_dates_each_heads_grace_from_its_own_read_and_compares_each_pair_once(self) -> None:
        # Synthetic: two pull requests on one head, which GitHub compares as an ancestor of an invented commit.
        sha = "1b2c3d4e" * 5
        pulls = {
            f"pr{number}": invented_pull(number, 5, sha, "shared", commit=invented_commit(branch="shared"))
            for number in (1, 2)
        }
        gh = Invented(pulls, now=offset(20))
        gh.comparisons[f"{sha}...{'f' * 40}"] = "ahead"
        read, compared = gh.rest, []

        def rest(endpoint: str, *args: Any) -> Any:
            compared.append("/compare/" in endpoint)
            return read(endpoint, *args)

        gh.rest = rest
        reads = iter([at(offset(30)), at(offset(90))])
        value = ADAPTER.observation(
            gh, INVENTED_REPO, [1, 2], {1: "f" * 40, 2: "f" * 40}, gh.now, clock=lambda: next(reads),
        )
        self.assertEqual([item["boundAt"] for item in value["pullRequests"]], [offset(330), offset(390)])
        self.assertEqual(sum(compared), 1)

    def test_a_closed_pull_request_whose_head_moved_on_invalidates_after_the_grace(self) -> None:
        # Synthetic: GitHub compared 39a6ab08 as an ancestor of an invented commit until the pull
        # request merged at 06:47, and as a descendant from then on.
        gh = Replay(self.REF, now="2026-09-26T06:43:00Z")
        read = gh.rest

        def rest(endpoint: str, *args: Any) -> Any:
            if "/compare/" in endpoint:
                return {"status": "ahead" if gh.now < at("2026-09-26T06:47:00Z") else "behind"}
            return read(endpoint, *args)

        gh.rest = rest
        final, reason, _value = run(gh, self.REF, "2026-09-26T06:58:00Z", interval=600, head="f" * 40)
        self.assertEqual(gh.now, at("2026-09-26T06:48:00Z"))
        self.assertEqual(final, "invalidated", reason)
        self.assertIn("a later commit than the expected one", reason)

    def test_a_retry_never_sleeps_a_negative_time(self) -> None:
        # Synthetic: the second comparison fails 0.1 s before the grace ends, and the clock
        # passes the grace end while the run works out when to retry.
        gh = Replay(self.REF, now="2026-09-26T06:35:00Z")
        read, compared, pending = gh.rest, [], []

        def rest(endpoint: str, *args: Any) -> Any:
            if "/compare/" in endpoint:
                compared.append(gh.now)
                if len(compared) == 2:
                    gh.now = compared[0] + 299.9
                    pending.extend([gh.now, gh.now, compared[0] + 300.1])
                    raise ADAPTER.TransientError("gh: Bad Gateway (HTTP 502)")
            return read(endpoint, *args)

        def sleep(seconds: float) -> None:
            self.assertGreaterEqual(seconds, 0)
            gh.now += seconds

        gh.rest = rest
        repo, number = gh.refs[self.REF]
        final, reason, _value = ADAPTER.run_review(
            gh, repo, number, "0" * 40, at("2026-09-26T06:45:00Z"), 200,
            clock=lambda: pending.pop(0) if pending else gh.now, sleeper=sleep,
        )
        self.assertEqual(final, "invalidated", reason)

    def test_a_recorded_parent_that_was_never_a_head_is_known_to_github(self) -> None:
        # 4bccca05 is a merge commit; its second parent cc98e18a was never the pull request's head.
        gh = Replay(self.REF, now="2026-09-26T06:35:00Z")
        parent = next(sha for sha in gh.case(self.REF)["heads"][gh.head(self.REF)]["parents"] if sha.startswith("cc98e18a"))
        result = observe(gh, self.REF, head=parent)
        self.assertEqual(result["state"], "invalidated")
        self.assertEqual(result["headLag"], {"relation": "descendant"})

    def test_a_run_that_saw_the_expected_head_gives_a_head_that_moves_off_it_no_grace(self) -> None:
        # Synthetic: CodeRabbit's review of 4bccca05 is still running when 39a6ab08 arrives, and
        # GitHub compares 39a6ab08 as an ancestor of 4bccca05, which a push can leave behind.
        gh = Replay(self.REF, now="2026-09-26T06:38:00Z")
        gh.truncate(self.REF, "2026-09-26T06:38:00Z")
        older = head(gh.case(self.REF), "4bccca05")
        self.assertEqual(observe(gh, self.REF, head=older)["state"], "in-progress")
        gh.comparisons[f"{self.PUSHED}...{older}"] = "ahead"
        final, reason, _value = run(gh, self.REF, "2026-09-26T06:46:00Z", interval=30, head=older)
        self.assertEqual(final, "invalidated")
        self.assertIn("after this wait had seen the expected head", reason)

    def test_the_previous_heads_review_and_marker_do_not_complete_the_new_head(self) -> None:
        # duetto#55: 39a6ab08 pushed at 06:41:14 while the summary still marked 4bccca05.
        gh = Replay("duetto#55", now="2026-09-26T06:41:30Z")
        self.assertEqual(gh.head("duetto#55")[:8], "39a6ab08")
        result = observe(gh, "duetto#55")
        self.assertIsNone(result["findingsReview"])
        self.assertIsNone(result["cleanReview"])
        self.assertEqual(result["state"], "awaiting-automatic")

    def test_a_findings_review_counts_only_for_its_own_commit(self) -> None:
        gh = Replay("duetto#55", now="2026-09-26T06:40:00Z")
        for review in gh.case("duetto#55")["reviews"]:
            review["commit_id"] = "0" * 40
        self.assertIsNone(observe(gh, "duetto#55")["findingsReview"])

    def test_a_marker_of_another_kind_does_not_complete(self) -> None:
        gh = Replay("duetto#55", now="2026-09-25T19:50:00Z")
        for version in gh.summary("duetto#55")["versions"]:
            version[1] = version[1].replace('"kind":"reviewed"', '"kind":"skipped"')
        self.assertIsNone(observe(gh, "duetto#55")["cleanReview"])

    def test_a_check_suite_on_another_branch_does_not_date_the_head(self) -> None:
        gh = Replay("GocciaScript#1212", now="2026-08-22T23:56:40Z")
        head = gh.case("GocciaScript#1212")["heads"][gh.head("GocciaScript#1212")]
        head["checkSuites"].append({"created_at": "2026-08-22T23:00:00Z", "head_branch": "another-branch"})
        self.assertEqual(observe(gh, "GocciaScript#1212")["headArrival"], {"at": "2026-08-22T23:56:32Z", "source": "check-suite"})


class EscalationTest(unittest.TestCase):
    """An unconfirmed completion gets one full review per head, then blocks."""

    def test_a_full_review_answered_without_evidence_blocks(self) -> None:
        # GocciaScript#1164: the full review requested at 20:50:13 completed at 20:53:24 with no
        # coverage marker or findings review for 096a3344.
        result = state("GocciaScript#1164", "2026-08-15T20:53:24Z")
        self.assertEqual([trigger["mode"] for trigger in result["triggers"]], ["incremental", "full"])
        self.assertEqual((result["state"], result["nextMode"]), ("blocked-unconfirmed", None))


class RunTest(unittest.TestCase):
    def test_a_run_triggers_once_exactly_when_the_stated_wait_ends(self) -> None:
        # GocciaScript#1162: the recorded full review at 17:47:55 is replaced by the run's trigger.
        gh = Replay("GocciaScript#1162", now="2026-08-15T17:00:00Z")
        answering(gh, "GocciaScript#1162")
        final, _reason, value = run(gh, "GocciaScript#1162", "2026-08-15T17:47:50Z")
        self.assertEqual(posts(gh), [("@coderabbitai review", "2026-08-15T17:47:30Z")])
        self.assertEqual(final, "triggered")
        self.assertEqual(value["triggers"][0]["mode"], "incremental")

    def test_a_run_started_while_an_earlier_head_is_reviewed_does_not_post_before_the_automatic_review(self) -> None:
        gh = Replay("GocciaScript#1265", now="2026-09-27T09:23:00Z")
        answering(gh, "GocciaScript#1265")
        final, _reason, _value = run(gh, "GocciaScript#1265", "2026-09-27T09:30:00Z", interval=5)
        self.assertEqual(gh.posts, [])
        self.assertEqual(final, "in-progress")

    def test_a_trigger_no_listing_shows_yet_is_never_posted_twice(self) -> None:
        gh = Replay("GocciaScript#1162", now="2026-08-15T17:47:30Z")
        answering(gh, "GocciaScript#1162", listed=False)
        final, _reason, _value = run(gh, "GocciaScript#1162", "2026-08-15T17:47:50Z", interval=5)
        self.assertEqual(len(gh.posts), 1)
        self.assertEqual(final, "triggered")

    def test_run_waits_out_a_refusal_then_retries(self) -> None:
        # Synthetic answers after GocciaScript#1162's wait ended.
        ref = "GocciaScript#1162"
        gh = Replay(ref, now="2026-08-15T17:47:30Z")
        gh.truncate(ref, "2026-08-15T17:47:30Z")
        summary = gh.summary(ref)["id"]

        def refuses(posted: float) -> None:
            gh.add_status(ref, "Review in progress", iso(posted + 10), state="pending")
            gh.add_version(ref, summary, f"{ADAPTER.SUMMARY_MARKER}\n> **Next review available in:** **5 minutes**", iso(posted + 15))
            gh.add_status(ref, "Review rate limited", iso(posted + 16))

        def reviews(posted: float) -> None:
            gh.add_status(ref, "Review in progress", iso(posted + 10), state="pending")
            gh.case(ref)["reviews"].append(
                {
                    "id": 1,
                    "user": {"login": "coderabbitai[bot]"},
                    "body": "**Actionable comments posted: 2**",
                    "commit_id": gh.head(ref),
                    "submitted_at": iso(posted + 200),
                }
            )
            gh.add_status(ref, "Review completed", iso(posted + 205))

        answering(gh, ref, refuses, reviews)
        final, _reason, _value = run(gh, ref, "2026-08-15T18:30:00Z")
        self.assertEqual(posts(gh), [("@coderabbitai review", "2026-08-15T17:47:30Z"), ("@coderabbitai review", "2026-08-15T17:53:45Z")])
        self.assertEqual(final, "review-complete")

    def test_in_progress_is_polled_until_the_review_completes(self) -> None:
        # duetto#55: the triggered review of 1ca17f50 completed clean at 19:47:10.
        gh = Replay("duetto#55", now="2026-09-25T19:43:00Z")
        final, _reason, _value = run(gh, "duetto#55", "2026-09-25T20:00:00Z", interval=30)
        self.assertEqual((final, gh.posts), ("clean-complete", []))
        self.assertGreaterEqual(gh.now, at("2026-09-25T19:47:10Z"))

    def test_an_unknown_wait_backs_off_then_triggers_once_per_refusal_then_blocks(self) -> None:
        # GocciaScript#1162, refused at 16:49:32. Synthetic: the notice moved 62 s before the
        # refusal, so no wait pairs with it, and CodeRabbit refuses every trigger 5 s after it
        # without stating a wait.
        ref = "GocciaScript#1162"
        gh = Replay(ref, now="2026-08-15T16:50:00Z")
        gh.truncate(ref, "2026-08-15T16:50:00Z")
        gh.move_version(ref, gh.summary(ref)["id"], "2026-08-15T16:49:30Z", "2026-08-15T16:48:30Z")

        def refuse(posted: float) -> None:
            gh.add_status(ref, "Review rate limited", iso(posted + 5))

        answering(gh, ref, refuse, refuse, refuse, refuse)
        final, reason, value = run(gh, ref, "2026-08-15T20:00:00Z")
        self.assertEqual(
            [when for _body, when in posts(gh)],
            ["2026-08-15T17:04:32Z", "2026-08-15T17:34:37Z", "2026-08-15T18:34:42Z"],
        )
        self.assertEqual(final, "blocked-unknown-wait")
        self.assertIn("refusal 4 since", reason)
        self.assertEqual(value["pullRequests"][0]["since"], "2026-08-15T18:34:47Z")
        # The run observes the fourth refusal at its next poll, 60 s after its last trigger.
        self.assertEqual(iso(gh.now), "2026-08-15T18:35:42Z")

    def test_a_trigger_posted_as_the_deadline_passes_is_reported(self) -> None:
        # GocciaScript#1162 at 17:47:29. Synthetic: the POST takes 2 s, past the deadline.
        ref = "GocciaScript#1162"
        gh = Replay(ref, now="2026-08-15T17:47:29Z")
        gh.truncate(ref, "2026-08-15T17:47:29Z")

        def post(_endpoint: str, fields: dict[str, str]) -> int:
            identifier = gh.add_comment(ref, fields["body"], iso(gh.now))
            gh.now += 2
            return identifier

        gh.now = at("2026-08-15T17:47:30Z")
        gh.on_post = post
        final, _reason, value = run(gh, ref, "2026-08-15T17:47:31Z", interval=1)
        self.assertEqual(final, "triggered")
        self.assertEqual([item["mode"] for item in value["triggers"]], ["incremental"])
        self.assertEqual(value["pullRequests"][0]["state"], "triggered")
        again, _reason, _value = run(gh, ref, "2026-08-15T17:57:31Z")
        self.assertEqual((again, len(gh.posts)), ("blocked-unanswered", 1))

    def test_an_expired_deadline_never_posts(self) -> None:
        gh = Replay("GocciaScript#1162", now="2026-08-15T17:47:30Z")
        final, reason, _value = run(gh, "GocciaScript#1162", "2026-08-15T17:47:30Z")
        self.assertEqual((final, gh.posts), ("trigger-incremental", []))
        self.assertIn("before the permitted trigger", reason)


class TriggerLockTest(unittest.TestCase):
    def setUp(self) -> None:
        self.directory = tempfile.TemporaryDirectory()
        patcher = mock.patch.object(ADAPTER, "lock_directory", lambda: Path(self.directory.name))
        patcher.start()
        self.addCleanup(patcher.stop)
        self.addCleanup(self.directory.cleanup)

    def test_the_lock_path_is_the_same_whatever_tmpdir_or_home_a_process_has(self) -> None:
        program = (
            "import importlib.util, sys; sys.dont_write_bytecode = True; "
            f"spec = importlib.util.spec_from_file_location('adapter', {str(MODULE_PATH)!r}); "
            "module = importlib.util.module_from_spec(spec); spec.loader.exec_module(module); "
            "print(module.lock_path('https://api.github.com', 'quillworks'))"
        )
        paths = set()
        for variable in ("TMPDIR", "HOME"):
            for value in ("/var/empty/one", "/var/empty/two"):
                environment = dict(os.environ, **{variable: value})
                completed = subprocess.run(
                    [sys.executable, "-c", program], env=environment, capture_output=True, text=True, check=True
                )
                paths.add(completed.stdout.strip())
        self.assertEqual(len(paths), 1)
        self.assertTrue(paths.pop().startswith(pwd.getpwuid(os.getuid()).pw_dir + os.sep))

    def test_status_names_the_run_holding_the_lock(self) -> None:
        self.assertEqual(ADAPTER.lock_status(GITHUB_API, "quillworks")["held"], False)
        holder = {"repo": "quillworks/duetto", "pr": 55, "head": CORPUS["duetto#55"]["head"]}
        handle = ADAPTER.acquire_lock(GITHUB_API, "quillworks", holder, 0, 1)
        self.assertIsNotNone(handle)
        try:
            status = ADAPTER.lock_status(GITHUB_API, "quillworks")
            self.assertEqual((status["apiRoot"], status["owner"], status["held"]), (GITHUB_API, "quillworks", True))
            self.assertEqual(
                {key: status["holder"][key] for key in ("repo", "pr", "head", "apiRoot", "owner")},
                holder | {"apiRoot": GITHUB_API, "owner": "quillworks"},
            )
            self.assertIsInstance(status["holder"]["pid"], int)
            self.assertIsNone(ADAPTER.acquire_lock(GITHUB_API, "quillworks", {"pr": 58}, 0, 1))
        finally:
            ADAPTER.release_lock(handle)
        self.assertEqual(
            ADAPTER.lock_status(GITHUB_API, "quillworks"),
            {"apiRoot": GITHUB_API, "owner": "quillworks", "path": status["path"], "held": False, "holder": None},
        )

    def test_two_owners_hold_their_locks_at_the_same_time(self) -> None:
        first = ADAPTER.acquire_lock(GITHUB_API, "quillworks", {"repo": "quillworks/duetto", "pr": 55}, 0, 1)
        self.assertIsNotNone(first)
        self.addCleanup(ADAPTER.release_lock, first)
        second = ADAPTER.acquire_lock(GITHUB_API, "marlowe-labs", {"repo": "marlowe-labs/duetto", "pr": 7}, 0, 1)
        self.assertIsNotNone(second)
        self.addCleanup(ADAPTER.release_lock, second)
        quill, marlowe = ADAPTER.lock_status(GITHUB_API, "quillworks"), ADAPTER.lock_status(GITHUB_API, "marlowe-labs")
        self.assertNotEqual(quill["path"], marlowe["path"])
        self.assertEqual((quill["held"], quill["holder"]["repo"]), (True, "quillworks/duetto"))
        self.assertEqual((marlowe["held"], marlowe["holder"]["repo"]), (True, "marlowe-labs/duetto"))

    def test_the_owner_is_the_repository_owner_in_lowercase(self) -> None:
        self.assertEqual(ADAPTER.lock_owner("Quillworks/Duetto"), "quillworks")
        self.assertEqual(ADAPTER.lock_owner("quillworks/ledger"), "quillworks")
        with self.assertRaises(ADAPTER.WaitError):
            ADAPTER.lock_owner("quillworks")

    def test_the_api_root_is_gh_current_user_url_without_user(self) -> None:
        for url, expected in (
            ("https://api.github.com/user", GITHUB_API),
            ("https://ghe.example.com/api/v3/user", ENTERPRISE_API),
        ):
            with self.subTest(url=url):
                gh = mock.Mock()
                gh.rest.return_value = {"current_user_url": url}
                self.assertEqual(ADAPTER.api_root(gh), expected)
                gh.rest.assert_called_once_with("/")
        for value in ({}, {"current_user_url": None}, {"current_user_url": "https://api.github.com/users"}):
            with self.subTest(response=value), self.assertRaises(ADAPTER.WaitError):
                gh = mock.Mock()
                gh.rest.return_value = value
                ADAPTER.api_root(gh)

    def test_github_and_an_enterprise_root_hold_separate_locks_for_one_owner_name(self) -> None:
        public = ADAPTER.acquire_lock(GITHUB_API, "quillworks", {"repo": "Quillworks/one", "pr": 1}, 0, 1)
        self.assertIsNotNone(public)
        self.addCleanup(ADAPTER.release_lock, public)
        gh = owned("duetto#55", "quillworks", now="2026-09-25T19:50:00Z")
        head = gh.head_at("quillworks/duetto", 55)
        code, status = main(
            gh, "status", "--repo", "quillworks/duetto", "--pr", "55", "--head", f"55={head}", "--json", root=ENTERPRISE_API,
        )
        lock = status["observation"]["lock"]
        self.assertEqual((code, lock["apiRoot"], lock["held"]), (0, ENTERPRISE_API, False))
        self.assertNotEqual(lock["path"], str(ADAPTER.lock_path(GITHUB_API, "quillworks")))
        code, finished = main(
            gh, "run", "--repo", "quillworks/duetto", "--pr", "55", "--head", head,
            "--deadline", "2026-09-25T20:50:00Z", "--interval", "1", "--json", root=ENTERPRISE_API,
        )
        self.assertEqual((code, finished["state"]), (0, "clean-complete"))
        self.assertTrue(ADAPTER.lock_status(GITHUB_API, "quillworks")["held"])

    def test_one_root_and_differently_cased_owners_share_a_lock(self) -> None:
        gh = owned("duetto#55", "quillworks", now="2026-09-25T19:50:00Z")
        head = gh.head_at("quillworks/duetto", 55)
        holder = {"repo": "quillworks/ledger", "pr": 58, "head": "abc"}
        handle = ADAPTER.acquire_lock(GITHUB_API, "quillworks", holder, 0, 1)
        self.addCleanup(ADAPTER.release_lock, handle)
        code, status = main(gh, "status", "--repo", "quillworks/duetto", "--pr", "55", "--head", f"55={head}", "--json")
        self.assertEqual((code, status["state"]), (0, "satisfied"))
        lock = status["observation"]["lock"]
        self.assertEqual(
            (lock["apiRoot"], lock["owner"], lock["path"]),
            (GITHUB_API, "quillworks", str(ADAPTER.lock_path(GITHUB_API, "quillworks"))),
        )
        self.assertEqual((lock["holder"]["repo"], lock["holder"]["pr"]), ("quillworks/ledger", 58))
        code, blocked = main(
            gh, "run", "--repo", "QuillWorks/duetto", "--pr", "55", "--head", head,
            "--deadline", "2000-01-01T00:00:00Z", "--interval", "1", "--json",
        )
        self.assertEqual((code, blocked["state"]), (0, "lock-held"))
        lock = blocked["observation"]["lock"]
        self.assertEqual((lock["apiRoot"], lock["owner"], lock["holder"]["pr"]), (GITHUB_API, "quillworks", 58))
        self.assertEqual((gh.root_reads, gh.posts), (1, []))

    def test_a_short_head_is_refused_and_an_uppercase_one_is_the_same_commit(self) -> None:
        gh = owned("duetto#55", "quillworks", now="2026-09-25T19:50:00Z")
        head = gh.head_at("quillworks/duetto", 55)
        for argv in (
            ("status", "--repo", "quillworks/duetto", "--pr", "55", "--head", f"55={head[:7]}", "--json"),
            ("run", "--repo", "quillworks/duetto", "--pr", "55", "--head", head[:7],
             "--deadline", "2026-09-25T20:50:00Z", "--interval", "1", "--json"),
        ):
            with self.subTest(command=argv[0]):
                code, output = main(gh, *argv)
                self.assertEqual((code, output["state"]), (2, "operational-error"))
                self.assertIn(f"{head[:7]!r} is not a full commit SHA", output["reason"])
                self.assertEqual(gh.root_reads, 0)
        self.assertFalse(ADAPTER.lock_status(GITHUB_API, "quillworks")["held"])
        self.assertEqual(gh.posts, [])
        code, upper = main(gh, "status", "--repo", "quillworks/duetto", "--pr", "55", "--head", f"55={head.upper()}", "--json")
        code, lower = main(gh, "status", "--repo", "quillworks/duetto", "--pr", "55", "--head", f"55={head}", "--json")
        self.assertEqual((code, upper["state"], upper["identity"]), (0, lower["state"], lower["identity"]))

    def test_a_run_for_another_owner_does_not_wait_for_the_held_lock(self) -> None:
        gh = owned("duetto#55", "marlowe-labs", now="2026-09-25T19:50:00Z")
        head = gh.head_at("marlowe-labs/duetto", 55)
        handle = ADAPTER.acquire_lock(GITHUB_API, "quillworks", {"repo": "quillworks/duetto", "pr": 55}, 0, 1)
        self.addCleanup(ADAPTER.release_lock, handle)
        code, status = main(gh, "status", "--repo", "marlowe-labs/duetto", "--pr", "55", "--head", f"55={head}", "--json")
        self.assertEqual((code, status["state"]), (0, "satisfied"))
        self.assertEqual(
            status["observation"]["lock"],
            {
                "apiRoot": GITHUB_API, "owner": "marlowe-labs", "path": str(ADAPTER.lock_path(GITHUB_API, "marlowe-labs")),
                "held": False, "holder": None,
            },
        )
        code, finished = main(
            gh, "run", "--repo", "marlowe-labs/duetto", "--pr", "55", "--head", head,
            "--deadline", "2026-09-25T20:50:00Z", "--interval", "1", "--json",
        )
        self.assertEqual((code, finished["state"]), (0, "clean-complete"))
        self.assertEqual((gh.root_reads, gh.posts), (1, []))
        self.assertTrue(ADAPTER.lock_status(GITHUB_API, "quillworks")["held"])
        self.assertFalse(ADAPTER.lock_status(GITHUB_API, "marlowe-labs")["held"])

    def test_a_failing_api_root_read_is_an_operational_error_without_lock_or_trigger(self) -> None:
        # Synthetic: GitHub fails `gh api /` while CodeRabbit has not yet reviewed the head.
        gh = owned("duetto#55", "quillworks", now="2026-09-25T19:43:00Z")
        head = gh.head_at("quillworks/duetto", 55)
        locked: list[Any] = []
        acquire = ADAPTER.acquire_lock
        with mock.patch.object(ADAPTER, "acquire_lock", lambda *args, **kw: locked.append(args) or acquire(*args, **kw)):
            for command in (
                ["status", "--repo", "quillworks/duetto", "--pr", "55", "--head", f"55={head}", "--json"],
                ["run", "--repo", "quillworks/duetto", "--pr", "55", "--head", head,
                 "--deadline", "2026-09-25T20:50:00Z", "--interval", "60", "--json"],
            ):
                with self.subTest(command=command[0]):
                    code, failed = main(gh, *command, root=None)
                    self.assertEqual((code, failed["state"]), (2, "operational-error"))
                    self.assertIn("HTTP 502", failed["reason"])
                    self.assertNotIn("lock", failed["observation"])
        self.assertEqual((locked, gh.posts), ([], []))
        self.assertEqual(list(Path(self.directory.name).iterdir()), [])

    def test_a_running_review_holds_its_owner_lock_until_it_ends(self) -> None:
        # duetto#55 at 19:43:00: CodeRabbit completes the head at 19:47:10, so `run` polls until then.
        gh = owned("duetto#55", "quillworks", now="2026-09-25T19:43:00Z")
        head = gh.head_at("quillworks/duetto", 55)
        waits: list[dict[str, Any]] = []

        def contend() -> None:
            seen = {}
            for name, root, owner in (
                ("same owner", GITHUB_API, "quillworks"),
                ("other owner", GITHUB_API, "marlowe-labs"),
                ("other root", ENTERPRISE_API, "quillworks"),
            ):
                handle = ADAPTER.acquire_lock(root, owner, {"repo": f"{owner}/ledger", "pr": 9}, 0, 1)
                seen[name] = handle is not None
                if handle:
                    ADAPTER.release_lock(handle)
            waits.append(seen | {"holder": ADAPTER.lock_status(GITHUB_API, "quillworks")["holder"]})

        code, finished = main(
            gh, "run", "--repo", "quillworks/duetto", "--pr", "55", "--head", head,
            "--deadline", "2026-09-25T20:50:00Z", "--interval", "60", "--json", while_waiting=contend,
        )
        self.assertEqual((code, finished["state"]), (0, "clean-complete"))
        self.assertEqual(gh.posts, [])
        self.assertGreaterEqual(len(waits), 2)
        for seen in waits:
            self.assertEqual(
                {key: seen[key] for key in ("same owner", "other owner", "other root")},
                {"same owner": False, "other owner": True, "other root": True},
            )
            self.assertEqual((seen["holder"]["repo"], seen["holder"]["pr"]), ("quillworks/duetto", 55))
        released = ADAPTER.acquire_lock(GITHUB_API, "quillworks", {"pr": 9}, 0, 1)
        self.assertIsNotNone(released)
        ADAPTER.release_lock(released)


ALREADY_REVIEWED_REPLY = (
    "<!-- coderabbit-ai-generated:v1 -->\n\n<!-- This is an auto-generated reply by CodeRabbit -->\n"
    "<details>\n<summary>⚠️ Action not completed</summary>\n<dl>\n<dd>\n\n"
    "Already reviewed the last commit. Use `@coderabbitai full review` to rerun a review of the entire changeset.\n\n"
    "> Note: CodeRabbit is an incremental review system and does not re-review already reviewed commits. "
    "This command is applicable only when automatic reviews are paused.\n\n</dd>\n</dl>\n</details>"
)


class AlreadyReviewedTest(unittest.TestCase):
    """CodeRabbit declines a trigger on a commit it reviewed with a reply and starts no review.

    Synthetic pull requests after three heads observed on 2026-10-30: CodeRabbit's check run
    finished with no actionable comments, an incremental trigger followed, and CodeRabbit
    replied "Already reviewed the last commit" 13 s to 4 min later with no status or check
    run. The adapter reported blocked-unanswered 10 minutes after the trigger.
    """

    HEAD = "5e6f7a8b" * 5
    BRANCH = "invoice-rounding"

    def pull(self, clean: bool = True, reviewed: bool = True) -> dict[str, dict[str, Any]]:
        commit = invented_commit(branch=self.BRANCH)
        summary = [(35, REVIEWING_SUMMARY), (195, coverage_summary(self.HEAD, clean=clean))]
        if reviewed:
            commit["checkRuns"] = [{
                "id": 4301, "name": "CodeRabbit", "app": {"slug": "coderabbitai"}, "status": "completed",
                "conclusion": "success", "started_at": offset(30), "completed_at": offset(200),
                "output": {"title": "Finished", "summary": "Result: Success - Review completed"},
            }]
        else:
            summary = [(35, f"{ADAPTER.SUMMARY_MARKER}\n<!-- walkthrough_start -->")]
        return {"A": invented_pull(1, 5, self.HEAD, self.BRANCH, commit=commit,
                                   comments=[summary_comment(9301, *summary)])}

    def declined(self, now: int, **options: bool) -> tuple[Invented, int]:
        gh = Invented(self.pull(**options), offset(now))
        gh.add_comment("A", "@coderabbitai review", offset(400))
        return gh, gh.add_comment("A", ALREADY_REVIEWED_REPLY, offset(413), login="coderabbitai[bot]")

    def test_a_declined_trigger_leaves_the_clean_review_complete(self) -> None:
        for now in (420, 1001, 4000):
            with self.subTest(now=now):
                gh, reply = self.declined(now)
                result = observe(gh, "A")
                self.assertEqual(result["cleanReview"]["coveredCommitId"], self.HEAD)
                self.assertEqual(result["triggers"][0]["alreadyReviewed"], {"commentId": reply, "createdAt": offset(413)})
                self.assertEqual(result["state"], "clean-complete")

    def test_until_the_reply_the_trigger_awaits_an_answer(self) -> None:
        gh, _reply = self.declined(410)
        gh.remove_comment("A", _reply)
        self.assertEqual(observe(gh, "A")["state"], "triggered")

    def test_a_run_on_a_declined_trigger_posts_nothing(self) -> None:
        gh, _reply = self.declined(420)
        final, _reason, _value = run(gh, "A", offset(2000))
        self.assertEqual((final, posts(gh)), ("clean-complete", []))

    def test_without_a_review_of_the_head_the_reply_blocks_instead_of_a_full_review(self) -> None:
        gh = Invented(self.pull(clean=False), offset(1001))
        gh.add_comment("A", "@coderabbitai review", offset(400))
        self.assertEqual(observe(gh, "A")["state"], "blocked-unanswered")
        gh.add_comment("A", ALREADY_REVIEWED_REPLY, offset(413), login="coderabbitai[bot]")
        result = observe(gh, "A")
        self.assertEqual((result["state"], result["nextMode"], result["since"]), ("blocked-already-reviewed", None, offset(413)))
        final, _reason, _value = run(gh, "A", offset(3000))
        self.assertEqual((final, posts(gh)), ("blocked-already-reviewed", []))

    def test_a_run_whose_trigger_is_declined_stops_without_a_full_review(self) -> None:
        gh = Invented(self.pull(reviewed=False), offset(200))

        def reply(posted: float) -> None:
            gh.add_comment("A", ALREADY_REVIEWED_REPLY, iso(posted + 13), login="coderabbitai[bot]")

        answering(gh, "A", reply)
        final, _reason, _value = run(gh, "A", offset(4000))
        self.assertEqual(posts(gh), [("@coderabbitai review", offset(200))])
        self.assertEqual(final, "blocked-already-reviewed")

    def test_a_status_after_the_reply_decides(self) -> None:
        gh, _reply = self.declined(500, clean=False)
        gh.add_status("A", "Review in progress", offset(450), state="pending")
        self.assertEqual(observe(gh, "A")["state"], "in-progress")

    def test_a_trigger_after_the_reply_awaits_its_own_answer(self) -> None:
        gh, _reply = self.declined(700)
        gh.add_comment("A", "@coderabbitai review", offset(600))
        result = observe(gh, "A")
        self.assertEqual([trigger.get("alreadyReviewed") is not None for trigger in result["triggers"]], [True, False])
        self.assertEqual(result["state"], "triggered")

    def test_a_reply_answers_the_newest_trigger_before_it(self) -> None:
        trigger = {"mode": "incremental", "createdAt": offset(0), "at": PUSHED}
        triggers = [trigger | {"id": 1}, trigger | {"id": 2, "at": PUSHED + 60}, trigger | {"id": 3, "at": PUSHED + 300}]
        replies = [{"id": 11, "user": {"login": "coderabbitai[bot]"}, "created_at": offset(100), "body": ALREADY_REVIEWED_REPLY},
                   {"id": 12, "user": {"login": "maintainer"}, "created_at": offset(400), "body": ALREADY_REVIEWED_REPLY},
                   {"id": 13, "user": {"login": "coderabbitai[bot]"}, "created_at": offset(500),
                    "body": "Already reviewed the last commit."}]
        found = ADAPTER.declined(replies, triggers)
        self.assertEqual([(item["alreadyReviewed"] or {}).get("commentId") for item in found], [None, 11, None])

    def test_a_marker_after_the_completed_status_is_awaited_before_blocking(self) -> None:
        pulls = self.pull()
        pulls["A"]["comments"][0]["versions"][1][0] = offset(400)
        gh = Invented(pulls, offset(230))
        gh.add_comment("A", "@coderabbitai review", offset(210))
        gh.add_comment("A", ALREADY_REVIEWED_REPLY, offset(223), login="coderabbitai[bot]")
        waiting = observe(gh, "A")
        self.assertEqual((waiting["state"], waiting["boundAt"]), ("awaiting-automatic", offset(320)))
        self.assertEqual(observed_at(gh, "A", offset(330))["state"], "blocked-already-reviewed")
        self.assertEqual(observed_at(gh, "A", offset(500))["state"], "clean-complete")

    def test_a_trigger_declined_on_another_pull_request_of_the_head_speaks_for_the_commit(self) -> None:
        pulls = self.pull(clean=False)
        pulls["B"] = invented_pull(2, 300, self.HEAD, self.BRANCH, commit=pulls["A"]["heads"][self.HEAD])
        gh = Invented(pulls, offset(420))
        gh.add_comment("B", "@coderabbitai review", offset(400))
        gh.add_comment("B", ALREADY_REVIEWED_REPLY, offset(413), login="coderabbitai[bot]")
        for now in (420, 1100):
            with self.subTest(now=now):
                result = observed_at(gh, "A", offset(now))
                self.assertEqual(result["sharedWith"], [2])
                self.assertEqual((result["state"], result["nextMode"]), ("blocked-already-reviewed", None))
        final, _reason, _value = run(gh, "A", offset(3000))
        self.assertEqual((final, posts(gh)), ("blocked-already-reviewed", []))

    def test_the_recorder_keeps_the_reply_and_the_replay_counts_it(self) -> None:
        reduced = recorder_module().reduce_body(ALREADY_REVIEWED_REPLY)
        self.assertTrue(ADAPTER.already_reviewed({"user": {"login": "coderabbitai[bot]"}, "body": reduced}))
        pulls, history = self.pull(), None
        pulls["A"]["comments"] += [trigger_comment(9302, 400),
                                   {"id": 9303, "user": {"login": "coderabbitai[bot]"}, "created_at": offset(413),
                                    "versions": [[offset(413), reduced]]}]
        history = REPLAY.History(list(pulls.values()))
        self.assertEqual(history.violations(pulls["A"], self.HEAD, PUSHED + 1001, {"state": "clean-complete"}), [])
        self.assertEqual(history.violations(pulls["A"], self.HEAD, PUSHED + 1001, {"state": "blocked-unanswered"}),
                         ["answered-trigger"])
        self.assertIn("declined-trigger", history.violations(
            pulls["A"], self.HEAD, PUSHED + 1001, {"state": "trigger-full", "nextMode": "full"}))


class ContractTest(unittest.TestCase):
    def test_only_the_two_included_review_commands_exist(self) -> None:
        self.assertEqual(set(ADAPTER.TRIGGERS.values()), {"@coderabbitai review", "@coderabbitai full review"})
        commands = set(re.findall(r"@coderabbitai[a-z ]*", MODULE_PATH.read_text()))
        self.assertEqual(commands, {"@coderabbitai review", "@coderabbitai full review"})

    def test_cli_keeps_status_and_run_without_an_account_scan(self) -> None:
        status = ADAPTER.parser().parse_args(["status", "--repo", "o/r", "--pr", "1", "--head", "1=abc", "--json"])
        self.assertEqual((status.command, status.pr, status.head), ("status", [1], ["1=abc"]))
        run_args = ADAPTER.parser().parse_args(
            ["run", "--repo", "o/r", "--pr", "1", "--head", "abc", "--deadline", "2026-10-01T00:00:00Z", "--json"]
        )
        self.assertEqual((run_args.command, run_args.interval), ("run", 60.0))
        with self.assertRaises(SystemExit), mock.patch("sys.stderr"):
            ADAPTER.parser().parse_args(["status", "--repo", "o/r", "--pr", "1", "--head", "1=abc", "--scan-repo", "o/s"])

    def test_status_aggregates_every_pull_request(self) -> None:
        def aggregate(*states: str) -> str:
            return ADAPTER.aggregate_status({"pullRequests": [{"state": value} for value in states]})[0]

        self.assertEqual(aggregate("review-complete", "clean-complete"), "satisfied")
        self.assertEqual(aggregate("review-complete", "invalidated", "skipped"), "invalidated")
        for blocked in sorted(ADAPTER.BLOCKED_STATES):
            with self.subTest(state=blocked):
                self.assertEqual(aggregate("waiting", blocked), "blocked")
        for pending in ("rate-limited-unknown-wait", "awaiting-automatic", "triggered", "in-progress"):
            with self.subTest(state=pending):
                self.assertEqual(aggregate("review-complete", pending), "pending")

    def test_a_command_never_reports_a_state_it_does_not_declare(self) -> None:
        metrics = ADAPTER.Metrics(0.0)
        with self.assertRaises(ADAPTER.WaitError):
            ADAPTER.envelope("status", "lock-held", {}, {}, metrics, "")
        with self.assertRaises(ADAPTER.WaitError):
            ADAPTER.envelope("run", "satisfied", {}, {}, metrics, "")
        self.assertEqual(ADAPTER.envelope("run", "pending", {}, {}, metrics, "")["state"], "pending")
        self.assertLessEqual(ADAPTER.FINAL_STATES, ADAPTER.HEAD_STATES)

    def test_the_docs_list_every_state_with_the_commands_that_report_it(self) -> None:
        text = (ROOT / "address-feedback" / "references" / "pr-readiness.md").read_text()
        section = text.split("\n## CodeRabbit\n", 1)[1].split("\n## ", 1)[0]
        documented: dict[str, frozenset[str]] = {}
        for line in section.splitlines():
            cells = [cell.strip() for cell in line.strip().strip("|").split("|")]
            if not line.startswith("|") or len(cells) != 3 or not cells[0].startswith("`"):
                continue
            commands = frozenset(re.findall(r"`([a-z]+)`", cells[1]))
            for name in re.findall(r"`([a-z-]+)`", cells[0]):
                self.assertNotIn(name, documented, f"{name} is listed twice")
                documented[name] = commands
        self.assertEqual(documented, ADAPTER.STATE_COMMANDS)


class RecorderTest(unittest.TestCase):
    def test_every_recorded_body_keeps_only_lines_the_adapter_reads(self) -> None:
        spec = importlib.util.spec_from_file_location(
            "record_coderabbit", Path(__file__).resolve().parent / "record_coderabbit.py"
        )
        assert spec and spec.loader
        recorder = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(recorder)
        for pull in CORPUS.values():
            for item in pull["comments"]:
                for _edited, body in item["versions"]:
                    if item["user"]["login"] == "maintainer":
                        self.assertEqual(recorder.reduce_command(body), body)
                        self.assertTrue(all(line in {"", "[text]"} or "@coderabbitai " in line for line in body.splitlines()), body)
                    else:
                        self.assertEqual(recorder.reduce_body(body), body)
            for review in pull["reviews"]:
                self.assertEqual(recorder.reduce_body(review["body"]), review["body"])

    def test_the_recorder_refuses_a_repository_that_is_not_public(self) -> None:
        spec = importlib.util.spec_from_file_location(
            "record_coderabbit", Path(__file__).resolve().parent / "record_coderabbit.py"
        )
        assert spec and spec.loader
        recorder = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(recorder)
        error = recorder.urllib.error.HTTPError("https://api.github.com/repos/o/r", 404, "Not Found", None, io.BytesIO())
        self.addCleanup(error.close)
        with mock.patch.object(recorder.urllib.request, "urlopen", side_effect=error):
            with self.assertRaisesRegex(SystemExit, "refusing o/r"):
                recorder.require_public("o/r")


class GitHubHoldTest(unittest.TestCase):
    def test_a_hold_past_the_deadline_stops_the_review_loop_before_it_reads(self) -> None:
        clock = [1_000.0]

        class Held:
            metrics = ADAPTER.Metrics(0.0)

            def pace(self, value: float) -> float:
                return value

            def not_before(self) -> float:
                return 2_000.0  # Set by the API-root lookup; the deadline is earlier.

            def __getattr__(self, name: str) -> Any:
                raise AssertionError(f"read GitHub through {name} during a hold")

        state, reason, _ = ADAPTER.run_review(
            Held(), "owner/repo", 7, "head-1", 1_100.0, 60.0,
            clock=lambda: clock[0], sleeper=lambda seconds: clock.__setitem__(0, clock[0] + seconds),
        )
        self.assertEqual(state, "pending")
        self.assertIn("allows no read before", reason)
        self.assertEqual(clock[0], 1_100.0)


class MissingGhTest(unittest.TestCase):
    def test_a_run_with_no_gh_ends_at_its_deadline(self) -> None:
        # While `brew upgrade` relinks gh, gh is missing from PATH; a run looks for it only until its deadline.
        with tempfile.TemporaryDirectory() as empty:
            started = time.monotonic()
            completed = subprocess.run(
                [sys.executable, str(MODULE_PATH), "run", "--repo", "example-org/app", "--pr", "7",
                 "--head", "3f786850e387550fdab836ed7e6dc881de23001b", "--deadline", "2s", "--json"],
                env=dict(os.environ, PATH=empty), capture_output=True, text=True, timeout=120,
            )
        output = json.loads(completed.stdout)
        self.assertEqual((completed.returncode, output["state"], output["reason"]), (2, "operational-error", "gh is not on PATH"))
        self.assertLess(time.monotonic() - started, 30)

    def test_a_run_with_a_past_deadline_ends_cleanly_without_crashing(self) -> None:
        head = "3f786850e387550fdab836ed7e6dc881de23001b"
        with tempfile.TemporaryDirectory() as directory:
            tmp = Path(directory)
            fake_gh = tmp / "gh"
            pr_rest = {"state": "open", "draft": False, "created_at": "2026-01-01T00:00:00Z", "head": {"sha": head}, "base": {"ref": "main"}}
            presence_gql = {
                "data": {
                    "repository": {
                        "root": {"entries": [{"name": ".coderabbit.yaml"}]},
                        "pullRequest": {"timelineItems": {"nodes": [], "pageInfo": {"hasPreviousPage": False, "startCursor": None}}},
                    },
                },
            }
            fake_gh.write_text(
                "#!/usr/bin/env python3\n"
                "import json, sys\n"
                "args = sys.argv[1:]\n"
                "if args[:2] == ['api', 'graphql']:\n"
                f"    print({json.dumps(json.dumps(presence_gql))})\n"
                "    sys.exit(0)\n"
                "endpoint = args[-1] if args else ''\n"
                "if '--include' in args:\n"
                "    if endpoint == '/':\n"
                "        body = '{\"current_user_url\": \"https://api.github.com/user\"}'\n"
                "    elif endpoint.endswith('/pulls/7'):\n"
                f"        body = {json.dumps(json.dumps(pr_rest))}\n"
                "    elif '/check-runs' in endpoint:\n"
                "        body = '{\"check_runs\": []}'\n"
                f"    elif endpoint.endswith('/commits/{head}'):\n"
                "        body = '{\"commit\": {\"committer\": {\"date\": \"2026-01-01T00:00:00Z\"}}}'\n"
                "    else:\n"
                "        body = '[]'\n"
                "    print(f'HTTP/2.0 200 OK\\r\\n\\r\\n{body}', end='')\n"
                "    sys.exit(0)\n"
                "print('{}')\n"
            )
            fake_gh.chmod(0o755)
            completed = subprocess.run(
                [sys.executable, str(MODULE_PATH), "run", "--repo", "example-org/app", "--pr", "7",
                 "--head", head, "--deadline", "2020-01-01T00:00:00Z", "--json"],
                env=dict(os.environ, PATH=f"{tmp}{os.pathsep}{os.environ['PATH']}"),
                capture_output=True, text=True, timeout=120,
            )
        self.assertEqual(completed.returncode, 0, f"stderr={completed.stderr!r} stdout={completed.stdout!r}")
        output = json.loads(completed.stdout)
        self.assertEqual(output["state"], "trigger-incremental", output["reason"])
        self.assertIn("deadline reached", output["reason"])


if __name__ == "__main__":
    unittest.main()
