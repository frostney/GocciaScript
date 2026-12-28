#!/usr/bin/env python3
"""Behavioral tests for deterministic GitHub transition commands."""

from __future__ import annotations

import hashlib
import io
import json
import os
import shutil
import stat
import subprocess
import sys
import tempfile
import time
import unittest
import unittest.mock
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Any, Callable


ROOT = Path(__file__).resolve().parents[2]
DELIVERY = ROOT / "delivery-wait" / "scripts" / "delivery_wait.py"
# A wait a test expects to end on its own, such as satisfied or invalidated,
# gets a deadline it should never reach, and a helper process a limit it
# should never reach: both only catch a hang, so a loaded machine, where a
# helper that takes a fraction of a second can take several, passes them too.
# Tests of the deadline itself pass a short one of their own.
WAIT_GUARD = 60
PROCESS_GUARD = 120
# A test that needs the helper to act before a moment passes, such as reading
# a lagging head before its grace ends or learning a hold before its deadline,
# leaves it this long, which covers a helper's start on a loaded machine. What
# happens at that moment is then driven by the fake GitHub, not by sleeping.
STARTUP_ROOM = 5
REVIEW = ROOT / "address-feedback" / "scripts" / "review_wait.py"
sys.path.insert(0, str(DELIVERY.parent))
import kgr_github  # noqa: E402
from kgr_github import FOLLOW_UP_RETRY, HEAD_GRACE  # noqa: E402


FAKE_GH = r'''#!/usr/bin/env python3
import json, os, pathlib, re, sys, time
from datetime import datetime


def sleep_until(moment):
    """Answer only once MOMENT, an ISO time such as the end of a grace, has passed."""
    time.sleep(max(0.0, datetime.fromisoformat(moment).timestamp() - time.time()))


def replace_text(path, text):
    """Write TEXT to PATH whole: a wait that ends at its deadline kills this process, maybe mid-write."""
    partial = path.with_name(f"{path.name}.{os.getpid()}.partial")
    partial.write_text(text)
    os.replace(partial, path)

scenario = json.loads(pathlib.Path(os.environ["FAKE_GH_SCENARIO"]).read_text())
counter_path = pathlib.Path(os.environ["FAKE_GH_COUNTER"])
counter = int(counter_path.read_text()) if counter_path.exists() else 0
args = sys.argv[1:]
stdin = sys.stdin.read() if "--input" in args else ""
if "checkSuites(" not in stdin:
    replace_text(counter_path, str(counter + 1))
# A REST GET asks for headers and may repeat an ETag, as GitHub's API answers them.
include = "--include" in args
sent_etag = None
if "--header" in args:
    at = args.index("--header")
    sent_etag = args[at + 1].split(":", 1)[1].strip()
    del args[at:at + 2]
args = [arg.removeprefix("https://api.github.com/") for arg in args if arg != "--include"]
with open(os.environ["FAKE_GH_COUNTER"] + ".log", "a") as log:
    log.write(json.dumps({"args": args, "etag": sent_etag, "at": time.time()}) + "\n")
if counter < scenario.get("transientFailures", 0) or counter >= scenario.get("failFrom", float("inf")):
    if "transientUntil" in scenario:
        # Fail only once that moment has come, as a slow failing read does.
        sleep_until(scenario["transientUntil"])
    print("connection reset by peer", file=sys.stderr)
    sys.exit(1)

def output(value=None, pages=None):
    """VALUE, or one page of PAGES as the endpoint's page parameter selects."""
    following = None
    if pages is not None:
        from urllib.parse import parse_qsl, urlencode, urlsplit
        path, _, query = endpoint.partition("?")
        params = [(key, item) for key, item in parse_qsl(query) if key != "page"]
        page = int(dict(parse_qsl(query)).get("page", 1))
        value = pages[page - 1]
        if page < len(pages):
            following = "https://api.github.com/" + path + "?" + urlencode(params + [("page", page + 1)])
    body = json.dumps(value)
    if not include:
        print(body)
        sys.exit(0)
    import hashlib
    etag = 'W/"' + hashlib.sha256(body.encode()).hexdigest() + '"'
    headers = ["ETag: " + etag]
    if following:
        headers.append(f'Link: <{following}>; rel="next"')
    if sent_etag == etag:
        print("HTTP/2.0 304 Not Modified\n" + "\r\n".join(headers) + "\r\n\r\n", end="")
        print("gh: HTTP 304", file=sys.stderr)
        sys.exit(1)
    if "coreRemaining" in scenario:
        headers += ["X-Ratelimit-Remaining: " + str(scenario["coreRemaining"]),
                    "X-Ratelimit-Reset: " + str(scenario["coreReset"]), "X-Ratelimit-Resource: core"]
    print("HTTP/2.0 200 OK\n" + "\r\n".join(headers) + "\r\n\r\n" + body)
    sys.exit(0)

def with_connection_counts(value):
    if isinstance(value, dict):
        if "nodes" in value and "pageInfo" in value:
            value["totalCount"] = len(value["nodes"])
        for item in value.values():
            with_connection_counts(item)
    elif isinstance(value, list):
        for item in value:
            with_connection_counts(item)
    return value

if args[:2] == ["api", "graphql"]:
    request = json.loads(stdin)
    query = request.get("query", "")
    if "mergeable headRefName" in query:
        with open(os.environ["FAKE_GH_COUNTER"] + ".mergeability", "a") as asked:
            asked.write("1\n")
    if scenario.get("mergeabilityRateLimited") and "mergeable headRefName" in query:
        print("GraphQL API rate limit exceeded", file=sys.stderr)
        sys.exit(1)
    if scenario.get("graphqlRateLimited") and counter < scenario.get("graphqlRateLimitedAttempts", 1):
        print("GraphQL API rate limit exceeded", file=sys.stderr)
        sys.exit(1)
    if "resolveReviewThread" in query:
        scenario["thread"]["isResolved"] = True
        replace_text(pathlib.Path(os.environ["FAKE_GH_SCENARIO"]), json.dumps(scenario))
        output({"data":{"resolveReviewThread":{"thread":{"id":request["variables"]["thread"],"isResolved":True}}}})
    if "node(id:" in query:
        output({"data":{"node":scenario["thread"]}})
    if "{headRefOid }" in query:
        # The review helper confirms another head by its head alone.
        if scenario.get("reviewHeadsByRequest"):
            heads = scenario["reviewHeadsByRequest"]
            scenario["review"]["headRefOid"] = heads[min(counter, len(heads) - 1)]
        output({"data":{"repository":{"pullRequest":{"headRefOid":scenario["review"]["headRefOid"]}}}})
    if "reviewThreads" in query and scenario.get("reviewCensusTimesOut"):
        print("gh: Something went wrong while executing your query. This may be the result of a timeout (HTTP 502)", file=sys.stderr)
        sys.exit(1)
    if "reviewThreads" in query and scenario.get("reviewQueriesAllowed") is not None:
        allowed = pathlib.Path(os.environ["FAKE_GH_COUNTER"] + ".review-queries")
        used = int(allowed.read_text()) if allowed.exists() else 0
        replace_text(allowed, str(used + 1))
        if used >= scenario["reviewQueriesAllowed"]:
            print("gh: Resource limits for this query exceeded (RESOURCE_LIMITS_EXCEEDED)", file=sys.stderr)
            sys.exit(1)
    if "reviewThreads" in query:
        if scenario.get("reviewHeadsByRequest"):
            heads = scenario["reviewHeadsByRequest"]
            scenario["review"]["headRefOid"] = heads[min(counter, len(heads) - 1)]
        for review in scenario["review"]["reviews"]["nodes"]:
            review.setdefault("comments", {"nodes":[], "pageInfo":{"hasNextPage":False}})
        output({"data":{"repository":{"pullRequest":with_connection_counts(scenario["review"])}}})
    if "checkSuites(" in query and scenario.get("suitesRateLimited"):
        print("GraphQL API rate limit exceeded", file=sys.stderr)
        sys.exit(1)
    if "checkSuites(" in query:
        # A commit's GitHub Actions check suites: "suites" when the scenario
        # gives them, else one for each listed run that names its suite, as
        # GitHub keeps them. It is not counted as a request, so scenarios
        # sequenced by request number see the same order as before.
        suites = scenario.get("suites")
        if suites is None:
            census_path = pathlib.Path(os.environ["FAKE_GH_COUNTER"] + ".census")
            index = max(0, int(census_path.read_text()) - 1) if census_path.exists() else 0
            states = scenario.get("census") or [{"runPages": [scenario.get("restWorkflowRuns", {"total_count": 0, "workflow_runs": []})]}]
            listed = [run for page in states[min(index, len(states) - 1)]["runPages"] for run in page["workflow_runs"]]
            suites = [{"databaseId": run["check_suite_id"], "workflowRun": {"databaseId": run["id"]}}
                      for run in listed if run.get("check_suite_id") is not None]
        nodes = [{"repository": {"nameWithOwner": "owner/repo"}, **suite} for suite in suites]
        page = {"totalCount":len(nodes),"pageInfo":{"hasNextPage":False,"endCursor":None},"nodes":nodes}
        if "suitePages" in scenario:
            # Pages as GitHub might send them, the cursor "pN" asking for page N.
            index = int((request["variables"].get("after") or "p0")[1:])
            given = scenario["suitePages"][index]
            nodes = [{"repository": {"nameWithOwner": "owner/repo"}, **suite} for suite in given["nodes"]]
            following = index + 1 < len(scenario["suitePages"])
            page = {"totalCount": given["totalCount"], "nodes": nodes,
                    "pageInfo": {"hasNextPage": following, "endCursor": f"p{index + 1}" if following else None}}
        output({"data":{"repository":{"object":{"__typename":"Commit","oid":request["variables"]["oid"],"checkSuites":page}}}})
    if "releaseAssets" in query:
        output({"data":{"repository":scenario["tag"]}})
    if "object(oid:" in query and "commitPages" in scenario:
        # Pages of a commit's rollup, keyed by the cursor that asks for each.
        page = scenario["commitPages"][request["variables"].get("after") or ""]
        output({"data":{"repository":{"object":{"__typename":"Commit","oid":request["variables"]["oid"],"statusCheckRollup":page}}}})
    if "object(oid:" in query:
        # A commit with no pull request; a missing "commit" is one GitHub does not know.
        # "commitsByRequest" gives one commit per lookup, the last repeating.
        commit = scenario.get("commit")
        if scenario.get("commitsByRequest"):
            lookups = pathlib.Path(os.environ["FAKE_GH_COUNTER"] + ".commits")
            seen = int(lookups.read_text()) if lookups.exists() else 0
            replace_text(lookups, str(seen + 1))
            commit = scenario["commitsByRequest"][min(seen, len(scenario["commitsByRequest"]) - 1)]
        if commit is not None and "statusCheckRollup" not in query:
            commit = {key: value for key, value in commit.items() if key != "statusCheckRollup"}
        output({"data":{"repository":{"object":commit}}})
    pulls = scenario.get("pullsByRequest") or [scenario["pull"]]
    selected = dict(pulls[min(counter, len(pulls) - 1)])
    pull_fields = set(re.findall(r"[A-Za-z_][A-Za-z0-9_]*", query.split("commits(")[0]))
    for field in ("state", "mergeable", "mergeStateStatus"):
        if field not in pull_fields:
            selected.pop(field, None)
    output({"data":{"repository":{"pullRequest":selected}}})

endpoint = next((arg for arg in args if arg.startswith("repos/")), "")
import time
if scenario.get("restSecondaryLimited") and include:
    print("HTTP/2.0 403 Forbidden\nRetry-After: 25\r\n\r\n" + json.dumps({"message": "secondary rate limit"}))
    print("gh: You have exceeded a secondary rate limit. (HTTP 403)", file=sys.stderr)
    sys.exit(1)
if scenario.get("restRateLimited") and include and time.time() < scenario["coreReset"]:
    print("HTTP/2.0 403 Forbidden\nX-Ratelimit-Remaining: 0\r\nX-Ratelimit-Reset: " + str(scenario["coreReset"])
          + "\r\nX-Ratelimit-Resource: core\r\n\r\n" + json.dumps({"message": "API rate limit exceeded"}))
    print("gh: API rate limit exceeded for user ID 1. (HTTP 403)", file=sys.stderr)
    sys.exit(1)
if "per_page=" in endpoint and "expectedRestPageSize" in scenario:
    from urllib.parse import parse_qs, urlsplit
    size = int(parse_qs(urlsplit(endpoint).query)["per_page"][0])
    if size != scenario["expectedRestPageSize"]:
        print("unexpected REST page size: " + str(size), file=sys.stderr)
        sys.exit(3)
if "user" in args:
    output({"login":"maintainer"})
if "/compare/" in endpoint:
    # GitHub's comparison of the observed head with the expected one, keyed "observed...expected".
    import time
    time.sleep(scenario.get("compareSeconds", 0))
    if "compareUntil" in scenario:
        sleep_until(scenario["compareUntil"])
    unavailable = pathlib.Path(os.environ["FAKE_GH_COUNTER"] + ".compare-unavailable")
    if scenario.get("compareUnavailableOnce") and not unavailable.exists():
        unavailable.write_text("1")
        print("HTTP/2.0 503 Service Unavailable\r\n\r\n" + json.dumps({"message": "unavailable"}))
        print("gh: Service Unavailable (HTTP 503)", file=sys.stderr)
        sys.exit(1)
    compared = scenario.get("compare", {}).get(endpoint.split("/compare/", 1)[1].split("?", 1)[0])
    if compared is None:
        print("HTTP/2.0 404 Not Found\r\n\r\n" + json.dumps({"message": "Not Found"}))
        print("gh: Not Found (HTTP 404)", file=sys.stderr)
        sys.exit(1)
    output(compared)
if endpoint.endswith("/pulls/comments/10"):
    output({"id":10,"pull_request_url":"https://api.github.com/repos/owner/repo/pulls/7","body":"finding","user":{"login":"reviewer"}})
if endpoint.endswith("/pulls/7"):
    output(scenario["restPull"])
import re
if re.fullmatch(r"repos/[^/]+/[^/]+/commits/[^/?]+", endpoint):
    if "restCommit" not in scenario:
        print("HTTP/2.0 404 Not Found\r\n\r\n" + json.dumps({"message": "Not Found"}))
        print("gh: Not Found (HTTP 404)", file=sys.stderr)
        sys.exit(1)
    output(scenario["restCommit"])
if "/check-suites?" in endpoint:
    suites = scenario.get("restSuites", [])
    output(pages=[{"total_count": len(suites), "check_suites": suites}])
if "/check-runs" in endpoint:
    # GitHub numbers each check run and counts the list, as the census needs.
    page = scenario.get("restChecks", {"check_runs":[]})
    for index, item in enumerate(page["check_runs"]):
        item.setdefault("id", 9000 + index)
    page.setdefault("total_count", len(page["check_runs"]))
    output(pages=[page])
if "/statuses" in endpoint:
    output(pages=[scenario.get("restStatuses", [])])
if endpoint.endswith("/comments?per_page=100"):
    output(pages=[scenario.get("comments", [])])
if endpoint.endswith("/replies"):
    output({"id":901,"body":"created"})
if "/actions/workflows?" in endpoint:
    workflows = scenario.get("workflows", [])
    output(pages=[{"total_count": len(workflows), "workflows": workflows}])
if re.fullmatch(r"repos/[^/]+/[^/]+/branches/[^?]+", endpoint):
    # Classic branch protection, none unless the scenario gives it.
    output({"name": endpoint.split("/branches/", 1)[1], "protection": scenario.get(
        "protection", {"enabled": False, "required_status_checks": {"enforcement_level": "off", "contexts": [], "checks": []}})})
if "/rules/branches/" in endpoint:
    if scenario.get("rulesForbidden"):
        print("HTTP/2.0 403 Forbidden\r\n\r\n" + json.dumps({"message": "Resource not accessible by integration"}))
        print("gh: Resource not accessible by integration (HTTP 403)", file=sys.stderr)
        sys.exit(1)
    output(pages=[scenario.get("rules", [])])
if "/contents/" in endpoint:
    import base64, hashlib
    from urllib.parse import parse_qs, unquote, urlsplit
    path = unquote(endpoint.split("/contents/", 1)[1].split("?", 1)[0])
    ref = parse_qs(urlsplit(endpoint).query).get("ref", [None])[0]
    # The workflow files at each ref: "workflowDirs" by ref, None for no
    # directory, else "workflowFiles" at every ref, else one CI workflow, as
    # most repositories have.
    files = scenario.get("workflowFiles", {".github/workflows/ci.yml": "on: [push, pull_request]\n"})
    files = scenario.get("workflowDirs", {}).get(ref, files)
    if path in scenario.get("forbiddenFiles", []):
        print("HTTP/2.0 403 Forbidden\r\n\r\n" + json.dumps({"message": "Resource not accessible"}))
        print("gh: Resource not accessible (HTTP 403)", file=sys.stderr)
        sys.exit(1)
    if path == ".github/workflows" and scenario.get("workflowsPathIsFile"):
        output({"type": "file", "name": "workflows", "path": path, "content": ""})
    if path == ".github/workflows" and files is not None:
        output([{"type": "file", "name": name.rsplit("/", 1)[1], "path": name,
                 "sha": hashlib.sha1(text.encode()).hexdigest()} for name, text in files.items()])
    flaky = pathlib.Path(os.environ["FAKE_GH_COUNTER"] + ".contents-flaky")
    # The first read of this one path fails.
    if scenario.get("contentsTransientOnce") == path and not flaky.exists():
        flaky.write_text("1")
        print("connection reset by peer", file=sys.stderr)
        sys.exit(1)
    if path in scenario.get("largeFiles", []):
        output({"content": "", "encoding": "none", "size": 2000000})
    if path not in (files or {}):
        print("HTTP/2.0 404 Not Found\r\n\r\n" + json.dumps({"message": "Not Found"}))
        print("gh: Not Found (HTTP 404)", file=sys.stderr)
        sys.exit(1)
    output({"content": base64.b64encode(files[path].encode()).decode()})
if "/actions/runs?" in endpoint:
    census_path = pathlib.Path(os.environ["FAKE_GH_COUNTER"] + ".census")
    index = int(census_path.read_text()) if census_path.exists() else 0
    if "&page=" not in endpoint:
        replace_text(census_path, str(index + 1))
    else:
        index -= 1
    page_delays = scenario.get("restRunsPageDelays")
    if page_delays:
        from urllib.parse import parse_qs, urlsplit
        page_num = int(parse_qs(urlsplit(endpoint).query).get("page", ["1"])[0])
        delay = page_delays[min(page_num - 1, len(page_delays) - 1)]
        if delay:
            time.sleep(delay)
    states = scenario.get("census") or [{"runPages": [scenario.get("restWorkflowRuns", {"total_count": 0, "workflow_runs": []})]}]
    output(pages=states[min(index, len(states) - 1)]["runPages"])
if scenario.get("notServedFirst") and "/actions/runs/" in endpoint and (
        "/jobs" in endpoint or endpoint.split("/actions/runs/", 1)[1] in scenario.get("runsById", {})):
    # A run GitHub has just created: named by its check suite, but 404 for the first reads.
    unserved = pathlib.Path(os.environ["FAKE_GH_COUNTER"] + ".unserved")
    refused = int(unserved.read_text()) if unserved.exists() else 0
    if refused < scenario["notServedFirst"]:
        replace_text(unserved, str(refused + 1))
        print("HTTP/2.0 404 Not Found\r\n\r\n" + json.dumps({"message": "Not Found"}))
        print("gh: Not Found (HTTP 404)", file=sys.stderr)
        sys.exit(1)
if "/actions/runs/" in endpoint and "/jobs" in endpoint:
    census_path = pathlib.Path(os.environ["FAKE_GH_COUNTER"] + ".census")
    index = int(census_path.read_text()) - 1
    states = scenario["census"]
    run_id = endpoint.split("/actions/runs/", 1)[1].split("/", 1)[0]
    output(pages=states[min(index, len(states) - 1)]["jobPages"][run_id])
if "/actions/runs/" in endpoint and endpoint.split("/actions/runs/", 1)[1] in scenario.get("runsById", {}):
    # A run read by its id, as GitHub answers it whatever its listings show.
    output(scenario["runsById"][endpoint.split("/actions/runs/", 1)[1]])
if "/actions/runs/" in endpoint:
    later = scenario.get("workflowLater")
    output(later["workflow"] if later and counter >= later["after"] else scenario["workflow"])
print("unexpected fake gh invocation: " + repr(args), file=sys.stderr)
sys.exit(3)
'''


def check(
    name: str,
    status: str,
    conclusion: str | None,
    started_at: str = "2026-08-12T08:00:00Z",
    app: str = "automated-review-app",
    completed_at: str | None = None,
    event: str | None = None,
    suite_id: int | None = None,
    workflow: int = 1,
) -> dict:
    """A check run; with an event, a job of a workflow triggered by that event."""
    suite = {"app": {"slug": app}, "databaseId": suite_id}
    if event:
        suite["workflowRun"] = {"event": event, "workflow": {"databaseId": workflow}}
    return {
        "__typename": "CheckRun",
        "id": f"check-{name}-{app}-{started_at}",
        "name": name,
        "status": status,
        "conclusion": conclusion,
        "detailsUrl": "https://example.invalid/check",
        "startedAt": started_at,
        "completedAt": completed_at or (started_at if status == "COMPLETED" else None),
        "checkSuite": suite,
    }


def pull(head: str, checks: list[dict], merged: bool = False, state: str | None = None) -> dict:
    return {
        "headRefOid": head,
        "baseRefName": "main",
        "state": state or ("MERGED" if merged else "OPEN"),
        "merged": merged,
        "mergedAt": "2026-08-12T08:00:00Z" if merged else None,
        "mergeCommit": {"oid": "merge-sha"} if merged else None,
        "commits": {"nodes":[{"commit":{"statusCheckRollup":{"contexts":{"nodes":checks}}}}]},
    }


def workflow_job(job_id: int, name: str, status: str = "completed", conclusion: str | None = "success", run_id: int = 101) -> dict:
    return {
        "id": job_id,
        "run_id": run_id,
        "name": name,
        "status": status,
        "conclusion": conclusion,
        "completed_at": "2026-08-12T08:05:00Z" if status == "completed" else None,
    }


def workflow_run(
    run_id: int,
    jobs: list[dict],
    status: str = "completed",
    conclusion: str | None = "success",
    head: str = "b111111111111111111111111111111111111111",
    name: str = "PR",
    workflow_id: int | None = None,
    event: str = "pull_request",
    check_suite_id: int | None = None,
    attempt: int = 1,
    branch: str = "feature",
    head_repository: int = 1,
    started_at: str | None = None,
    pull_requests: list[int] | None = None,
    created_at: str = "2026-08-12T08:00:00Z",
    updated_at: str = "2026-08-12T08:05:00Z",
    path: str | None = None,
) -> dict:
    return {
        "run": {
            "id": run_id,
            "name": name,
            **({"path": path} if path is not None else {}),
            **({"workflow_id": workflow_id} if workflow_id is not None else {}),
            **({"check_suite_id": check_suite_id} if check_suite_id is not None else {}),
            "event": event,
            "run_attempt": attempt,
            "head_sha": head,
            "head_branch": branch,
            "head_repository": {"id": head_repository},
            "created_at": created_at,
            "run_started_at": started_at or created_at,
            **({"pull_requests": [{"number": n} for n in pull_requests]} if pull_requests is not None else {}),
            "updated_at": updated_at,
            "status": status,
            "conclusion": conclusion,
            "html_url": f"https://example.invalid/runs/{run_id}",
        },
        "jobs": jobs,
    }


QUEUED_GH = r'''#!/usr/bin/env python3
import json, os, sys
path = os.environ["QUEUED_GH"]
queue = json.loads(open(path).read())
response = queue.pop(0)
# Written whole: a wait that ends at its deadline kills this process, maybe mid-write.
partial = f"{path}.{os.getpid()}.partial"
with open(partial, "w") as written:
    written.write(json.dumps(queue))
os.replace(partial, path)
reason = {
    200: "OK",
    304: "Not Modified",
    403: "Forbidden",
    404: "Not Found",
    408: "Request Timeout",
    422: "Unprocessable Entity",
    429: "Too Many Requests",
    502: "Bad Gateway",
    503: "Service Unavailable",
    504: "Gateway Timeout",
}[response["status"]]
head = "\r\n".join(f"{key}: {value}" for key, value in response["headers"].items())
body = json.dumps(response["body"]) if "body" in response else ""
print(f"HTTP/2.0 {response['status']} {reason}\n{head}\r\n\r\n{body}", end="")
if response["status"] >= 300:
    stderr = response.get("stderr", f"gh: {reason} (HTTP {response['status']})")
    if stderr:
        print(stderr, file=sys.stderr)
    sys.exit(1)
'''


def parse_time(value: str) -> float:
    return datetime.fromisoformat(value.replace("Z", "+00:00")).timestamp()


def census(*runs: dict) -> dict:
    """One observation of every workflow run on a head and each run's jobs."""
    return {
        "runPages": [{"total_count": len(runs), "workflow_runs": [item["run"] for item in runs]}],
        "jobPages": {
            str(item["run"]["id"]): [{"total_count": len(item["jobs"]), "jobs": item["jobs"]}]
            for item in runs
        },
    }


def matrix_jobs(count: int, status: str = "completed", conclusion: str | None = "success", start: int = 0, run_id: int = 101) -> list[dict]:
    return [
        workflow_job(1000 + index, f"test ({index})", status, conclusion, run_id)
        for index in range(start, start + count)
    ]


class WaitCommandsTest(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory()
        self.directory = Path(self.temp.name)
        fake = self.directory / "gh"
        fake.write_text(FAKE_GH)
        fake.chmod(fake.stat().st_mode | stat.S_IXUSR)
        self.scenario = self.directory / "scenario.json"
        self.counter = self.directory / "counter"
        self.environment = os.environ.copy()
        self.environment.update({
            "PATH": f"{self.directory}{os.pathsep}{self.environment['PATH']}",
            "FAKE_GH_SCENARIO": str(self.scenario),
            "FAKE_GH_COUNTER": str(self.counter),
        })
        self.environment["PYTHONDONTWRITEBYTECODE"] = "1"
        self.policy = self.directory / "policy.json"
        self.policy.write_text(json.dumps({"automations":[{
            "id":"automated-review", "actors":["review-bot[bot]"],
            "check_contexts":["Automated review"], "check_app_slugs":["automated-review-app"],
            "terminal_check_conclusions":["success"], "terminal_review_states":[],
            "nonterminal_review_markers":["rate limit"],
        }]}))

    def tearDown(self) -> None:
        self.temp.cleanup()

    def deadline(self) -> str:
        return (datetime.now(timezone.utc) + timedelta(seconds=WAIT_GUARD)).isoformat()

    def run_json(self, script: Path, *args: str) -> tuple[subprocess.CompletedProcess[str], dict]:
        result = subprocess.run(
            [sys.executable, str(script), *args, "--json"],
            text=True,
            capture_output=True,
            cwd=self.directory,
            env=self.environment,
            timeout=PROCESS_GUARD,
        )
        self.assertTrue(result.stdout, result.stderr)
        return result, json.loads(result.stdout)

    def write_scenario(self, **values: object) -> None:
        defaults = {
            "pull": pull("b111111111111111111111111111111111111111", [check("CI", "COMPLETED", "SUCCESS")]),
            "restPull": {"head":{"sha":"b111111111111111111111111111111111111111"},"merged":False,"merged_at":None,"merge_commit_sha":None},
            "review": {
                "headRefOid":"b111111111111111111111111111111111111111",
                "comments":{"nodes":[],"pageInfo":{"hasNextPage":False}},
                "reviews":{"nodes":[],"pageInfo":{"hasNextPage":False}},
                "reviewThreads":{"nodes":[],"pageInfo":{"hasNextPage":False}},
                "commits":{"nodes":[{"commit":{"statusCheckRollup":{"contexts":{"nodes":[check("Automated review","COMPLETED","SUCCESS")],"pageInfo":{"hasNextPage":False}}}}}]},
            },
            "tag":{"ref":None,"release":None},
            "workflow":{"id":44,"head_sha":"b111111111111111111111111111111111111111","status":"completed","conclusion":"success","html_url":"https://example.invalid/run"},
            "thread":{"id":"thread-1","isResolved":False,"pullRequest":{"number":7,"headRefOid":"b111111111111111111111111111111111111111","repository":{"nameWithOwner":"owner/repo"}}},
        }
        defaults.update(values)
        self.scenario.write_text(json.dumps(defaults))

    def test_terminal_checks_satisfy_without_model_polling(self) -> None:
        self.write_scenario()
        result, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--deadline", self.deadline(), "--interval", "0.01",
        )
        self.assertEqual(result.returncode, 0)
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["metrics"]["observations"], 1)

    def test_a_named_check_that_came_from_a_dispatched_run_satisfies_with_the_required_check_note(self) -> None:
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [
            check("ci", "COMPLETED", "SUCCESS", app="github-actions", event="workflow_dispatch", suite_id=701),
        ]))
        for check_name, noted in (("ci", True), ("other", False)):
            with self.subTest(check=check_name):
                self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [
                    check("ci", "COMPLETED", "SUCCESS", app="github-actions", event="workflow_dispatch", suite_id=701),
                    check("other", "COMPLETED", "SUCCESS", app="github-actions", event="pull_request", suite_id=702, workflow=2),
                ]))
                _, output = self.run_json(
                    DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
                    "--head", "b111111111111111111111111111111111111111", "--check", check_name,
                    "--deadline", self.deadline(), "--interval", "0.01",
                )
                self.assertEqual(output["state"], "satisfied", output["reason"])
                self.assertEqual("came from workflow_dispatch" in output["reason"], noted, output["reason"])
                self.assertEqual("mergeStateStatus is not BLOCKED" in output["reason"], noted, output["reason"])

    def test_delivery_inspect_takes_one_snapshot_without_checkpoint(self) -> None:
        self.write_scenario()
        result, output = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--check", "CI",
        )
        self.assertEqual(result.returncode, 0)
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["metrics"]["observations"], 1)

    def test_a_short_head_is_refused_by_every_kind_before_github_is_asked(self) -> None:
        # GitHub lists runs only by a full SHA, so a short one would find a
        # commit with no CI, and it never equals the head GitHub reports.
        self.write_scenario()
        short = "b111111"
        kinds = {
            "pull request checks": ("checks-terminal", "--pr", "7", "--check", "CI"),
            "pull request census": ("checks-terminal", "--pr", "7", "--all-workflows"),
            "commit census": ("checks-terminal", "--all-workflows"),
            "merge": ("pr-merged", "--pr", "7"),
            "workflow run": ("workflow-terminal", "--run-id", "44"),
            "tag": ("tag-target", "--tag", "v1"),
            "release": ("release-assets", "--tag", "v1", "--asset", "a.zip"),
        }
        for name, (kind, *extra) in kinds.items():
            for command in ("inspect", "wait"):
                state = self.directory / f"{kind}-{command}.json"
                waiting = ("--deadline", self.deadline(), "--state", str(state)) if command == "wait" else ()
                with self.subTest(kind=name, command=command):
                    result, output = self.run_json(
                        DELIVERY, command, kind, "--repo", "owner/repo", "--head", short, *extra, *waiting,
                    )
                    self.assertEqual(result.returncode, 2)
                    self.assertEqual(output["state"], "operational-error")
                    self.assertIn("'b111111' is not a full commit SHA", output["reason"])
                    self.assertIn("git rev-parse b111111", output["reason"])
                    self.assertEqual(output["metrics"]["apiRequests"], 0)
                    self.assertEqual(output["identity"]["head"], short)
                    self.assertFalse(state.exists())

    def test_an_uppercase_full_head_names_the_same_commit_in_every_kind(self) -> None:
        upper = "B111111111111111111111111111111111111111"
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [check("CI", "COMPLETED", "SUCCESS")], merged=True),
            tag={"ref": {"target": {"oid": "b111111111111111111111111111111111111111"}}, "release": None},
        )
        for kind, *extra in (
            ("checks-terminal", "--pr", "7", "--check", "CI"),
            ("pr-merged", "--pr", "7"),
            ("workflow-terminal", "--run-id", "44"),
            ("tag-target", "--tag", "v1"),
        ):
            with self.subTest(kind=kind):
                result, output = self.run_json(DELIVERY, "inspect", kind, "--repo", "owner/repo", "--head", upper, *extra)
                self.assertEqual(output["state"], "satisfied", output["reason"])
                self.assertEqual(output["identity"]["head"], upper.lower())

    def test_completed_check_with_stale_status_satisfies_inspect_and_wait(self) -> None:
        completed_at = "2026-08-12T08:01:00Z"
        self.write_scenario(
            pull=pull(
                "b111111111111111111111111111111111111111",
                [check("CI", "IN_PROGRESS", "SUCCESS", completed_at=completed_at)],
            )
        )
        _, inspected = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--check", "CI",
        )
        _, waited = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--deadline", self.deadline(), "--interval", "0.01",
        )
        self.assertEqual(inspected["state"], "satisfied")
        self.assertEqual(waited["state"], "satisfied")
        self.assertEqual(waited["metrics"]["observations"], 1)
        self.assertEqual(inspected["observation"]["checks"][0]["status"], "IN_PROGRESS")
        self.assertEqual(inspected["observation"]["checks"][0]["completedAt"], completed_at)

    def test_success_without_completion_remains_waiting(self) -> None:
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [check("CI", "IN_PROGRESS", "SUCCESS")])
        )
        _, output = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--check", "CI",
        )
        self.assertEqual(output["state"], "waiting")

    def test_a_running_context_keeps_its_check_name_waiting(self) -> None:
        self.write_scenario(
            pull=pull(
                "b111111111111111111111111111111111111111",
                [
                    check("CI", "COMPLETED", "SUCCESS", "2026-08-12T08:00:00Z"),
                    check("CI", "IN_PROGRESS", None, "2026-08-12T08:01:00Z"),
                ],
            )
        )
        _, output = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--check", "CI",
        )
        self.assertEqual(output["state"], "waiting")

    def test_wait_rejects_a_deadline_without_timezone(self) -> None:
        self.write_scenario()
        result, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--check", "CI",
            "--deadline", "2026-08-12T12:00:00", "--interval", "0.01",
        )
        self.assertEqual(result.returncode, 2)
        self.assertEqual(output["state"], "operational-error")
        self.assertIn("timezone", output["reason"])

    def test_head_change_invalidates(self) -> None:
        self.write_scenario(pull=pull("c222222222222222222222222222222222222222", []), compare={"c222222222222222222222222222222222222222...b111111111111111111111111111111111111111": {"status": "behind"}})
        _, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--deadline", self.deadline(), "--interval", "0.01",
        )
        self.assertEqual(output["state"], "invalidated")
        self.assertEqual(output["observation"]["head"], "c222222222222222222222222222222222222222")
        self.assertIn("a later commit than the expected one", output["reason"])
        self.assertEqual(output["metrics"]["observations"], 1)

    def lagging_head_wait(self, *selector: str, state: Path | None = None, seconds: float = WAIT_GUARD) -> dict:
        deadline = (datetime.now(timezone.utc) + timedelta(seconds=seconds)).isoformat()
        return self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
            *(selector or ("--check", "CI")), "--deadline", deadline, "--interval", "0.05",
            *(("--state", str(state)) if state else ()),
        )[1]

    def test_a_wait_armed_right_after_a_push_waits_for_github_to_move_the_head(self) -> None:
        # Seen in practice: GitHub still reported the head before the push.
        for relation, status in (("ancestor", "ahead"), ("diverged", "diverged")):
            with self.subTest(relation=relation):
                self.counter.unlink(missing_ok=True)
                before = pull("a000000000000000000000000000000000000000", [check("CI", "COMPLETED", "SUCCESS")])
                self.write_scenario(
                    pullsByRequest=[before] * 4 + [pull("b111111111111111111111111111111111111111", [check("CI", "IN_PROGRESS", None)])] * 4
                    + [pull("b111111111111111111111111111111111111111", [check("CI", "COMPLETED", "SUCCESS")])],
                    compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": status}},
                )
                output = self.lagging_head_wait(state=self.directory / f"{relation}.json")
                self.assertEqual(output["state"], "satisfied", output["reason"])
                self.assertEqual(output["observation"]["head"], "b111111111111111111111111111111111111111")
                self.assertGreaterEqual(output["metrics"]["observations"], 4)

    def test_a_lagging_head_is_reported_as_waiting_with_its_relation(self) -> None:
        self.write_scenario(pull=pull("a000000000000000000000000000000000000000", []), compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        _, inspected = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--check", "CI",
        )
        self.assertEqual(inspected["state"], "waiting")
        self.assertIn("an ancestor of the expected commit", inspected["reason"])
        self.assertEqual(inspected["observation"]["headLag"]["relation"], "ancestor")
        # A commit GitHub does not know yet is given the same grace.
        self.write_scenario(pull=pull("a000000000000000000000000000000000000000", []))
        state = self.directory / "wait.json"
        output = self.lagging_head_wait(state=state, seconds=-1)
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertIn("headLag", output["observation"], output["reason"])
        self.assertEqual(output["observation"]["headLag"]["relation"], "missing")

    def test_a_resumed_wait_keeps_the_grace_its_first_lagging_observation_started(self) -> None:
        self.write_scenario(pull=pull("a000000000000000000000000000000000000000", []), compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        state = self.directory / "wait.json"
        first = self.lagging_head_wait(state=state, seconds=-1)
        self.assertEqual(first["state"], "timed-out", first["reason"])
        self.assertIn("headLag", first["observation"], first["reason"])
        since = first["observation"]["headLag"]["since"]
        second = self.lagging_head_wait(state=state, seconds=-1)
        self.assertEqual(second["state"], "timed-out", second["reason"])
        self.assertIn("headLag", second["observation"], second["reason"])
        self.assertEqual(second["observation"]["headLag"]["since"], since)
        # Once the grace has passed, a head that never moved invalidates the wait.
        checkpoint = json.loads(state.read_text())
        checkpoint["expectedHead"]["since"] = "2026-08-12T08:00:00Z"
        state.write_text(json.dumps(checkpoint))
        self.counter.with_name("counter.log").unlink()
        expired = self.lagging_head_wait(state=state)
        self.assertEqual(expired["state"], "invalidated")
        self.assertIn("expected head b111111111111111111111111111111111111111, observed a000000000000000000000000000000000000000", expired["reason"])
        self.assertIn("check that the push reached", expired["reason"])
        self.assertEqual(expired["metrics"]["observations"], 1)
        # GitHub is not asked again once the grace has passed.
        self.assertNotIn("/compare/", self.counter.with_name("counter.log").read_text())

    def test_a_head_that_moves_off_the_expected_one_invalidates_at_once(self) -> None:
        # Seen by this wait, then replaced: even an ancestor is not a lag.
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [check("CI", "IN_PROGRESS", None)]))
        state = self.directory / "wait.json"
        self.assertEqual(self.lagging_head_wait(state=state, seconds=-1)["state"], "timed-out")
        self.write_scenario(pull=pull("a000000000000000000000000000000000000000", []), compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        output = self.lagging_head_wait(state=state)
        self.assertEqual(output["state"], "invalidated")
        self.assertEqual(output["reason"], "expected head b111111111111111111111111111111111111111, observed a000000000000000000000000000000000000000, after this wait had seen the expected head")
        # The checkpoint keeps that the expected head was seen, so a rerun gives no grace either.
        again = self.lagging_head_wait(state=state)
        self.assertEqual(again["state"], "invalidated")
        self.assertEqual(again["observation"]["headLag"], {"relation": "replaced"})
        self.assertNotIn("/compare/", self.counter.with_name("counter.log").read_text())

    def test_a_head_read_before_a_failed_census_counts_as_seen(self) -> None:
        # The census for head-1 is incomplete, then GitHub reports head-0.
        incomplete = {"runPages": [{"total_count": 2, "workflow_runs": []}], "jobPages": {}}
        self.write_scenario(
            pullsByRequest=[pull("b111111111111111111111111111111111111111", [])] * 2 + [pull("a000000000000000000000000000000000000000", [])],
            census=[incomplete], compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}},
        )
        _, output = self.census_wait()
        self.assertEqual(output["state"], "invalidated")
        self.assertIn("after this wait had seen the expected head", output["reason"])

    def test_the_expected_head_stays_seen_when_every_census_after_it_failed(self) -> None:
        incomplete = {"runPages": [{"total_count": 2, "workflow_runs": []}], "jobPages": {}}
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", []), census=[incomplete])
        state = self.directory / "wait.json"
        self.assertEqual(self.lagging_head_wait("--all-workflows", state=state, seconds=-1)["state"], "timed-out")
        self.assertEqual(json.loads(state.read_text()).get("expectedHead", {}).get("seen"), True)
        self.write_scenario(pull=pull("a000000000000000000000000000000000000000", []), census=[incomplete], compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        output = self.lagging_head_wait("--all-workflows", state=state)
        self.assertEqual(output["state"], "invalidated")
        self.assertIn("after this wait had seen the expected head", output["reason"])

    def test_the_checks_of_another_head_are_not_read(self) -> None:
        # Through the REST fallback, no check runs or statuses are read for a lagging head.
        self.write_scenario(
            graphqlRateLimited=True, restPull={"head": {"sha": "a000000000000000000000000000000000000000"}, "merged": False, "merged_at": None, "merge_commit_sha": None},
            compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}},
        )
        _, output = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--check", "CI",
        )
        self.assertEqual(output["state"], "waiting", output["reason"])
        log = self.counter.with_name("counter.log").read_text()
        self.assertNotIn("/check-runs", log)
        self.assertNotIn("/statuses", log)
        # Nor are more than 100 contexts on a lagging head an error.
        crowded = pull("a000000000000000000000000000000000000000", [])
        crowded["commits"]["nodes"][0]["commit"]["statusCheckRollup"]["contexts"]["pageInfo"] = {"hasNextPage": True}
        self.write_scenario(pull=crowded, compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        _, output = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--check", "CI",
        )
        self.assertEqual(output["state"], "waiting", output["reason"])

    def test_a_retry_after_a_lagging_head_still_looks_again_when_its_grace_ends(self) -> None:
        state = self.directory / "wait.json"
        grace_ends = self.grace_nearly_over(state, STARTUP_ROOM).timestamp()
        # The first read fails a second before the grace ends, so a retry after
        # FOLLOW_UP_RETRY would come well after it.
        self.write_scenario(
            pull=pull("a000000000000000000000000000000000000000", []), compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}}, transientFailures=1,
            transientUntil=datetime.fromtimestamp(grace_ends - 1, timezone.utc).isoformat(),
        )
        deadline = (datetime.now(timezone.utc) + timedelta(seconds=WAIT_GUARD)).isoformat()
        _, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
            "--check", "CI", "--deadline", deadline, "--interval", "600", "--state", str(state),
        )
        self.assertEqual(output["state"], "invalidated", output["reason"])
        self.assertEqual(output["metrics"]["retries"], 1)
        # It looked again when the grace ended, not FOLLOW_UP_RETRY after the failure.
        self.assertGreaterEqual(self.graphql_times()[-1], grace_ends - 1)
        self.assertLess(self.graphql_times()[-1] - grace_ends, FOLLOW_UP_RETRY / 2)

    def grace_nearly_over(self, state: Path, seconds_left: float) -> datetime:
        """A checkpoint of a lagging wait whose grace ends SECONDS_LEFT from now, which it returns."""
        since = datetime.now(timezone.utc) - timedelta(seconds=HEAD_GRACE - seconds_left)
        state.write_text(json.dumps(self.saved_checkpoint(since=since, lag=True)))
        return since + timedelta(seconds=HEAD_GRACE)

    def slow_wait(self, state: Path) -> dict:
        """A wait on a lagging head that only the fake GitHub's moments can end before its deadline."""
        deadline = (datetime.now(timezone.utc) + timedelta(seconds=WAIT_GUARD)).isoformat()
        return self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--deadline", deadline, "--interval", "600",
            "--state", str(state),
        )[1]

    def test_a_head_read_before_the_grace_ended_is_read_again_before_it_expires_the_wait(self) -> None:
        # The comparison finishes after the grace ends; the head GitHub then reports decides.
        state = self.directory / "wait.json"
        grace_ends = self.grace_nearly_over(state, STARTUP_ROOM)
        arrived = pull("b111111111111111111111111111111111111111", [check("CI", "COMPLETED", "SUCCESS")])
        self.write_scenario(
            pullsByRequest=[pull("a000000000000000000000000000000000000000", [])] * 2 + [arrived],
            compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}},
            compareUntil=(grace_ends + timedelta(seconds=0.2)).isoformat(),
        )
        output = self.slow_wait(state)
        self.assertEqual(output["state"], "satisfied", output["reason"])
        # It read the head again as soon as the comparison ended, not after a retry delay.
        self.assertGreaterEqual(self.graphql_times()[-1], grace_ends.timestamp())
        self.assertLess(self.graphql_times()[-1] - grace_ends.timestamp(), FOLLOW_UP_RETRY / 2)

    def test_a_comparison_that_fails_at_the_end_of_the_grace_is_retried_promptly(self) -> None:
        state = self.directory / "wait.json"
        grace_ends = self.grace_nearly_over(state, STARTUP_ROOM)
        arrived = pull("b111111111111111111111111111111111111111", [check("CI", "COMPLETED", "SUCCESS")])
        self.write_scenario(
            pullsByRequest=[pull("a000000000000000000000000000000000000000", [])] * 2 + [arrived],
            compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}}, compareUnavailableOnce=True,
            compareUntil=(grace_ends + timedelta(seconds=0.2)).isoformat(),
        )
        output = self.slow_wait(state)
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual(output["metrics"]["retries"], 1)
        # FOLLOW_UP_RETRY seconds after the failed comparison, not at once and not at the deadline.
        retried = self.graphql_times()[-1] - grace_ends.timestamp()
        self.assertGreater(retried, FOLLOW_UP_RETRY - 1)
        self.assertLess(retried, WAIT_GUARD / 2)

    def test_the_expected_head_stays_seen_after_an_operational_error(self) -> None:
        crowded = pull("b111111111111111111111111111111111111111", [])
        crowded["commits"]["nodes"][0]["commit"]["statusCheckRollup"]["contexts"]["pageInfo"] = {"hasNextPage": True}
        # Pages past the helper's limit are an error, not a retry.
        endless = {("" if n == 0 else f"c{n}"): {"contexts": {"nodes": [], "totalCount": 0, "pageInfo": {"hasNextPage": True, "endCursor": f"c{n + 1}"}}}
                   for n in range(60)}
        self.write_scenario(pull=crowded, commitPages=endless)
        state = self.directory / "wait.json"
        self.assertEqual(self.lagging_head_wait(state=state, seconds=WAIT_GUARD)["state"], "operational-error")
        self.write_scenario(pull=pull("a000000000000000000000000000000000000000", []), compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        output = self.lagging_head_wait(state=state)
        self.assertEqual(output["state"], "invalidated")
        self.assertIn("after this wait had seen the expected head", output["reason"])

    def test_a_checkpoint_digest_of_no_head_is_no_baseline(self) -> None:
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [check("CI", "IN_PROGRESS", None)]))
        state = self.directory / "wait.json"
        self.lagging_head_wait(state=state, seconds=-1)
        checkpoint = json.loads(state.read_text())
        checkpoint.pop("expectedHead", None)
        checkpoint["observation"] = {"head": None, "checks": []}
        checkpoint["digest"] = "0" * 64
        state.write_text(json.dumps(checkpoint))
        self.assertEqual(self.lagging_head_wait(state=state, seconds=-1)["state"], "timed-out")

    def saved_checkpoint(self, selector: tuple[str, ...] = ("--check", "CI"), since: datetime | None = None, lag: bool = False) -> dict:
        """The checkpoint of a wait for the expected head, saved while GitHub still reported another, SINCE its first read of it.

        With LAG, as the helper saves it now, the observation has the `headLag`
        of that read and the digest is none; without, as an earlier helper
        saved it, the observation has no `headLag` and the digest is that of
        the other head. It is written here rather than by a wait with a
        deadline already past: that wait takes one observation and, when the
        observation fails or outlasts its one transport timeout, saves none
        (see test_a_wait_whose_one_observation_fails_saves_no_observation), so
        a test that needs the observation to exist cannot get it from a wait.
        A test of what the wait itself observes still runs one.
        """
        expected_head = "b111111111111111111111111111111111111111"
        since = since or datetime.now(timezone.utc)
        read = since.isoformat().replace("+00:00", "Z")
        observation: dict[str, Any] = {"head": "a000000000000000000000000000000000000000", "state": "OPEN", "checks": []}
        if lag:
            observation["headLag"] = {
                "relation": "ancestor", "since": read, "readAt": read,
                "until": (since + timedelta(seconds=HEAD_GRACE)).isoformat().replace("+00:00", "Z"),
            }
        return {
            "schemaVersion": 1,
            "kind": "checks-terminal",
            "identity": {
                "repo": "owner/repo", "pr": 7, "head": expected_head, "runId": None, "tag": None,
                "checks": [] if selector == ("--all-workflows",) else ["CI"], "assets": [],
                **({"allWorkflows": True} if selector == ("--all-workflows",) else {}),
            },
            "observation": observation,
            "digest": None if lag else "0" * 64,
            "reason": "GitHub still reports another head",
            "updatedAt": kgr_github.utc_now(),
            "expectedHead": {"seen": False, "since": read, "relation": "ancestor"},
        }

    def test_a_wait_whose_one_observation_fails_saves_no_observation(self) -> None:
        # A deadline already past allows one observation within one transport
        # timeout, and a wait that cannot take it ends with the reason and no
        # observation, in its output and in its checkpoint.
        for selector in (("--check", "CI"), ("--all-workflows",)):
            with self.subTest(selector=selector):
                self.counter.unlink(missing_ok=True)
                state = self.directory / f"{selector[0]}.json"
                self.write_scenario(
                    pull=pull("a000000000000000000000000000000000000000", []),
                    compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}},
                    transientFailures=1,
                )
                output = self.lagging_head_wait(*selector, state=state, seconds=-1)
                self.assertEqual(output["state"], "timed-out")
                self.assertIn("the last read failed", output["reason"])
                self.assertEqual(output["observation"], {})
                self.assertEqual(json.loads(state.read_text())["observation"], {})

    def test_a_checkpoint_digest_of_another_head_is_no_baseline(self) -> None:
        # An earlier helper saved the stale head's digest when it invalidated the wait.
        for selector in (("--check", "CI"), ("--all-workflows",)):
            with self.subTest(selector=selector):
                state = self.directory / f"{selector[0]}.json"
                checkpoint = self.saved_checkpoint(selector)
                for lagging in (True, False):
                    state.write_text(json.dumps(checkpoint))
                    arrived = [pull("b111111111111111111111111111111111111111", [check("CI", "IN_PROGRESS", None)])]
                    self.write_scenario(
                        pullsByRequest=([pull("a000000000000000000000000000000000000000", [])] * 2 if lagging else []) + arrived,
                        census=[census(workflow_run(101, matrix_jobs(1, "in_progress", None), status="in_progress", conclusion=None))],
                        compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}},
                    )
                    self.counter.unlink(missing_ok=True)
                    output = self.lagging_head_wait(*selector, state=state, seconds=0.5)
                    self.assertEqual(output["state"], "timed-out", output["reason"])

    def test_a_lagging_head_is_looked_at_again_when_its_grace_ends(self) -> None:
        self.write_scenario(pull=pull("a000000000000000000000000000000000000000", []), compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        state = self.directory / "wait.json"
        almost = datetime.now(timezone.utc) - timedelta(seconds=HEAD_GRACE - STARTUP_ROOM)
        state.write_text(json.dumps(self.saved_checkpoint(since=almost, lag=True)))
        deadline = (datetime.now(timezone.utc) + timedelta(seconds=WAIT_GUARD)).isoformat()
        _, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
            "--check", "CI", "--deadline", deadline, "--interval", "600", "--state", str(state),
        )
        self.assertEqual(output["state"], "invalidated", output["reason"])
        self.assertEqual(output["metrics"]["observations"], 2)
        # It looked again when the grace ended, not at the deadline or after the interval.
        grace_ends = almost.timestamp() + HEAD_GRACE
        self.assertGreaterEqual(self.graphql_times()[-1], grace_ends)
        self.assertLess(self.graphql_times()[-1] - grace_ends, FOLLOW_UP_RETRY / 2)

    def test_deadline_performs_a_final_authoritative_observation(self) -> None:
        self.write_scenario()
        past = (datetime.now(timezone.utc) - timedelta(seconds=1)).isoformat()
        _, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--check", "CI",
            "--deadline", past, "--interval", "0.01",
        )
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["metrics"]["observations"], 1)

    def test_graphql_rate_limit_falls_back_to_rest(self) -> None:
        self.write_scenario(
            graphqlRateLimited=True,
            restChecks={"check_runs":[{"name":"CI","status":"completed","conclusion":"success"}]},
            restStatuses=[],
        )
        _, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--deadline", self.deadline(), "--interval", "0.01",
        )
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["metrics"]["rateLimitFallbacks"], 1)

    def test_rest_fallback_accepts_completed_check_with_stale_status(self) -> None:
        completed_at = "2026-08-12T08:01:00Z"
        self.write_scenario(
            graphqlRateLimited=True,
            restChecks={"check_runs":[{
                "name":"CI", "status":"in_progress", "conclusion":"success",
                "started_at":"2026-08-12T08:00:00Z", "completed_at":completed_at,
            }]},
            restStatuses=[],
        )
        _, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--deadline", self.deadline(), "--interval", "0.01",
        )
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["metrics"]["observations"], 1)
        self.assertEqual(output["observation"]["checks"][0]["status"], "IN_PROGRESS")
        self.assertEqual(output["observation"]["checks"][0]["completedAt"], completed_at)

    def test_checkpoint_reconciliation_reports_missed_change(self) -> None:
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", []))
        state = self.directory / "wait.json"
        state.write_text(json.dumps({
            "schemaVersion":1, "kind":"checks-terminal",
            "identity":{"repo":"owner/repo","pr":7,"head":"b111111111111111111111111111111111111111","runId":None,"tag":None,"checks":["CI"],"assets":[]},
            "observation":{"head":"b111111111111111111111111111111111111111","checks":[]}, "digest":"old", "updatedAt":"earlier",
        }))
        _, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--deadline", self.deadline(), "--interval", "0.01", "--state", str(state),
        )
        self.assertEqual(output["state"], "changed")

    def named_check_wait(self, *checks: str, state: Path | None = None, seconds: float = -1) -> dict:
        deadline = (datetime.now(timezone.utc) + timedelta(seconds=seconds)).isoformat()
        return self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", *(part for name in checks for part in ("--check", name)),
            "--deadline", deadline, "--interval", "0.05",
            *(("--state", str(state)) if state else ()),
        )[1]

    def test_named_check_wait_ignores_checks_it_was_not_asked_about(self) -> None:
        pending = check("CI", "IN_PROGRESS", None)
        others = [check(f"other {conclusion}", "COMPLETED", conclusion) for conclusion in ("SKIPPED", "NEUTRAL", "FAILURE")]
        with self.subTest("one wait"):
            self.write_scenario(pullsByRequest=[pull("b111111111111111111111111111111111111111", [pending]), pull("b111111111111111111111111111111111111111", [pending, *others])])
            # Room to start and read twice; the wait still times out, as checks still run.
            output = self.named_check_wait("CI", seconds=STARTUP_ROOM)
            self.assertEqual(output["state"], "timed-out")
            self.assertEqual(len(output["observation"]["checks"]), 4)
        with self.subTest("resumed checkpoint"):
            state = self.directory / "wait.json"
            self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [pending]))
            self.assertEqual(self.named_check_wait("CI", state=state)["state"], "timed-out")
            self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [pending, *others]))
            self.assertEqual(self.named_check_wait("CI", state=state)["state"], "timed-out")

    def test_named_checks_are_judged_alone_and_pass_when_skipped_or_neutral(self) -> None:
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [
            check("CI", "COMPLETED", "SKIPPED"),
            check("Lint", "COMPLETED", "NEUTRAL"),
            check("optional", "COMPLETED", "FAILURE"),
        ]))
        output = self.named_check_wait("CI", "Lint", seconds=3)
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["metrics"]["observations"], 1)

    def test_named_check_failure_wakes_the_wait_while_another_named_check_runs(self) -> None:
        deploy = check("Deploy", "IN_PROGRESS", None)
        self.write_scenario(pullsByRequest=[
            pull("b111111111111111111111111111111111111111", [check("CI", "IN_PROGRESS", None), deploy]),
            pull("b111111111111111111111111111111111111111", [check("CI", "COMPLETED", "FAILURE"), deploy]),
        ])
        output = self.named_check_wait("CI", "Deploy", seconds=WAIT_GUARD)
        self.assertEqual(output["state"], "changed")
        self.assertIn("non-success terminal result: CI", output["reason"])
        self.assertEqual(output["metrics"]["observations"], 2)

    def test_named_check_that_ends_skipped_or_neutral_does_not_wake_the_wait(self) -> None:
        deploy = check("Deploy", "IN_PROGRESS", None)
        state = self.directory / "wait.json"
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [check("CI", "IN_PROGRESS", None), check("Lint", "IN_PROGRESS", None), deploy]))
        self.assertEqual(self.named_check_wait("CI", "Lint", "Deploy", state=state)["state"], "timed-out")
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [check("CI", "COMPLETED", "SKIPPED"), check("Lint", "COMPLETED", "NEUTRAL"), deploy]))
        self.assertEqual(self.named_check_wait("CI", "Lint", "Deploy", state=state)["state"], "timed-out")

    def test_named_check_that_already_failed_ends_the_wait_while_others_run(self) -> None:
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [
            check("CI", "COMPLETED", "FAILURE"), check("Deploy", "IN_PROGRESS", None),
        ]))
        _, inspected = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--check", "Deploy",
        )
        self.assertEqual(inspected["state"], "changed")
        self.assertIn("CI", inspected["reason"])
        output = self.named_check_wait("CI", "Deploy", seconds=WAIT_GUARD)
        self.assertEqual(output["state"], "changed")
        self.assertEqual(output["metrics"]["observations"], 1)

    def test_every_source_of_a_check_name_must_pass(self) -> None:
        # One workflow on both push and pull_request runs each job twice per head.
        for name, runs, expected in (
            ("push failed, pull_request passed", [("push", 1, "automated-review-app", "FAILURE"), ("pull_request", 1, "automated-review-app", "SUCCESS")], "changed"),
            ("push failed, pull_request running", [("push", 1, "automated-review-app", "FAILURE"), ("pull_request", 1, "automated-review-app", None)], "changed"),
            ("both passed", [("push", 1, "automated-review-app", "SUCCESS"), ("pull_request", 1, "automated-review-app", "SUCCESS")], "satisfied"),
            ("two workflows with one job name", [("pull_request", 1, "automated-review-app", "FAILURE"), ("pull_request", 2, "automated-review-app", "SUCCESS")], "changed"),
            ("two apps with one check name", [(None, 1, "vercel", "FAILURE"), (None, 1, "netlify", "SUCCESS")], "changed"),
        ):
            with self.subTest(name):
                shutil.rmtree(self.directory / ".agent", ignore_errors=True)
                self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [
                    check("test", "COMPLETED" if conclusion else "IN_PROGRESS", conclusion, f"2026-08-12T08:00:0{index}Z",
                          app=app, event=event, suite_id=10 + index, workflow=workflow)
                    for index, (event, workflow, app, conclusion) in enumerate(runs)
                ]))
                self.assertEqual(self.named_check_wait("test", seconds=3)["state"], expected)

    def test_a_newer_check_suite_from_the_same_source_replaces_the_older(self) -> None:
        # A run cancelled by a newer one, or a re-check after an edit, stays on the head.
        # A newer suite's job can start before an older suite's job does.
        for name, older, newer, newer_started, expected in (
            ("failure then success", "FAILURE", "SUCCESS", "2026-09-08T07:43:45Z", "satisfied"),
            ("cancelled then success", "CANCELLED", "SUCCESS", "2026-09-08T07:43:45Z", "satisfied"),
            ("success then failure", "SUCCESS", "FAILURE", "2026-09-08T07:43:45Z", "changed"),
            ("newer suite started first and failed", "SUCCESS", "FAILURE", "2026-09-08T07:43:05Z", "changed"),
        ):
            with self.subTest(name):
                shutil.rmtree(self.directory / ".agent", ignore_errors=True)
                self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [
                    check("conventional-title", "COMPLETED", newer, newer_started, event="pull_request", suite_id=12),
                    check("conventional-title", "COMPLETED", older, "2026-09-08T07:43:25Z", event="pull_request", suite_id=11),
                ]))
                self.assertEqual(self.named_check_wait("conventional-title", seconds=3)["state"], expected)

    def test_jobs_with_one_name_in_one_suite_all_count(self) -> None:
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [
            check("test", "COMPLETED", "SUCCESS", "2026-08-12T08:00:05Z", event="pull_request", suite_id=11),
            check("test", "COMPLETED", "FAILURE", "2026-08-12T08:00:00Z", event="pull_request", suite_id=11),
        ]))
        self.assertEqual(self.named_check_wait("test", seconds=3)["state"], "changed")

    def test_rest_fallback_finds_the_source_of_each_check_run(self) -> None:
        older = {"name": "test", "status": "completed", "conclusion": "failure", "started_at": "2026-08-12T08:00:05Z", "id": 1, "app": {"slug": "github-actions"}, "check_suite": {"id": 11}}
        newer = {"name": "test", "status": "completed", "conclusion": "success", "started_at": "2026-08-12T08:00:00Z", "id": 2, "app": {"slug": "github-actions"}, "check_suite": {"id": 12}}
        for events, expected in ((("pull_request", "pull_request"), "satisfied"), (("push", "pull_request"), "changed")):
            with self.subTest(events=events):
                self.counter.unlink(missing_ok=True)
                self.counter.with_name("counter.census").unlink(missing_ok=True)
                shutil.rmtree(self.directory / ".agent", ignore_errors=True)
                self.write_scenario(
                    graphqlRateLimited=True,
                    restChecks={"check_runs": [newer, older]},
                    restWorkflowRuns={"total_count": 2, "workflow_runs": [
                        {"id": 100 + index, "check_suite_id": suite, "workflow_id": 1, "event": event}
                        for index, (suite, event) in enumerate(zip((11, 12), events))
                    ]},
                )
                output = self.named_check_wait("test", seconds=3)
                self.assertEqual(output["state"], expected)
                self.assertEqual(output["metrics"]["rateLimitFallbacks"], 1)

    def test_rest_fallback_waits_until_every_actions_run_is_listed(self) -> None:
        run = {"name": "test", "status": "completed", "conclusion": "success", "started_at": "2026-08-12T08:00:00Z", "id": 1, "app": {"slug": "github-actions"}, "check_suite": {"id": 11}}
        self.write_scenario(graphqlRateLimited=True, restChecks={"check_runs": [run]})
        output = self.named_check_wait("test")
        self.assertEqual(output["state"], "timed-out")
        self.assertGreater(output["metrics"]["retries"], 0)

    def test_named_check_that_failed_to_start_or_went_stale_ends_the_wait(self) -> None:
        # Both are conclusions in GitHub's GraphQL CheckConclusionState.
        for conclusion in ("STARTUP_FAILURE", "STALE"):
            with self.subTest(conclusion=conclusion):
                self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [check("CI", "COMPLETED", conclusion)]))
                _, output = self.run_json(
                    DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
                    "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--check", "CI",
                )
                self.assertEqual(output["state"], "changed")

    def test_rest_fallback_judges_a_commit_status_by_its_latest_state(self) -> None:
        # GitHub lists statuses newest first; one context can change twice in a second.
        for history, expected in (
            ([("failure", "08:00"), ("success", "08:05")], "satisfied"),
            ([("success", "08:00"), ("failure", "08:05")], "changed"),
            ([("pending", "08:00"), ("success", "08:00")], "satisfied"),
        ):
            with self.subTest(expected=expected):
                self.counter.unlink(missing_ok=True)
                shutil.rmtree(self.directory / ".agent", ignore_errors=True)
                self.write_scenario(
                    graphqlRateLimited=True,
                    restStatuses=[
                        {"context": "Vercel", "state": state, "created_at": f"2026-08-12T{time}:00Z"}
                        for state, time in reversed(history)
                    ],
                )
                output = self.named_check_wait("Vercel", seconds=3)
                self.assertEqual(output["state"], expected)
                self.assertEqual(len(output["observation"]["checks"]), 1)

    def test_checkpoint_from_the_earlier_helper_resumes_without_a_change(self) -> None:
        # The earlier key listed every terminal check that did not succeed.
        pending = check("CI", "IN_PROGRESS", None)
        skipped = check("optional", "COMPLETED", "SKIPPED")
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [pending, skipped]))
        state = self.directory / "wait.json"
        self.assertEqual(self.named_check_wait("CI", state=state)["state"], "timed-out")
        checkpoint = json.loads(state.read_text())
        earlier = {"head": "b111111111111111111111111111111111111111", "nonSuccess": ["optional"], "terminal": False}
        checkpoint["digest"] = hashlib.sha256(
            json.dumps(earlier, sort_keys=True, separators=(",", ":")).encode()
        ).hexdigest()
        state.write_text(json.dumps(checkpoint))
        self.assertEqual(self.named_check_wait("CI", state=state)["state"], "timed-out")
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [check("CI", "COMPLETED", "FAILURE"), skipped]))
        state.write_text(json.dumps(checkpoint))
        self.assertEqual(self.named_check_wait("CI", state=state)["state"], "changed")
        # A wait for other checks on the same state file leaves it untouched.
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [pending, skipped]))
        state.write_text(json.dumps(checkpoint))
        self.assertEqual(self.named_check_wait("optional", state=state)["state"], "invalidated")
        self.assertEqual(json.loads(state.read_text())["digest"], checkpoint["digest"])
        self.assertEqual(self.named_check_wait("CI", state=state)["state"], "timed-out")

    def merge_wait(self, command: str = "wait", seconds: float = WAIT_GUARD) -> dict:
        deadline = (datetime.now(timezone.utc) + timedelta(seconds=seconds)).isoformat()
        timing = ("--deadline", deadline, "--interval", "0.05") if command == "wait" else ()
        return self.run_json(
            DELIVERY, command, "pr-merged", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111", *timing,
        )[1]

    def test_pr_merged_reports_a_merge(self) -> None:
        head = "b111111111111111111111111111111111111111"
        self.write_scenario(pull=pull(head, [], merged=True))
        output = self.merge_wait()
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["observation"]["mergeCommit"], "merge-sha")
        self.assertEqual(output["reason"], "pull request merged (mergeCommit merge-sha)")
        # Without a mergeCommit, the reason omits the parenthetical.
        no_commit = pull(head, [], merged=True)
        no_commit["mergeCommit"] = None
        self.write_scenario(pull=no_commit)
        inspected = self.merge_wait("inspect")
        self.assertEqual(inspected["state"], "satisfied")
        self.assertEqual(inspected["reason"], "pull request merged")

    def test_pr_merged_keeps_waiting_on_an_open_pull_request(self) -> None:
        # GitHub's current test merge changes the tip: the change is not there.
        self.write_scenario(pull=self.landed_pull(merge_tree="tree-merged"))
        output = self.merge_wait(seconds=-1)
        self.assertEqual(output["state"], "timed-out")
        # A wait that ends unmet says what it was still waiting for.
        self.assertEqual(output["reason"], "deadline reached; pull request remains open")

    def test_pr_merged_ends_when_the_pull_request_closes_without_merging(self) -> None:
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [], state="CLOSED"))
        for command in ("wait", "inspect"):
            with self.subTest(command=command):
                output = self.merge_wait(command)
                self.assertEqual(output["state"], "changed")
                self.assertIn("closed without merging", output["reason"])
                self.assertEqual(output["metrics"]["observations"], 1)
        self.write_scenario(pull=pull("c222222222222222222222222222222222222222", [], state="CLOSED"), compare={"c222222222222222222222222222222222222222...b111111111111111111111111111111111111111": {"status": "behind"}})
        self.assertEqual(self.merge_wait()["state"], "invalidated")

    def landed_pull(self, merge_tree: str = "tree-tip", merge_parent: str = "tip-sha",
                    merge_head: str = "b111111111111111111111111111111111111111", squash: bool = True) -> dict:
        """An open pull request whose squash commit is on main (seen on 7 Dec 2026), with GitHub's test merge."""
        head = "b111111111111111111111111111111111111111"
        return {**pull(head, []), "baseRefName": "main",
                "potentialMergeCommit": {"oid": "test-merge", "tree": {"oid": merge_tree},
                                         "parents": {"nodes": [{"oid": merge_parent}, {"oid": merge_head}]}},
                "baseRef": {"target": {"oid": "tip-sha", "tree": {"oid": "tree-tip"}, "history": {"nodes": [
                    {"oid": "tip-sha", "messageHeadline": "docs: later change (#9)"},
                    *([{"oid": "squash-sha", "messageHeadline": "fix: the change (#7)"}] if squash else []),
                    {"oid": "older-sha", "messageHeadline": "fix: an older change (#70)"}]}}}}

    def test_pr_merged_reports_a_change_that_landed_without_a_recorded_merge(self) -> None:
        self.write_scenario(pull=self.landed_pull())
        # landed is a result, not an error: it exits 0.
        result, _ = self.run_json(DELIVERY, "inspect", "pr-merged", "--repo", "owner/repo", "--pr", "7",
                                  "--head", "b111111111111111111111111111111111111111")
        self.assertEqual(result.returncode, 0, result.stderr)
        for command in ("wait", "inspect"):
            with self.subTest(command=command):
                shutil.rmtree(self.directory / ".agent", ignore_errors=True)
                output = self.merge_wait(command)
                self.assertEqual(output["state"], "landed", output["reason"])
                self.assertIn("already on main in squash-sha (fix: the change (#7))", output["reason"])
                self.assertIn("Do not merge it again", output["reason"])
                self.assertEqual(output["observation"]["landed"]["commit"], "squash-sha")
        # With no commit naming it, the change came in another way: nothing is to be closed blindly.
        shutil.rmtree(self.directory / ".agent", ignore_errors=True)
        self.write_scenario(pull=self.landed_pull(squash=False))
        output = self.merge_wait("inspect")
        self.assertEqual(output["state"], "landed", output["reason"])
        self.assertIn("no recent commit there names it", output["reason"])
        self.assertNotIn("Close the pull request", output["reason"])

    def test_pr_merged_waits_while_the_change_is_not_on_the_base(self) -> None:
        # A current test merge that changes the tip says the change is not there.
        self.write_scenario(pull=self.landed_pull(merge_tree="tree-merged"))
        output = self.merge_wait(seconds=-1)
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertEqual(output["reason"], "deadline reached; pull request remains open")
        self.assertNotIn("landed", output["observation"])
        self.assertNotIn("testMergeStale", output["observation"])
        # One GitHub computed against an older tip or head, or not at all, says nothing either
        # way, so the result must not read as safe to merge again.
        unknown = self.landed_pull()
        unknown["potentialMergeCommit"] = None
        for label, scenario in (("against an older tip", self.landed_pull(merge_parent="older-sha")),
                                # The landed head was H1; H2 was pushed since, and its test merge is not computed yet.
                                ("of an older head", self.landed_pull(merge_head="a000000000000000000000000000000000000000")),
                                ("not computed", unknown)):
            for command in ("wait", "inspect"):
                with self.subTest(label, command=command):
                    shutil.rmtree(self.directory / ".agent", ignore_errors=True)
                    self.write_scenario(pull=scenario)
                    output = self.merge_wait(command, seconds=-1)
                    self.assertEqual(output["state"], "timed-out" if command == "wait" else "waiting", output["reason"])
                    self.assertIn("GitHub has not computed its test merge of this head into main's current tip yet",
                                  output["reason"])
                    self.assertIn("its commit squash-sha (fix: the change (#7)) names it", output["reason"])
                    self.assertIn("do not merge it while this says so", output["reason"])
                    self.assertNotIn("landed", output["observation"])
                    self.assertEqual(output["observation"]["testMergeStale"]["commit"], "squash-sha")
                    self.assertIn("the current directory is not in a checkout of ", output["reason"])
        # A conflicting pull request gets no test merge at all: the reason says to resolve the conflict.
        conflicting = {**unknown, "mergeable": "CONFLICTING"}
        shutil.rmtree(self.directory / ".agent", ignore_errors=True)
        self.write_scenario(pull=conflicting)
        output = self.merge_wait("inspect")
        self.assertEqual(output["state"], "waiting", output["reason"])
        self.assertIn("conflicts with its base", output["reason"])
        self.assertIn("resolve the conflict by merging the base into its branch", output["reason"])
        self.assertIn("do not merge it", output["reason"])

    def stale_merge(
        self, main: list[dict[str, str | None]], topic: dict[str, str | None] | None = None, cloned: str = "full",
        config: str = "", attributes: str = "", before: Callable[[Callable[..., str], Path], object] | None = None,
    ) -> tuple[dict, dict[str, bool]]:
        """`inspect pr-merged` in a checkout of example-org/repo, for a pull request #7 whose test merge GitHub left stale.

        The first commit has `a`, `b` and `d/x`. TOPIC, the pull request, changes `a` unless
        given; each entry of MAIN is a commit on main since, and None deletes a file.
        CLONED says what the checkout has: `full` history, `before` it only the first
        commit, or a `shallow` clone. CONFIG is the user's Git configuration, ATTRIBUTES
        the checkout's info/attributes, and BEFORE changes the repositories first.
        Returns the output and whether the checkout had main's tip and the head before.
        """
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            upstream, checkout = root / "upstream", root / "checkout"
            environment = {k: v for k, v in self.environment.items() if k not in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE")}
            environment.update({
                "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": str(root / "gitconfig"),
                "GIT_AUTHOR_NAME": "T", "GIT_AUTHOR_EMAIL": "t@example.invalid",
                "GIT_COMMITTER_NAME": "T", "GIT_COMMITTER_EMAIL": "t@example.invalid",
            })

            def git(*args: str, cwd: Path = upstream, env: dict[str, str] | None = None) -> str:
                return subprocess.run(["git", *args], cwd=cwd, env={**environment, **(env or {})}, check=True,
                                      capture_output=True, text=True, timeout=PROCESS_GUARD).stdout.strip()

            def commit(files: dict[str, str | None], message: str) -> str:
                for name, text in files.items():
                    path = upstream / name
                    if text is None:
                        path.unlink()
                    else:
                        path.parent.mkdir(exist_ok=True)
                        path.write_text(text)
                git("add", "-A")
                # The fixture's own commits start no background maintenance; the helper's fetch must not either.
                git("-c", "maintenance.auto=false", "commit", "-q", "-m", message)
                return git("rev-parse", "HEAD")

            # The checkout names GitHub, as a real one does; only the transport goes to the local upstream.
            (root / "gitconfig").write_text(
                f'[url "file://{upstream}"]\n\tinsteadOf = https://github.com/example-org/repo.git\n'
                f"[init]\n\tdefaultBranch = main\n{config}")
            upstream.mkdir()
            git("init", "-q")
            old = commit({"a": "1\n", "b": "1\n", "d/x": "x\n"}, "first")

            def clone(*options: str) -> None:
                git("clone", "-q", *options, "https://github.com/example-org/repo.git", str(checkout), cwd=root)

            if cloned == "before":
                clone()
            git("switch", "-q", "-c", "topic")
            head = commit(topic or {"a": "2\n"}, "fix: the change")
            git("update-ref", "refs/pull/7/head", head)
            git("switch", "-q", "main")
            for files in main:
                tip = commit(files, "fix: the change (#7)")
            if cloned != "before":
                clone(*(("--depth", "1", "--no-single-branch") if cloned == "shallow" else ()))
            if attributes:
                (checkout / ".git" / "info").mkdir(exist_ok=True)
                (checkout / ".git" / "info" / "attributes").write_text(attributes)
            if before:
                before(git, root)
            had = {commit: subprocess.run(["git", "cat-file", "-e", commit], cwd=checkout, env=environment,
                                          capture_output=True).returncode == 0 for commit in (tip, head)}
            self.write_scenario(pull={
                **pull(head, []), "mergeable": "MERGEABLE", "baseRefName": "main",
                "potentialMergeCommit": {"oid": "test-merge", "tree": {"oid": "tree-merged"},
                                         "parents": {"nodes": [{"oid": old}, {"oid": head}]}},
                "baseRef": {"target": {"oid": tip, "tree": {"oid": git("rev-parse", f"{tip}^{{tree}}")},
                                       "history": {"nodes": [{"oid": tip, "messageHeadline": "fix: the change (#7)"}]}}}})

            def files() -> dict[str, bytes]:
                """Every file of the checkout but Git's objects, which a look may add."""
                return {str(path.relative_to(checkout)): path.read_bytes() for path in checkout.rglob("*")
                        if path.is_file() and not path.is_relative_to(checkout / ".git" / "objects")}

            kept, trace = files(), root / "trace"
            result = subprocess.run(
                [sys.executable, str(DELIVERY), "inspect", "pr-merged", "--repo", "example-org/repo", "--pr", "7", "--head", head, "--json"],
                text=True, capture_output=True, cwd=checkout, env={**environment, "GIT_TRACE2_EVENT": str(trace)}, timeout=PROCESS_GUARD)
            self.assertTrue(result.stdout, result.stderr)
            self.assertEqual(files(), kept, "looking changed the checkout")
            self.assertNotIn('"maintenance"', trace.read_text(), "looking started Git's background maintenance")
            return json.loads(result.stdout), had

    def test_pr_merged_computes_the_test_merge_github_left_stale(self) -> None:
        for label, case, had, state in (
            ("not on the base", {"main": [{"b": "2\n"}]}, True, "waiting"),
            ("not on the base, commits fetched", {"main": [{"b": "2\n"}], "cloned": "before"}, False, "waiting"),
            ("on the base", {"main": [{"a": "2\n"}, {"b": "2\n"}]}, True, "landed"),
            ("on the base, commits fetched", {"main": [{"a": "2\n"}, {"b": "2\n"}], "cloned": "before"}, False, "landed"),
        ):
            with self.subTest(label):
                output, present = self.stale_merge(**case)
                self.assertEqual(set(present.values()), {had}, "the fixture's checkout")
                self.assertEqual(output["state"], state, output["reason"])
                if state == "waiting":
                    self.assertEqual(output["reason"], "pull request remains open")
                else:
                    self.assertIn("Do not merge it again", output["reason"])
                self.assertNotIn("testMergeStale", output["observation"])

    def test_pr_merged_stays_unknown_when_no_test_merge_can_be_computed(self) -> None:
        def lose_the_pull_request(git: Callable[..., str], root: Path) -> None:
            git("update-ref", "-d", "refs/pull/7/head")

        def point_elsewhere(git: Callable[..., str], root: Path) -> None:
            git("remote", "set-url", "origin", "https://github.com/example-org/other.git", cwd=root / "checkout")

        def old_git(git: Callable[..., str], root: Path) -> None:
            # Git before 2.38 reads --write-tree as a revision.
            fake = self.directory / "git"
            fake.write_text('#!/bin/sh\ncase " $* " in *" merge-tree "*) echo "fatal: unknown rev --write-tree" >&2; exit 128;; esac\n'
                            f'exec "{shutil.which("git")}" "$@"\n')
            fake.chmod(0o755)
            self.addCleanup(lambda: fake.unlink(missing_ok=True))

        renamed = {"d/x": None, "d/new": None, "e/x": "x\n", "e/new": "new\n"}
        for label, case, why in (
            ("a conflict", {"main": [{"a": "3\n"}]}, "it conflicts"),
            # A driver that keeps main's side would make a change main lacks look landed.
            ("a conflict an attribute hides", {"main": [{"a": "3\n"}], "attributes": "a merge=ours\n",
                                              "config": '[merge "ours"]\n\tdriver = true\n'}, "it conflicts"),
            # The change is on main, in a directory renamed since; the setting would make it look missing.
            ("a renamed directory a setting hides", {"topic": {"d/new": "new\n"}, "main": [{"d/new": "new\n"}, renamed],
                                                     "config": "[merge]\n\tdirectoryRenames = false\n"}, "it conflicts"),
            ("a shallow clone", {"main": [{"b": "2\n"}], "cloned": "shallow"}, "this checkout is a shallow clone"),
            ("a head that cannot be fetched", {"main": [{"b": "2\n"}], "cloned": "before", "before": lose_the_pull_request},
             "could not be fetched from origin (fatal: couldn't find remote ref refs/pull/7/head)"),
            ("another repository", {"main": [{"b": "2\n"}], "cloned": "before", "before": point_elsewhere}, "not in a checkout of example-org/repo"),
            ("an old Git", {"main": [{"b": "2\n"}], "before": old_git}, "git merge-tree failed (fatal: unknown rev --write-tree); it needs Git 2.38 or newer"),
        ):
            with self.subTest(label):
                output, _ = self.stale_merge(**case)
                self.assertEqual(output["state"], "waiting", output["reason"])
                self.assertIn(why, output["reason"])
                self.assertIn("do not merge it while this says so", output["reason"])
                self.assertIn("testMergeStale", output["observation"])

    def test_pr_merged_rest_fallback_tells_closed_from_merged(self) -> None:
        # REST gives an unmerged pull request its test merge commit.
        for rest, state, merge_commit, expected in (
            ({"state": "closed", "merged": False, "merged_at": None, "merge_commit_sha": "test-merge-sha"}, "CLOSED", None, "changed"),
            ({"state": "closed", "merged": True, "merged_at": "2026-08-12T08:00:00Z", "merge_commit_sha": "merge-sha"}, "MERGED", "merge-sha", "satisfied"),
        ):
            with self.subTest(expected=expected):
                self.counter.unlink(missing_ok=True)
                shutil.rmtree(self.directory / ".agent", ignore_errors=True)
                self.write_scenario(graphqlRateLimited=True, restPull={"head": {"sha": "b111111111111111111111111111111111111111"}, **rest})
                output = self.merge_wait()
                self.assertEqual(output["state"], expected)
                self.assertEqual(output["observation"]["state"], state)
                self.assertEqual(output["observation"]["mergeCommit"], merge_commit)
                self.assertEqual(output["metrics"]["rateLimitFallbacks"], 1)
                self.assertNotIn("landedUnknown", output["observation"])

    def test_pr_merged_rest_fallback_says_it_cannot_tell_whether_an_open_change_landed(self) -> None:
        # REST does not answer whether the change is on the base, so an open
        # pull request read through it must not look safe to merge again.
        for command in ("wait", "inspect"):
            with self.subTest(command=command):
                self.counter.unlink(missing_ok=True)
                shutil.rmtree(self.directory / ".agent", ignore_errors=True)
                self.write_scenario(graphqlRateLimited=True, graphqlRateLimitedAttempts=10**6, restPull={
                    "head": {"sha": "b111111111111111111111111111111111111111"}, "state": "open", "merged": False,
                    "merged_at": None, "merge_commit_sha": "test-merge-sha"})
                output = self.merge_wait(command, seconds=-1)
                self.assertEqual(output["state"], "timed-out" if command == "wait" else "waiting", output["reason"])
                self.assertIn("GraphQL is rate limited, so whether its change is already on its base is unknown",
                              output["reason"])
                self.assertIn("do not merge it while this says so", output["reason"])
                self.assertTrue(output["observation"]["landedUnknown"])
                self.assertNotIn("landed", output["observation"])

    def write_digestless_checkpoint(self, *arguments: str) -> None:
        """Leave the checkpoint a run writes when GitHub never answered."""
        self.write_scenario(transientFailures=10**6)
        _, first = self.run_json(*arguments, "--deadline", self.short_deadline())
        self.assertEqual(first["state"], "timed-out")
        self.assertGreater(first["metrics"]["retries"], 0)
        self.assertIsNone(json.loads(Path(arguments[-1]).read_text())["digest"])

    def test_digestless_checkpoint_does_not_turn_a_satisfied_review_into_changed(self) -> None:
        state = self.directory / "review.json"
        arguments = (
            REVIEW, "wait", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
            "--policy", str(self.policy), "--interval", "0.01", "--state", str(state),
        )
        self.write_digestless_checkpoint(*arguments)
        self.write_scenario()
        _, output = self.run_json(*arguments, "--deadline", self.deadline())
        self.assertEqual(output["state"], "satisfied")

    def test_digestless_checkpoint_does_not_turn_a_pending_wait_into_changed(self) -> None:
        state = self.directory / "wait.json"
        arguments = (
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--interval", "0.01", "--state", str(state),
        )
        self.write_digestless_checkpoint(*arguments)
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", []))
        _, output = self.run_json(*arguments, "--deadline", self.short_deadline())
        self.assertEqual(output["state"], "timed-out")

    def test_the_default_state_file_sits_at_the_top_of_the_checkout_from_any_directory(self) -> None:
        self.write_scenario()
        checkout = self.directory / "checkout "
        other = self.directory / "other"
        clean = {k: v for k, v in self.environment.items() if k not in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE")}
        for repository in (checkout, other):
            subprocess.run(["git", "init", "-q", str(repository)], check=True, capture_output=True, env=clean)
        nested = checkout / ".agents" / "skills" / "delivery-wait" / "scripts"
        nested.mkdir(parents=True)
        environment = {**self.environment, "GIT_DIR": str(other / ".git"), "GIT_WORK_TREE": str(other)}
        for directory in (checkout, nested, nested.parent):
            with self.subTest(directory=directory.relative_to(self.directory)):
                result = subprocess.run(
                    [sys.executable, str(DELIVERY), "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
                     "--head", "b111111111111111111111111111111111111111", "--check", "CI",
                     "--deadline", self.deadline(), "--interval", "0.01", "--json"],
                    text=True, capture_output=True, cwd=directory, env=environment, timeout=PROCESS_GUARD,
                )
                self.assertEqual(json.loads(result.stdout)["state"], "satisfied", result.stderr)
                states = list((checkout / ".agent" / "waits").glob("checks-terminal-*.json"))
                self.assertEqual(len(states), 1, states)
                self.assertEqual(json.loads(states[0].read_text())["terminalResult"]["state"], "satisfied")
                self.assertEqual(sorted(p.relative_to(checkout).as_posix() for p in checkout.rglob(".agent")), [".agent"])
                self.assertFalse((other / ".agent").exists())

    def test_a_state_file_an_earlier_version_left_below_the_directory_is_still_used(self) -> None:
        checkout = self.directory.resolve() / "checkout"
        subprocess.run(["git", "init", "-q", str(checkout)], check=True, capture_output=True,
                       env={k: v for k, v in self.environment.items() if k not in ("GIT_DIR", "GIT_WORK_TREE")})
        nested = checkout / ".agents" / "skills" / "delivery-wait"
        nested.mkdir(parents=True)
        identity = {"repo": "owner/repo", "pr": 7, "operationId": "reply-1"}
        here = os.getcwd()
        os.chdir(nested)
        try:
            current = kgr_github.default_state_path("review-reply", identity)
            earlier = nested / ".agent" / "waits" / current.name
            earlier.parent.mkdir(parents=True)
            earlier.write_text('{"phase": "posting"}')
            with_earlier = kgr_github.default_state_path("review-reply", identity)
            earlier.unlink()
            Path(f"{earlier}.lock").write_text("")
            with_earlier_lock = kgr_github.default_state_path("review-reply", identity)
            current.parent.mkdir(parents=True)
            current.write_text("{}")
            with_both = kgr_github.default_state_path("review-reply", identity)
        finally:
            os.chdir(here)
        self.assertEqual(current.parent, checkout / ".agent" / "waits")
        self.assertEqual(with_earlier, earlier)
        self.assertEqual(with_earlier_lock, earlier)
        self.assertEqual(with_both, current)

    def test_a_wait_stops_when_git_cannot_find_the_checkout(self) -> None:
        self.write_scenario()
        checkout = self.directory / "checkout"
        nested = checkout / "scripts"
        nested.mkdir(parents=True)
        clean = {k: v for k, v in self.environment.items() if k not in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE")}
        subprocess.run(["git", "init", "-q", str(checkout)], check=True, capture_output=True, env=clean)
        for name, broken in (
            ("unreadable configuration", {**clean, "GIT_CONFIG_COUNT": "1", "GIT_CONFIG_KEY_0": "core.bare",
                                          "GIT_CONFIG_VALUE_0": "not-a-boolean"}),
            ("missing object directory", {**clean, "GIT_OBJECT_DIRECTORY": str(self.directory / "missing")}),
        ):
            with self.subTest(name):
                result = subprocess.run(
                    [sys.executable, str(DELIVERY), "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
                     "--head", "b111111111111111111111111111111111111111", "--check", "CI",
                     "--deadline", self.deadline(), "--interval", "0.01", "--json"],
                    text=True, capture_output=True, cwd=nested, env=broken, timeout=PROCESS_GUARD,
                )
                output = json.loads(result.stdout)
                self.assertEqual(output["state"], "operational-error", output)
                self.assertIn("checkout's top", output["reason"])
                self.assertEqual(list(checkout.rglob(".agent")), [])

    def test_wake_at_waits_for_each_deadline_despite_an_earlier_wake(self) -> None:
        state = self.directory / "wake.json"
        past = (datetime.now(timezone.utc) - timedelta(seconds=1)).isoformat()
        for arguments in ((), ("--state", str(state))):
            with self.subTest(arguments=arguments):
                _, first = self.run_json(
                    DELIVERY, "wait", "wake-at", "--deadline", past, "--interval", "0.05", *arguments,
                )
                self.assertEqual(first["state"], "satisfied")
                later = datetime.now(timezone.utc) + timedelta(seconds=0.3)
                _, output = self.run_json(
                    DELIVERY, "wait", "wake-at", "--deadline", later.isoformat(),
                    "--interval", "0.05", *arguments,
                )
                self.assertEqual(output["state"], "satisfied")
                self.assertGreaterEqual(datetime.now(timezone.utc), later)
        self.assertFalse(state.exists())
        self.assertFalse((self.directory / ".agent" / "waits").exists())

    def test_checkpoint_identity_change_invalidates(self) -> None:
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", []))
        state = self.directory / "wait.json"
        state.write_text(json.dumps({
            "schemaVersion":1, "kind":"checks-terminal",
            "identity":{"repo":"other/repo","pr":7,"head":"b111111111111111111111111111111111111111","runId":None,"tag":None,"checks":["CI"],"assets":[]},
            "observation":{"head":"b111111111111111111111111111111111111111","checks":[]}, "digest":"old", "updatedAt":"earlier",
        }))
        _, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--deadline", self.deadline(), "--interval", "0.01", "--state", str(state),
        )
        self.assertEqual(output["state"], "invalidated")

    def test_dead_checkpoint_lock_is_reclaimed(self) -> None:
        self.write_scenario()
        state = self.directory / "wait.json"
        Path(f"{state}.lock").write_text("99999999:stale\n")
        _, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--deadline", self.deadline(),
            "--interval", "0.01", "--state", str(state),
        )
        self.assertEqual(output["state"], "satisfied")
        self.assertFalse(Path(f"{state}.lock").exists())

    def hold_checkpoint(self, state: Path, seconds: float | None = None) -> subprocess.Popen[str]:
        """Start a process that holds STATE's checkpoint, for SECONDS or until killed."""
        ready = self.directory / f"held-{time.time_ns()}"
        holder = subprocess.Popen(
            [sys.executable, "-c", (
                "import pathlib, sys, time\n"
                f"sys.path.insert(0, {str(DELIVERY.parent)!r})\n"
                "from kgr_github import StateLock\n"
                f"with StateLock(pathlib.Path({str(state)!r})):\n"
                f"    pathlib.Path({str(ready)!r}).write_text('held')\n"
                f"    time.sleep({seconds if seconds is not None else 3600})\n"
            )],
            text=True, env=self.environment,
        )
        self.addCleanup(lambda: (holder.kill(), holder.wait()))
        limit = time.monotonic() + PROCESS_GUARD
        while not ready.exists():
            self.assertIsNone(holder.poll(), "the holder ended before it held the checkpoint")
            self.assertLess(time.monotonic(), limit, "the holder never held the checkpoint")
            time.sleep(0.02)
        return holder

    def checks_wait(self, state: Path, deadline: str) -> dict:
        _, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--deadline", deadline,
            "--interval", "0.01", "--state", str(state),
        )
        return output

    def test_a_duration_deadline_counts_from_now(self) -> None:
        self.write_scenario()
        for duration in ("45m", "2h", "1h30m", "90s"):
            with self.subTest(duration=duration):
                self.assertEqual(self.checks_wait(self.directory / "wait.json", duration)["state"], "satisfied")
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [check("CI", "IN_PROGRESS", None)]))
        started = time.monotonic()
        output = self.checks_wait(self.directory / "pending.json", "0.3s")
        self.assertEqual(output["state"], "timed-out")
        self.assertGreaterEqual(time.monotonic() - started, 0.3)

    def test_a_deadline_that_is_neither_a_time_nor_a_duration_names_both_forms(self) -> None:
        self.write_scenario()
        for value in (
            "soon", "45", "0m", "2026-12-04T12:00:00", "9" * 400 + "s", "999999999999d", "9999-12-31T23:59:59.999999Z",
        ):
            with self.subTest(value=value):
                result, output = self.run_json(
                    DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
                    "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--deadline", value,
                    "--interval", "0.01",
                )
                self.assertEqual((result.returncode, output["state"]), (2, "operational-error"))
                self.assertIn(value, output["reason"])
        self.assertIn("1h30m", subprocess.run(
            [sys.executable, str(DELIVERY), "wait", "checks-terminal", "--help"], text=True, capture_output=True,
        ).stdout)

    def test_wake_at_rejects_a_duration_too_long_to_name_a_time(self) -> None:
        result, output = self.run_json(DELIVERY, "wait", "wake-at", "--deadline", "9" * 400 + "s")
        self.assertEqual((result.returncode, output["state"]), (2, "operational-error"))
        self.assertIn("too long", output["reason"])

    def test_wake_at_takes_a_duration(self) -> None:
        started = time.monotonic()
        _, output = self.run_json(DELIVERY, "wait", "wake-at", "--deadline", "0.5s", "--interval", "0.05")
        self.assertEqual(output["state"], "satisfied")
        self.assertGreaterEqual(time.monotonic() - started, 0.5)

    def test_a_second_wait_on_a_held_checkpoint_waits_for_it(self) -> None:
        self.write_scenario()
        state = self.directory / "wait.json"
        holder = self.hold_checkpoint(state, seconds=1)
        output = self.checks_wait(state, self.deadline())
        self.assertEqual(output["state"], "satisfied")
        self.assertIsNotNone(holder.poll(), "the second wait finished while the first still held the checkpoint")
        self.assertFalse(Path(f"{state}.lock").exists())

    def test_a_checkpoint_held_past_the_deadline_reports_the_holder_and_its_last_reason(self) -> None:
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [check("CI", "IN_PROGRESS", None)]))
        state = self.directory / "wait.json"
        first = self.checks_wait(state, self.short_deadline())
        self.assertEqual(first["state"], "timed-out")
        waiting_for = json.loads(state.read_text())["reason"]
        holder = self.hold_checkpoint(state)
        started = time.monotonic()
        output = self.checks_wait(state, "1s")
        self.assertGreaterEqual(time.monotonic() - started, 1)
        self.assertEqual(output["state"], "timed-out")
        self.assertIn(f"another wait, process {holder.pid}, held this checkpoint", output["reason"])
        self.assertIn(waiting_for, output["reason"])
        self.assertEqual(output["observation"], first["observation"])
        self.assertEqual(output["metrics"]["observations"], 0)

    def test_a_killed_holder_leaves_the_checkpoint_free(self) -> None:
        self.write_scenario()
        state = self.directory / "wait.json"
        holder = self.hold_checkpoint(state)
        holder.kill()
        holder.wait()
        self.assertTrue(Path(f"{state}.lock").exists())
        self.assertEqual(self.checks_wait(state, "30s")["state"], "satisfied")

    def test_a_lock_file_naming_a_live_process_without_its_lock_does_not_block(self) -> None:
        # A later process can reuse a dead holder's id; only the held lock counts.
        self.write_scenario()
        state = self.directory / "wait.json"
        Path(f"{state}.lock").write_text(f"flock {os.getpid()}:1\n")
        self.assertEqual(self.checks_wait(state, "30s")["state"], "satisfied")

    def test_a_lock_file_from_a_helper_before_the_flock_is_honored_while_its_process_lives(self) -> None:
        self.write_scenario()
        state = self.directory / "wait.json"
        Path(f"{state}.lock").write_text(f"{os.getpid()}:1\n")
        output = self.checks_wait(state, "0.5s")
        self.assertEqual(output["state"], "timed-out")
        self.assertIn(f"process {os.getpid()}", output["reason"])

    def test_an_empty_lock_file_an_older_helper_just_created_is_held(self) -> None:
        # An older helper creates its lock file, then writes its process id.
        self.write_scenario()
        state = self.directory / "wait.json"
        Path(f"{state}.lock").write_text("")
        output = self.checks_wait(state, "0.5s")
        self.assertEqual(output["state"], "timed-out")
        self.assertEqual(output["metrics"]["observations"], 0)
        self.assertEqual(Path(f"{state}.lock").read_text(), "")

    def test_an_empty_lock_file_left_long_ago_does_not_block(self) -> None:
        self.write_scenario()
        state = self.directory / "wait.json"
        lock = Path(f"{state}.lock")
        lock.write_text("")
        past = time.time() - 60
        os.utime(lock, (past, past))
        self.assertEqual(self.checks_wait(state, "30s")["state"], "satisfied")

    def test_a_queued_wait_never_takes_the_checkpoint_after_its_deadline(self) -> None:
        import kgr_github
        from kgr_github import LockHeld, StateLock

        state = self.directory / "wait.json"
        holder = self.hold_checkpoint(state)
        sleep = time.sleep
        until = time.time() + 0.5

        def oversleep(_seconds: float) -> None:
            # The holder lets go while this process sleeps past its deadline.
            holder.kill()
            holder.wait()
            sleep(max(0.0, until - time.time()) + 0.05)

        with unittest.mock.patch.object(kgr_github.time, "sleep", oversleep):
            with self.assertRaises(LockHeld) as raised:
                with StateLock(state, until=until):
                    self.fail("took the checkpoint after the deadline")
        self.assertFalse(raised.exception.cancelled)

    def test_a_queued_wait_paused_past_its_deadline_gives_the_checkpoint_back(self) -> None:
        import kgr_github
        from kgr_github import LockHeld, StateLock

        state = self.directory / "wait.json"
        holder = self.hold_checkpoint(state)
        # The first poll ends a second in, well before the deadline.
        until = time.time() + 3
        current = StateLock._current
        sleep = time.sleep
        taken: list[bool] = []

        def release(_seconds: float) -> None:
            holder.kill()
            holder.wait()

        def paused(lock: StateLock, descriptor: int) -> bool:
            # The scheduler pauses this process past its deadline just before it takes the checkpoint.
            if not taken:
                taken.append(time.time() < until)
                sleep(max(0.0, until - time.time()) + 0.05)
            return current(lock, descriptor)

        with unittest.mock.patch.object(kgr_github.time, "sleep", release), \
                unittest.mock.patch.object(StateLock, "_current", paused):
            with self.assertRaises(LockHeld) as raised:
                with StateLock(state, until=until):
                    self.fail("took the checkpoint after the deadline")
        self.assertEqual(taken, [True], "the lock was not reached before the deadline")
        self.assertFalse(raised.exception.cancelled)
        self.assertEqual(raised.exception.pid, holder.pid)
        self.assertFalse(Path(f"{state}.lock").exists())
        with StateLock(state):
            pass

    def test_an_older_helper_that_hands_over_during_the_checks_admits_no_second_holder(self) -> None:
        from kgr_github import LockHeld, StateLock

        state = self.directory / "wait.json"
        lock = Path(f"{state}.lock")
        older = subprocess.Popen([sys.executable, "-c", "import time; time.sleep(3600)"])
        self.addCleanup(lambda: (older.kill(), older.wait()))
        lock.write_text(f"{older.pid}:1\n")
        successor: list[subprocess.Popen[str]] = []
        process_exists = StateLock._process_exists

        def handed_over(pid: int) -> bool:
            # The older helper removes its file and ends; another wait takes the new one.
            if pid == older.pid and not successor:
                lock.unlink()
                successor.append(self.hold_checkpoint(state))
                return False
            return process_exists(pid)

        with unittest.mock.patch.object(StateLock, "_process_exists", staticmethod(handed_over)):
            with self.assertRaises(LockHeld) as raised:
                with StateLock(state, until=time.time() + 1):
                    self.fail("held a lock file nobody else opens while the successor held the new one")
        self.assertEqual(raised.exception.pid, successor[0].pid)
        self.assertTrue(lock.read_text().startswith(f"flock {successor[0].pid}:"))

    def test_the_windows_lock_takes_a_checkpoint_its_holder_lets_go_between_create_and_read(self) -> None:
        from kgr_github import StateLock

        state = self.directory / "wait.json"
        lock_path = Path(f"{state}.lock")
        lock_path.write_text(f"{os.getpid()}:1\n")
        read_text = Path.read_text
        reads: list[Path] = []

        def released(path: Path, *args: Any, **kwargs: Any) -> str:
            # The holder removes its file after this process's create failed and before it reads.
            if path == lock_path and not reads:
                reads.append(path)
                path.unlink()
            return read_text(path, *args, **kwargs)

        lock = StateLock(state, until=time.time() + 30)
        with unittest.mock.patch.object(Path, "read_text", released):
            lock._enter_exclusive()
        self.assertEqual(reads, [lock_path])
        self.assertEqual(lock_path.read_text().strip(), lock.owner)
        lock.__exit__()
        self.assertFalse(lock_path.exists())

    def test_a_signal_while_queued_cancels_the_wait_for_the_checkpoint(self) -> None:
        state = self.directory / "wait.json"
        state.write_text(json.dumps({"schemaVersion": 1, "kind": "checks-terminal", "identity": {"head": "b"}, "observation": {"seen": 1}}))
        checkpoint = state.read_text()
        holder = self.hold_checkpoint(state)
        # The queued process signals itself once it is waiting, so the signal
        # cannot arrive before the lock's handler is in place.
        result = subprocess.run(
            [sys.executable, "-c", (
                "import json, os, pathlib, signal, sys, threading, time\n"
                f"sys.path.insert(0, {str(DELIVERY.parent)!r})\n"
                "from kgr_github import LockHeld, Metrics, StateLock, held_result\n"
                f"state = pathlib.Path({str(state)!r})\n"
                "previous = signal.getsignal(signal.SIGTERM)\n"
                "threading.Timer(0.3, lambda: os.kill(os.getpid(), signal.SIGTERM)).start()\n"
                "try:\n"
                "    with StateLock(state, until=time.time() + 30):\n"
                "        print(json.dumps({'took': True}))\n"
                "except LockHeld as error:\n"
                "    print(json.dumps({'cancelled': error.cancelled, 'pid': error.pid,\n"
                "        'restored': signal.getsignal(signal.SIGTERM) is previous,\n"
                "        'result': held_result('checks-terminal', {'head': 'b'}, Metrics(time.monotonic()), error, state)}))\n"
            )],
            text=True, capture_output=True, env=self.environment, timeout=PROCESS_GUARD,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        output = json.loads(result.stdout)
        self.assertEqual((output["cancelled"], output["pid"], output["restored"]), (True, holder.pid, True))
        self.assertEqual(output["result"]["state"], "cancelled")
        self.assertEqual(output["result"]["observation"], {"seen": 1})
        self.assertIn(f"process {holder.pid}", output["result"]["reason"])
        self.assertEqual(state.read_text(), checkpoint)

    def test_a_mutation_on_a_held_checkpoint_still_refuses_at_once(self) -> None:
        from kgr_github import LockHeld, StateLock

        state = self.directory / "wait.json"
        holder = self.hold_checkpoint(state)
        with self.assertRaises(LockHeld) as raised:
            with StateLock(state):
                pass
        self.assertEqual(raised.exception.pid, holder.pid)
        self.assertIn("already owned", str(raised.exception))

    def test_a_review_wait_on_a_held_checkpoint_waits_and_takes_a_duration(self) -> None:
        self.write_scenario()
        state = self.directory / "review.json"
        holder = self.hold_checkpoint(state, seconds=1)
        _, output = self.run_json(
            REVIEW, "wait", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
            "--policy", str(self.policy), "--interval", "0.01", "--state", str(state), "--deadline", "1m",
        )
        self.assertEqual(output["state"], "satisfied")
        self.assertIsNotNone(holder.poll())

    def test_a_review_wait_on_a_checkpoint_held_past_its_deadline_times_out(self) -> None:
        self.write_scenario()
        state = self.directory / "review.json"
        holder = self.hold_checkpoint(state)
        _, output = self.run_json(
            REVIEW, "wait", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
            "--policy", str(self.policy), "--interval", "0.01", "--state", str(state), "--deadline", "0.5s",
        )
        self.assertEqual(output["state"], "timed-out")
        self.assertIn(f"process {holder.pid}", output["reason"])

    def test_review_convergence_uses_policy_and_thread_state(self) -> None:
        self.write_scenario()
        _, output = self.run_json(
            REVIEW, "inspect", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
        )
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["observation"]["unresolvedThreads"], 0)

    def test_review_wait_retries_racing_census_then_reports_changed_head(self) -> None:
        self.write_scenario(reviewHeadsByRequest=["b111111111111111111111111111111111111111", "c222222222222222222222222222222222222222", "c222222222222222222222222222222222222222", "c222222222222222222222222222222222222222"])
        result, output = self.run_json(
            REVIEW, "wait", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
            "--policy", str(self.policy), "--deadline", self.deadline(), "--interval", "0.01",
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "invalidated")
        self.assertEqual(output["metrics"]["retries"], 1)
        self.assertEqual(output["metrics"]["observations"], 1)
        self.assertEqual(output["observation"]["head"], "c222222222222222222222222222222222222222")

    def review_wait(self, state: Path, seconds: float = WAIT_GUARD) -> dict:
        deadline = (datetime.now(timezone.utc) + timedelta(seconds=seconds)).isoformat()
        return self.run_json(
            REVIEW, "wait", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
            "--deadline", deadline, "--interval", "0.05", "--state", str(state),
        )[1]

    def test_a_review_wait_armed_right_after_a_push_waits_for_github_to_move_the_head(self) -> None:
        # Seen in practice: GitHub still reported the head before the push.
        for relation, status in (("ancestor", "ahead"), ("diverged", "diverged")):
            with self.subTest(relation=relation):
                self.counter.unlink(missing_ok=True)
                # Each observation reads the census twice; a lagging one also compares the heads.
                self.write_scenario(
                    reviewHeadsByRequest=["a000000000000000000000000000000000000000"] * 6 + ["b111111111111111111111111111111111111111"],
                    compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": status}},
                )
                output = self.review_wait(self.directory / f"{relation}.json")
                self.assertEqual(output["state"], "satisfied", output["reason"])
                self.assertEqual(output["observation"]["head"], "b111111111111111111111111111111111111111")
                self.assertGreaterEqual(output["metrics"]["observations"], 3)

    def test_a_review_wait_reports_a_lagging_head_without_judging_its_reviews(self) -> None:
        self.write_scenario(reviewHeadsByRequest=["a000000000000000000000000000000000000000"], compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        _, inspected = self.run_json(
            REVIEW, "inspect", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
        )
        self.assertEqual(inspected["state"], "waiting")
        self.assertIn("an ancestor of the expected commit", inspected["reason"])
        self.assertEqual(inspected["observation"]["headLag"]["relation"], "ancestor")
        # An inspection keeps the whole census its callers read, such as the threads.
        self.assertEqual(inspected["observation"]["threads"], [])
        output = self.review_wait(self.directory / "review.json", seconds=-1)
        self.assertEqual(output["state"], "timed-out")
        self.assertEqual(output["observation"]["headLag"]["relation"], "ancestor")
        self.assertNotIn("automations", output["observation"])

    def test_a_review_wait_confirms_another_head_by_its_head_alone(self) -> None:
        # GitHub answers two review censuses, one for each observation, and refuses any more:
        # each observation confirms the lagging head by its head alone (never a second review census).
        self.write_scenario(
            reviewHeadsByRequest=["a000000000000000000000000000000000000000"], compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}}, reviewQueriesAllowed=2,
        )
        state = self.directory / "review.json"
        for _ in range(2):
            output = self.review_wait(state, seconds=-1)
            self.assertEqual(output["state"], "timed-out", output["reason"])
            self.assertEqual(output["observation"]["headLag"]["relation"], "ancestor")
        self.assertEqual(self.counter.with_name("counter.review-queries").read_text(), "2")

    def test_a_review_wait_counts_the_expected_head_its_confirmation_saw(self) -> None:
        # The census sees head-0, its confirmation head-1, and then GitHub shows a force-push replacing head-1.
        self.write_scenario(
            reviewHeadsByRequest=["a000000000000000000000000000000000000000", "b111111111111111111111111111111111111111", "c222222222222222222222222222222222222222"],
            compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}, "c222222222222222222222222222222222222222...b111111111111111111111111111111111111111": {"status": "diverged"}},
        )
        output = self.review_wait(self.directory / "review.json")
        self.assertEqual(output["state"], "invalidated", output["reason"])
        self.assertIn("after this wait had seen the expected head", output["reason"])

    def test_a_review_wait_classifies_another_head_when_github_refuses_its_census(self) -> None:
        self.write_scenario(
            reviewHeadsByRequest=["a000000000000000000000000000000000000000"], compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}}, reviewQueriesAllowed=0,
        )
        output = self.review_wait(self.directory / "review.json", seconds=-1)
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertEqual(output["observation"]["headLag"]["relation"], "ancestor")
        # The expected head's census is still required.
        self.write_scenario(reviewQueriesAllowed=0)
        self.counter.with_name("counter.review-queries").unlink(missing_ok=True)
        output = self.review_wait(self.directory / "expected.json", seconds=-1)
        self.assertEqual(output["state"], "operational-error")

    def test_a_review_wait_classifies_another_head_when_its_census_times_out(self) -> None:
        self.write_scenario(reviewHeadsByRequest=["c222222222222222222222222222222222222222"], compare={"c222222222222222222222222222222222222222...b111111111111111111111111111111111111111": {"status": "behind"}}, reviewCensusTimesOut=True)
        output = self.review_wait(self.directory / "review.json")
        self.assertEqual(output["state"], "invalidated", output["reason"])
        self.assertIn("a later commit than the expected one", output["reason"])

    def test_a_review_inspection_keeps_its_census_when_github_cannot_compare_the_heads(self) -> None:
        self.write_scenario(reviewHeadsByRequest=["a000000000000000000000000000000000000000"], compareUnavailableOnce=True)
        result, inspected = self.run_json(
            REVIEW, "inspect", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(inspected["state"], "invalidated")
        self.assertIn("GitHub could not compare them", inspected["reason"])
        self.assertEqual(inspected["observation"]["threads"], [])
        self.assertEqual(inspected["observation"]["headLag"]["relation"], "unverified")

    def test_a_review_wait_with_a_rejected_deadline_leaves_its_checkpoint_alone(self) -> None:
        state = self.directory / "review.json"
        self.write_scenario(reviewHeadsByRequest=["a000000000000000000000000000000000000000"], compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        self.review_wait(state, seconds=-1)
        checkpoint = json.loads(state.read_text())
        checkpoint.pop("expectedHead", None)
        checkpoint["digest"] = "digest-of-head-0"
        state.write_text(json.dumps(checkpoint))
        result, output = self.run_json(
            REVIEW, "wait", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
            "--deadline", "mistyped", "--state", str(state),
        )
        self.assertEqual((result.returncode, output["state"]), (2, "operational-error"))
        self.assertEqual(json.loads(state.read_text()), checkpoint)

    def test_a_review_wait_invalidates_a_later_push_at_once(self) -> None:
        self.write_scenario(reviewHeadsByRequest=["c222222222222222222222222222222222222222"], compare={"c222222222222222222222222222222222222222...b111111111111111111111111111111111111111": {"status": "behind"}})
        output = self.review_wait(self.directory / "review.json")
        self.assertEqual(output["state"], "invalidated")
        self.assertIn("a later commit than the expected one", output["reason"])
        self.assertEqual(output["metrics"]["observations"], 1)

    def test_a_review_wait_keeps_the_expected_head_seen_and_the_grace_in_its_checkpoint(self) -> None:
        state = self.directory / "review.json"
        self.write_scenario(reviewHeadsByRequest=["a000000000000000000000000000000000000000"], compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        first = self.review_wait(state, seconds=-1)
        self.assertEqual(first["state"], "timed-out")
        since = first["observation"]["headLag"]["since"]
        self.assertEqual(self.review_wait(state, seconds=-1)["observation"]["headLag"]["since"], since)
        # Once the grace has passed, a head that never moved invalidates the wait.
        checkpoint = json.loads(state.read_text())
        checkpoint["expectedHead"]["since"] = "2026-08-12T08:00:00Z"
        state.write_text(json.dumps(checkpoint))
        expired = self.review_wait(state)
        self.assertEqual(expired["state"], "invalidated")
        self.assertIn("check that the push reached", expired["reason"])
        # A wait that saw the expected head gives a head that moves off it no grace, on a rerun too.
        state.unlink()
        self.counter.unlink(missing_ok=True)
        self.write_scenario(reviewHeadsByRequest=["b111111111111111111111111111111111111111"] * 2 + ["a000000000000000000000000000000000000000"], compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        scenario = json.loads(self.scenario.read_text())
        scenario["review"]["commits"]["nodes"][0]["commit"]["statusCheckRollup"]["contexts"]["nodes"] = [
            check("Automated review", "IN_PROGRESS", None)
        ]
        self.scenario.write_text(json.dumps(scenario))
        changed = self.review_wait(state)
        self.assertEqual(changed["state"], "invalidated", changed["reason"])
        self.assertIn("after this wait had seen the expected head", changed["reason"])
        self.assertEqual(json.loads(state.read_text())["expectedHead"]["seen"], True)
        self.assertEqual(self.review_wait(state)["observation"]["headLag"], {"relation": "replaced"})

    def test_a_review_checkpoint_digest_of_another_head_is_no_baseline(self) -> None:
        # An earlier helper saved the later push's digest when it invalidated at once.
        state = self.directory / "review.json"
        self.write_scenario(reviewHeadsByRequest=["a000000000000000000000000000000000000000"], compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}})
        self.review_wait(state, seconds=-1)
        checkpoint = json.loads(state.read_text())
        checkpoint.pop("expectedHead", None)
        checkpoint["digest"] = "digest-of-head-0"
        state.write_text(json.dumps(checkpoint))
        self.counter.unlink(missing_ok=True)
        self.write_scenario()
        self.assertEqual(self.review_wait(state)["state"], "satisfied")

    def test_review_policy_accepts_the_existing_single_context_shape(self) -> None:
        self.write_scenario()
        self.policy.write_text(json.dumps({"automations":[{
            "id":"automated-review", "actors":["review-bot[bot]"],
            "check_context":"Automated review",
            "terminal_review_states":["APPROVED", "COMMENTED"],
        }]}))
        _, output = self.run_json(
            REVIEW, "inspect", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
        )
        self.assertEqual(output["state"], "satisfied")

    def test_review_wait_requires_judgment_for_unresolved_finding(self) -> None:
        self.write_scenario()
        scenario = json.loads(self.scenario.read_text())
        scenario["review"]["reviewThreads"]["nodes"] = [{
            "id":"thread-1", "isResolved":False,
            "comments":{"nodes":[{"id":"node-1","databaseId":10,"body":"finding","createdAt":"now","author":{"login":"review-bot[bot]"},"authorAssociation":"NONE","replyTo":None}],"pageInfo":{"hasNextPage":False}},
        }]
        self.scenario.write_text(json.dumps(scenario))
        _, output = self.run_json(
            REVIEW, "wait", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
            "--deadline", self.deadline(), "--interval", "0.02",
        )
        self.assertEqual(output["state"], "judgment-required")
        self.assertEqual(output["observation"]["findingSurfaceCount"], 1)

    def test_terminal_neutral_check_cannot_hide_review_or_comment_bodies(self) -> None:
        self.policy.write_text(json.dumps({"automations":[{
            "id":"automated-review", "actors":["review-bot[bot]"],
            "check_contexts":["Automated review"], "check_app_slugs":["review-app"],
            "terminal_check_conclusions":["success", "neutral"],
            "terminal_review_states":["COMMENTED"],
            "nonterminal_review_markers":[],
        }]}))
        self.write_scenario()
        scenario = json.loads(self.scenario.read_text())
        scenario["review"]["commits"]["nodes"][0]["commit"]["statusCheckRollup"]["contexts"]["nodes"] = [
            check("Automated review", "COMPLETED", "NEUTRAL", app="review-app")
        ]
        scenario["review"]["reviews"]["nodes"] = [{
            "id":"review-node-1", "databaseId":31,
            "author":{"login":"review-bot[bot]"}, "authorAssociation":"NONE",
            "state":"COMMENTED", "body":"Critical: unsafe state transition.",
            "submittedAt":"2026-08-12T08:02:00Z", "commit":{"oid":"b111111111111111111111111111111111111111"},
        }]
        scenario["review"]["comments"]["nodes"] = [{
            "id":"comment-node-1", "databaseId":32,
            "author":{"login":"review-bot[bot]"}, "authorAssociation":"NONE",
            "body":"Review summary with one critical issue.",
            "createdAt":"2026-08-12T08:02:01Z",
        }]
        self.scenario.write_text(json.dumps(scenario))

        _, output = self.run_json(
            REVIEW, "inspect", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
        )

        self.assertEqual(output["state"], "judgment-required")
        surfaces = output["observation"]["findingSurfaces"]
        self.assertEqual(output["observation"]["findingSurfaceCount"], 2)
        self.assertEqual(
            {surface["kind"] for surface in surfaces},
            {"review", "top-level-comment"},
        )
        review_surface = next(surface for surface in surfaces if surface["kind"] == "review")
        self.assertIn("Critical", review_surface["review"]["body"])

    def test_unknown_review_policy_inspects_feedback_without_claiming_readiness(self) -> None:
        for content in (None, "[]", "{", '{"automations":false}'):
            with self.subTest(content=content):
                self.write_scenario()
                scenario = json.loads(self.scenario.read_text())
                scenario["review"]["comments"]["nodes"] = [{
                    "id":"human-comment", "body":"Please handle rollback.",
                    "author":{"login":"maintainer"},
                }]
                scenario["review"]["reviews"]["nodes"] = [{
                    "id":"unknown-review", "body":"Falsy values disappear.",
                    "author":{"login":"unconfigured-bot[bot]"},
                    "state":"COMMENTED", "commit":{"oid":"b111111111111111111111111111111111111111"},
                }]
                scenario["review"]["reviewThreads"]["nodes"] = [{
                    "id":"thread", "isResolved":False,
                    "comments":{"nodes":[],"pageInfo":{"hasNextPage":False}},
                }]
                self.scenario.write_text(json.dumps(scenario))
                if content is None:
                    self.policy.unlink(missing_ok=True)
                else:
                    self.policy.write_text(content)
                result, output = self.run_json(
                    REVIEW, "inspect", "--repo", "owner/repo", "--pr", "7",
                    "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
                )
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(output["state"], "waiting")
                self.assertEqual(output["metrics"]["apiRequests"], 2)
                observation = output["observation"]
                self.assertFalse(observation["policyAvailable"])
                self.assertTrue(observation["policyError"])
                self.assertEqual(observation["checks"][0]["name"], "Automated review")
                self.assertIsNone(observation["unansweredAutomationThreads"])
                self.assertEqual(observation["unresolvedThreads"], 1)
                self.assertIsNone(observation["threads"][0]["automation"])
                self.assertIsNone(observation["threads"][0]["maintainerReply"])
                self.assertEqual(observation["findingSurfaceCount"], 3)
                self.assertEqual(observation["unclassifiedTopLevelComments"][0]["body"], "Please handle rollback.")

    def test_missing_policy_never_turns_empty_feedback_into_success(self) -> None:
        self.write_scenario(compare={"b111111111111111111111111111111111111111...d333333333333333333333333333333333333333": {"status": "behind"}})
        self.policy.unlink()
        _, output = self.run_json(
            REVIEW, "inspect", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
        )
        self.assertEqual(output["state"], "waiting")
        self.assertEqual(output["observation"]["findingSurfaceCount"], 0)
        _, output = self.run_json(
            REVIEW, "inspect", "--repo", "owner/repo", "--pr", "7",
            "--head", "d333333333333333333333333333333333333333", "--policy", str(self.policy),
        )
        self.assertEqual(output["state"], "invalidated")

    def test_wait_requires_valid_policy_before_creating_checkpoint(self) -> None:
        self.write_scenario()
        self.policy.unlink()
        state = self.directory / "review.json"
        result, output = self.run_json(
            REVIEW, "wait", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
            "--deadline", self.deadline(), "--state", str(state),
        )
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(output["state"], "operational-error")
        self.assertEqual(output["metrics"]["apiRequests"], 0)
        self.assertFalse(state.exists())

    def test_current_review_feedback_does_not_depend_on_automation_membership(self) -> None:
        for author, body, state, head, expected in (
            ("maintainer", "Rollback fails.", "COMMENTED", "b111111111111111111111111111111111111111", "judgment-required"),
            ("other-bot[bot]", "Rollback fails.", "COMMENTED", "b111111111111111111111111111111111111111", "judgment-required"),
            ("maintainer", "", "CHANGES_REQUESTED", "b111111111111111111111111111111111111111", "judgment-required"),
            ("maintainer", "Previous review.", "COMMENTED", "d333333333333333333333333333333333333333", "satisfied"),
        ):
            with self.subTest(author=author, body=body, head=head):
                self.write_scenario()
                scenario = json.loads(self.scenario.read_text())
                scenario["review"]["reviews"]["nodes"] = [{
                    "id":"review-1", "author":{"login":author}, "body":body,
                    "state":state, "commit":{"oid":head},
                }]
                self.scenario.write_text(json.dumps(scenario))
                _, output = self.run_json(
                    REVIEW, "inspect", "--repo", "owner/repo", "--pr", "7",
                    "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
                )
                self.assertEqual(output["state"], expected)
                if expected == "judgment-required":
                    self.assertEqual(output["observation"]["findingSurfaces"][0]["review"]["body"], body)

    def test_human_top_level_feedback_is_retained_with_valid_automation_policy(self) -> None:
        self.write_scenario()
        scenario = json.loads(self.scenario.read_text())
        scenario["review"]["comments"]["nodes"] = [{
            "id":"human-comment", "body":"The migration drops existing data.",
            "author":{"login":"maintainer"},
        }]
        self.scenario.write_text(json.dumps(scenario))
        _, output = self.run_json(
            REVIEW, "inspect", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
        )
        self.assertEqual(output["state"], "judgment-required")
        self.assertEqual(output["observation"]["findingSurfaces"][0]["id"], "human-comment")
        self.assertEqual(output["observation"]["topLevelAutomationComments"], [])
        self.assertEqual(len(output["observation"]["unclassifiedTopLevelComments"]), 1)

    def test_edited_human_review_wakes_wait_without_storing_body(self) -> None:
        self.write_scenario()
        scenario = json.loads(self.scenario.read_text())
        scenario["review"]["reviews"]["nodes"] = [{
            "id":"human-review", "body":"First finding.", "state":"COMMENTED",
            "author":{"login":"maintainer"}, "commit":{"oid":"b111111111111111111111111111111111111111"},
        }]
        self.scenario.write_text(json.dumps(scenario))
        state = self.directory / "review.json"
        arguments = (
            "wait", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
            "--policy", str(self.policy), "--deadline", self.deadline(),
            "--interval", "0.01", "--state", str(state),
        )
        _, first = self.run_json(REVIEW, *arguments)
        self.assertEqual(first["state"], "judgment-required")
        scenario["review"]["reviews"]["nodes"][0]["body"] = "New finding with private details."
        self.scenario.write_text(json.dumps(scenario))
        _, second = self.run_json(REVIEW, *arguments)
        self.assertEqual(second["state"], "changed")
        self.assertNotIn("private details", state.read_text())
        self.assertNotIn("private details", json.dumps(second))
        self.assertIn("bodyDigest", state.read_text())

    def test_pr_without_check_rollup_is_pending_not_an_exception(self) -> None:
        self.write_scenario()
        scenario = json.loads(self.scenario.read_text())
        scenario["review"]["commits"]["nodes"][0]["commit"]["statusCheckRollup"] = None
        self.scenario.write_text(json.dumps(scenario))
        result, output = self.run_json(
            REVIEW, "inspect", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "waiting")
        self.assertFalse(output["observation"]["automations"][0]["terminal"])

    def test_review_wait_reports_new_finding_before_convergence(self) -> None:
        self.write_scenario()
        state = self.directory / "review.json"
        identity = {
            "repo":"owner/repo", "pr":7, "head":"b111111111111111111111111111111111111111",
            "policyDigest": hashlib.sha256(
                json.dumps(json.loads(self.policy.read_text()), sort_keys=True, separators=(",", ":")).encode()
            ).hexdigest(),
        }
        state.write_text(json.dumps({
            "schemaVersion":1, "kind":"review", "identity":identity,
            "observation":{"head":"b111111111111111111111111111111111111111"}, "digest":"prior", "updatedAt":"earlier",
        }))
        _, output = self.run_json(
            REVIEW, "wait", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--policy", str(self.policy),
            "--deadline", self.deadline(), "--interval", "0.01", "--state", str(state),
        )
        self.assertEqual(output["state"], "changed")

    def test_wait_checkpoint_does_not_store_comment_bodies(self) -> None:
        self.write_scenario()
        scenario = json.loads(self.scenario.read_text())
        scenario["review"]["reviewThreads"]["nodes"] = [{
            "id":"thread-1", "isResolved":False,
            "comments":{"nodes":[{"id":"node-1","databaseId":10,"body":"sensitive finding detail","createdAt":"now","author":{"login":"review-bot[bot]"},"authorAssociation":"NONE","replyTo":None}],"pageInfo":{"hasNextPage":False}},
        }]
        self.scenario.write_text(json.dumps(scenario))
        state = self.directory / "review.json"
        self.run_json(
            REVIEW, "wait", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
            "--policy", str(self.policy), "--deadline",
            self.deadline(),
            "--interval", "0.01", "--state", str(state),
        )
        checkpoint = state.read_text()
        self.assertNotIn("sensitive finding detail", checkpoint)
        self.assertIn("bodyDigest", checkpoint)

    def test_unbound_legacy_reply_marker_is_not_a_valid_receipt(self) -> None:
        marker = "<!-- known-good-route-operation:op-1 -->"
        self.write_scenario(comments=[{"id":777,"body":f"already done {marker}"}])
        _, output = self.run_json(
            REVIEW, "reply", "--repo", "owner/repo", "--pr", "7", "--comment-id", "10",
            "--head", "b111111111111111111111111111111111111111", "--body", "Fixed with regression coverage.", "--operation-id", "op-1",
        )
        self.assertEqual(output["state"], "operational-error")
        self.assertIn("does not match", output["reason"])

    def test_resolve_operation_is_explicit(self) -> None:
        self.write_scenario()
        _, output = self.run_json(
            REVIEW, "resolve", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--thread-id", "thread-1",
        )
        self.assertEqual(output["state"], "satisfied")
        self.assertTrue(output["observation"]["resolved"])

    def test_the_review_helper_refuses_a_short_head_before_github_is_asked(self) -> None:
        self.write_scenario()
        policy = ("--policy", str(self.policy))
        for command, *extra in (
            ("inspect", *policy),
            ("wait", *policy, "--deadline", self.deadline(), "--state", str(self.directory / "review-short.json")),
            ("reply", "--comment-id", "10", "--body", "Fixed.", "--operation-id", "op-short"),
            ("resolve", "--thread-id", "thread-1"),
        ):
            with self.subTest(command=command):
                result, output = self.run_json(
                    REVIEW, command, "--repo", "owner/repo", "--pr", "7", "--head", "b111111", *extra,
                )
                self.assertEqual(result.returncode, 2)
                self.assertEqual(output["state"], "operational-error")
                self.assertIn("'b111111' is not a full commit SHA", output["reason"])
                self.assertEqual(output["metrics"]["apiRequests"], 0)
        self.assertFalse((self.directory / "review-short.json").exists())
        _, output = self.run_json(
            REVIEW, "resolve", "--repo", "owner/repo", "--pr", "7",
            "--head", "B111111111111111111111111111111111111111", "--thread-id", "thread-1",
        )
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual(output["identity"]["head"], "b111111111111111111111111111111111111111")

    def short_deadline(self) -> str:
        return (datetime.now(timezone.utc) - timedelta(seconds=1)).isoformat()

    def reset_census(self) -> None:
        """Start a subtest with a fresh fake census and no saved checkpoint."""
        self.counter.with_name("counter.census").unlink(missing_ok=True)
        Path(f"{self.counter}.commits").unlink(missing_ok=True)
        shutil.rmtree(self.directory / ".agent", ignore_errors=True)

    def census_wait(self, *extra: str, deadline: str | None = None) -> tuple[subprocess.CompletedProcess[str], dict]:
        return self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--all-workflows", *extra,
            "--deadline", deadline or self.deadline(), "--interval", "0.01",
        )

    def graphql_times(self) -> list[float]:
        """When the fake GitHub received each GraphQL request, such as a pull request read."""
        log = self.counter.with_name("counter.log")
        return [entry["at"] for entry in map(json.loads, log.read_text().splitlines()) if entry["args"][1] == "graphql"]

    def rest_requests(self) -> list[dict]:
        log = self.counter.with_name("counter.log")
        return [entry for entry in map(json.loads, log.read_text().splitlines()) if entry["args"][1] != "graphql"]

    def test_an_unchanged_census_is_revalidated_without_spending_the_rest_budget(self) -> None:
        # Two pages of runs, so the next page GitHub links to is revalidated too.
        runs = census(workflow_run(101, matrix_jobs(2)), workflow_run(102, matrix_jobs(1, start=5, run_id=102), workflow_id=8))
        first, second = runs["runPages"][0]["workflow_runs"]
        runs["runPages"] = [{"total_count": 2, "workflow_runs": [first]}, {"total_count": 2, "workflow_runs": [second]}]
        self.write_scenario(census=[runs])
        result, output = self.census_wait()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["metrics"]["observations"], 2)
        requests = self.rest_requests()
        # Two pages of runs and the jobs of two runs, once each observation.
        self.assertEqual(len(requests), 8)
        self.assertEqual([entry["etag"] is not None for entry in requests], [False] * 4 + [True] * 4)
        self.assertEqual(output["metrics"]["notModified"], 4)

    def test_a_changed_resource_is_read_again_in_full(self) -> None:
        self.write_scenario(census=[
            census(workflow_run(101, matrix_jobs(1, status="in_progress", conclusion=None), status="in_progress", conclusion=None)),
            census(workflow_run(101, matrix_jobs(1))),
        ])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied")
        # The changed census answered in full; only the third observation was unchanged.
        self.assertEqual(output["metrics"]["observations"], 3)
        self.assertEqual(output["metrics"]["notModified"], 2)

    MERGE = "ecaaad4ed6e5f3f849cd7a828e4755b5b8fe5256"

    def commit_wait(self, *extra: str, head: str | None = None, command: str = "wait", deadline: str | None = None) -> tuple[subprocess.CompletedProcess[str], dict]:
        timing = ("--deadline", deadline or self.deadline(), "--interval", "0.01") if command == "wait" else ()
        return self.run_json(
            DELIVERY, command, "checks-terminal", "--repo", "owner/repo", "--head", head or self.MERGE, *extra, *timing,
        )

    def merge_commit(self, checks: list[dict] | None = None) -> dict:
        return {"__typename": "Commit", "oid": self.MERGE,
                "statusCheckRollup": {"contexts": {"nodes": checks or [], "pageInfo": {"hasNextPage": False}}}}

    def merge_run(self, run_id: int, event: str, conclusion: str = "success", name: str = "CI", **values: Any) -> dict:
        return workflow_run(run_id, [workflow_job(run_id * 10, "job", conclusion=conclusion, run_id=run_id)],
                            conclusion=conclusion, head=self.MERGE, name=name, event=event, branch="main",
                            workflow_id=run_id, **values)

    def test_a_merge_commit_census_needs_no_pull_request(self) -> None:
        self.write_scenario(commit=self.merge_commit(), census=[census(self.merge_run(101, "push"))])
        result, output = self.commit_wait("--all-workflows")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "satisfied")
        self.assertIsNone(output["identity"]["pr"])
        self.assertEqual([run["id"] for run in output["observation"]["runs"]], [101])

    def test_runs_github_records_on_the_default_branch_tip_do_not_decide_a_commit(self) -> None:
        # Seen on a merge commit: the previous deployment's gate, dispatched after the merge,
        # failed holding a superseded deployment, and another PR's build chained a workflow_run.
        own = [self.merge_run(101, "push"), self.merge_run(102, "deployment_status", name="Smoke")]
        held = self.merge_run(103, "repository_dispatch", "failure", "Deployment Gate")
        chained = self.merge_run(104, "workflow_run", "failure", "Image build for pull request 12")
        later = self.merge_run(105, "repository_dispatch", "skipped", "Deployment Gate")
        # Unbound runs arriving between two observations do not stop them confirming the census.
        self.write_scenario(commit=self.merge_commit(), census=[census(*own, held), census(*own, held, chained, later)])
        result, output = self.commit_wait("--all-workflows")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual(output["metrics"]["observations"], 2)
        self.assertEqual([run["id"] for run in output["observation"]["runs"]], [101, 102])
        self.assertEqual([(run["id"], run["event"]) for run in output["observation"]["unboundRuns"]],
                         [(103, "repository_dispatch"), (104, "workflow_run"), (105, "repository_dispatch")])
        self.assertIn("3 runs of events GitHub records on the default branch's latest commit were not counted", output["reason"])
        # An unbound run's jobs are never read.
        jobs = [entry["args"] for entry in self.rest_requests() if "/jobs" in entry["args"][-1]]
        self.assertTrue(jobs)
        self.assertFalse([args for args in jobs if any(f"/runs/{run_id}/" in arg for arg in args for run_id in (103, 104, 105))])

    def test_a_failed_run_the_commit_started_still_fails_its_census(self) -> None:
        self.write_scenario(commit=self.merge_commit(), census=[census(
            self.merge_run(101, "push", "failure"), self.merge_run(102, "pull_request_target"),
        )])
        _, output = self.commit_wait("--all-workflows")
        self.assertEqual(output["state"], "changed")
        self.assertIn("CI: failure", output["reason"])
        self.reset_census()
        # pull_request_target runs are recorded on the pull request's head and count.
        self.write_scenario(commit=self.merge_commit(), census=[census(
            self.merge_run(101, "push"), self.merge_run(102, "pull_request_target", "failure", "Label"),
        )])
        _, output = self.commit_wait("--all-workflows")
        self.assertEqual(output["state"], "changed")
        self.assertEqual(output["observation"]["unboundRuns"], [])

    def test_a_pull_request_census_does_not_count_unbound_runs_either(self) -> None:
        self.write_scenario(census=[census(
            workflow_run(101, matrix_jobs(1)),
            workflow_run(102, [workflow_job(1020, "gate", conclusion="failure", run_id=102)], conclusion="failure",
                         event="repository_dispatch", workflow_id=9),
        )])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual([run["id"] for run in output["observation"]["unboundRuns"]], [102])

    def test_named_checks_on_a_commit_read_its_own_rollup(self) -> None:
        status = {"__typename": "StatusContext", "context": "deploy/production", "state": "SUCCESS",
                  "targetUrl": "https://example.invalid", "createdAt": "2026-08-12T08:00:00Z"}
        self.write_scenario(commit=self.merge_commit([status, check("CI", "COMPLETED", "SUCCESS", event="push")]))
        result, output = self.commit_wait("--check", "deploy/production", "--check", "CI")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "satisfied", output["reason"])
        status["state"] = "PENDING"
        self.write_scenario(commit=self.merge_commit([status]))
        _, output = self.commit_wait("--check", "deploy/production", command="inspect")
        self.assertEqual(output["state"], "waiting")

    def test_a_commit_falls_back_to_rest_when_graphql_is_rate_limited(self) -> None:
        self.write_scenario(
            graphqlRateLimited=True, restCommit={"sha": self.MERGE},
            restStatuses=[{"context": "deploy", "state": "success", "created_at": "2026-08-12T08:00:00Z"}],
        )
        _, output = self.commit_wait("--check", "deploy", command="inspect")
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual(output["metrics"]["rateLimitFallbacks"], 1)
        self.write_scenario(graphqlRateLimited=True)
        result, output = self.commit_wait("--check", "deploy", command="inspect")
        self.assertEqual(result.returncode, 2)
        self.assertIn(f"commit {self.MERGE} was not found in owner/repo", output["reason"])

    def test_a_commit_wait_names_what_it_needs(self) -> None:
        self.write_scenario()
        result, output = self.commit_wait("--all-workflows", head="ecaaad4")
        self.assertEqual(result.returncode, 2)
        self.assertIn("'ecaaad4' is not a full commit SHA", output["reason"])
        result, output = self.commit_wait("--all-workflows")
        self.assertEqual(result.returncode, 2)
        self.assertIn(f"commit {self.MERGE} was not found in owner/repo", output["reason"])
        result, output = self.run_json(DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo", "--all-workflows")
        self.assertEqual(result.returncode, 2)
        self.assertIn("without --pr a commit such as a merge commit", output["reason"])
        result, output = self.run_json(DELIVERY, "inspect", "pr-merged", "--repo", "owner/repo", "--head", "b111111111111111111111111111111111111111")
        self.assertEqual(output["reason"], "pr-merged requires --pr and --head")
        result, output = self.run_json(DELIVERY, "inspect", "workflow-terminal", "--repo", "owner/repo", "--head", "b111111111111111111111111111111111111111")
        self.assertEqual(output["reason"], "workflow-terminal requires --run-id")

    def deploy_status(self, context: str = "deploy", state: str = "SUCCESS") -> dict:
        return {"__typename": "StatusContext", "id": f"status-{context}", "context": context, "state": state,
                "targetUrl": "https://example.invalid", "createdAt": "2026-08-12T08:00:00Z"}

    def test_checks_from_unbound_runs_neither_decide_nor_unsettle_a_commit_census(self) -> None:
        # Each observation sees one more failed check, named like the requested status,
        # from a repository dispatch; the commit's own status decides.
        dispatched = [check("deploy", "COMPLETED", "FAILURE", app="github-actions", event="repository_dispatch",
                            suite_id=600 + n, workflow=7, started_at=f"2026-08-12T08:0{n}:00Z") for n in range(3)]
        self.write_scenario(commitsByRequest=[self.merge_commit([self.deploy_status(), *dispatched[:n]]) for n in (1, 2, 3)],
                            census=[census(self.merge_run(101, "push"))])
        _, output = self.commit_wait("--all-workflows", "--check", "deploy")
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual(output["metrics"]["observations"], 2)
        self.assertEqual([(c["name"], c["source"]) for c in output["observation"]["checks"]], [("deploy", "status")])
        # Through REST too: the dispatch run's check run is left out by its run's event.
        self.reset_census()
        self.counter.unlink()  # GraphQL refuses the first call only.
        dispatch = workflow_run(103, [], head=self.MERGE, event="repository_dispatch", branch="main", workflow_id=7,
                                check_suite_id=603, conclusion="failure")
        self.write_scenario(
            graphqlRateLimited=True, restCommit={"sha": self.MERGE}, census=[census(dispatch)],
            restChecks={"check_runs": [{"name": "deploy", "status": "completed", "conclusion": "failure",
                                        "app": {"slug": "github-actions"}, "check_suite": {"id": 603}}]},
            restStatuses=[{"context": "deploy", "state": "success", "created_at": "2026-08-12T08:00:00Z"}],
        )
        _, output = self.commit_wait("--check", "deploy", command="inspect")
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual(len(output["observation"]["checks"]), 1)

    def test_statuses_arriving_on_a_commit_hold_the_census_until_they_settle(self) -> None:
        # Every commit status counts, named or not: a pending one holds the
        # census, and statuses still arriving delay its confirmation.
        pending = [self.deploy_status(f"preview-{n}", "PENDING") for n in range(3)]
        self.write_scenario(commitsByRequest=[self.merge_commit([self.deploy_status(), *pending[:n]]) for n in (1, 2, 3)],
                            census=[census(self.merge_run(101, "push"))])
        _, output = self.commit_wait("--all-workflows", deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertIn("checks are not terminal: preview-0", output["reason"])
        self.reset_census()
        passed = [self.deploy_status(f"preview-{n}") for n in range(3)]
        self.write_scenario(commitsByRequest=[self.merge_commit([self.deploy_status(), *passed[:n]]) for n in (1, 2, 3)],
                            census=[census(self.merge_run(101, "push"))])
        _, output = self.commit_wait("--all-workflows")
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual(output["metrics"]["observations"], 4)

    def test_a_failed_status_nobody_named_fails_a_commit_census(self) -> None:
        # The deployment's status on a merge commit counts without a --check,
        # through GraphQL and through the REST fallback alike.
        self.write_scenario(commit=self.merge_commit([self.deploy_status("Vercel", "FAILURE")]),
                            census=[census(self.merge_run(101, "push"))])
        _, output = self.commit_wait("--all-workflows")
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("check Vercel: failure", output["reason"])
        self.reset_census()
        self.counter.unlink()  # GraphQL refuses the first call only.
        self.write_scenario(
            graphqlRateLimited=True, restCommit={"sha": self.MERGE},
            restStatuses=[{"context": "Vercel", "state": "failure", "created_at": "2026-08-12T08:00:00Z"}],
            census=[census(self.merge_run(101, "push"))],
        )
        _, output = self.commit_wait("--all-workflows")
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("check Vercel: failure", output["reason"])
        self.assertGreaterEqual(output["metrics"]["rateLimitFallbacks"], 1)

    def test_a_rerun_waits_for_active_unbound_runs_on_the_commit(self) -> None:
        older = self.merge_run(101, "push")
        cancelled = workflow_run(102, [workflow_job(1021, "job", conclusion="cancelled", run_id=102)], conclusion="cancelled",
                                 head=self.MERGE, event="push", branch="main", workflow_id=101, updated_at="2026-08-12T08:00:02Z")
        dispatch = workflow_run(103, [], status="in_progress", conclusion=None, head=self.MERGE, event="repository_dispatch",
                                branch="main", workflow_id=103, name="Gate")
        self.write_scenario(commit=self.merge_commit(), census=[census(older, cancelled, dispatch)])
        _, output = self.commit_wait("--all-workflows", command="inspect")
        self.assertEqual(output["state"], "waiting")
        self.assertIn("can be rerun once the other 1 workflow runs", output["reason"])
        self.reset_census()
        dispatch["run"].update(status="completed", conclusion="failure")
        self.write_scenario(commit=self.merge_commit(), census=[census(older, cancelled, dispatch)])
        _, output = self.commit_wait("--all-workflows")
        self.assertEqual(output["state"], "recoverable", output["reason"])

    def test_commit_runs_of_different_pull_requests_are_not_duplicates(self) -> None:
        older = workflow_run(101, [workflow_job(1011, "job", run_id=101)], head=self.MERGE, event="push", branch="main",
                             workflow_id=9, pull_requests=[7])
        cancelled = workflow_run(102, [workflow_job(1021, "job", conclusion="cancelled", run_id=102)], conclusion="cancelled",
                                 head=self.MERGE, event="push", branch="main", workflow_id=9, pull_requests=[8],
                                 updated_at="2026-08-12T08:00:02Z")
        self.write_scenario(commit=self.merge_commit(), census=[census(older, cancelled)])
        _, output = self.commit_wait("--all-workflows")
        self.assertEqual(output["state"], "changed", output["reason"])
        self.reset_census()
        cancelled["run"]["pull_requests"] = [{"number": 8}, {"number": 7}]
        self.write_scenario(commit=self.merge_commit(), census=[census(older, cancelled)])
        _, output = self.commit_wait("--all-workflows")
        self.assertEqual(output["state"], "recoverable", output["reason"])

    def test_a_named_check_past_the_first_hundred_contexts_is_read(self) -> None:
        filler = [self.deploy_status(f"other-{n}") for n in range(100)]
        deploy = self.deploy_status()
        self.write_scenario(commitPages={
            "": {"contexts": {"nodes": filler, "totalCount": 101, "pageInfo": {"hasNextPage": True, "endCursor": "c1"}}},
            "c1": {"contexts": {"nodes": [deploy], "totalCount": 101, "pageInfo": {"hasNextPage": False, "endCursor": None}}},
        })
        result, output = self.commit_wait("--check", "deploy", command="inspect")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "satisfied", output["reason"])
        # A pull request's rollup is read the same way.
        crowded = pull("b111111111111111111111111111111111111111", filler)
        crowded["commits"]["nodes"][0]["commit"]["statusCheckRollup"]["contexts"]["pageInfo"] = {"hasNextPage": True, "endCursor": "c1"}
        self.write_scenario(pull=crowded, commitPages={
            "": {"contexts": {"nodes": filler, "totalCount": 101, "pageInfo": {"hasNextPage": True, "endCursor": "c1"}}},
            "c1": {"contexts": {"nodes": [deploy], "totalCount": 101, "pageInfo": {"hasNextPage": False}}},
        })
        _, output = self.run_json(DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
                                  "--head", "b111111111111111111111111111111111111111", "--check", "deploy")
        self.assertEqual(output["state"], "satisfied", output["reason"])

    def test_an_incomplete_rollup_page_is_never_the_end_of_the_list(self) -> None:
        filler = [self.deploy_status(f"other-{n}") for n in range(100)]
        failed = check("deploy", "COMPLETED", "FAILURE", app="other-app")
        first = {"contexts": {"nodes": filler, "totalCount": 101, "pageInfo": {"hasNextPage": True, "endCursor": "c1"}}}
        for second in (None, {"contexts": {"nodes": [], "totalCount": 100, "pageInfo": {"hasNextPage": False}}}):
            with self.subTest(second=second):
                self.write_scenario(commitPages={"": first, "c1": second})
                result, output = self.commit_wait("--check", "deploy", command="inspect")
                self.assertEqual(result.returncode, 2)
                self.assertIn("check rollup", output["reason"])
        self.write_scenario(commitPages={"": first, "c1": {"contexts": {"nodes": [failed], "totalCount": 101, "pageInfo": {"hasNextPage": False}}}})
        _, output = self.commit_wait("--check", "deploy", command="inspect")
        self.assertEqual(output["state"], "changed", output["reason"])

    def test_a_census_checkpoint_saved_before_unbound_runs_were_set_aside_resumes_without_a_change(self) -> None:
        sys.path.insert(0, str(DELIVERY.parent))
        try:
            from kgr_github import stable_digest
        finally:
            sys.path.pop(0)
        def run(run_id: int, event: str, conclusion: str, name: str) -> dict:
            return {"id": run_id, "name": name, "workflowId": run_id, "event": event, "checkSuiteId": 500 + run_id,
                    "headBranch": "feature", "headRepositoryId": 1, "pullRequests": [], "runStartedAt": "2026-08-12T08:00:00Z",
                    "updatedAt": "2026-08-12T08:05:00Z", "attempt": 1, "status": "completed", "conclusion": conclusion,
                    "url": f"https://example.invalid/runs/{run_id}",
                    "jobs": [{"id": run_id * 10, "name": "job", "status": "completed", "conclusion": conclusion,
                              "completedAt": "2026-08-12T08:05:00Z"}]}
        state = self.directory / "census.json"
        identity = {"repo": "owner/repo", "pr": 7, "head": "b111111111111111111111111111111111111111", "runId": None, "tag": None, "checks": [], "assets": [],
                    "allWorkflows": True}
        # What the helper before this change saved: the dispatch run's failure in the census key.
        state.write_text(json.dumps({
            "schemaVersion": 1, "kind": "checks-terminal", "identity": identity,
            "observation": {"head": "b111111111111111111111111111111111111111", "runs": [run(101, "pull_request", "success", "PR"),
                                                       run(102, "repository_dispatch", "failure", "Gate")]},
            "digest": stable_digest({"head": "b111111111111111111111111111111111111111", "failures": ["Gate / job: failure", "Gate: failure"]}),
            "updatedAt": "2026-08-12T08:06:00Z",
        }))
        self.write_scenario(census=[census(
            workflow_run(101, [workflow_job(1010, "job", run_id=101)], workflow_id=101, check_suite_id=601),
            workflow_run(102, [workflow_job(1020, "job", conclusion="failure", run_id=102)], conclusion="failure",
                         event="repository_dispatch", workflow_id=102, check_suite_id=602, name="Gate"),
        )])
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "satisfied", output["reason"])

    def test_an_empty_head_is_refused_rather_than_skipped(self) -> None:
        self.write_scenario()
        result, output = self.run_json(DELIVERY, "inspect", "workflow-terminal", "--repo", "owner/repo", "--run-id", "44", "--head", "")
        self.assertEqual(result.returncode, 2)
        self.assertIn("--head is empty", output["reason"])

    def test_a_check_graphql_cannot_tie_to_its_unbound_run_is_left_out_by_its_suite(self) -> None:
        orphan = check("deploy", "COMPLETED", "FAILURE", app="github-actions", suite_id=603)
        dispatch = workflow_run(103, [], head=self.MERGE, event="repository_dispatch", branch="main", workflow_id=7,
                                check_suite_id=603, conclusion="failure")
        self.write_scenario(commit=self.merge_commit([self.deploy_status(), orphan]),
                            census=[census(self.merge_run(101, "push"), dispatch)])
        _, output = self.commit_wait("--all-workflows", "--check", "deploy")
        self.assertEqual(output["state"], "satisfied", output["reason"])

    def test_an_uppercase_full_sha_names_the_same_commit(self) -> None:
        self.write_scenario(commit=self.merge_commit(), census=[census(self.merge_run(101, "push"))])
        _, output = self.commit_wait("--all-workflows", head=self.MERGE.upper())
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual(output["identity"]["head"], self.MERGE)

    def test_a_rollup_that_lists_fewer_or_repeated_contexts_is_retried(self) -> None:
        failed = {**check("deploy", "COMPLETED", "FAILURE", app="other-app"), "databaseId": 1}
        status = self.deploy_status()
        cases = {
            "short single page": {"": {"contexts": {"nodes": [status], "totalCount": 2, "pageInfo": {"hasNextPage": False}}}},
            "overlapping pages": {
                "": {"contexts": {"nodes": [failed, *[self.deploy_status(f"other-{n}") for n in range(99)]], "totalCount": 101,
                                  "pageInfo": {"hasNextPage": True, "endCursor": "c1"}}},
                "c1": {"contexts": {"nodes": [failed, status], "totalCount": 101, "pageInfo": {"hasNextPage": False}}},
            },
        }
        for label, pages in cases.items():
            with self.subTest(label):
                self.write_scenario(commitPages=pages)
                result, output = self.commit_wait("--check", "deploy", command="inspect")
                self.assertEqual(result.returncode, 2, output["reason"])
                self.assertIn("check rollup", output["reason"])
        # Through REST, a check-run list shorter than its count is retried too.
        self.counter.unlink(missing_ok=True)
        self.write_scenario(graphqlRateLimited=True, restCommit={"sha": self.MERGE},
                            restChecks={"total_count": 2, "check_runs": [{"name": "deploy", "status": "completed", "conclusion": "success",
                                                                         "app": {"slug": "other-app"}, "check_suite": {"id": 1}}]})
        result, output = self.commit_wait("--check", "deploy", command="inspect")
        self.assertEqual(result.returncode, 2, output["reason"])
        self.assertIn("check run", output["reason"])

    def test_a_named_check_of_an_untied_actions_suite_is_attributed_from_the_run_listing(self) -> None:
        orphan = check("deploy", "COMPLETED", "SUCCESS", app="github-actions", suite_id=603)
        dispatch = workflow_run(103, [], head=self.MERGE, event="repository_dispatch", branch="main", workflow_id=7,
                                check_suite_id=603, conclusion="success")
        self.write_scenario(commit=self.merge_commit([orphan]), census=[census(dispatch)])
        _, output = self.commit_wait("--check", "deploy", command="inspect")
        # The dispatch run's success is not the commit's deployment signal.
        self.assertEqual(output["state"], "waiting", output["reason"])
        self.assertIn("have not appeared", output["reason"])
        self.reset_census()
        push = workflow_run(101, [], head=self.MERGE, event="push", branch="main", workflow_id=8, check_suite_id=603)
        self.write_scenario(commit=self.merge_commit([orphan]), census=[census(push)])
        _, output = self.commit_wait("--check", "deploy", command="inspect")
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual(output["observation"]["checks"][0]["event"], "push")

    def test_an_app_named_like_an_event_keeps_its_check(self) -> None:
        watched = check("deploy", "COMPLETED", "FAILURE", app="watch")
        self.write_scenario(commit=self.merge_commit([self.deploy_status(), watched]), census=[census(self.merge_run(101, "push"))])
        _, output = self.commit_wait("--all-workflows", "--check", "deploy")
        self.assertEqual(output["state"], "changed", output["reason"])

    def test_a_named_check_checkpoint_saved_before_unbound_checks_were_left_out_resumes_without_a_change(self) -> None:
        sys.path.insert(0, str(DELIVERY.parent))
        try:
            from kgr_github import stable_digest
        finally:
            sys.path.pop(0)
        state = self.directory / "named.json"
        identity = {"repo": "owner/repo", "pr": 7, "head": "b111111111111111111111111111111111111111", "runId": None, "tag": None, "checks": ["deploy"], "assets": []}
        pending = {"name": "deploy", "status": "COMPLETED", "conclusion": "PENDING", "observedAt": "2026-08-12T08:00:00Z", "source": "status"}
        dispatched = {"name": "deploy", "status": "COMPLETED", "conclusion": "FAILURE", "completedAt": "2026-08-12T08:00:00Z",
                      "observedAt": "2026-08-12T08:00:00Z", "suite": 603, "source": "github-actions/7/repository_dispatch"}
        # What the helper before this change saved: the dispatch run's failed check in the key.
        state.write_text(json.dumps({
            "schemaVersion": 1, "kind": "checks-terminal", "identity": identity,
            "observation": {"head": "b111111111111111111111111111111111111111", "state": "OPEN", "merged": False, "mergedAt": None, "mergeCommit": None,
                            "checks": [dispatched, pending]},
            "digest": stable_digest({"head": "b111111111111111111111111111111111111111", "nonSuccess": ["deploy"], "terminal": False}),
            "expectedHead": {"seen": True, "since": None, "relation": "missing"},
            "updatedAt": "2026-08-12T08:06:00Z",
        }))
        status = {**self.deploy_status(state="PENDING")}
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [status, check("deploy", "COMPLETED", "FAILURE", app="github-actions",
                                                               event="repository_dispatch", suite_id=603, workflow=7)]))
        _, output = self.run_json(DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
                                  "--check", "deploy", "--state", str(state), "--deadline", self.short_deadline(), "--interval", "0.05")
        self.assertEqual(output["state"], "timed-out", output["reason"])

    def test_a_census_with_named_checks_lists_the_runs_once_per_observation(self) -> None:
        self.write_scenario(graphqlRateLimited=True, restCommit={"sha": self.MERGE},
                            restChecks={"check_runs": [{"name": "CI", "status": "completed", "conclusion": "success",
                                                        "app": {"slug": "github-actions"}, "check_suite": {"id": 601}}]},
                            census=[census(workflow_run(101, [workflow_job(1010, "job", run_id=101)], head=self.MERGE,
                                                        event="push", branch="main", workflow_id=9, check_suite_id=601))])
        _, output = self.commit_wait("--all-workflows", "--check", "CI", command="inspect")
        self.assertEqual(output["metrics"]["observations"], 1)
        listings = [entry for entry in self.rest_requests() if "/actions/runs?" in entry["args"][-1]]
        self.assertEqual(len(listings), 1, listings)

    def test_an_unnamed_untied_actions_check_holds_neither_a_merge_nor_a_named_wait(self) -> None:
        # GraphQL did not tie this Actions check to a workflow run, and the run listing has no run for its suite.
        untied = check("lint", "COMPLETED", "FAILURE", app="github-actions", suite_id=603)
        merged = pull("b111111111111111111111111111111111111111", [untied, self.deploy_status()], merged=True)
        self.write_scenario(pull=merged)
        _, output = self.run_json(DELIVERY, "inspect", "pr-merged", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111")
        self.assertEqual(output["state"], "satisfied", output["reason"])
        _, output = self.run_json(DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
                                  "--check", "deploy")
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertFalse([entry for entry in self.rest_requests() if "/actions/runs?" in entry["args"][-1]])
        # A named one is looked up, and waits while its suite has no listed run.
        _, output = self.run_json(DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
                                  "--check", "lint")
        self.assertIn("no workflow run is listed yet for check suite 603", output["reason"])

    def test_a_saved_untied_check_is_resolved_by_its_suite_before_the_wait_resumes(self) -> None:
        sys.path.insert(0, str(DELIVERY.parent))
        try:
            from kgr_github import stable_digest
        finally:
            sys.path.pop(0)
        state = self.directory / "untied.json"
        identity = {"repo": "owner/repo", "pr": 7, "head": "b111111111111111111111111111111111111111", "runId": None, "tag": None, "checks": ["deploy"], "assets": []}
        pending = {"name": "deploy", "status": "COMPLETED", "conclusion": "PENDING", "observedAt": "2026-08-12T08:00:00Z", "source": "status"}
        untied = {"name": "deploy", "status": "COMPLETED", "conclusion": "FAILURE", "completedAt": "2026-08-12T08:00:00Z",
                  "observedAt": "2026-08-12T08:00:00Z", "suite": 603, "source": "github-actions"}
        state.write_text(json.dumps({
            "schemaVersion": 1, "kind": "checks-terminal", "identity": identity,
            "observation": {"head": "b111111111111111111111111111111111111111", "state": "OPEN", "merged": False, "mergedAt": None, "mergeCommit": None,
                            "checks": [untied, pending]},
            "digest": stable_digest({"head": "b111111111111111111111111111111111111111", "nonSuccess": ["deploy"], "terminal": False}),
            "expectedHead": {"seen": True, "since": None, "relation": "missing"},
            "updatedAt": "2026-08-12T08:06:00Z",
        }))
        dispatch = workflow_run(103, [], event="repository_dispatch", workflow_id=7, check_suite_id=603, conclusion="failure")
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [self.deploy_status(state="PENDING"),
                                                 check("deploy", "COMPLETED", "FAILURE", app="github-actions", suite_id=603)]),
                            census=[census(dispatch)])
        _, output = self.run_json(DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7", "--head", "b111111111111111111111111111111111111111",
                                  "--check", "deploy", "--state", str(state), "--deadline", self.short_deadline(), "--interval", "0.05")
        self.assertEqual(output["state"], "timed-out", output["reason"])

    def test_pages_that_repeat_a_context_without_a_database_id_are_retried(self) -> None:
        deploy = self.deploy_status()
        repeated = {**check("build", "COMPLETED", "SUCCESS", app="other-app"), "databaseId": None}
        self.write_scenario(commitPages={
            "": {"contexts": {"nodes": [repeated, deploy, *[self.deploy_status(f"other-{n}") for n in range(98)]], "totalCount": 101,
                              "pageInfo": {"hasNextPage": True, "endCursor": "c1"}}},
            "c1": {"contexts": {"nodes": [repeated], "totalCount": 101, "pageInfo": {"hasNextPage": False}}},
        })
        result, output = self.commit_wait("--check", "deploy", command="inspect")
        self.assertEqual(result.returncode, 2, output["reason"])
        self.assertIn("twice or without an id", output["reason"])

    def test_help_names_each_kind_and_the_flags_it_needs(self) -> None:
        for args in ((), ("wait",), ("inspect",)):
            result = subprocess.run([sys.executable, str(DELIVERY), *args, "--help"], text=True, capture_output=True, timeout=PROCESS_GUARD)
            with self.subTest(args=args):
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertIn("without --pr, on the commit itself", result.stdout)
                self.assertIn("workflow-terminal  --run-id ID; --head SHA also checks the run's commit", result.stdout)

    def test_a_workflow_run_is_awaited_by_its_id_alone(self) -> None:
        self.write_scenario()
        result, output = self.run_json(
            DELIVERY, "wait", "workflow-terminal", "--repo", "owner/repo", "--run-id", "44",
            "--deadline", self.deadline(), "--interval", "0.01",
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "satisfied")
        _, output = self.run_json(DELIVERY, "inspect", "workflow-terminal", "--repo", "owner/repo", "--run-id", "44", "--head", "e444444444444444444444444444444444444444")
        self.assertEqual(output["state"], "invalidated")

    def rest_budget_wait(self, remaining: int, reset_in: float, seconds: float = STARTUP_ROOM, **scenario: object) -> dict:
        reset = int(datetime.now(timezone.utc).timestamp() + reset_in)
        running = {"id": 44, "head_sha": "b111111111111111111111111111111111111111", "status": "in_progress", "conclusion": None, "html_url": "https://example.invalid/run"}
        self.write_scenario(**{"workflow": running, "coreRemaining": remaining, "coreReset": reset, **scenario})
        self.counter.unlink(missing_ok=True)
        _, output = self.run_json(
            DELIVERY, "wait", "workflow-terminal", "--repo", "owner/repo", "--run-id", "44", "--head", "b111111111111111111111111111111111111111",
            "--deadline", (datetime.now(timezone.utc) + timedelta(seconds=seconds)).isoformat(), "--interval", "0.05",
            "--state", str(self.directory / f"budget-{remaining}.json"),
        )
        return output

    def test_a_wait_stops_spending_the_rest_budget_below_the_reserve(self) -> None:
        # Above the reserve the wait keeps reading until the run completes, from
        # the fake GitHub's ninth answer on.
        done = {"id": 44, "head_sha": "b111111111111111111111111111111111111111", "status": "completed", "conclusion": "success", "html_url": "https://example.invalid/run"}
        # The reset comes after the deadline, so a wait that held for it would time out.
        above = self.rest_budget_wait(4_900, reset_in=2 * WAIT_GUARD, seconds=WAIT_GUARD, workflowLater={"after": 8, "workflow": done})
        self.assertEqual(above["state"], "satisfied", above["reason"])
        self.assertGreater(above["metrics"]["observations"], 5)
        # Below the reserve kept for other work, the next observation would come
        # after the reset, past the deadline, so the wait ends without it.
        output = self.rest_budget_wait(900, reset_in=3600)
        self.assertEqual(output["state"], "timed-out")
        self.assertIn("REST budget held", output["reason"])
        self.assertEqual(output["metrics"]["observations"], 1)

    def test_a_census_reads_no_further_page_below_the_reserve(self) -> None:
        reset = int(datetime.now(timezone.utc).timestamp() + 3600)
        runs = census(workflow_run(101, matrix_jobs(1)), workflow_run(102, matrix_jobs(1, start=5, run_id=102), workflow_id=8))
        first, second = runs["runPages"][0]["workflow_runs"]
        runs["runPages"] = [{"total_count": 2, "workflow_runs": [first]}, {"total_count": 2, "workflow_runs": [second]}]
        self.write_scenario(census=[runs], coreRemaining=999, coreReset=reset)
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out")
        self.assertEqual(len(self.rest_requests()), 1)  # The first page told it 999 were left.

    def test_a_wait_spends_at_most_its_allowance_in_a_budget_window(self) -> None:
        sys.path.insert(0, str(DELIVERY.parent))
        from kgr_github import Gh, Metrics

        gh = Gh(Metrics(0.0))
        self.assertEqual(gh.pace(30, now=0), 30)  # Nothing known about the budget yet.
        now, remaining, spent = 0.0, 1_500, 0
        while now < 3_600:
            for _ in range(4):  # Four counted GETs an observation.
                remaining -= 1
                spent += 1
                gh.spent += 1
                gh.note_rate({"x-ratelimit-remaining": str(remaining), "x-ratelimit-reset": "3600"})
            now += gh.pace(30, now=now)
        # A quarter of the 500 above the reserve of 1,000, instead of spending
        # faster as the reset nears.
        self.assertLessEqual(spent, 125)
        self.assertGreater(spent, 100)
        self.assertEqual(gh.pace(30, now=3_601), 30)  # The budget has reset.

    def test_a_wait_honours_retry_after(self) -> None:
        sys.path.insert(0, str(DELIVERY.parent))
        from kgr_github import Gh, Metrics

        gh = Gh(Metrics(0.0))
        gh.note_rate({"retry-after": "120"})
        self.assertGreater(gh.pace(30), 110)

    def test_a_rate_limited_rest_read_retries_after_the_reset(self) -> None:
        reset = int((datetime.now(timezone.utc) + timedelta(hours=1)).timestamp())
        self.write_scenario(restRateLimited=True, coreReset=reset)
        _, output = self.run_json(
            DELIVERY, "wait", "workflow-terminal", "--repo", "owner/repo", "--run-id", "44", "--head", "b111111111111111111111111111111111111111",
            "--deadline", (datetime.now(timezone.utc) + timedelta(seconds=STARTUP_ROOM)).isoformat(), "--interval", "0.05",
        )
        self.assertEqual(output["state"], "timed-out")
        self.assertEqual(len(self.rest_requests()), 1)  # The reset falls after the deadline.

    def test_a_rate_limited_wait_recovers_once_the_budget_resets(self) -> None:
        reset = int(datetime.now(timezone.utc).timestamp() + STARTUP_ROOM) + 1
        self.write_scenario(restRateLimited=True, coreReset=reset)
        _, output = self.run_json(
            DELIVERY, "wait", "workflow-terminal", "--repo", "owner/repo", "--run-id", "44", "--head", "b111111111111111111111111111111111111111",
            "--deadline", (datetime.now(timezone.utc) + timedelta(seconds=WAIT_GUARD)).isoformat(), "--interval", "0.05",
        )
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(len(self.rest_requests()), 2)

    def test_a_retry_after_past_the_deadline_ends_the_wait_without_another_read(self) -> None:
        self.write_scenario(restSecondaryLimited=True)
        _, output = self.run_json(
            DELIVERY, "wait", "workflow-terminal", "--repo", "owner/repo", "--run-id", "44", "--head", "b111111111111111111111111111111111111111",
            "--deadline", (datetime.now(timezone.utc) + timedelta(seconds=STARTUP_ROOM)).isoformat(), "--interval", "30",
        )
        self.assertEqual(output["state"], "timed-out")
        self.assertIn("held the next observation until", output["reason"])
        self.assertEqual(len(self.rest_requests()), 1)

    def queued_gh(self, responses: list[dict]) -> "Any":
        """A Gh whose `gh` answers RESPONSES in order, as `gh api --include` prints them."""
        sys.path.insert(0, str(DELIVERY.parent))
        from kgr_github import Gh, Metrics

        queue = self.directory / "queue.json"
        queue.write_text(json.dumps(responses))
        script = self.directory / "queued" / "gh"
        script.parent.mkdir(exist_ok=True)
        script.write_text(QUEUED_GH)
        script.chmod(script.stat().st_mode | stat.S_IXUSR)
        patch = unittest.mock.patch.dict(os.environ, {
            "PATH": f"{script.parent}{os.pathsep}{os.environ['PATH']}", "QUEUED_GH": str(queue)})
        patch.start()
        self.addCleanup(patch.stop)
        return Gh(Metrics(time.monotonic()), reserve=1_000)

    def test_a_304_refreshes_the_budget_and_the_page_links(self) -> None:
        reset = str(int(time.time()) + 3600)
        rate = lambda left: {"X-Ratelimit-Remaining": str(left), "X-Ratelimit-Reset": reset}
        gh = self.queued_gh([
            {"status": 200, "headers": {"ETag": "one", "Link": '<https://api.github.com/x?page=2>; rel="next"', **rate(1_500)}, "body": [1]},
            {"status": 200, "headers": {"ETag": "two", **rate(1_499)}, "body": [2]},
            # The list shrank to one page, and other work spent the budget meanwhile.
            {"status": 304, "headers": {"Link": '<https://api.github.com/x?page=1>; rel="first"', **rate(999)}},
            {"status": 304, "headers": {}},
        ])
        self.assertEqual(gh.rest_pages("x"), [[1], [2]])
        self.assertEqual(gh.rest_pages("x"), [[1]])
        self.assertEqual(gh.metrics.not_modified, 1)
        self.assertEqual(gh.spent, 2)  # A 304 is not spent.
        self.assertIsNotNone(gh.not_before())
        with self.assertRaises(Exception) as raised:
            gh.rest_pages("x")  # Below the reserve, no read goes out.
        self.assertIn("under the 1000", str(raised.exception))
        self.assertEqual(len(json.loads((self.directory / "queue.json").read_text())), 1)

    def test_a_secondary_limit_without_a_retry_time_backs_off_a_minute(self) -> None:
        gh = self.queued_gh([{"status": 429, "headers": {}, "body": {"message": "Too Many Requests"}}])
        with self.assertRaises(Exception):
            gh.rest("x")
        self.assertGreater(gh.not_before() - time.time(), 55)
        self.assertGreater(gh.pace(30), 55)

    def test_a_resumed_wait_honours_the_hold_an_earlier_run_learned(self) -> None:
        state = str(self.directory / "held.json")
        command = [DELIVERY, "wait", "workflow-terminal", "--repo", "owner/repo", "--run-id", "44", "--head", "b111111111111111111111111111111111111111",
                   "--interval", "0.05", "--state", state, "--deadline"]
        self.write_scenario(restSecondaryLimited=True)
        # GitHub asks for 25 seconds, so a deadline that leaves room to start still falls inside the hold.
        _, first = self.run_json(*command, (datetime.now(timezone.utc) + timedelta(seconds=STARTUP_ROOM)).isoformat())
        self.assertIn("held the next observation until", first["reason"])
        self.write_scenario()  # GitHub would answer now, but asked for 25 seconds.
        _, second = self.run_json(*command, (datetime.now(timezone.utc) + timedelta(seconds=STARTUP_ROOM)).isoformat())
        self.assertEqual(second["state"], "timed-out")
        self.assertIn("held the next observation until", second["reason"])
        self.assertEqual(len(self.rest_requests()), 1)

    def test_a_smaller_budget_keeps_a_proportionate_reserve(self) -> None:
        sys.path.insert(0, str(DELIVERY.parent))
        from kgr_github import Gh, Metrics

        gh = Gh(Metrics(0.0), reserve=1_000)
        reset = str(int(time.time()) + 3600)
        # A GitHub Actions token's 1,000 an hour: a fifth of it is kept, so a wait can still read.
        gh.note_rate({"x-ratelimit-limit": "1000", "x-ratelimit-remaining": "999", "x-ratelimit-reset": reset})
        self.assertEqual(gh.kept(), 200)
        self.assertFalse(gh.below_reserve())
        gh.note_rate({"x-ratelimit-limit": "5000", "x-ratelimit-remaining": "999", "x-ratelimit-reset": reset})
        self.assertTrue(gh.below_reserve())

    @staticmethod
    def rest_holds(reset: float) -> tuple[tuple[str, dict[str, Any]], ...]:
        return (
            ("below-reserve", {"core": [500, reset], "limit": 5000, "window": {"reset": reset, "allowance": 100, "spent": 0}, "retryAt": None}),
            ("retry-after", {"core": None, "limit": None, "window": {}, "retryAt": reset}),
            ("exhausted-allowance", {"core": [2000, reset], "limit": 5000, "window": {"reset": reset, "allowance": 10, "spent": 10}, "retryAt": None}),
        )

    def test_graphql_only_waits_observe_on_schedule_while_rest_is_held(self) -> None:
        head = "b111111111111111111111111111111111111111"
        reset = time.time() + 3600
        cases = [
            (
                "pr-merged",
                {"repo": "owner/repo", "pr": 7, "head": head, "runId": None, "tag": None, "checks": [], "assets": []},
                {"pull": pull(head, [], merged=True, state="MERGED")},
                [DELIVERY, "wait", "pr-merged", "--repo", "owner/repo", "--pr", "7", "--head", head],
            ),
            (
                "checks-terminal",
                {"repo": "owner/repo", "pr": 7, "head": head, "runId": None, "tag": None, "checks": ["CI"], "assets": []},
                {"pull": pull(head, [check("CI", "COMPLETED", "SUCCESS")])},
                [DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7", "--head", head, "--check", "CI"],
            ),
            (
                "tag-target",
                {"repo": "owner/repo", "pr": None, "head": head, "runId": None, "tag": "v1.0.0", "checks": [], "assets": []},
                {"tag": {"ref": {"target": {"oid": head}}, "release": None}},
                [DELIVERY, "wait", "tag-target", "--repo", "owner/repo", "--tag", "v1.0.0", "--head", head],
            ),
            (
                "release-assets",
                {"repo": "owner/repo", "pr": None, "head": head, "runId": None, "tag": "v1.0.0", "checks": [], "assets": ["app.tar.gz"]},
                {"tag": {"ref": {"target": {"oid": head}}, "release": {"isDraft": False, "isPrerelease": False, "url": "https://example.invalid/r", "releaseAssets": {"nodes": [{"name": "app.tar.gz"}], "pageInfo": {"hasNextPage": False}}}}},
                [DELIVERY, "wait", "release-assets", "--repo", "owner/repo", "--tag", "v1.0.0", "--head", head, "--asset", "app.tar.gz"],
            ),
            (
                "review",
                {"repo": "owner/repo", "pr": 7, "head": head, "policyDigest": kgr_github.stable_digest(json.loads(self.policy.read_text()))},
                {"pull": pull(head, [check("CodeRabbit", "COMPLETED", "SUCCESS")])},
                [REVIEW, "wait", "--repo", "owner/repo", "--pr", "7", "--head", head, "--policy", str(self.policy)],
            ),
        ]
        for hold_name, held_limits in self.rest_holds(reset):
            for kind, identity, scenario, command in cases:
                with self.subTest(hold=hold_name, kind=kind):
                    self.counter.unlink(missing_ok=True)
                    self.counter.with_name("counter.log").unlink(missing_ok=True)
                    self.write_scenario(**scenario)
                    state = self.directory / f"held-{hold_name}-{kind}.json"
                    state.write_text(json.dumps({
                        "schemaVersion": 1, "kind": kind, "identity": identity,
                        "observation": {}, "digest": None, "githubLimits": held_limits,
                    }))
                    deadline = (datetime.now(timezone.utc) + timedelta(seconds=STARTUP_ROOM)).isoformat()
                    _, output = self.run_json(
                        *command, "--deadline", deadline, "--interval", "0.05", "--state", str(state),
                    )
                    self.assertEqual(output["state"], "satisfied", output["reason"])
                    self.assertEqual(len(self.rest_requests()), 0)

    def test_graphql_wait_recovers_while_rest_is_held_and_honours_hold_for_rest_fallback(self) -> None:
        head = "b111111111111111111111111111111111111111"
        # The retry-after hold names the time it ends; this one ends at .404000 seconds,
        # which a status-less error once read as GitHub answering 404 (#281).
        reset = int(time.time()) + 3600 + 0.404
        self.assertIn("404", kgr_github.timestamp(reset))
        fallback_cases = (
            (
                "pr-merged",
                {"repo": "owner/repo", "pr": 7, "head": head, "runId": None, "tag": None, "checks": [], "assets": []},
                {"pull": pull(head, [], merged=True, state="MERGED")},
                ["pr-merged", "--repo", "owner/repo", "--pr", "7", "--head", head],
            ),
            (
                "tag-target",
                {"repo": "owner/repo", "pr": None, "head": head, "runId": None, "tag": "v1.0.0", "checks": [], "assets": []},
                {"tag": {"ref": {"target": {"oid": head}}, "release": None}},
                ["tag-target", "--repo", "owner/repo", "--tag", "v1.0.0", "--head", head],
            ),
            (
                "release-assets",
                {"repo": "owner/repo", "pr": None, "head": head, "runId": None, "tag": "v1.0.0", "checks": [], "assets": ["app.tar.gz"]},
                {"tag": {"ref": {"target": {"oid": head}}, "release": {"isDraft": False, "isPrerelease": False, "url": "https://example.invalid/r", "releaseAssets": {"nodes": [{"name": "app.tar.gz"}], "pageInfo": {"hasNextPage": False}}}}},
                ["release-assets", "--repo", "owner/repo", "--tag", "v1.0.0", "--head", head, "--asset", "app.tar.gz"],
            ),
        )
        for label, limits in self.rest_holds(reset):
            for kind, identity, scenario, flags in fallback_cases:
                with self.subTest(hold=label, kind=kind):
                    self.counter.unlink(missing_ok=True)
                    self.counter.with_name("counter.log").unlink(missing_ok=True)
                    # First two GraphQL calls are rate-limited; REST fallback is held past the deadline;
                    # GraphQL recovers on attempt 3 before the deadline.
                    self.write_scenario(
                        **scenario,
                        graphqlRateLimited=True,
                        graphqlRateLimitedAttempts=2,
                    )
                    state = self.directory / f"fallback-{label}-{kind}.json"
                    state.write_text(json.dumps({
                        "schemaVersion": 1, "kind": kind, "identity": identity,
                        "observation": {}, "digest": None, "githubLimits": limits,
                    }))
                    deadline = (datetime.now(timezone.utc) + timedelta(seconds=STARTUP_ROOM)).isoformat()
                    _, output = self.run_json(
                        DELIVERY, "wait", *flags, "--deadline", deadline, "--interval", "0.05", "--state", str(state),
                    )
                    self.assertEqual(output["state"], "satisfied", output["reason"])
                    # Each held REST fallback is retried; none stands for a missing tag or release.
                    self.assertEqual(output["metrics"]["retries"], 2)
                    self.assertEqual(output["metrics"]["observations"], 1)
                    self.assertEqual(len(self.rest_requests()), 0)

    def test_lagging_head_recovers_via_graphql_while_rest_is_held(self) -> None:
        head = "b111111111111111111111111111111111111111"
        old = "a000000000000000000000000000000000000000"
        reset = time.time() + 3600
        identity = {"repo": "owner/repo", "pr": 7, "head": head, "runId": None, "tag": None, "checks": [], "assets": []}
        # Attempt 1 sees a lagging head and hits the REST hold in ExpectedHead.compare;
        # attempt 2 sees the expected merged head on GraphQL and succeeds with 0 REST requests.
        self.write_scenario(pullsByRequest=[pull(old, []), pull(head, [], merged=True, state="MERGED")])
        state = self.directory / "lagging-held.json"
        state.write_text(json.dumps({
            "schemaVersion": 1, "kind": "pr-merged", "identity": identity,
            "observation": {}, "digest": None, "githubLimits": self.rest_holds(reset)[0][1],
        }))
        deadline = (datetime.now(timezone.utc) + timedelta(seconds=STARTUP_ROOM)).isoformat()
        _, output = self.run_json(
            DELIVERY, "wait", "pr-merged", "--repo", "owner/repo", "--pr", "7", "--head", head,
            "--deadline", deadline, "--interval", "0.05", "--state", str(state),
        )
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual(len(self.rest_requests()), 0)

    def test_a_workflow_census_makes_no_request_after_its_deadline(self) -> None:
        runs = census(
            workflow_run(101, matrix_jobs(1)),
            workflow_run(102, matrix_jobs(1, start=5, run_id=102), workflow_id=8),
        )
        first, second = runs["runPages"][0]["workflow_runs"]
        runs["runPages"] = [
            {"total_count": 2, "workflow_runs": [first]},
            {"total_count": 2, "workflow_runs": [second]},
        ]
        # Page 1 finishes inside STARTUP_ROOM, page 2 outlasts it;
        # neither page 3 nor any /jobs request may start after the deadline.
        self.write_scenario(census=[runs], restRunsPageDelays=[0.2, STARTUP_ROOM + 6.0])
        deadline_epoch = time.time() + STARTUP_ROOM
        deadline = datetime.fromtimestamp(deadline_epoch, timezone.utc).isoformat()
        started = time.monotonic()
        _, output = self.census_wait(deadline=deadline)
        elapsed = time.monotonic() - started
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertLess(elapsed, STARTUP_ROOM + 4.0)
        rest_calls = self.rest_requests()
        self.assertTrue(all("/jobs" not in " ".join(entry["args"]) for entry in rest_calls))
        # No request was started after the deadline passed.
        self.assertTrue(all(entry["at"] <= deadline_epoch for entry in rest_calls))

    def test_rest_pages_stops_launching_pages_once_deadline_has_passed(self) -> None:
        gh = kgr_github.Gh(kgr_github.Metrics(time.monotonic()), timeout=30)
        clock = [100.0]
        calls: list[list[str]] = []

        def fake_run(command, **_kwargs):
            calls.append(command)
            # Page 1 finishes after the deadline has passed.
            clock[0] = 106.0
            return subprocess.CompletedProcess(
                command, 0,
                stdout='HTTP/2.0 200 OK\r\nLink: <https://api.github.com/x?page=2>; rel="next"\r\n\r\n[1]',
                stderr="",
            )

        with unittest.mock.patch.object(kgr_github.time, "time", side_effect=lambda: clock[0]), \
                unittest.mock.patch.object(kgr_github.subprocess, "run", side_effect=fake_run):
            with gh.observation(deadline=105.0, now=100.0):
                with self.assertRaises(kgr_github.WaitError):
                    gh.rest_pages("x")
        self.assertEqual(len(calls), 1)
        self.assertIsNone(gh.deadline)

    def test_wait_performs_final_read_at_deadline_when_not_cut_short(self) -> None:
        head = "b111111111111111111111111111111111111111"
        gh = kgr_github.Gh(kgr_github.Metrics(time.monotonic()))
        observations = [0]

        def observe() -> dict:
            observations[0] += 1
            return {"head": head, "merged": observations[0] >= 2}

        result = kgr_github.wait_for_transition(
            kind="pr-merged",
            identity={"repo": "example-org/app", "pr": 7, "head": head},
            observe=observe,
            classify=lambda value: ("satisfied", "merged") if value["merged"] else ("waiting", "open"),
            state_path=None,
            deadline=time.time() + 0.25,
            interval=10.0,
            metrics=gh.metrics,
            limits=gh,
        )
        self.assertEqual(result["state"], "satisfied", result["reason"])
        self.assertEqual(result["metrics"]["observations"], 2)

    def test_rekey_unbound_checkpoint_swallows_observation_deadline(self) -> None:
        import delivery_wait

        head = "b111111111111111111111111111111111111111"
        identity = {"repo": "example-org/app", "pr": 7, "head": head, "runId": None, "tag": None, "checks": ["CI"], "assets": []}
        state = self.directory / "rekey.json"
        original = {
            "schemaVersion": 1,
            "kind": "checks-terminal",
            "identity": identity,
            "observation": {
                "head": head,
                "checks": [{
                    "name": "CI",
                    "source": "github-actions",
                    "suite": 42,
                    "status": "COMPLETED",
                    "conclusion": "SUCCESS",
                }],
            },
            "digest": "old-digest",
        }
        state.write_text(json.dumps(original))
        gh = kgr_github.Gh(kgr_github.Metrics(time.monotonic()))
        raised: list[Exception] = []

        def suite_events() -> dict[int, str]:
            try:
                return {r.get("check_suite_id"): r.get("event") for r in delivery_wait.head_runs(gh, "example-org/app", head, 100)}
            except kgr_github._DeadlineReached as error:
                raised.append(error)
                raise

        with gh.observation(deadline=time.time() - 1.0):
            delivery_wait.rekey_unbound_checkpoint(
                state,
                identity,
                lambda _value: {"ok": True},
                suite_events,
            )
        self.assertEqual(len(raised), 1)
        self.assertEqual(json.loads(state.read_text())["digest"], "old-digest")

    def test_restarted_after_cancel_propagates_observation_deadline(self) -> None:
        import delivery_wait

        gh = kgr_github.Gh(kgr_github.Metrics(time.monotonic()))
        restarting = delivery_wait.RestartedWorkflows(gh, "example-org/app")
        with gh.observation(deadline=time.time() - 1.0):
            with self.assertRaises(kgr_github._DeadlineReached):
                delivery_wait.restarted_after_cancel(gh, "example-org/app")
            with self.assertRaises(kgr_github._DeadlineReached):
                restarting()
        # The cut-off read must not cache an empty set.
        self.assertIsNone(restarting.names)

    def test_graphql_primary_wait_paces_when_an_observation_spends_rest(self) -> None:
        gh = kgr_github.Gh(kgr_github.Metrics(time.monotonic()), reserve=1_000)
        now = 1_000.0
        reset = now + 3_600.0
        gh.core = (2_000, reset)
        gh.limit = 5_000
        gh.window = {"reset": reset, "allowance": 100.0, "spent": 10.0}
        # Zero REST spent in this observation -> keeps interval even when below reserve or retry_at is set.
        gh.retry_at = reset
        self.assertEqual(gh.pace(10.0, now=now, hold_on_exhaustion=False), 10.0)
        # Spending REST inside an observation stretches the interval to spread the allowance.
        gh.spent = 1
        paced = gh.pace(10.0, now=now, hold_on_exhaustion=False)
        self.assertGreater(paced, 10.0)
        self.assertLess(paced, 3_600.0)
        # Spending REST when allowance is exhausted does not stall GraphQL-primary waits until reset.
        gh.window["spent"] = 100.0
        gh.spent = 2
        self.assertEqual(gh.pace(10.0, now=now, hold_on_exhaustion=False), 10.0)

    def test_transient_stderr_markers_classify_transport_drops_without_catching_client_errors(self) -> None:
        transient_stderrs = [
            "unexpected end of JSON input",
            "stream error: stream ID 1; CANCEL; received from peer",
            'Post "https://api.github.com/graphql": http2: Transport: cannot retry err [stream error: stream ID 1; REFUSED_STREAM; received from peer] after Request.Body was written',
            'Post "https://api.github.com/graphql": http2: client connection lost',
            'Get "https://api.github.com/repos/example-org/app/actions/runs/1/jobs?filter=latest&per_page=100": unexpected EOF',
            'Post "https://api.github.com/graphql": EOF',
            'Post "https://api.github.com/graphql": dial tcp 20.26.156.210:443: connect: network is unreachable',
            'Post "https://api.github.com/graphql": read tcp: i/o timeout',
            'Post "https://api.github.com/graphql": net/http: TLS handshake timeout',
            'Get "https://api.github.com/": net/http: timeout awaiting response headers',
            'Post "https://api.github.com/graphql": context deadline exceeded (Client.Timeout exceeded while awaiting headers)',
            "error connecting to api.github.com\ncheck your internet connection or https://githubstatus.com",
            "gh: HTTP 408",
            "gh: 502 Bad Gateway",
            "gh: Something went wrong while executing your query on 2026-11-23T15:46:30Z.",
        ]
        for message in transient_stderrs:
            with self.subTest(stderr=message):
                completed = subprocess.CompletedProcess(["gh"], 1, stdout="", stderr=message)
                with self.assertRaises(kgr_github.TransientError):
                    kgr_github.Gh.fail(completed)

        # Permanent errors stay WaitError even with status=None (GraphQL / non-GET REST path),
        # including 4xx responses whose text contains a real transient marker.
        permanent_stderrs = [
            "gh: Bad credentials (HTTP 401)",
            "gh: Resource not accessible by integration (HTTP 403)",
            "gh: Not Found (HTTP 404)",
            "gh: Validation Failed (HTTP 422)",
            "gh: No ref named timeout-fix (HTTP 404)",
            "gh: Validation Failed: stream error: stream ID 3 (HTTP 422)",
            "gh: Not Found (HTTP 404)\nunexpected EOF",
            "gh: Forbidden: unexpected end of JSON input (HTTP 403)",
            "gh: HTTP 404: timed out",
            "unknown flag: --bogus",
            "Could not resolve to a Repository with the name 'example-org/timeout-svc'",
            "error connecting to ghe.example.invalid",
        ]
        for message in permanent_stderrs:
            with self.subTest(permanent=message):
                completed = subprocess.CompletedProcess(["gh"], 1, stdout="", stderr=message)
                with self.assertRaises(kgr_github.WaitError) as ctx:
                    kgr_github.Gh.fail(completed)
                self.assertNotIsInstance(ctx.exception, kgr_github.TransientError)

    def test_rest_status_codes_classify_transient_and_permanent_errors(self) -> None:
        # HTTP 408/502/503/504 from --include headers is transient even when stderr omits status text.
        for status in (408, 502, 503, 504):
            with self.subTest(status=status):
                gh = self.queued_gh([
                    {"status": status, "headers": {}, "body": {"message": "upstream drop"}, "stderr": "gh: upstream drop"},
                ])
                with self.assertRaises(kgr_github.TransientError):
                    gh.rest("x")

        # HTTP 403/404/422 through Gh.get stays permanent even if stderr mentions a transient phrase.
        for status, stderr in (
            (403, "gh: Resource not accessible: unexpected EOF"),
            (404, "gh: timed out branch not found"),
            (422, "gh: stream error: stream ID 1 rejected"),
        ):
            with self.subTest(status=status, stderr=stderr):
                gh = self.queued_gh([
                    {"status": status, "headers": {}, "body": {"message": stderr}, "stderr": stderr},
                ])
                with self.assertRaises(kgr_github.WaitError) as ctx:
                    gh.rest("x")
                self.assertNotIsInstance(ctx.exception, kgr_github.TransientError)

    def test_graphql_errors_classify_transient_backend_errors_only_on_decode_and_exit_one(self) -> None:
        # Direct decode and real `gh api graphql` exit-1 subprocess path both classify per error.
        transient_payloads = (
            {"errors": [{"message": "Something went wrong while executing your query."}]},
            {"errors": [{"message": "Query timed out while executing."}]},
        )
        permanent_payloads = (
            {"errors": [{"type": "NOT_FOUND", "message": "Could not resolve to a Ref with the name timeout-fix."}]},
            {"errors": [{"type": "NOT_FOUND", "message": "Ref timed out-branch was not found"}]},
            {"errors": [{"message": "Field 'bogus' doesn't exist on type 'Query'"}]},
            {"errors": [
                {"message": "Something went wrong while executing your query."},
                {"type": "NOT_FOUND", "message": "Could not resolve to a Ref."},
            ]},
        )
        for payload in transient_payloads:
            with self.subTest(decode_transient=payload):
                with self.assertRaises(kgr_github.TransientError):
                    kgr_github.Gh.decode(json.dumps(payload))
        for payload in permanent_payloads:
            with self.subTest(decode_permanent=payload):
                with self.assertRaises(kgr_github.WaitError) as ctx:
                    kgr_github.Gh.decode(json.dumps(payload))
                self.assertNotIsInstance(ctx.exception, kgr_github.TransientError)

        # Subprocess exit-1 path: `gh api graphql` prints JSON errors to stdout and messages to stderr,
        # while HTTP 5xx/429 statuses on stderr still take precedence over JSON `errors` bodies.
        for label, payload, stderr_text, expected_exc in (
            ("backend-only", transient_payloads[0], "gh: Something went wrong while executing your query.", kgr_github.TransientError),
            ("mixed-not-found-and-backend", permanent_payloads[3], "gh: Something went wrong while executing your query.", kgr_github.WaitError),
            ("http-502-with-json-errors", {"errors": [{"message": "Server Error"}]}, "gh: Server Error (HTTP 502)", kgr_github.TransientError),
            ("http-429-with-json-errors", {"errors": [{"message": "Too Many Requests"}]}, "gh: Too Many Requests (HTTP 429)", kgr_github.RateLimited),
        ):
            with self.subTest(subprocess_graphql=label):
                fake_dir = self.directory / f"gql-{label}"
                fake_dir.mkdir(exist_ok=True)
                script = fake_dir / "gh"
                script.write_text(
                    "#!/usr/bin/env python3\n"
                    "import sys\n"
                    f"print({json.dumps(payload)!r})\n"
                    f"print({stderr_text!r}, file=sys.stderr)\n"
                    "sys.exit(1)\n"
                )
                script.chmod(0o755)
                gh = kgr_github.Gh(kgr_github.Metrics(time.monotonic()))
                with unittest.mock.patch.dict(os.environ, {"PATH": f"{fake_dir}{os.pathsep}{os.environ['PATH']}"}):
                    with self.assertRaises(expected_exc) as ctx:
                        gh.graphql("query { viewer { login } }", {})
                    if expected_exc is kgr_github.WaitError:
                        self.assertNotIsInstance(ctx.exception, (kgr_github.TransientError, kgr_github.RateLimited))

    def test_wait_retries_each_transient_error_class_through_subprocess_and_recovers(self) -> None:
        # Subprocess retry coverage for HTTP 502 (empty stderr) and every Gh.run transport failure class.
        gh = self.queued_gh([
            {"status": 502, "headers": {}, "body": {"message": "proxy drop"}, "stderr": ""},
            {"status": 200, "headers": {}, "body": {"ok": True}},
        ])
        result = kgr_github.wait_for_transition(
            kind="workflow-terminal",
            identity={"repo": "example-org/app", "runId": 1},
            observe=lambda: gh.rest("x"),
            classify=lambda value: ("satisfied", "ok") if value.get("ok") else ("waiting", "pending"),
            state_path=None,
            deadline=time.time() + 5,
            interval=0.05,
            metrics=gh.metrics,
            limits=gh,
        )
        self.assertEqual(result["state"], "satisfied", result["reason"])
        self.assertEqual(result["metrics"]["retries"], 1)

        run_failures = (
            ("json-eof", "", "unexpected end of JSON input"),
            ("http2-cancel", "", "stream error: stream ID 1; CANCEL; received from peer"),
            ("http2-conn-lost", "", 'Post "https://api.github.com/graphql": http2: client connection lost'),
            ("unexpected-eof", "", 'Get "https://api.github.com/x": unexpected EOF'),
            ("network-unreachable", "", 'Post "https://api.github.com/graphql": dial tcp 20.26.156.210:443: connect: network is unreachable'),
            ("dns-footer", "", "error connecting to api.github.com\ncheck your internet connection or https://githubstatus.com"),
            ("graphql-backend", json.dumps({"errors": [{"message": "Something went wrong while executing your query."}]}), "gh: Something went wrong while executing your query."),
        )
        for label, stdout_text, stderr_text in run_failures:
            with self.subTest(transient_class=label):
                fake_dir = self.directory / f"retry-{label}"
                fake_dir.mkdir(exist_ok=True)
                counter_file = fake_dir / "count"
                script = fake_dir / "gh"
                script.write_text(
                    "#!/usr/bin/env python3\n"
                    "import os, pathlib, sys\n"
                    f"c = pathlib.Path({str(counter_file)!r})\n"
                    "n = int(c.read_text()) if c.exists() else 0\n"
                    "partial = c.with_name(f'{c.name}.{os.getpid()}.partial')\n"
                    "partial.write_text(str(n + 1))\n"
                    "os.replace(partial, c)\n"
                    "if n == 0:\n"
                    f"    if {stdout_text!r}: print({stdout_text!r})\n"
                    f"    print({stderr_text!r}, file=sys.stderr)\n"
                    "    sys.exit(1)\n"
                    'print(\'{"data":{"ok":true}}\')\n'
                )
                script.chmod(0o755)
                sub_gh = kgr_github.Gh(kgr_github.Metrics(time.monotonic()))
                with unittest.mock.patch.dict(os.environ, {"PATH": f"{fake_dir}{os.pathsep}{os.environ['PATH']}"}):
                    out = kgr_github.wait_for_transition(
                        kind="pr-merged",
                        identity={"repo": "example-org/app", "pr": 7},
                        observe=lambda: sub_gh.graphql("query { ok }", {}),
                        classify=lambda value: ("satisfied", "ok") if value.get("ok") else ("waiting", "pending"),
                        state_path=None,
                        deadline=time.time() + 5,
                        interval=0.05,
                        metrics=sub_gh.metrics,
                        limits=sub_gh,
                    )
                self.assertEqual(out["state"], "satisfied", f"{label}: {out['reason']}")
                self.assertEqual(out["metrics"]["retries"], 1, label)

    def test_all_workflows_reports_changed_for_a_conflicting_pull_request(self) -> None:
        head = "b111111111111111111111111111111111111111"
        passing_run = workflow_run(101, matrix_jobs(1), event="push")
        for label, extra, runs in (
            ("conflicting-with-passing-run", {"mergeable": "CONFLICTING", "mergeStateStatus": "DIRTY"}, [census(passing_run)]),
            ("dirty-only-with-passing-run", {"mergeable": "MERGEABLE", "mergeStateStatus": "DIRTY"}, [census(passing_run)]),
            ("conflicting-with-no-runs", {"mergeable": "CONFLICTING", "mergeStateStatus": "DIRTY"}, [census()]),
        ):
            with self.subTest(case=label):
                self.reset_census()
                self.write_scenario(pull={**pull(head, []), **extra}, census=runs)
                _, output = self.census_wait()
                self.assertEqual(output["state"], "changed", output["reason"])
                self.assertIn("merge conflict", output["reason"])
                _, inspected = self.run_json(
                    DELIVERY, "inspect", "checks-terminal", "--repo", "example-org/app",
                    "--pr", "7", "--head", head, "--all-workflows",
                )
                self.assertEqual(inspected["state"], "changed", inspected["reason"])
                self.assertIn("merge conflict", inspected["reason"])

    def test_all_workflows_waits_while_mergeability_is_unknown_and_succeeds_once_mergeable(self) -> None:
        head = "b111111111111111111111111111111111111111"
        passing_run = workflow_run(101, matrix_jobs(1), event="push")
        # Stays waiting while GitHub has not computed mergeability, even with a passing run.
        self.write_scenario(
            pull={**pull(head, []), "mergeable": "UNKNOWN", "mergeStateStatus": "UNKNOWN"},
            census=[census(passing_run)],
        )
        _, timed_out = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(timed_out["state"], "timed-out", timed_out["reason"])
        self.assertIn("has not computed the pull request's mergeability", timed_out["reason"])
        self.assertIn("close and reopen", timed_out["reason"])
        _, inspected = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", head, "--all-workflows",
        )
        self.assertEqual(inspected["state"], "waiting", inspected["reason"])
        self.assertIn("has not computed the pull request's mergeability", inspected["reason"])

        # Transitions UNKNOWN -> MERGEABLE -> confirms satisfied across two identical MERGEABLE snapshots.
        self.reset_census()
        self.counter.unlink(missing_ok=True)
        self.write_scenario(
            pullsByRequest=[
                {**pull(head, []), "mergeable": "UNKNOWN", "mergeStateStatus": "UNKNOWN"},
                {**pull(head, []), "mergeable": "MERGEABLE", "mergeStateStatus": "CLEAN"},
                {**pull(head, []), "mergeable": "MERGEABLE", "mergeStateStatus": "CLEAN"},
            ],
            census=[census(passing_run)],
        )
        _, satisfied = self.census_wait()
        self.assertEqual(satisfied["state"], "satisfied", satisfied["reason"])
        self.assertEqual(satisfied["metrics"]["observations"], 3)

    def test_merged_or_closed_pr_with_stale_or_unknown_mergeability_is_not_blocked(self) -> None:
        head = "b111111111111111111111111111111111111111"
        passing_run = workflow_run(101, matrix_jobs(1))
        for state, merged in (("MERGED", True), ("CLOSED", False)):
            for merge_label, merge_extra in (
                ("unknown", {"mergeable": "UNKNOWN", "mergeStateStatus": "UNKNOWN"}),
                ("conflicting-dirty", {"mergeable": "CONFLICTING", "mergeStateStatus": "DIRTY"}),
            ):
                with self.subTest(state=state, merge=merge_label):
                    self.reset_census()
                    self.write_scenario(
                        pull={**pull(head, [check("CI", "COMPLETED", "SUCCESS")], merged=merged, state=state), **merge_extra},
                        census=[census(passing_run)],
                    )
                    _, output = self.census_wait()
                    self.assertEqual(output["state"], "satisfied", output["reason"])
                    named = self.named_check_wait("CI", seconds=WAIT_GUARD)
                    self.assertEqual(named["state"], "satisfied", named["reason"])

    def test_mergeable_pr_with_non_dirty_merge_state_statuses_reaches_satisfied(self) -> None:
        head = "b111111111111111111111111111111111111111"
        passing_run = workflow_run(101, matrix_jobs(1))
        for merge_state in ("BEHIND", "BLOCKED", "UNSTABLE"):
            with self.subTest(mergeStateStatus=merge_state):
                self.reset_census()
                self.write_scenario(
                    pull={**pull(head, [check("CI", "COMPLETED", "SUCCESS")]), "mergeable": "MERGEABLE", "mergeStateStatus": merge_state},
                    census=[census(passing_run)],
                )
                _, output = self.census_wait()
                self.assertEqual(output["state"], "satisfied", output["reason"])
                named = self.named_check_wait("CI", seconds=WAIT_GUARD)
                self.assertEqual(named["state"], "satisfied", named["reason"])

        # Changing volatile mergeStateStatus (BLOCKED -> CLEAN) between identical censuses
        # must not reset the two-observation stability confirmation.
        self.reset_census()
        self.counter.unlink(missing_ok=True)
        self.write_scenario(
            pullsByRequest=[
                {**pull(head, []), "mergeable": "MERGEABLE", "mergeStateStatus": "BLOCKED"},
                {**pull(head, []), "mergeable": "MERGEABLE", "mergeStateStatus": "CLEAN"},
            ],
            census=[census(passing_run)],
        )
        _, confirmed = self.census_wait()
        self.assertEqual(confirmed["state"], "satisfied", confirmed["reason"])
        self.assertEqual(confirmed["metrics"]["observations"], 2)

    def test_named_checks_and_rest_fallback_block_conflicting_and_unknown_mergeability(self) -> None:
        import delivery_wait

        self.assertEqual(delivery_wait.rest_merge_state({}), (None, None))
        self.assertEqual(delivery_wait.rest_merge_state({"mergeable": None, "mergeable_state": ""}), ("UNKNOWN", None))
        self.assertEqual(delivery_wait.rest_merge_state({"mergeable": True, "mergeable_state": "clean"}), ("MERGEABLE", "CLEAN"))
        self.assertEqual(delivery_wait.rest_merge_state({"mergeable": False, "mergeable_state": "dirty"}), ("CONFLICTING", "DIRTY"))
        self.assertEqual(delivery_wait.rest_merge_state({"mergeable_state": "dirty"}), (None, "DIRTY"))

        head = "b111111111111111111111111111111111111111"
        # Named --check on a conflicting PR reports changed instead of satisfied.
        self.write_scenario(
            pull={**pull(head, [check("CI", "COMPLETED", "SUCCESS")]), "mergeable": "CONFLICTING", "mergeStateStatus": "DIRTY"},
        )
        output = self.named_check_wait("CI", seconds=WAIT_GUARD)
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("merge conflict", output["reason"])

        # Named --check on a PR with UNKNOWN mergeability stays waiting.
        self.write_scenario(
            pull={**pull(head, [check("CI", "COMPLETED", "SUCCESS")]), "mergeable": "UNKNOWN", "mergeStateStatus": "UNKNOWN"},
        )
        output = self.named_check_wait("CI")
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertIn("has not computed the pull request's mergeability", output["reason"])

        # REST fallback (through pr_snapshot for both --all-workflows and named --check)
        # isolates mergeable and mergeable_state independently so neither field masks the other.
        rest_checks = {"check_runs": [{"name": "CI", "status": "completed", "conclusion": "success"}]}
        for label, mergeable_val, mergeable_state, expected_state, expected_text in (
            ("rest-mergeable-false-only", False, "clean", "changed", "merge conflict"),
            ("rest-state-dirty-only", True, "dirty", "changed", "merge conflict"),
            ("rest-mergeable-null-only", None, "clean", "timed-out", "has not computed the pull request's mergeability"),
        ):
            with self.subTest(case=label):
                self.reset_census()
                self.counter.unlink(missing_ok=True)
                self.write_scenario(
                    graphqlRateLimited=True,
                    restPull={
                        "head": {"sha": head}, "state": "open", "merged": False, "merged_at": None,
                        "merge_commit_sha": None, "mergeable": mergeable_val, "mergeable_state": mergeable_state,
                    },
                    restChecks=rest_checks,
                    census=[census(workflow_run(101, matrix_jobs(1), event="push"))],
                )
                deadline = self.deadline() if expected_state == "changed" else self.short_deadline()
                _, output = self.census_wait(deadline=deadline)
                self.assertEqual(output["state"], expected_state, output["reason"])
                self.assertIn(expected_text, output["reason"])
                self.assertGreaterEqual(output["metrics"]["rateLimitFallbacks"], 1)

                self.counter.unlink(missing_ok=True)
                named = self.named_check_wait("CI", seconds=WAIT_GUARD if expected_state == "changed" else -1)
                self.assertEqual(named["state"], expected_state, named["reason"])
                self.assertIn(expected_text, named["reason"])
                self.assertGreaterEqual(named["metrics"]["rateLimitFallbacks"], 1)

    def test_emit_front_loads_state_and_reason_ahead_of_large_observations(self) -> None:
        large_obs = {
            "runs": [{"id": i, "name": f"job-{i}", "jobs": ({"name": "step", "id": i * 10},)} for i in range(250)],
        }
        envelope = kgr_github.result_envelope(
            "checks-terminal",
            "satisfied",
            {"repo": "example-org/app", "pr": 7},
            large_obs,
            kgr_github.Metrics(time.monotonic()),
            "all 250 workflow runs succeeded",
        )
        buf = io.StringIO()
        with unittest.mock.patch("sys.stdout", buf):
            kgr_github.emit(envelope, as_json=True)
        raw = buf.getvalue().strip()
        self.assertGreater(len(raw), 10_000)
        self.assertTrue(raw.startswith('{"state":"satisfied","reason":"all 250 workflow runs succeeded",'), raw[:200])
        self.assertLess(raw.index('"state"'), raw.index('"observation"'))
        self.assertLess(raw.index('"reason"'), raw.index('"observation"'))
        parsed = json.loads(raw)
        self.assertEqual(
            list(parsed.keys()),
            ["state", "reason", "kind", "timestamp", "schemaVersion", "identity", "metrics", "observation"],
        )
        # Nested dicts (including inside tuples) stay deterministically sorted.
        self.assertEqual(list(parsed["identity"].keys()), ["pr", "repo"])
        self.assertEqual(list(parsed["observation"]["runs"][0]["jobs"][0].keys()), ["id", "name"])

        plain = io.StringIO()
        with unittest.mock.patch("sys.stdout", plain):
            kgr_github.emit(envelope, as_json=False)
        self.assertEqual(plain.getvalue(), "satisfied: all 250 workflow runs succeeded\n")

    def test_a_paced_wait_stops_promptly_when_asked(self) -> None:
        reset = int(datetime.now(timezone.utc).timestamp() + 3600)
        running = {"id": 44, "head_sha": "b111111111111111111111111111111111111111", "status": "in_progress", "conclusion": None, "html_url": "https://example.invalid/run"}
        # 1,004 left: the allowance is under one read, so the next observation waits for
        # the reset an hour away, inside the deadline; only a prompt stop ends the wait
        # before the process limit.
        self.write_scenario(workflow=running, coreRemaining=1_004, coreReset=reset)
        process = subprocess.Popen(
            [sys.executable, str(DELIVERY), "wait", "workflow-terminal", "--repo", "owner/repo", "--run-id", "44",
             "--head", "b111111111111111111111111111111111111111", "--deadline", (datetime.now(timezone.utc) + timedelta(hours=2)).isoformat(),
             "--interval", "0.05", "--json"],
            cwd=self.directory, env=self.environment, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
        )
        log = self.counter.with_name("counter.log")
        end = time.monotonic() + WAIT_GUARD
        while not log.exists() and time.monotonic() < end:
            time.sleep(0.05)
        # Once the helper has asked GitHub, its signal handlers are in place.
        process.terminate()
        stdout, _ = process.communicate(timeout=PROCESS_GUARD)
        self.assertEqual(json.loads(stdout)["state"], "cancelled")

    def test_checks_terminal_without_a_selector_names_all_workflows(self) -> None:
        self.write_scenario()
        result, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--deadline", self.deadline(), "--interval", "0.01",
        )
        self.assertEqual(result.returncode, 2)
        self.assertEqual(output["state"], "operational-error")
        self.assertIn("--all-workflows", output["reason"])
        self.assertIn("--check", output["reason"])
        self.assertEqual(output["metrics"]["apiRequests"], 0)

    def test_all_workflows_is_not_satisfied_by_the_jobs_visible_so_far(self) -> None:
        # GocciaScript#1287: 4 checks were visible while 35 more were pending.
        partial = census(workflow_run(101, matrix_jobs(4), status="in_progress", conclusion=None))
        self.write_scenario(census=[partial])
        _, inspected = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--all-workflows",
        )
        self.assertEqual(inspected["state"], "waiting")
        # The census sequence, not a wall-clock deadline, bounds the wait: a
        # short deadline can pass before the first observation completes.
        self.reset_census()
        complete = census(workflow_run(101, matrix_jobs(39)))
        self.write_scenario(census=[partial, partial, complete])
        _, waited = self.census_wait()
        self.assertEqual(waited["state"], "satisfied")
        self.assertEqual(len(waited["observation"]["runs"][0]["jobs"]), 39)
        # Two identical partial observations, then two complete ones: a stable
        # partial census never satisfies the wait.
        self.assertEqual(waited["metrics"]["observations"], 4)

    def test_all_workflows_waits_for_jobs_that_spawn_later(self) -> None:
        self.write_scenario(census=[
            census(workflow_run(101, matrix_jobs(4), status="in_progress", conclusion=None)),
            census(workflow_run(101, matrix_jobs(4) + matrix_jobs(35, "queued", None, start=4), status="in_progress", conclusion=None)),
            census(workflow_run(101, matrix_jobs(39))),
        ])
        result, output = self.census_wait()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(len(output["observation"]["runs"][0]["jobs"]), 39)
        # Two identical all-success observations follow the two pending ones.
        self.assertEqual(output["metrics"]["observations"], 4)

    def silent_pull(self, mergeable: str = "UNKNOWN", fork: bool = False, **scenario: object) -> None:
        """A pull request head with no workflow run, as GitHub left a layer `gh stack link` opened."""
        head = pull("b111111111111111111111111111111111111111", [])
        head.update(mergeable=mergeable, headRefName="layer-4", isCrossRepository=fork)
        workflow = lambda id, name, state="active": {"id": id, "name": name, "path": f".github/workflows/{name}", "state": state}
        values = dict(
            pull=head,
            workflows=[workflow(1, "ci.yml"), workflow(2, "runtime.yml"), workflow(3, "bench.yml"),
                       workflow(4, "old.yml", "disabled_manually"), workflow(5, "deploy.yml"), workflow(6, "target.yml"),
                       # Deleted, but GitHub still lists it as active: no file at the head.
                       workflow(7, "gone.yml"), workflow(8, "release.yml"), workflow(9, "ship.yml"), workflow(10, "docs.yml")],
            workflowFiles={
                ".github/workflows/ci.yml": "on:\n  pull_request:\n  workflow_dispatch:\n",
                # Quoted event names are as valid as bare ones.
                ".github/workflows/runtime.yml": "on: ['pull_request', \"workflow_dispatch\"]\n",
                # Named only in a condition and a comment, which start nothing.
                ".github/workflows/bench.yml": "on: pull_request  # not workflow_dispatch\njobs:\n  b:\n    if: github.event_name == 'workflow_dispatch'\n",
                ".github/workflows/old.yml": "on: [pull_request, workflow_dispatch]\n",
                # Not run for pull requests, so never dispatched on one's branch.
                ".github/workflows/deploy.yml": "on:\n  push:\n    branches: [main]\n  workflow_dispatch:\n",
                ".github/workflows/target.yml": "on: [pull_request_target, workflow_dispatch]\n",
                # An input or a path filter that names an event is no event.
                ".github/workflows/ship.yml": "on:\n  push:\n    branches: [main]\n  workflow_dispatch:\n    inputs:\n      pull_request:\n        type: string\n",
                ".github/workflows/docs.yml": "on:\n  pull_request:\n    paths: ['workflow_dispatch/**']\n",
                # Names pull_request only outside its `on:` block, so it never runs for one.
                ".github/workflows/release.yml": ("on:\n  push:\n    tags: ['v*']\n  workflow_dispatch:\njobs:\n  pull_request_notes:\n"
                                                  "    name: pull_request release\n    if: github.event_name != 'pull_request'\n"
                                                  "    env:\n      KIND: ${{ github.event_name == 'pull_request' }}\n"),
            },
            restPull={"head": {"sha": "b111111111111111111111111111111111111111", "ref": "layer-4", "repo": {"id": 2 if fork else 1}},
                      "base": {"repo": {"id": 1}}, "mergeable": None, "merged": False, "merged_at": None, "merge_commit_sha": None},
        )
        self.write_scenario(**{**values, **scenario})

    def silent_since(self, state: Path, minutes: float) -> None:
        """Move the checkpoint's start of the head's silence MINUTES back."""
        checkpoint = json.loads(state.read_text())
        since = datetime.now(timezone.utc) - timedelta(minutes=minutes)
        checkpoint["silentHead"]["since"] = since.isoformat().replace("+00:00", "Z")
        state.write_text(json.dumps(checkpoint))

    def test_a_head_with_no_run_and_unknown_mergeability_stalls_after_the_grace(self) -> None:
        self.silent_pull()
        state = self.directory / "silent.json"
        _, output = self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertEqual(output["observation"]["noRuns"]["mergeable"], "UNKNOWN")
        self.assertNotIn("dispatch", output["observation"]["noRuns"])
        self.assertIsNotNone(json.loads(state.read_text())["silentHead"]["since"])
        # Ten minutes with no run, not even a queued one, is not a slow runner.
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        self.assertEqual(output["observation"]["noRuns"]["dispatch"], {
            "branch": "layer-4", "candidates": ["ci.yml", "runtime.yml"], "notDispatchable": ["bench.yml", "docs.yml"], "unread": [], "fork": False,
            "onClose": [], "onCloseUnknown": [],
        })
        self.assertIn("no workflow runs when it closes", output["reason"])
        self.assertIn("has not computed the pull request's mergeability", output["reason"])
        self.assertIn("take workflow_dispatch are ci.yml, runtime.yml", output["reason"])
        self.assertIn("`gh workflow run FILE --repo owner/repo --ref layer-4`", output["reason"])
        self.assertIn("a dispatch can do more than a pull request run", output["reason"])
        self.assertIn("close and reopen the pull request (`gh pr close <number> --repo owner/repo`", output["reason"])
        self.assertIn("gives an early signal only", output["reason"])
        self.assertIn("does not evaluate a dispatched run's checks for a pull request's required status checks", output["reason"])
        self.assertIn("pull request workflows without workflow_dispatch: bench.yml, docs.yml", output["reason"])
        self.assertIn("a dispatched run whose jobs all skipped is no evidence", output["reason"])
        self.assertNotIn("deploy.yml", output["reason"])
        _, inspected = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--all-workflows",
        )
        self.assertEqual(inspected["state"], "waiting")
        self.assertIn("has not computed the pull request's mergeability", inspected["reason"])
        # An inspection keeps no checkpoint, so it does not claim to know since when.
        self.assertNotIn(" since ", inspected["reason"])
        self.assertNotIn("since", inspected["observation"]["noRuns"])

    def test_a_stall_names_the_workflows_closing_the_pull_request_would_start(self) -> None:
        workflow = lambda id, name: {"id": id, "name": name, "path": f".github/workflows/{name}", "state": "active"}
        self.silent_pull(
            workflows=[workflow(1, "ci.yml"), workflow(2, "preview-cleanup.yml"), workflow(3, "label.yml")],
            workflowFiles={
                ".github/workflows/ci.yml": "on:\n  pull_request:\n  workflow_dispatch:\n",
                ".github/workflows/preview-cleanup.yml": "on:\n  pull_request:\n    types: [closed]\n  workflow_dispatch:\n",
                # pull_request_target runs on a close too, from the base branch's file.
                ".github/workflows/label.yml": "on:\n  pull_request_target:\n    types:\n      - opened\n      - closed\n",
            },
        )
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        dispatch = output["observation"]["noRuns"]["dispatch"]
        self.assertEqual(dispatch["onClose"], ["preview-cleanup.yml", "label.yml"])
        # A workflow that runs on pull_request only when one closes is no pull request workflow to start by hand.
        self.assertEqual((dispatch["candidates"], dispatch["notDispatchable"]), (["ci.yml"], []))
        self.assertIn("closing the pull request would also start preview-cleanup.yml, label.yml", output["reason"])
        self.assertIn("push a new commit through the publication path instead", output["reason"])
        self.assertIn("which sends synchronize", output["reason"])
        self.assertNotIn("no workflow runs when it closes", output["reason"])

    def test_a_close_only_workflow_run_the_reopen_cancelled_is_not_counted(self) -> None:
        ci = workflow_run(101, matrix_jobs(2), path=".github/workflows/ci.yml")
        cleanup = workflow_run(102, [workflow_job(1021, "delete previews", conclusion="cancelled", run_id=102)],
                               conclusion="cancelled", name="Preview cleanup", workflow_id=12, check_suite_id=1202,
                               path=".github/workflows/preview-cleanup.yml")
        files = {".github/workflows/ci.yml": "on: [push, pull_request]\n",
                 ".github/workflows/preview-cleanup.yml": "on:\n  pull_request:\n    types: [closed]\n"}
        self.write_scenario(workflowFiles=files, census=[census(ci, cleanup)])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual([run["id"] for run in output["observation"]["runs"]], [101])
        self.assertEqual([(run["id"], run.get("closeEvent")) for run in output["observation"]["unboundRuns"]], [(102, True)])
        self.assertIn("runs of workflows that run only when a pull request closes, Preview cleanup, were not counted",
                      output["reason"])
        # A workflow that also runs for other pull request activity says something about the change: its cancel counts.
        self.reset_census()
        files[".github/workflows/preview-cleanup.yml"] = "on:\n  pull_request:\n    types: [opened, closed]\n"
        self.write_scenario(workflowFiles=files, census=[census(ci, cleanup)])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("Preview cleanup", output["reason"])

    def test_a_close_only_workflow_run_counts_for_nothing_whatever_its_state(self) -> None:
        ci = workflow_run(101, matrix_jobs(2), path=".github/workflows/ci.yml")
        files = {".github/workflows/ci.yml": "on: [push, pull_request]\n",
                 ".github/workflows/preview-cleanup.yml": "on:\n  pull_request:\n    types: [closed]\n"}
        for status, conclusion in (("completed", "success"), ("in_progress", None)):
            self.reset_census()
            cleanup = workflow_run(102, [workflow_job(1021, "delete previews", status=status, conclusion=conclusion,
                                                      run_id=102)],
                                   status=status, conclusion=conclusion, name="Preview cleanup", workflow_id=12,
                                   check_suite_id=1202, path=".github/workflows/preview-cleanup.yml")
            self.write_scenario(workflowFiles=files, census=[census(ci, cleanup)])
            _, output = self.census_wait()
            self.assertEqual(output["state"], "satisfied", (status, output["reason"]))
            self.assertEqual([run["id"] for run in output["observation"]["unboundRuns"]], [102])

    def test_a_pull_request_target_run_counts_since_the_base_branch_file_ran(self) -> None:
        # GitHub runs pull_request_target from the base branch's file, which the head cannot narrow to closed.
        ci = workflow_run(101, matrix_jobs(2), path=".github/workflows/ci.yml")
        label = workflow_run(103, [workflow_job(1031, "label", conclusion="cancelled", run_id=103)],
                             conclusion="cancelled", name="Label", workflow_id=13, check_suite_id=1303,
                             event="pull_request_target", path=".github/workflows/label.yml")
        files = {".github/workflows/ci.yml": "on: [push, pull_request]\n",
                 ".github/workflows/label.yml": "on:\n  pull_request_target:\n    types: [closed]\n"}
        self.write_scenario(workflowFiles=files, census=[census(ci, label)])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("Label", output["reason"])

    def test_event_types_reads_only_the_forms_it_can_tell_apart(self) -> None:
        sys.path.insert(0, str(DELIVERY.parent))
        from delivery_wait import DEFAULT_PULL_REQUEST_TYPES, event_types
        default = set(DEFAULT_PULL_REQUEST_TYPES)
        cases = {
            "on: pull_request\n": default,
            "on: [push, pull_request]\n": default,
            "on:\n  - push\n  - pull_request\n": default,
            "on:\n  push:\n": set(),
            "on:\n  pull_request:\n": default,
            "on:\n  pull_request:\n    branches: [main]\n": default,
            "on:\n  pull_request:\n    types: [closed]\n": {"closed"},
            "on:\n  pull_request:\n    types: ['closed']  # cleanup\n": {"closed"},
            "on:\n  pull_request:\n    types:\n      - closed\n": {"closed"},
            "on:\n  pull_request:\n    types:\n      - opened\n      - closed\n": {"opened", "closed"},
            "on:\n  pull_request: {types: [closed]}\n": {"closed"},
            "on:\n  pull_request_target:\n    types: [closed]\n": set(),
            # A flow collection continued on the next line is not read: it could hold any type.
            "on:\n  pull_request: {types: [closed,\n    opened]}\n": None,
            "on:\n  pull_request: {branches: [main],\n    types: [closed]}\n": None,
            "on:\n  pull_request:\n    types: [closed,\n      opened]\n": None,
            "on: {pull_request: {types: [closed]}}\n": None,
            # A list item whose value is on the next line, or a comment, could be any type.
            "on:\n  pull_request:\n    types:\n      - closed\n      -\n        opened\n": None,
            "on:\n  pull_request:\n    types:\n      - closed\n      - # opened\n": None,
            # A quoted value that holds more than a type, an anchor, an alias or a merge key could be anything.
            "on:\n  pull_request: {paths: ['docs/types: closed']}\n": None,
            "on:\n  pull_request:\n    types: &t [closed]\n": None,
            "on:\n  pull_request: &p\n    types: [closed]\n": None,
            "on:\n  pull_request:\n    <<: *base\n    types: [closed]\n": None,
            "on:\n  pull_request:\n    types: >-\n      closed\n": None,
            # A flow list or scalar on the next line is not read either.
            "on:\n  pull_request:\n    types:\n      [closed, opened]\n": None,
            "on:\n  pull_request:\n    types: closed\n": {"closed"},
            "on:\n  pull_request:\n    types:\n    - closed\n    - opened\n": {"closed", "opened"},
        }
        for text, expected in cases.items():
            self.assertEqual(event_types(text, "pull_request"), expected, text)
        self.assertEqual(event_types("on:\n  pull_request_target:\n    types: [closed]\n", "pull_request_target"),
                         {"closed"})

    def test_a_stall_names_the_workflows_whose_close_types_it_cannot_read(self) -> None:
        workflow = lambda id, name: {"id": id, "name": name, "path": f".github/workflows/{name}", "state": "active"}
        self.silent_pull(
            workflows=[workflow(1, "ci.yml"), workflow(2, "flow.yml")],
            workflowFiles={".github/workflows/ci.yml": "on:\n  pull_request:\n  workflow_dispatch:\n",
                           ".github/workflows/flow.yml": "on: {pull_request: {types: [closed]}}\n"},
        )
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        dispatch = output["observation"]["noRuns"]["dispatch"]
        self.assertEqual((dispatch["onClose"], dispatch["onCloseUnknown"], dispatch["unread"]), ([], ["flow.yml"], []))
        self.assertIn("whether flow.yml run when it closes could not be read from their files", output["reason"])
        self.assertNotIn("no workflow runs when it closes", output["reason"])
        # With a file it could not read as well, the reason still names the ones whose close types it could not tell.
        self.reset_census()
        self.silent_pull(
            workflows=[workflow(1, "ci.yml"), workflow(2, "flow.yml"), workflow(3, "locked.yml")],
            workflowFiles={".github/workflows/ci.yml": "on:\n  pull_request:\n  workflow_dispatch:\n",
                           ".github/workflows/flow.yml": "on: {pull_request: {types: [closed]}}\n"},
            forbiddenFiles=[".github/workflows/locked.yml"],
        )
        state = self.directory / "silent-locked.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        self.assertIn("whether flow.yml run when it closes could not be read from their files", output["reason"])
        self.assertIn("may also run when it closes", output["reason"])

    def test_a_run_counts_when_the_merge_refs_workflow_runs_for_more_than_closing(self) -> None:
        # GitHub runs pull_request from the merge ref's file: a base that widened the types decides, not the head.
        ci = workflow_run(101, matrix_jobs(2), path=".github/workflows/ci.yml")
        cleanup = workflow_run(102, [workflow_job(1021, "delete previews", conclusion="failure", run_id=102)],
                               conclusion="failure", name="Preview cleanup", workflow_id=12, check_suite_id=1202,
                               path=".github/workflows/preview-cleanup.yml")
        head = {".github/workflows/ci.yml": "on: [push, pull_request]\n",
                ".github/workflows/preview-cleanup.yml": "on:\n  pull_request:\n    types: [closed]\n"}
        merged = {**head, ".github/workflows/preview-cleanup.yml": "on:\n  pull_request:\n    types: [closed, synchronize]\n"}
        self.write_scenario(workflowFiles=head, workflowDirs={"refs/pull/7/merge": merged}, census=[census(ci, cleanup)])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("Preview cleanup", output["reason"])

    def test_a_run_whose_workflow_file_cannot_be_read_counts(self) -> None:
        ci = workflow_run(101, matrix_jobs(2), path=".github/workflows/ci.yml")
        cleanup = workflow_run(102, [workflow_job(1021, "delete previews", conclusion="cancelled", run_id=102)],
                               conclusion="cancelled", name="Preview cleanup", workflow_id=12, check_suite_id=1202,
                               path=".github/workflows/preview-cleanup.yml")
        self.write_scenario(workflowFiles={".github/workflows/ci.yml": "on: [push, pull_request]\n"},
                            forbiddenFiles=[".github/workflows/preview-cleanup.yml"], census=[census(ci, cleanup)])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("Preview cleanup", output["reason"])

    def test_a_close_only_run_leaves_the_head_silent(self) -> None:
        # After a close and reopen that again started no CI, the cleanup run alone does not end the silence.
        cleanup = workflow_run(102, [workflow_job(1021, "delete previews", run_id=102)], name="Preview cleanup",
                               workflow_id=12, check_suite_id=1202, path=".github/workflows/preview-cleanup.yml")
        workflow = lambda id, name: {"id": id, "name": name, "path": f".github/workflows/{name}", "state": "active"}
        self.silent_pull(
            census=[census(cleanup)],
            workflows=[workflow(1, "ci.yml"), workflow(2, "preview-cleanup.yml")],
            workflowFiles={".github/workflows/ci.yml": "on:\n  pull_request:\n  workflow_dispatch:\n",
                           ".github/workflows/preview-cleanup.yml": "on:\n  pull_request:\n    types: [closed]\n"},
        )
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        self.assertEqual(output["observation"]["noRuns"]["dispatch"]["onClose"], ["preview-cleanup.yml"])

    def test_a_wait_resumed_right_after_a_stall_gives_the_dispatched_runs_time(self) -> None:
        self.silent_pull()
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        # Waiting again, at once or after reading the candidates for a while, is
        # no new stall before GitHub has had time to create the reopened pull request's runs.
        _, again = self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.assertEqual(again["state"], "timed-out", again["reason"])
        checkpoint = json.loads(state.read_text())
        checkpoint["silentHead"]["stalledAt"] = (datetime.now(timezone.utc) - timedelta(minutes=10)).isoformat().replace("+00:00", "Z")
        state.write_text(json.dumps(checkpoint))
        _, later = self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.assertEqual(later["state"], "timed-out", later["reason"])

    def test_the_grace_periods_are_the_ten_and_two_minutes_the_docs_name(self) -> None:
        sys.path.insert(0, str(DELIVERY.parent))
        from delivery_wait import NO_CHECKS_GRACE, NO_RUNS_GRACE, RESUMED_GRACE
        self.assertEqual((NO_RUNS_GRACE, RESUMED_GRACE, NO_CHECKS_GRACE), (600, 120, 120))

    def test_a_resumed_stall_needs_two_minutes_of_silence_from_the_resume(self) -> None:
        sys.path.insert(0, str(DELIVERY.parent))
        from delivery_wait import RESUMED_GRACE, SilentHead
        now = [time.time()]
        stamp = lambda minutes: (datetime.now(timezone.utc) - timedelta(minutes=minutes)).isoformat().replace("+00:00", "Z")
        silent = SilentHead(clock=lambda: now[0])
        # Silent for half an hour, a stall reported twenty minutes ago, and resumed now.
        silent.restore({"since": stamp(30), "stalledAt": stamp(20)})
        self.assertFalse(silent.ended())
        now[0] += RESUMED_GRACE - 1
        self.assertFalse(silent.ended())
        now[0] += 1
        self.assertTrue(silent.ended())

    def test_a_workflow_file_that_cannot_be_read_is_named_not_dropped(self) -> None:
        self.silent_pull(forbiddenFiles=[".github/workflows/runtime.yml"], largeFiles=[".github/workflows/bench.yml"])
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        self.assertEqual(output["observation"]["noRuns"]["dispatch"]["unread"], ["runtime.yml", "bench.yml"])
        self.assertIn("could not be read, so whether they run for pull requests is unknown: runtime.yml, bench.yml", output["reason"])
        self.assertIn("a workflow file that could not be read, named below, may also run when it closes", output["reason"])
        self.assertNotIn("no workflow runs when it closes", output["reason"])

    def test_a_failed_read_of_a_workflow_file_retries_instead_of_shortening_the_list(self) -> None:
        # runtime.yml is read only for the stall's dispatch candidates.
        self.silent_pull(contentsTransientOnce=".github/workflows/runtime.yml")
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        self.assertGreaterEqual(output["metrics"]["retries"], 1)
        self.assertEqual(output["observation"]["noRuns"]["dispatch"]["candidates"], ["ci.yml", "runtime.yml"])
        self.assertEqual(output["observation"]["noRuns"]["dispatch"]["unread"], [])

    def test_a_fork_is_told_apart_by_repository_while_graphql_is_rate_limited(self) -> None:
        self.silent_pull(fork=True, mergeabilityRateLimited=True)
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        self.assertTrue(output["observation"]["noRuns"]["dispatch"]["fork"])

    def test_a_stall_is_found_while_graphql_is_rate_limited(self) -> None:
        self.silent_pull(mergeabilityRateLimited=True)
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        self.assertGreaterEqual(output["metrics"]["rateLimitFallbacks"], 1)
        self.assertEqual(output["observation"]["noRuns"]["dispatch"]["candidates"], ["ci.yml", "runtime.yml"])

    def test_a_stall_with_no_dispatchable_workflow_says_none_can_start_by_hand(self) -> None:
        self.silent_pull(workflows=[{"id": 3, "name": "bench.yml", "path": ".github/workflows/bench.yml", "state": "active"}])
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        self.assertIn("none of the workflows that run for pull requests takes workflow_dispatch", output["reason"])
        self.assertIn("close and reopen the pull request", output["reason"])

    def test_a_silent_head_whose_mergeability_github_computed_keeps_waiting(self) -> None:
        self.silent_pull(mergeable="MERGEABLE")
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 30)
        _, output = self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertNotIn("dispatch", output["observation"]["noRuns"])
        self.assertNotIn("/actions/workflows", self.counter.with_name("counter.log").read_text())

    def test_a_stalled_fork_head_names_no_command(self) -> None:
        self.silent_pull(fork=True)
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "stalled", output["reason"])
        self.assertIn("in a fork", output["reason"])
        self.assertIn("close and reopen the pull request", output["reason"])
        # A fork's workflow files are not read, so nothing is claimed about what its closing starts.
        self.assertIn("which workflows run when it closes was not read", output["reason"])
        self.assertNotIn("no workflow runs when it closes", output["reason"])
        self.assertNotIn("gh workflow run", output["reason"])
        self.assertEqual(output["observation"]["noRuns"]["dispatch"]["fork"], True)

    def test_a_run_on_the_head_ends_its_silence(self) -> None:
        self.silent_pull()
        state = self.directory / "silent.json"
        self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.silent_since(state, 11)
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", []),
                            census=[census(workflow_run(101, matrix_jobs(2)))])
        _, output = self.census_wait("--state", str(state))
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertNotIn("noRuns", output["observation"])
        self.assertEqual(json.loads(state.read_text())["silentHead"], {"since": None, "stalledAt": None})
        # Mergeability is asked only while the head has no run.
        asked = self.counter.with_name("counter.mergeability")
        before = len(asked.read_text().splitlines())
        self.census_wait("--state", str(state))
        self.assertEqual(len(asked.read_text().splitlines()), before)

    def shadow_build(self, attempt: int, status: str, conclusion: str | None, job: str | None = None) -> dict:
        """A run of a workflow that cancels itself until an image it needs is pushed, then is rerun."""
        return workflow_run(
            202, [workflow_job(2001, "shadow build", status, job or conclusion, 202)], status=status, conclusion=conclusion,
            name="Data Plane Shadow Build", workflow_id=7, check_suite_id=702, attempt=attempt,
        )

    def test_a_declared_self_cancelling_run_waits_for_its_restart(self) -> None:
        ci = workflow_run(101, matrix_jobs(2))
        cancelled = self.shadow_build(1, "completed", "cancelled")
        declared = {"ORCHESTRATION.md": '---\nendpoint: merged\nrestarted-after-cancel: ["Data Plane Shadow Build"]\n---\n# Orchestration\n'}
        # Undeclared, the cancel is a failure, as before.
        self.write_scenario(census=[census(ci, cancelled)])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("Data Plane Shadow Build: cancelled", output["reason"])
        # Declared, it waits for the rerun the repository's own chain starts, then decides on it.
        self.reset_census()
        self.write_scenario(workflowFiles=declared, census=[census(ci, cancelled)])
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertTrue(output["observation"]["runs"][1]["restartsAfterCancel"])
        _, inspected = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--all-workflows",
        )
        self.assertEqual(inspected["state"], "waiting")
        self.assertIn("Data Plane Shadow Build (202) cancelled itself", inspected["reason"])
        self.assertIn("restarted-after-cancel", inspected["reason"])
        self.reset_census()
        self.write_scenario(workflowFiles=declared, census=[
            census(ci, cancelled), census(ci, cancelled),
            census(ci, self.shadow_build(2, "in_progress", None)),
            census(ci, self.shadow_build(2, "completed", "success")),
        ])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])
        # A rerun that fails is a failure.
        self.reset_census()
        self.write_scenario(workflowFiles=declared, census=[census(ci, cancelled), census(ci, self.shadow_build(2, "completed", "failure"))])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed", output["reason"])

    def test_a_declared_cancel_restarted_as_a_new_run_is_decided_by_that_run(self) -> None:
        ci = workflow_run(101, matrix_jobs(2))
        cancelled = self.shadow_build(1, "completed", "cancelled")  # cancelled at 08:05
        declared = {"ORCHESTRATION.md": '---\nrestarted-after-cancel: ["Data Plane Shadow Build"]\n---\n'}
        restart = lambda status, conclusion, event, started="2026-08-12T08:10:00Z": workflow_run(
            303, [workflow_job(3001, "shadow build", status, conclusion, 303)], status=status, conclusion=conclusion,
            name="Data Plane Shadow Build", workflow_id=7, check_suite_id=703, event=event, created_at=started,
        )
        for event in ("workflow_dispatch", "push"):
            with self.subTest(event=event):
                self.reset_census()
                self.write_scenario(workflowFiles=declared, census=[
                    census(ci, cancelled, restart("in_progress", None, event)),
                    census(ci, cancelled, restart("completed", "success", event)),
                ])
                _, output = self.census_wait()
                self.assertEqual(output["state"], "satisfied", output["reason"])
                self.assertEqual(output["observation"]["runs"][1]["restartedAs"], 303)
                self.reset_census()
                self.write_scenario(workflowFiles=declared, census=[census(ci, cancelled, restart("completed", "failure", event))])
                _, output = self.census_wait()
                self.assertEqual(output["state"], "changed", output["reason"])
        # A run of the same workflow that started with the cancelled one, such as
        # its push run, is no restart: the cancelled run still waits for one.
        with self.subTest(race=True):
            self.reset_census()
            self.write_scenario(workflowFiles=declared, census=[census(ci, cancelled, restart("completed", "success", "push", "2026-08-12T08:00:00Z"))])
            _, output = self.census_wait(deadline=self.short_deadline())
            self.assertEqual(output["state"], "timed-out", output["reason"])
            self.assertTrue(output["observation"]["runs"][1]["restartsAfterCancel"])

    def test_a_declared_cancel_on_the_default_branch_tip_is_decided_by_an_unbound_restart(self) -> None:
        # GitHub records a workflow_run or repository_dispatch restart on the tip,
        # so a commit's census sees it; it decides by its own result.
        cancelled = self.merge_run(202, "push", "cancelled", "Data Plane Shadow Build", updated_at="2026-08-12T08:05:00Z")
        restart = lambda event, status, conclusion, started="2026-08-12T08:10:00Z": self.merge_run(
            303, event, conclusion, "Data Plane Shadow Build", status=status, created_at=started)
        declared = {"ORCHESTRATION.md": '---\nrestarted-after-cancel: ["Data Plane Shadow Build"]\n---\n'}
        for conclusion, state in (("success", "satisfied"), ("failure", "changed")):
            with self.subTest(conclusion=conclusion):
                self.reset_census()
                self.write_scenario(commit=self.merge_commit(), workflowFiles=declared, census=[
                    census(self.merge_run(101, "push"), cancelled, restart("workflow_run", "in_progress", None)),
                    census(self.merge_run(101, "push"), cancelled, restart("workflow_run", "completed", conclusion)),
                    census(self.merge_run(101, "push"), cancelled, restart("workflow_run", "completed", conclusion)),
                ])
                _, output = self.commit_wait("--all-workflows")
                self.assertEqual(output["state"], state, output["reason"])
                if state == "changed":
                    self.assertIn("Data Plane Shadow Build restart (303): failure", output["reason"])
        # A named check of the declared workflow passes with its unbound restart.
        with self.subTest(check=True):
            self.reset_census()
            cancelled_suite = self.merge_run(202, "push", "cancelled", "Data Plane Shadow Build", updated_at="2026-08-12T08:05:00Z", check_suite_id=702)
            passed_restart = self.merge_run(303, "workflow_run", "success", "Data Plane Shadow Build", created_at="2026-08-12T08:10:00Z", check_suite_id=703)
            checks = [check("shadow build", "COMPLETED", "CANCELLED", event="push", suite_id=702, workflow=202),
                      check("shadow build", "COMPLETED", "SUCCESS", started_at="2026-08-12T08:10:00Z", event="workflow_run", suite_id=703, workflow=303)]
            self.write_scenario(commit=self.merge_commit(checks), workflowFiles=declared,
                                census=[census(self.merge_run(101, "push"), cancelled_suite, passed_restart)])
            _, output = self.commit_wait("--all-workflows", "--check", "shadow build")
            self.assertEqual(output["state"], "satisfied", output["reason"])
        # A run of it whose jobs all skipped did not run, so it is no restart.
        with self.subTest(skipped=True):
            self.reset_census()
            self.write_scenario(commit=self.merge_commit(), workflowFiles=declared,
                                census=[census(self.merge_run(101, "push"), cancelled, restart("workflow_run", "completed", "skipped"))])
            _, output = self.run_json(
                DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--head", self.MERGE, "--all-workflows",
                "--deadline", self.short_deadline(), "--interval", "0.01",
            )
            self.assertEqual(output["state"], "timed-out", output["reason"])
            self.assertTrue(output["observation"]["runs"][1]["restartsAfterCancel"])
        # A scheduled run of that workflow is no restart.
        self.reset_census()
        self.write_scenario(commit=self.merge_commit(), workflowFiles=declared,
                            census=[census(self.merge_run(101, "push"), cancelled, restart("schedule", "completed", "success"))])
        result, output = self.run_json(
            DELIVERY, "wait", "checks-terminal", "--repo", "owner/repo", "--head", self.MERGE, "--all-workflows",
            "--deadline", self.short_deadline(), "--interval", "0.01",
        )
        self.assertEqual(output["state"], "timed-out", output["reason"])

    def test_a_declared_restart_with_a_named_check_reaches_satisfied(self) -> None:
        declared = {"ORCHESTRATION.md": '---\nrestarted-after-cancel: ["Data Plane Shadow Build"]\n---\n'}
        cancelled_check = check("shadow build", "COMPLETED", "CANCELLED", event="pull_request", suite_id=702, workflow=7)
        passed_check = check("shadow build", "COMPLETED", "SUCCESS", started_at="2026-08-12T08:10:00Z",
                             event="workflow_dispatch", suite_id=703, workflow=7)
        restarted = workflow_run(303, [workflow_job(3001, "shadow build", "completed", "success", 303)],
                                 name="Data Plane Shadow Build", workflow_id=7, check_suite_id=703,
                                 event="workflow_dispatch", created_at="2026-08-12T08:10:00Z")
        self.write_scenario(
            workflowFiles=declared,
            pull=pull("b111111111111111111111111111111111111111", [cancelled_check, passed_check]),
            census=[census(workflow_run(101, matrix_jobs(1)), self.shadow_build(1, "completed", "cancelled"), restarted)],
        )
        _, output = self.census_wait("--check", "shadow build")
        self.assertEqual(output["state"], "satisfied", output["reason"])

    def test_a_declared_run_still_finishing_its_cancel_does_not_end_the_wait(self) -> None:
        # GitHub shows a run's jobs as cancelled seconds before the run completes.
        declared = {"ORCHESTRATION.md": '---\nrestarted-after-cancel: ["Data Plane Shadow Build"]\n---\n'}
        self.write_scenario(workflowFiles=declared, census=[census(
            workflow_run(101, matrix_jobs(1)), self.shadow_build(1, "in_progress", None, job="cancelled"))])
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertTrue(output["observation"]["runs"][1]["finishingCancel"])

    def test_the_settings_file_is_read_once_and_not_for_a_superseded_cancel(self) -> None:
        declared = {"ORCHESTRATION.md": '---\nrestarted-after-cancel: ["Data Plane Shadow Build"]\n---\n'}
        self.write_scenario(workflowFiles=declared, census=[census(workflow_run(101, matrix_jobs(1)), self.shadow_build(1, "completed", "cancelled"))])
        self.census_wait(deadline=self.short_deadline())
        reads = [line for line in self.counter.with_name("counter.log").read_text().splitlines() if "/contents/" in line]
        self.assertEqual(len(reads), 1)
        # A run a newer one of its workflow and event replaced is no cancel to look up.
        self.reset_census()
        self.counter.with_name("counter.log").unlink()
        older = workflow_run(201, [workflow_job(2001, "shadow build", "completed", "cancelled", 201)], conclusion="cancelled",
                             name="Data Plane Shadow Build", workflow_id=7)
        newer = workflow_run(202, [workflow_job(2002, "shadow build", "completed", "success", 202)],
                             name="Data Plane Shadow Build", workflow_id=7)
        self.write_scenario(workflowFiles=declared, census=[census(workflow_run(101, matrix_jobs(1)), older, newer)])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertNotIn("/contents/", self.counter.with_name("counter.log").read_text())

    def test_a_settings_file_that_cannot_be_read_declares_nothing(self) -> None:
        self.write_scenario(
            workflowFiles={"ORCHESTRATION.md": '---\nrestarted-after-cancel: ["Data Plane Shadow Build"]\n---\n'},
            forbiddenFiles=["ORCHESTRATION.md"],
            census=[census(workflow_run(101, matrix_jobs(1)), self.shadow_build(1, "completed", "cancelled"))],
        )
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("Data Plane Shadow Build: cancelled", output["reason"])

    def test_a_declared_runs_cancelled_named_check_waits_with_it(self) -> None:
        declared = {"ORCHESTRATION.md": '---\nrestarted-after-cancel: ["Data Plane Shadow Build"]\n---\n'}
        cancelled_check = check("shadow build", "COMPLETED", "CANCELLED", event="pull_request", suite_id=702, workflow=7)
        self.write_scenario(
            workflowFiles=declared,
            pull=pull("b111111111111111111111111111111111111111", [cancelled_check]),
            census=[census(workflow_run(101, matrix_jobs(1)), self.shadow_build(1, "completed", "cancelled"))],
        )
        _, output = self.census_wait("--check", "shadow build", deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])

    def test_a_declared_run_with_a_failed_job_still_fails(self) -> None:
        self.write_scenario(
            workflowFiles={"ORCHESTRATION.md": "---\nrestarted-after-cancel:\n  - Data Plane Shadow Build\n---\n"},
            census=[census(workflow_run(101, matrix_jobs(1)), self.shadow_build(1, "completed", "cancelled", job="failure"))],
        )
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("shadow build: failure", output["reason"])

    def test_the_settings_file_is_read_only_when_a_run_was_cancelled(self) -> None:
        self.write_scenario(census=[census(workflow_run(101, matrix_jobs(2)))])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertNotIn("/contents/", self.counter.with_name("counter.log").read_text())

    def test_restarted_workflows_are_read_from_the_frontmatter_in_each_form(self) -> None:
        sys.path.insert(0, str(DELIVERY.parent))
        from delivery_wait import parse_restarted
        for text, names in [
            ('---\nrestarted-after-cancel: ["A b", "C"]  # why\n---\n', {"A b", "C"}),
            ("---\nrestarted-after-cancel: [A b, 'C']\n---\n", {"A b", "C"}),
            ("---\nendpoint: merged\nrestarted-after-cancel:\n  - A b\n  - 'C'  # why\nother: x\n---\n", {"A b", "C"}),
            ('---\nrestarted-after-cancel: "A b"\n---\n', {"A b"}),
            ("restarted-after-cancel: A\n", set()),  # no frontmatter
            ("---\nrestarted-after-cancel: A\n", set()),  # unterminated
            ("---\nendpoint: merged\n---\nrestarted-after-cancel: A\n", set()),  # below the frontmatter
            ("---\nrestarted-after-cancel:\n- A b\n- C\n---\n", {"A b", "C"}),  # a block list at column 0
            ('---\nrestarted-after-cancel: "Build #2"  # why\n---\n', {"Build #2"}),  # a quoted value keeps its hash
            ("---\nrestarted-after-cancel: ['A, B', \"C\"]\n---\n", {"A, B", "C"}),  # commas inside quotes
            ("---\nrestarted-after-cancel:\n  - 'Build #3'  # why\n---\n", {"Build #3"}),
            ("---\nrestarted-after-cancel:  # declared below\n  # a comment\n  - A\n\n  - B\n---\n", {"A", "B"}),
        ]:
            with self.subTest(text=text):
                self.assertEqual(parse_restarted(text), names)

    def test_all_workflows_requires_a_stable_census_before_success(self) -> None:
        # A run triggered after the first run completes must not be missed.
        first = workflow_run(101, matrix_jobs(4))
        later = workflow_run(202, matrix_jobs(35, run_id=202), name="Follow-up")
        self.write_scenario(census=[
            census(first),
            census(first, workflow_run(202, [], status="queued", conclusion=None, name="Follow-up")),
            census(first, later),
        ])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual([run["id"] for run in output["observation"]["runs"]], [101, 202])
        self.assertEqual(sum(len(run["jobs"]) for run in output["observation"]["runs"]), 39)
        self.assertEqual(output["metrics"]["observations"], 4)

    def test_all_workflows_stable_success_is_satisfied(self) -> None:
        self.write_scenario(census=[census(
            workflow_run(101, matrix_jobs(3) + [
                workflow_job(2000, "optional", conclusion="skipped"),
                workflow_job(2001, "advisory", conclusion="neutral"),
            ]),
            workflow_run(202, matrix_jobs(2, run_id=202), name="Lint"),
        )])
        result, output = self.census_wait()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["metrics"]["observations"], 2)
        self.assertEqual(len(output["observation"]["runs"]), 2)

    def test_a_pull_request_wait_satisfied_by_a_dispatched_run_says_github_does_not_evaluate_it(self) -> None:
        self.write_scenario(census=[census(
            workflow_run(101, matrix_jobs(3)),
            workflow_run(202, matrix_jobs(2, run_id=202), name="ci", event="workflow_dispatch", workflow_id=9),
        )])
        result, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertIn("1 of them came from workflow_dispatch", output["reason"])
        self.assertIn("not evaluated by GitHub for a pull request's required status checks", output["reason"])
        self.assertIn("mergeStateStatus is not BLOCKED", output["reason"])

    def test_a_pull_request_wait_without_a_dispatched_run_adds_no_such_note(self) -> None:
        self.write_scenario(census=[census(workflow_run(101, matrix_jobs(3)))])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertNotIn("workflow_dispatch", output["reason"])

    def test_a_held_run_is_reported_with_the_command_that_approves_it(self) -> None:
        self.write_scenario(census=[census(
            workflow_run(303, [], name="ci", conclusion="action_required"),
        )])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("ci: action_required (held for approval", output["reason"])
        self.assertIn("gh api -X POST repos/owner/repo/actions/runs/303/approve", output["reason"])

    def test_all_workflows_counts_only_the_newest_run_of_a_workflow_and_event(self) -> None:
        # A second event for the same head cancelled run 101; run 102 replaced it.
        for conclusion in ("cancelled", "failure"):
            with self.subTest(conclusion=conclusion):
                self.reset_census()
                self.write_scenario(census=[census(
                    workflow_run(101, [workflow_job(1000, "build", conclusion=conclusion)], conclusion=conclusion, workflow_id=9),
                    workflow_run(102, [workflow_job(1001, "build", run_id=102)], workflow_id=9),
                )])
                result, output = self.census_wait()
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(output["state"], "satisfied")
                self.assertIn("1 workflow runs", output["reason"])
                superseded = [run["id"] for run in output["observation"]["runs"] if run.get("superseded")]
                self.assertEqual(superseded, [101])

    def test_all_workflows_newest_run_decides_even_when_an_older_one_passed(self) -> None:
        self.write_scenario(census=[census(
            workflow_run(101, [workflow_job(1000, "build")], workflow_id=9),
            workflow_run(102, [workflow_job(1001, "build", conclusion="failure", run_id=102)], conclusion="failure", workflow_id=9),
        )])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed")
        self.assertIn("failure", output["reason"])

    def test_all_workflows_keeps_runs_of_other_events_and_workflows(self) -> None:
        # The same workflow on another event, and another workflow, are their own sources.
        for other in (
            workflow_run(102, [workflow_job(1001, "build", conclusion="failure", run_id=102)], conclusion="failure", workflow_id=9, event="push"),
            workflow_run(102, [workflow_job(1001, "lint", conclusion="failure", run_id=102)], conclusion="failure", workflow_id=10, name="Lint"),
        ):
            with self.subTest(event=other["run"]["event"], workflow=other["run"]["workflow_id"]):
                self.reset_census()
                self.write_scenario(census=[census(
                    workflow_run(103, [workflow_job(1002, "build", run_id=103)], workflow_id=9),
                    other,
                )])
                _, output = self.census_wait()
                self.assertEqual(output["state"], "changed")

    def test_all_workflows_waits_for_the_newest_run_while_it_is_in_progress(self) -> None:
        self.write_scenario(census=[census(
            workflow_run(101, [workflow_job(1000, "build", conclusion="cancelled")], conclusion="cancelled", workflow_id=9),
            workflow_run(102, [workflow_job(1001, "build", "in_progress", None, run_id=102)], status="in_progress", conclusion=None, workflow_id=9),
        )])
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertNotIn(output["state"], ("satisfied", "changed"))

    def cancelled_duplicate(self, older: dict | None = None, **newer: object) -> list[dict]:
        """Run 101 and the newer run 102 of workflow 9, both for one pull_request event.

        Their concurrency group cancelled 102, the run that joined it first.
        """
        return [
            older or workflow_run(101, [workflow_job(1000, "build")], workflow_id=9, check_suite_id=501),
            workflow_run(
                102, newer.pop("jobs", [workflow_job(1001, "build", conclusion="cancelled", run_id=102)]),
                conclusion="cancelled", workflow_id=9, check_suite_id=502,
                updated_at=newer.pop("updated_at", "2026-08-12T08:00:02Z"), **newer,
            ),
        ]

    def test_all_workflows_names_a_newest_run_cancelled_beside_a_passed_older_run(self) -> None:
        self.write_scenario(census=[census(*self.cancelled_duplicate())])
        for command in ("wait", "inspect"):
            with self.subTest(command=command):
                self.reset_census()
                if command == "wait":
                    result, output = self.census_wait()
                else:
                    result, output = self.run_json(
                        DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
                        "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--all-workflows",
                    )
                self.assertEqual(result.returncode, 0, result.stderr)
                # Like success, only wait can confirm the census is stable.
                self.assertEqual(output["state"], "recoverable" if command == "wait" else "waiting")
                self.assertIn("gh run rerun 102 --repo owner/repo", output["reason"])
                runs = {run["id"]: run for run in output["observation"]["runs"]}
                self.assertTrue(runs[101].get("superseded"))
                self.assertEqual(runs[102]["cancelledDuplicate"], {
                    "olderRunId": 101,
                    "olderRun": "passed",
                    "rerun": "gh run rerun 102 --repo owner/repo",
                })

    def test_all_workflows_does_not_name_a_cancelled_run_that_is_older(self) -> None:
        # The usual cancel-in-progress order: the newer run cancelled the older one.
        for conclusion, expected in (("success", "satisfied"), ("failure", "changed")):
            with self.subTest(newer=conclusion):
                self.reset_census()
                self.write_scenario(census=[census(
                    workflow_run(101, [workflow_job(1000, "build", conclusion="cancelled")], conclusion="cancelled", workflow_id=9),
                    workflow_run(102, [workflow_job(1001, "build", conclusion=conclusion, run_id=102)], conclusion=conclusion, workflow_id=9),
                )])
                _, output = self.census_wait()
                self.assertEqual(output["state"], expected)
                self.assertFalse(any(run.get("cancelledDuplicate") for run in output["observation"]["runs"]))

    def test_all_workflows_cancelled_newest_run_without_a_passed_older_run_is_a_failure(self) -> None:
        for name, older in (
            ("older run failed", workflow_run(101, [workflow_job(1000, "build", conclusion="failure")], conclusion="failure", workflow_id=9)),
            # A job that may fail without failing its run.
            ("older run passed with a failed job", workflow_run(101, [workflow_job(1000, "build", conclusion="failure")], workflow_id=9)),
            ("older run is another event", workflow_run(101, [workflow_job(1000, "build")], workflow_id=9, event="push")),
            ("older run is another workflow", workflow_run(101, [workflow_job(1000, "build")], workflow_id=10, name="Lint")),
        ):
            with self.subTest(name):
                self.reset_census()
                self.write_scenario(census=[census(*self.cancelled_duplicate(older))])
                _, output = self.census_wait()
                self.assertEqual(output["state"], "changed")
                self.assertIn("cancelled", output["reason"])

    def test_all_workflows_waits_for_the_older_run_beside_a_cancelled_newest_run(self) -> None:
        running = workflow_run(101, [workflow_job(1000, "build", "in_progress", None)], status="in_progress", conclusion=None, workflow_id=9)
        for conclusion, expected in (("success", "recoverable"), ("failure", "changed")):
            with self.subTest(older=conclusion):
                self.reset_census()
                finished = workflow_run(101, [workflow_job(1000, "build", conclusion=conclusion)], conclusion=conclusion, workflow_id=9)
                self.write_scenario(census=[
                    census(*self.cancelled_duplicate(running)),
                    census(*self.cancelled_duplicate(running)),
                    census(*self.cancelled_duplicate(finished)),
                ])
                _, output = self.census_wait()
                self.assertEqual(output["state"], expected)
                # A failure decides at once; a rerun waits for a second identical census.
                self.assertEqual(output["metrics"]["observations"], 4 if expected == "recoverable" else 3)
        self.reset_census()
        self.write_scenario(census=[census(*self.cancelled_duplicate(running))])
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out")
        _, output = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--all-workflows",
        )
        self.assertEqual(output["state"], "waiting")
        self.assertIn("waiting for the older run of the same workflow and event (101)", output["reason"])

    def test_a_cancelled_duplicate_cancelled_again_after_its_rerun_is_a_failure(self) -> None:
        # A rerun can be cancelled for its own reason, such as a job timeout;
        # naming it recoverable again would loop on reruns.
        self.write_scenario(census=[census(*self.cancelled_duplicate(attempt=2))])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed")
        self.assertIn("cancelled", output["reason"])
        self.assertFalse(any(run.get("cancelledDuplicate") for run in output["observation"]["runs"]))

    def test_a_cancelled_run_that_did_not_race_the_older_run_is_a_failure(self) -> None:
        for name, newer in (
            # Cancelled by hand after the older run had finished.
            ("cancelled after the older run finished", {"updated_at": "2026-08-12T09:00:00Z"}),
            # Another pull request whose branch points at the same commit.
            ("another branch", {"branch": "other"}),
            # A fork's pull request whose branch has the same name.
            ("another repository", {"head_repository": 2}),
            # The branch's pull request against another base.
            ("another pull request", {"pull_requests": [8]}),
            # A job failed before the rest were cancelled.
            ("a job failed", {"jobs": [
                workflow_job(1001, "build", conclusion="failure", run_id=102),
                workflow_job(1002, "test", conclusion="cancelled", run_id=102),
            ]}),
        ):
            with self.subTest(name):
                self.reset_census()
                self.write_scenario(census=[census(*self.cancelled_duplicate(**newer))])
                _, output = self.census_wait()
                self.assertEqual(output["state"], "changed")
                self.assertFalse(any(run.get("cancelledDuplicate") for run in output["observation"]["runs"]))

    def test_an_older_run_that_started_after_the_cancellation_did_not_race(self) -> None:
        # Created first, but it waited in a queue until after the cancellation.
        older = workflow_run(101, [workflow_job(1000, "build")], workflow_id=9, check_suite_id=501, started_at="2026-08-12T08:01:00Z")
        self.write_scenario(census=[census(*self.cancelled_duplicate(older))])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed")

    def test_a_superseded_run_still_going_holds_the_rerun(self) -> None:
        # Its newer run passed, but the active older run could share a group.
        active = workflow_run(103, [], status="in_progress", conclusion=None, workflow_id=10, name="Lint")
        replaced = workflow_run(104, [workflow_job(1004, "lint", run_id=104)], workflow_id=10, name="Lint")
        self.write_scenario(census=[census(*self.cancelled_duplicate(), active, replaced)])
        _, output = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--all-workflows",
        )
        self.assertEqual(output["state"], "waiting")
        self.assertIn("can be rerun once", output["reason"])

    def test_a_cancelled_named_check_left_from_before_a_passed_rerun_is_stale(self) -> None:
        # The rollup is read before the runs and still shows the first attempt.
        older = self.cancelled_duplicate()[0]
        passed = workflow_run(102, [workflow_job(1003, "build", run_id=102)], workflow_id=9, check_suite_id=502, attempt=2)
        stale = check("build", "COMPLETED", "CANCELLED", app="github-actions", event="pull_request", suite_id=502, workflow=9)
        fresh = check("build", "COMPLETED", "SUCCESS", app="github-actions", event="pull_request", suite_id=502, workflow=9)
        self.write_scenario(
            pullsByRequest=[pull("b111111111111111111111111111111111111111", [stale])] * 3 + [pull("b111111111111111111111111111111111111111", [fresh])],
            census=[census(older, passed)],
        )
        _, output = self.census_wait("--check", "build")
        self.assertEqual(output["state"], "satisfied")

    def test_runs_named_for_this_pull_request_can_be_duplicates(self) -> None:
        older = workflow_run(101, [workflow_job(1000, "build")], workflow_id=9, check_suite_id=501, pull_requests=[7])
        self.write_scenario(census=[census(*self.cancelled_duplicate(older, pull_requests=[7]))])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "recoverable")
        # An older run named only for another pull request does not count.
        self.reset_census()
        other = workflow_run(101, [workflow_job(1000, "build")], workflow_id=9, check_suite_id=501, pull_requests=[8])
        self.write_scenario(census=[census(*self.cancelled_duplicate(other))])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed")

    def test_a_failed_named_check_from_a_cancelled_duplicate_still_counts(self) -> None:
        # The rollup shows a failure the job census has not caught up with.
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [check("build", "COMPLETED", "FAILURE", app="github-actions", event="pull_request", suite_id=502, workflow=9)]),
            census=[census(*self.cancelled_duplicate())],
        )
        _, output = self.census_wait("--check", "build")
        self.assertEqual(output["state"], "changed")

    def test_a_run_that_appears_before_the_census_is_stable_holds_the_rerun(self) -> None:
        # A follow-up run could share the rerun's concurrency group.
        follow_up = workflow_run(103, [], status="queued", conclusion=None, workflow_id=10, name="Follow-up")
        self.write_scenario(census=[
            census(*self.cancelled_duplicate()),
            census(*self.cancelled_duplicate(), follow_up),
        ])
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertNotEqual(output["state"], "recoverable")

    def test_runs_without_a_known_head_repository_are_not_duplicates(self) -> None:
        runs = self.cancelled_duplicate()
        for item in runs:
            item["run"].pop("head_repository")
        self.write_scenario(census=[census(*runs)])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed")

    def test_a_first_attempt_cancelled_named_check_is_changed(self) -> None:
        # No earlier attempt exists for the cancellation to be left from.
        running = workflow_run(103, [workflow_job(1002, "build-x", "in_progress", None, run_id=103)], status="in_progress", conclusion=None, workflow_id=10, name="Build", check_suite_id=503)
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [check("build-x", "COMPLETED", "CANCELLED", app="github-actions", event="pull_request", suite_id=503, workflow=10)]),
            census=[census(running)],
        )
        _, output = self.census_wait("--check", "build-x")
        self.assertEqual(output["state"], "changed")

    def test_a_cancelled_job_waits_while_its_possible_duplicate_run_completes(self) -> None:
        # The race cancels the jobs seconds before the run itself completes.
        running = workflow_run(101, [workflow_job(1000, "build", "in_progress", None)], status="in_progress", conclusion=None, workflow_id=9, check_suite_id=501)
        finishing = workflow_run(102, [workflow_job(1001, "build", conclusion="cancelled", run_id=102)], status="in_progress", conclusion=None, workflow_id=9, check_suite_id=502)
        passed = self.cancelled_duplicate()[0]
        self.write_scenario(census=[
            census(running, finishing),
            census(*self.cancelled_duplicate(running)),
            census(*self.cancelled_duplicate(passed)),
        ])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "recoverable")

    def test_a_cancelled_named_check_waits_while_its_possible_duplicate_run_completes(self) -> None:
        running = workflow_run(101, [workflow_job(1000, "build", "in_progress", None)], status="in_progress", conclusion=None, workflow_id=9, check_suite_id=501)
        finishing = workflow_run(102, [workflow_job(1001, "build", conclusion="cancelled", run_id=102)], status="in_progress", conclusion=None, workflow_id=9, check_suite_id=502)
        cancelled_check = check("build", "COMPLETED", "CANCELLED", app="github-actions", event="pull_request", suite_id=502, workflow=9)
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [cancelled_check]),
            census=[census(running, finishing), census(*self.cancelled_duplicate())],
        )
        _, output = self.census_wait("--check", "build")
        self.assertEqual(output["state"], "recoverable")

    def test_a_cancelled_named_check_of_a_superseded_run_does_not_wait(self) -> None:
        # Run 102 is superseded by 103, so it can never be a cancelled duplicate.
        first = workflow_run(101, [workflow_job(1000, "build")], workflow_id=9, check_suite_id=501)
        superseded = workflow_run(102, [workflow_job(1001, "lint", conclusion="cancelled", run_id=102)], status="in_progress", conclusion=None, workflow_id=9, check_suite_id=502)
        newest = workflow_run(103, [workflow_job(1002, "build", run_id=103)], workflow_id=9, check_suite_id=503)
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [check("lint", "COMPLETED", "CANCELLED", app="github-actions", event="pull_request", suite_id=502, workflow=9)]),
            census=[census(first, superseded, newest)],
        )
        _, output = self.census_wait("--check", "lint")
        self.assertEqual(output["state"], "changed")

    def test_a_cancelled_named_check_a_passed_rerun_did_not_replace_is_changed(self) -> None:
        # The rerun's matrix no longer has the shard, so its cancellation is current.
        older = self.cancelled_duplicate()[0]
        passed = workflow_run(102, [workflow_job(1003, "build", run_id=102)], workflow_id=9, check_suite_id=502, attempt=2)
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [check("shard-9", "COMPLETED", "CANCELLED", app="github-actions", event="pull_request", suite_id=502, workflow=9)]),
            census=[census(older, passed)],
        )
        _, output = self.census_wait("--check", "shard-9")
        self.assertEqual(output["state"], "changed")

    def test_an_older_run_that_was_rerun_cannot_show_the_race(self) -> None:
        # Its creation and its latest update span two attempts.
        older = workflow_run(101, [workflow_job(1000, "build")], workflow_id=9, check_suite_id=501, attempt=2, updated_at="2026-08-12T09:30:00Z")
        self.write_scenario(census=[census(*self.cancelled_duplicate(older, updated_at="2026-08-12T09:00:00Z"))])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed")

    def test_a_current_named_check_failure_beside_a_cancelled_duplicate_is_changed(self) -> None:
        # A running workflow's check failed before its job census shows it.
        running = workflow_run(103, [workflow_job(1002, "lint", "in_progress", None, run_id=103)], status="in_progress", conclusion=None, workflow_id=10, name="Lint", check_suite_id=503)
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [check("lint", "COMPLETED", "FAILURE", app="github-actions", event="pull_request", suite_id=503, workflow=10)]),
            census=[census(*self.cancelled_duplicate(), running)],
        )
        _, output = self.census_wait("--check", "lint")
        self.assertEqual(output["state"], "changed")
        self.assertIn("check lint: failure", output["reason"])

    def test_a_cancelled_duplicate_is_recoverable_only_once_other_runs_have_finished(self) -> None:
        # Its rerun could join a concurrency group the running workflow shares.
        running = workflow_run(103, [workflow_job(1002, "lint", "in_progress", None, run_id=103)], status="in_progress", conclusion=None, workflow_id=10, name="Lint")
        finished = workflow_run(103, [workflow_job(1002, "lint", run_id=103)], workflow_id=10, name="Lint")
        self.write_scenario(census=[census(*self.cancelled_duplicate(), running)])
        _, output = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--all-workflows",
        )
        self.assertEqual(output["state"], "waiting")
        self.assertIn("can be rerun once the other 1 workflow runs", output["reason"])
        self.reset_census()
        self.write_scenario(census=[census(*self.cancelled_duplicate(), running), census(*self.cancelled_duplicate(), finished)])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "recoverable")

    def test_a_named_check_waits_for_a_rerun_that_has_no_check_runs_yet(self) -> None:
        # Until the new attempt creates its check runs, the rollup still shows
        # the first attempt's cancelled ones.
        older = self.cancelled_duplicate()[0]
        queued = workflow_run(102, [], status="queued", conclusion=None, workflow_id=9, check_suite_id=502, attempt=2)
        passed = workflow_run(102, [workflow_job(1003, "build", run_id=102)], workflow_id=9, check_suite_id=502, attempt=2)
        cancelled_check = check("build", "COMPLETED", "CANCELLED", app="github-actions", event="pull_request", suite_id=502, workflow=9)
        passed_check = check("build", "COMPLETED", "SUCCESS", app="github-actions", event="pull_request", suite_id=502, workflow=9)
        self.write_scenario(
            pullsByRequest=[pull("b111111111111111111111111111111111111111", [cancelled_check]), pull("b111111111111111111111111111111111111111", [cancelled_check]), pull("b111111111111111111111111111111111111111", [passed_check])],
            census=[census(older, queued), census(older, queued), census(older, passed)],
        )
        _, output = self.census_wait("--check", "build")
        self.assertEqual(output["state"], "satisfied")

    def test_all_workflows_reports_another_failure_before_a_cancelled_duplicate(self) -> None:
        self.write_scenario(census=[census(
            *self.cancelled_duplicate(),
            workflow_run(103, [workflow_job(1002, "lint", conclusion="failure", run_id=103)], conclusion="failure", workflow_id=10, name="Lint"),
        )])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed")
        self.assertIn("lint: failure", output["reason"])
        self.assertNotIn("build", output["reason"])

    def test_a_named_check_from_a_cancelled_duplicate_run_is_recoverable(self) -> None:
        # The run's jobs are also its check runs, numbered by its check suite.
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [
                check("build", "COMPLETED", "SUCCESS", app="github-actions", event="pull_request", suite_id=501, workflow=9),
                check("build", "COMPLETED", "CANCELLED", app="github-actions", event="pull_request", suite_id=502, workflow=9),
            ]),
            census=[census(*self.cancelled_duplicate())],
        )
        _, output = self.census_wait("--check", "build")
        self.assertEqual(output["state"], "recoverable")

    def test_all_workflows_is_satisfied_once_the_cancelled_duplicate_is_rerun(self) -> None:
        # `gh run rerun` starts a new attempt of the same run.
        older = self.cancelled_duplicate()[0]
        self.write_scenario(census=[
            census(older, workflow_run(102, [workflow_job(1003, "build", "in_progress", None, run_id=102)], status="in_progress", conclusion=None, workflow_id=9, attempt=2)),
            census(older, workflow_run(102, [workflow_job(1003, "build", run_id=102)], workflow_id=9, attempt=2)),
        ])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied")
        self.assertFalse(any(run.get("cancelledDuplicate") for run in output["observation"]["runs"]))

    def test_all_workflows_inspect_cannot_confirm_stability(self) -> None:
        self.write_scenario(census=[census(workflow_run(101, matrix_jobs(2)))])
        _, output = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo",
            "--pr", "7", "--head", "b111111111111111111111111111111111111111", "--all-workflows",
        )
        self.assertEqual(output["state"], "waiting")
        self.assertIn("stable", output["reason"])

    def test_rest_page_size_preserves_complete_workflow_census(self) -> None:
        runs = [
            workflow_run(101, matrix_jobs(3)),
            workflow_run(202, matrix_jobs(2, run_id=202), name="Follow-up"),
        ]
        state = census(*runs)
        state["runPages"] = [
            {"total_count": 2, "workflow_runs": [item["run"]]} for item in runs
        ]
        state["jobPages"] = {
            str(item["run"]["id"]): [
                {"total_count": len(item["jobs"]), "jobs": [job]} for job in item["jobs"]
            ]
            for item in runs
        }
        for size, arguments in (
            (100, []),
            (1, ["--rest-page-size", "1"]),
            (100, ["--rest-page-size", "100"]),
        ):
            with self.subTest(size=size, arguments=arguments):
                self.reset_census()
                self.write_scenario(census=[state], expectedRestPageSize=size)
                result, output = self.census_wait(*arguments)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(output["state"], "satisfied")
                self.assertEqual(output["metrics"]["observations"], 2)
                self.assertEqual([run["id"] for run in output["observation"]["runs"]], [101, 202])
                self.assertEqual(sum(len(run["jobs"]) for run in output["observation"]["runs"]), 5)

    def test_small_rest_pages_keep_later_failures_and_missing_pages_visible(self) -> None:
        jobs = matrix_jobs(2)
        jobs[-1]["conclusion"] = "failure"
        state = census(workflow_run(101, jobs))
        state["jobPages"]["101"] = [
            {"total_count": 2, "jobs": [job]} for job in jobs
        ]
        self.write_scenario(census=[state], expectedRestPageSize=1)
        _, output = self.census_wait("--rest-page-size", "1")
        self.assertEqual(output["state"], "changed")
        self.assertIn("test (1)", output["reason"])
        self.reset_census()
        state["jobPages"]["101"].pop()
        self.write_scenario(census=[state], expectedRestPageSize=1)
        _, output = self.census_wait("--rest-page-size", "1", deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out")
        self.assertGreater(output["metrics"]["retries"], 0)

    def test_rest_page_size_applies_to_rate_limit_fallback(self) -> None:
        self.write_scenario(
            graphqlRateLimited=True,
            expectedRestPageSize=5,
            restChecks={"check_runs": [{"name": "CI", "status": "completed", "conclusion": "success"}]},
        )
        result, output = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--check", "CI", "--rest-page-size", "5",
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["metrics"]["rateLimitFallbacks"], 1)

        # With --all-workflows the fallback runs inside the workflow census,
        # which must hand it the same page size.
        self.reset_census()
        self.counter.unlink(missing_ok=True)
        self.write_scenario(
            graphqlRateLimited=True,
            expectedRestPageSize=5,
            restChecks={"check_runs": [{"name": "CI", "status": "completed", "conclusion": "success"}]},
            census=[census(workflow_run(101, matrix_jobs(1)))],
        )
        result, output = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo", "--pr", "7",
            "--head", "b111111111111111111111111111111111111111", "--all-workflows", "--check", "CI", "--rest-page-size", "5",
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["metrics"]["rateLimitFallbacks"], 1)
        self.assertEqual([run["id"] for run in output["observation"]["runs"]], [101])

    def test_rest_page_size_rejects_invalid_values_before_transport(self) -> None:
        for command in ("inspect", "wait"):
            for value in ("0", "101", "-1", "five"):
                with self.subTest(command=command, value=value):
                    result = subprocess.run(
                        [sys.executable, str(DELIVERY), command, "checks-terminal",
                         "--rest-page-size", value],
                        text=True, capture_output=True, cwd=self.directory,
                        env=self.environment, timeout=PROCESS_GUARD,
                    )
                    self.assertEqual(result.returncode, 2)
                    self.assertIn("--rest-page-size", result.stderr)
                    self.assertFalse(self.counter.exists())

    def test_all_workflows_reports_a_later_failure(self) -> None:
        for conclusion in ("failure", "cancelled", "timed_out", "action_required"):
            with self.subTest(conclusion=conclusion):
                self.reset_census()
                self.write_scenario(census=[
                    census(workflow_run(101, matrix_jobs(4) + matrix_jobs(2, "in_progress", None, start=4), status="in_progress", conclusion=None)),
                    census(workflow_run(101, matrix_jobs(4) + [
                        workflow_job(1004, "test (4)", conclusion=conclusion),
                        workflow_job(1005, "test (5)", "in_progress", None),
                    ], status="in_progress", conclusion=None)),
                ])
                result, output = self.census_wait()
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(output["state"], "changed")
                self.assertIn("test (4)", output["reason"])
                self.assertIn(conclusion, output["reason"])
                self.assertEqual(output["metrics"]["observations"], 2)

    def test_all_workflows_reports_a_failed_run_without_failed_jobs(self) -> None:
        self.write_scenario(census=[census(workflow_run(101, [], conclusion="startup_failure"))])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed")
        self.assertIn("startup_failure", output["reason"])

    def test_all_workflows_keeps_waiting_while_any_run_is_not_terminal(self) -> None:
        for status in ("queued", "in_progress", "waiting", "pending", "requested"):
            with self.subTest(status=status):
                self.reset_census()
                self.write_scenario(census=[census(
                    workflow_run(101, matrix_jobs(3)),
                    workflow_run(202, [], status=status, conclusion=None, name="Deploy"),
                )])
                _, output = self.census_wait(deadline=self.short_deadline())
                self.assertEqual(output["state"], "timed-out")

    def test_all_workflows_waits_when_no_run_has_appeared(self) -> None:
        self.write_scenario(census=[census()])
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out")
        self.assertEqual(output["reason"], "deadline reached; no workflow runs have appeared for the head")
        self.assertEqual(output["observation"]["runs"], [])
        self.assertNotIn("listingLag", output["observation"])
        # A workflow at the head runs for it, so its run is still coming and
        # the base's protection is not read.
        self.assertEqual(output["observation"]["configured"], {"workflows": ["ci.yml"], "unread": [], "idle": [], "base": "main"})
        self.assertFalse([entry for entry in self.rest_requests() if "branches/" in entry["args"][1]])

    HEAD = "b111111111111111111111111111111111111111"

    def unconfigured_pull(self, checks: list[dict] | None = None, **scenario: object) -> None:
        """A pull request head with no workflow run, in a repository that has no workflow files."""
        head = pull(self.HEAD, checks or [])
        head.update(mergeable="MERGEABLE", mergeStateStatus="CLEAN", headRefName="feature", isCrossRepository=False)
        values = dict(pull=head, census=[census()], workflowDirs={self.HEAD: None, "main": None})
        self.write_scenario(**{**values, **scenario})

    def quiet_wait(self, wait: Callable[..., tuple[subprocess.CompletedProcess[str], dict]]) -> tuple[subprocess.CompletedProcess[str], dict]:
        """Run WAIT on a head nothing reports on until NO_CHECKS_GRACE has passed, then once more with its checkpoint.

        The first run sees the head quiet but waits out the grace; moving the
        checkpoint's start of the quiet back lets the second run end. The
        request log then holds only the second run's reads.
        """
        from delivery_wait import NO_CHECKS_GRACE
        state = self.directory / "quiet.json"
        state.unlink(missing_ok=True)
        _, first = wait("--state", str(state), deadline=self.short_deadline())
        self.assertEqual(first["state"], "timed-out", first["reason"])
        self.assertIn("for one an app may still post", first["reason"])
        checkpoint = json.loads(state.read_text())
        since = datetime.now(timezone.utc) - timedelta(seconds=NO_CHECKS_GRACE + 60)
        checkpoint["noChecks"]["since"] = since.isoformat().replace("+00:00", "Z")
        state.write_text(json.dumps(checkpoint))
        self.counter.with_name("counter.log").unlink(missing_ok=True)
        return wait("--state", str(state))

    def test_a_head_no_workflow_runs_for_ends_no_checks(self) -> None:
        # Seen on 18 Dec 2026: a repository with no workflows, no branch
        # protection and no check on its pull requests' heads, where every
        # wait ran to its whole deadline of about 110 minutes.
        idle = {".github/workflows/nightly.yml": "on:\n  schedule:\n    - cron: '0 3 * * *'\n",
                ".github/workflows/publish.yml": "on:\n  release:\n    types: [published]\n",
                ".github/workflows/release.yml": "on: [workflow_dispatch, workflow_call]\n"}
        for label, dirs, configured in (
            ("no workflow directory", {self.HEAD: None, "main": None},
             {"workflows": [], "unread": [], "idle": [], "base": "main", "requiredChecks": [], "requiredWorkflows": []}),
            ("workflows that never run for the head", {self.HEAD: idle, "main": idle},
             {"workflows": [], "unread": [], "idle": ["nightly.yml", "publish.yml", "release.yml"], "base": "main",
              "requiredChecks": [], "requiredWorkflows": []}),
        ):
            with self.subTest(label):
                self.reset_census()
                self.counter.with_name("counter.log").unlink(missing_ok=True)
                self.unconfigured_pull(workflowDirs=dirs)
                result, output = self.quiet_wait(self.census_wait)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(output["state"], "no-checks", output["reason"])
                recorded = dict(output["observation"]["configured"])
                self.assertTrue(recorded.pop("since"))
                self.assertEqual(recorded, configured)
                self.assertIn("no checks are configured for the head", output["reason"])
                self.assertIn("no workflow file in .github/workflows at the head or on main starts on an event that runs for it", output["reason"])
                self.assertIn("main requires no status check", output["reason"])
                self.assertIn("no check or status is on it", output["reason"])
                self.assertNotIn("GitHub-managed", output["reason"])
                # Two identical observations after the grace, as satisfied needs.
                self.assertEqual(output["metrics"]["observations"], 2)
                if configured["idle"]:
                    self.assertIn("(nightly.yml, publish.yml, release.yml start only by hand, from another workflow, when a "
                                  "release or package is published or on the default branch's latest commit)", output["reason"])
                # A commit's workflow files never change: its listing and each file are read once per wait.
                contents = [entry["args"][1] for entry in self.rest_requests() if "/contents/" in entry["args"][1]]
                self.assertEqual(len([path for path in contents if path.endswith(f"workflows?ref={self.HEAD}")]), 1)
                self.assertEqual(len([path for path in contents if "nightly.yml" in path]), 1 if configured["idle"] else 0)
        _, inspected = self.run_json(
            DELIVERY, "inspect", "checks-terminal", "--repo", "owner/repo", "--pr", "7", "--head", self.HEAD, "--all-workflows",
        )
        self.assertEqual(inspected["state"], "waiting")
        self.assertIn("no checks are configured for the head", inspected["reason"])
        self.assertIn("only wait can confirm that none appears", inspected["reason"])

    def test_a_check_on_a_head_no_workflow_runs_for_decides_the_wait(self) -> None:
        for label, checks, state, text in (
            ("pending", [check("Vercel", "IN_PROGRESS", None)], "timed-out", "checks are not terminal: Vercel"),
            ("passed", [check("Vercel", "COMPLETED", "SUCCESS")], "satisfied",
             "all the checks Vercel on the head succeeded across two identical observations; no workflow file"),
            ("failed", [check("Vercel", "COMPLETED", "FAILURE")], "changed", "check Vercel: failure"),
        ):
            with self.subTest(label):
                self.reset_census()
                self.unconfigured_pull(checks)
                _, output = self.census_wait(deadline=self.short_deadline() if state == "timed-out" else None)
                self.assertEqual(output["state"], state, output["reason"])
                self.assertIn(text, output["reason"])
        # A check the caller names is awaited until it appears.
        self.reset_census()
        self.unconfigured_pull()
        _, output = self.census_wait("--check", "Deploy", deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertIn("expected checks have not appeared: Deploy", output["reason"])

    def test_a_check_the_base_requires_is_awaited_on_a_head_no_workflow_runs_for(self) -> None:
        for label, protection in (
            ("branch protection", {"protection": {"enabled": True, "required_status_checks": {
                "enforcement_level": "everyone", "contexts": ["build"], "checks": [{"context": "build", "app_id": None}]}}}),
            ("ruleset", {"rules": [{"type": "required_status_checks", "parameters": {
                "required_status_checks": [{"context": "build", "integration_id": 1}]}}]}),
        ):
            with self.subTest(label):
                self.reset_census()
                self.unconfigured_pull(**protection)
                _, output = self.census_wait(deadline=self.short_deadline())
                self.assertEqual(output["state"], "timed-out", output["reason"])
                self.assertEqual(output["observation"]["configured"]["requiredChecks"], ["build"])
                self.assertIn("expected checks have not appeared: build", output["reason"])
                self.assertIn("no workflow runs for the head, and main requires build, so another app or service has to report them",
                              output["reason"])
                self.reset_census()
                self.unconfigured_pull([check("build", "COMPLETED", "SUCCESS")], **protection)
                _, output = self.census_wait()
                self.assertEqual(output["state"], "satisfied", output["reason"])
                self.assertIn("main requires build", output["reason"])
        # Protection that is switched off requires nothing.
        self.reset_census()
        self.unconfigured_pull(protection={"enabled": False, "required_status_checks": {
            "enforcement_level": "off", "contexts": ["build"], "checks": []}})
        _, output = self.quiet_wait(self.census_wait)
        self.assertEqual(output["state"], "no-checks", output["reason"])

    def test_a_check_posted_during_the_grace_decides_the_wait(self) -> None:
        # An app outside Actions, such as an external CI, posts its first
        # status some time after the push: two quiet observations are not
        # enough, the wait goes on looking until the grace ends, and judges
        # the check it then finds.
        fields = dict(mergeable="MERGEABLE", mergeStateStatus="CLEAN", headRefName="feature", isCrossRepository=False)
        quiet = {**pull(self.HEAD, []), **fields}
        posted = {**pull(self.HEAD, [check("ci/external", "COMPLETED", "SUCCESS")]), **fields}
        # The fake answers by request number; a quiet observation takes fewer than ten.
        self.write_scenario(pullsByRequest=[quiet] * 40 + [posted], census=[census()], workflowDirs={self.HEAD: None, "main": None})
        _, output = self.census_wait()
        self.assertGreater(output["metrics"]["observations"], 3)
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertIn("the checks ci/external", output["reason"])

    def test_a_workflow_that_could_run_keeps_the_wait_for_its_run(self) -> None:
        for label, scenario, configured in (
            # A pull request's runs take their workflow files from its test merge, so the base's count.
            ("a workflow on the base", {"workflowDirs": {self.HEAD: None, "main": {".github/workflows/ci.yml": "on: pull_request\n"}}},
             {"workflows": ["ci.yml"], "unread": [], "idle": [], "base": "main"}),
            ("a workflow file that names no event", {"workflowDirs": {self.HEAD: {".github/workflows/odd.yml": "name: odd\n"}}},
             {"workflows": ["odd.yml"], "unread": [], "idle": [], "base": "main"}),
            ("an unreadable workflow file", {"workflowDirs": {self.HEAD: {".github/workflows/ci.yml": "on: pull_request\n"}},
                                             "forbiddenFiles": [".github/workflows/ci.yml"]},
             {"workflows": [], "unread": ["ci.yml"], "idle": [], "base": "main"}),
            ("a workflow a ruleset requires", {"rules": [{"type": "workflows", "parameters": {
                "workflows": [{"path": ".github/workflows/policy.yml", "repository_id": 2, "ref": "main"}]}}]},
             {"workflows": [], "unread": [], "idle": [], "base": "main", "requiredChecks": [],
              "requiredWorkflows": [".github/workflows/policy.yml"]}),
            # Code scanning results come from a run GitHub starts itself.
            ("a ruleset rule that runs", {"rules": [{"type": "code_scanning", "parameters": {"code_scanning_tools": []}},
                                                    {"type": "pull_request", "parameters": {}}]},
             {"workflows": [], "unread": [], "idle": [], "base": "main", "requiredChecks": [],
              "requiredWorkflows": ["the code_scanning rule"]}),
            # A rule type this helper does not know may need a run or a result too.
            ("a ruleset rule of another type", {"rules": [{"type": "code_quality", "parameters": {}}]},
             {"workflows": [], "unread": [], "idle": [], "base": "main", "requiredChecks": [],
              "requiredWorkflows": ["the code_quality rule"]}),
            # A flow list that goes on past its line is a form the parser reads no further.
            ("an on: list that goes on past its line",
             {"workflowDirs": {self.HEAD: {".github/workflows/ci.yml": "on: [workflow_dispatch,\n  pull_request]\n"}}},
             {"workflows": [], "unread": ["ci.yml"], "idle": [], "base": "main"}),
            ("an on: mapping that goes on past its line",
             {"workflowDirs": {self.HEAD: {".github/workflows/ci.yml": "on: {workflow_dispatch: {},\n  pull_request: {}}\n"}}},
             {"workflows": [], "unread": ["ci.yml"], "idle": [], "base": "main"}),
            ("a workflows path that is not a directory", {"workflowsPathIsFile": True},
             {"workflows": [], "unread": [".github/workflows"], "idle": [], "base": "main"}),
            # A token that may not read contents cannot tell what runs.
            ("a workflows directory the token may not list", {"forbiddenFiles": [".github/workflows"]},
             {"workflows": [], "unread": [".github/workflows"], "idle": [], "base": "main"}),
            # A key with no value in a flow mapping is an event like any other, wherever it stands.
            *((f"an on: mapping {mapping}",
               {"workflowDirs": {self.HEAD: {".github/workflows/ci.yml": f"on: {mapping}\n"}, "main": None}},
               {"workflows": ["ci.yml"], "unread": [], "idle": [], "base": "main"})
              for mapping in ("{push, workflow_dispatch: {}}", "{pull_request, workflow_dispatch:}", "{workflow_dispatch, push}")),
            ("an on: mapping with a quoted bracket",
             {"workflowDirs": {self.HEAD: {".github/workflows/ci.yml":
                                           'on: {workflow_dispatch: {inputs: {x: {default: "}"}}}, pull_request: {}}\n'}}},
             {"workflows": [], "unread": ["ci.yml"], "idle": [], "base": "main"}),
            # A token that may not read the rulesets cannot tell what the base requires.
            ("rulesets that cannot be read", {"rulesForbidden": True},
             {"workflows": [], "unread": [], "idle": [], "base": "main", "requiredUnread": True}),
        ):
            with self.subTest(label):
                self.reset_census()
                self.unconfigured_pull(**scenario)
                _, output = self.census_wait(deadline=self.short_deadline())
                self.assertEqual(output["state"], "timed-out", output["reason"])
                expected = "deadline reached; no workflow runs have appeared for the head"
                if configured.get("requiredWorkflows"):
                    expected += (f"; main requires {', '.join(configured['requiredWorkflows'])}, "
                                 "which a run or another service still has to report")
                self.assertEqual(output["reason"], expected)
                self.assertEqual(output["observation"]["configured"], configured)

    def test_no_checks_waits_for_github_to_compute_mergeability(self) -> None:
        self.unconfigured_pull()
        scenario = json.loads(self.scenario.read_text())
        scenario["pull"]["mergeable"] = scenario["pull"]["mergeStateStatus"] = "UNKNOWN"
        self.scenario.write_text(json.dumps(scenario))
        state = self.directory / "silent.json"
        _, output = self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertIn("has not computed the pull request's mergeability", output["reason"])
        self.assertIn("no workflow runs for the head, so reopening the pull request would start none", output["reason"])
        self.assertNotIn("starts pull_request workflows", output["reason"])
        # No workflow would start on the pull_request event, so ten silent
        # minutes are no stall whose fix is reopening the pull request.
        self.silent_since(state, 11)
        _, output = self.census_wait("--state", str(state), deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertNotIn("dispatch", output["observation"]["noRuns"])
        # No read of the workflow list for dispatch candidates.
        self.assertFalse([entry for entry in self.rest_requests() if "/actions/workflows" in entry["args"][1]])

    def test_no_checks_reads_the_base_while_graphql_is_rate_limited(self) -> None:
        self.unconfigured_pull(
            mergeabilityRateLimited=True,
            restPull={"head": {"sha": self.HEAD, "ref": "feature", "repo": {"id": 1}}, "base": {"ref": "main", "repo": {"id": 1}},
                      "mergeable": True, "merged": False, "merged_at": None, "merge_commit_sha": None},
        )
        _, output = self.quiet_wait(self.census_wait)
        self.assertEqual(output["state"], "no-checks", output["reason"])
        self.assertGreaterEqual(output["metrics"]["rateLimitFallbacks"], 1)

    def test_github_managed_workflows_do_not_count(self) -> None:
        # Seen on 19 Dec 2026: a repository lists two active Copilot reviewer
        # workflows, which ran 19 times in all, on its default branch, while
        # its many pull requests carry no check. Such a workflow runs when
        # someone asks for it, or when a ruleset rule requires it, which counts.
        self.unconfigured_pull(workflows=[
            {"id": 1, "name": "Copilot code review", "state": "active",
             "path": "dynamic/copilot-pull-request-reviewer/copilot-pull-request-reviewer"},
            {"id": 2, "name": "Copilot cloud agent", "state": "active", "path": "dynamic/copilot-swe-agent/copilot"},
            {"id": 3, "name": "Dependabot Updates", "state": "active", "path": "dynamic/dependabot/dependabot-updates"}])
        _, output = self.quiet_wait(self.census_wait)
        self.assertEqual(output["state"], "no-checks", output["reason"])
        self.assertEqual(output["observation"]["configured"]["workflows"], [])
        self.assertFalse([entry for entry in self.rest_requests() if "/actions/workflows" in entry["args"][1]])

    def test_a_commit_whose_only_runs_are_unbound_ends_no_checks(self) -> None:
        # A default-branch commit keeps getting scheduled and dispatched runs,
        # which say nothing about it.
        nightly = {".github/workflows/nightly.yml": "on:\n  schedule:\n    - cron: '0 3 * * *'\n"}
        self.write_scenario(commit=self.merge_commit(), census=[census(self.merge_run(101, "schedule", name="Nightly"))],
                            workflowDirs={self.MERGE: nightly})
        _, output = self.quiet_wait(lambda *extra, **options: self.commit_wait("--all-workflows", *extra, **options))
        self.assertEqual(output["state"], "no-checks", output["reason"])
        self.assertEqual(output["observation"]["configured"]["idle"], ["nightly.yml"])
        self.assertEqual([run["id"] for run in output["observation"]["unboundRuns"]], [101])

    def test_a_commit_no_workflow_runs_for_ends_no_checks(self) -> None:
        self.write_scenario(commit=self.merge_commit(), census=[census()], workflowDirs={self.MERGE: None})
        result, output = self.quiet_wait(lambda *extra, **options: self.commit_wait("--all-workflows", *extra, **options))
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "no-checks", output["reason"])
        recorded = dict(output["observation"]["configured"])
        self.assertTrue(recorded.pop("since"))
        self.assertEqual(recorded, {"workflows": [], "unread": [], "idle": [], "requiredChecks": [], "requiredWorkflows": []})
        self.assertIn("no workflow file in .github/workflows at the head starts on an event that runs for it", output["reason"])
        self.assertNotIn("requires", output["reason"])
        # A commit has no base whose protection could require a check.
        self.assertFalse([entry for entry in self.rest_requests() if "branches/" in entry["args"][1]])

    def lagging(self, listed: list[dict], hidden: list[dict], unread: list[int] = (), **scenario: object) -> dict:
        """A scenario whose run listing filtered by head_sha leaves out HIDDEN, and the runs of the UNREAD suites.

        Seen on 2 Dec 2026: the listing returned none of a commit's runs for an
        hour after both had passed, while the commit's check suites named them
        and each run read by its id.
        """
        state = census(*listed, *hidden)
        state["runPages"] = census(*listed)["runPages"]
        suites = [{"databaseId": item["run"]["check_suite_id"], "workflowRun": {"databaseId": item["run"]["id"]}}
                  for item in [*listed, *hidden] if item["run"].get("check_suite_id") is not None]
        suites += [{"databaseId": suite, "workflowRun": None} for suite in unread]
        return dict(census=[state], suites=suites,
                    runsById={str(item["run"]["id"]): item["run"] for item in hidden}, **scenario)

    def test_all_workflows_reads_the_runs_the_filtered_listing_leaves_out(self) -> None:
        for label, head, wait in (
            ("pull request", "b111111111111111111111111111111111111111", lambda: self.census_wait()),
            ("merge commit", self.MERGE, lambda: self.commit_wait("--all-workflows")),
        ):
            with self.subTest(label):
                self.reset_census()
                runs = [workflow_run(101, matrix_jobs(2), head=head, event="push", check_suite_id=501),
                        workflow_run(202, matrix_jobs(1, run_id=202), head=head, check_suite_id=502)]
                self.write_scenario(**self.lagging([], runs, commit=self.merge_commit()))
                result, output = wait()
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(output["state"], "satisfied", output["reason"])
                self.assertEqual([run["id"] for run in output["observation"]["runs"]], [101, 202])
                self.assertEqual(output["observation"]["listingLag"], {"suites": [501, 502], "readById": [101, 202], "unread": []})
                self.assertIn("GitHub's run listing for the head left out 2 runs, read by id", output["reason"])
                self.assertNotIn("noRuns", output["observation"])

    def test_a_run_named_a_moment_before_github_serves_it_is_read_again(self) -> None:
        # Seen on 7 Dec 2026: a run GitHub created two seconds earlier answered 404
        # and ended a 45-minute merge-commit wait as an operational error.
        runs = [workflow_run(101, matrix_jobs(2), head=self.MERGE, event="push", check_suite_id=501)]
        self.write_scenario(**self.lagging([], runs, commit=self.merge_commit(), notServedFirst=2))
        result, output = self.commit_wait("--all-workflows")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertGreaterEqual(output["metrics"]["retries"], 2)
        # Its jobs too: the run is listed, its jobs are not served yet.
        self.reset_census()
        Path(f"{self.counter}.unserved").unlink()
        self.write_scenario(census=[census(workflow_run(101, matrix_jobs(2)))], notServedFirst=1)
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertGreaterEqual(output["metrics"]["retries"], 1)

    def test_a_run_github_never_serves_holds_the_wait_to_its_deadline_and_is_named(self) -> None:
        self.write_scenario(census=[census(workflow_run(101, matrix_jobs(2)))], notServedFirst=10_000)
        result, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertIn("GitHub does not serve the jobs of workflow run 101 yet", output["reason"])
        self.assertIn("(GET repos/owner/repo/actions/runs/101/jobs?filter=latest", output["reason"])

    def test_an_error_names_the_request_that_failed(self) -> None:
        failed = subprocess.CompletedProcess(["gh"], 1, stdout="", stderr="gh: Not Found (HTTP 404)")
        with self.assertRaises(kgr_github.WaitError) as caught:
            kgr_github.Gh.fail(failed, status=404, request="GET repos/owner/repo/actions/runs/404404")
        self.assertEqual(str(caught.exception), "gh: Not Found (HTTP 404) (GET repos/owner/repo/actions/runs/404404)")
        self.assertTrue(kgr_github.not_found(caught.exception))
        # A request that merely contains 404 is not taken for a 404.
        failed = subprocess.CompletedProcess(["gh"], 1, stdout="", stderr="gh: Server Error (HTTP 500)")
        with self.assertRaises(kgr_github.WaitError) as caught:
            kgr_github.Gh.fail(failed, status=500, request="GET repos/owner/repo/compare/a404...b404")
        self.assertFalse(kgr_github.not_found(caught.exception))
        # Without a status, only the words count, never the digits, such as in a REST hold's end.
        self.assertFalse(kgr_github.not_found(kgr_github.WaitError("gh: took 404123 microseconds")))
        self.assertTrue(kgr_github.not_found(kgr_github.WaitError("gh: Not Found")))
        # A rate limit or a transient failure never says what exists.
        self.assertFalse(kgr_github.not_found(kgr_github.RateLimited("GitHub REST retry-after holds requests until 2026-12-19T14:52:31.404000Z")))
        self.assertFalse(kgr_github.not_found(kgr_github.TransientError("GitHub does not serve run 101 yet: Not Found", status=404)))

    def test_all_workflows_waits_for_a_run_the_listing_leaves_out_and_github_does_not_name(self) -> None:
        # Without the check suites, the one listed run that passed would make the census complete.
        self.write_scenario(**self.lagging([workflow_run(101, matrix_jobs(2), check_suite_id=501)], [], unread=[502]))
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertEqual(output["observation"]["listingLag"], {"suites": [502], "readById": [], "unread": [502]})
        self.assertEqual(output["reason"], (
            "deadline reached; GitHub's run listing for the head leaves out the workflow runs of its GitHub Actions "
            "check suites 502, and GitHub does not name those runs yet"
        ))

    def test_a_check_suite_without_a_listed_run_is_no_silent_head(self) -> None:
        # The head has a run GitHub has not listed: it is not waiting on mergeability.
        self.silent_pull(**self.lagging([], [], unread=[502]))
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertNotIn("noRuns", output["observation"])
        self.assertIn("check suites 502", output["reason"])

    def test_a_run_github_does_not_name_holds_a_cancelled_duplicate_rerun(self) -> None:
        # The unnamed run may still be going and share the rerun's concurrency group.
        self.write_scenario(**self.lagging(list(self.cancelled_duplicate()), [], unread=[999]))
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertIn("check suites 999", output["reason"])
        self.assertNotIn("rerun", output["reason"])

    def test_an_incomplete_or_overlapping_suite_census_is_read_again(self) -> None:
        listed = workflow_run(101, matrix_jobs(2), check_suite_id=501)
        suite = lambda number, run=None: {"databaseId": number, "workflowRun": {"databaseId": run} if run else None}
        for label, pages, error in (
            ("short", [{"totalCount": 2, "nodes": [suite(501, 101)]}], "listed 1 of 2"),
            ("overlapping", [{"totalCount": 2, "nodes": [suite(501, 101)]}, {"totalCount": 2, "nodes": [suite(501, 101)]}],
             "list suite 501 twice"),
            ("count changed", [{"totalCount": 2, "nodes": [suite(501, 101)]}, {"totalCount": 3, "nodes": [suite(502)]}],
             "count changed"),
        ):
            with self.subTest(label):
                self.reset_census()
                self.write_scenario(**self.lagging([listed], []), suitePages=pages)
                _, output = self.census_wait(deadline=self.short_deadline())
                # Without a complete suite census the one listed run would be the whole census.
                self.assertEqual(output["state"], "timed-out", output["reason"])
                self.assertIn(error, output["reason"])
                self.assertGreater(output["metrics"]["retries"], 0)

    def test_a_failed_last_read_keeps_what_the_wait_still_waited_for(self) -> None:
        self.write_scenario(pull=self.landed_pull(merge_tree="tree-merged"), failFrom=1)
        state = self.directory / "merge.json"
        arguments = (DELIVERY, "wait", "pr-merged", "--repo", "owner/repo", "--pr", "7",
                     "--head", "b111111111111111111111111111111111111111", "--interval", "0.05", "--state", str(state))
        # The first read must succeed before the deadline, so the helper gets room to start.
        room = (datetime.now(timezone.utc) + timedelta(seconds=STARTUP_ROOM)).isoformat()
        _, output = self.run_json(*arguments, "--deadline", room)
        self.assertEqual(output["state"], "timed-out")
        self.assertTrue(output["reason"].startswith("deadline reached; pull request remains open; the last read failed: "), output["reason"])
        # A resumed wait whose every read fails still knows it from the checkpoint.
        _, output = self.run_json(*arguments, "--deadline", self.short_deadline())
        self.assertTrue(output["reason"].startswith("deadline reached; pull request remains open; the last read failed: "), output["reason"])

    def test_an_interrupted_wait_keeps_what_it_still_waited_for(self) -> None:
        self.write_scenario(pull=self.landed_pull(merge_tree="tree-merged"))
        state = self.directory / "merge.json"
        arguments = [sys.executable, str(DELIVERY), "wait", "pr-merged", "--repo", "owner/repo", "--pr", "7",
                     "--head", "b111111111111111111111111111111111111111", "--interval", "0.05", "--state", str(state), "--json"]
        process = subprocess.Popen([*arguments, "--deadline", self.deadline()], cwd=self.directory, env=self.environment,
                                   stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
        end = time.monotonic() + WAIT_GUARD
        while time.monotonic() < end and "remains open" not in (state.read_text() if state.exists() else ""):
            time.sleep(0.05)
        process.terminate()
        stdout, _ = process.communicate(timeout=PROCESS_GUARD)
        self.assertEqual(json.loads(stdout)["state"], "cancelled")
        # Resumed with GitHub unreachable, it still says what it waited for.
        self.write_scenario(pull=self.landed_pull(merge_tree="tree-merged"), failFrom=0)
        _, output = self.run_json(*arguments[1:-1], "--deadline", self.short_deadline())
        self.assertTrue(output["reason"].startswith("deadline reached; pull request remains open; the last read failed: "), output["reason"])

    def test_the_listing_is_checked_against_rest_check_suites_while_graphql_is_rate_limited(self) -> None:
        self.write_scenario(**self.lagging([workflow_run(101, matrix_jobs(2), check_suite_id=501)], [], suitesRateLimited=True,
                                           restSuites=[{"id": 501}, {"id": 502}]))
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertEqual(output["observation"]["listingLag"], {"suites": [502], "readById": [], "unread": [502]})
        self.assertGreater(output["metrics"]["rateLimitFallbacks"], 0)

    def test_all_workflows_invalidates_a_changed_head(self) -> None:
        self.write_scenario(
            pull=pull("c222222222222222222222222222222222222222", []), census=[census(workflow_run(101, matrix_jobs(2)))],
            compare={"c222222222222222222222222222222222222222...b111111111111111111111111111111111111111": {"status": "behind"}},
        )
        _, output = self.census_wait()
        self.assertEqual(output["state"], "invalidated")
        self.assertEqual(output["observation"]["head"], "c222222222222222222222222222222222222222")
        self.assertIn("a later commit than the expected one", output["reason"])

    def test_all_workflows_waits_for_github_to_move_the_head_after_a_push(self) -> None:
        self.write_scenario(
            pullsByRequest=[pull("a000000000000000000000000000000000000000", [])] * 4 + [pull("b111111111111111111111111111111111111111", [])],
            census=[census(workflow_run(101, matrix_jobs(2)))],
            compare={"a000000000000000000000000000000000000000...b111111111111111111111111111111111111111": {"status": "ahead"}},
        )
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual(output["observation"]["head"], "b111111111111111111111111111111111111111")

    def test_all_workflows_refuses_a_pull_request_without_a_head(self) -> None:
        self.write_scenario(pull={"headRefOid": None}, census=[census(workflow_run(101, matrix_jobs(2)))])
        result, output = self.census_wait()
        self.assertEqual(result.returncode, 2)
        self.assertEqual(output["state"], "operational-error")
        self.assertIn("head", output["reason"])

    def test_all_workflows_refuses_malformed_run_or_job_pages(self) -> None:
        good = census(workflow_run(101, matrix_jobs(2)))
        missing_run_total = dict(good, runPages=[{"workflow_runs": good["runPages"][0]["workflow_runs"]}])
        missing_runs = dict(good, runPages=[{"total_count": 1}])
        missing_job_total = dict(good, jobPages={"101": [{"jobs": matrix_jobs(2)}]})
        other_head = census(workflow_run(101, matrix_jobs(2), head="c222222222222222222222222222222222222222"))
        for name, state in (
            ("missing run total", missing_run_total),
            ("missing runs", missing_runs),
            ("missing job total", missing_job_total),
            ("run on another head", other_head),
        ):
            with self.subTest(name):
                self.reset_census()
                self.write_scenario(census=[state])
                result, output = self.census_wait()
                self.assertEqual(result.returncode, 2, name)
                self.assertEqual(output["state"], "operational-error", name)

    def test_all_workflows_never_treats_an_incomplete_census_as_complete(self) -> None:
        good = census(workflow_run(101, matrix_jobs(2)))
        short_runs = dict(good, runPages=[{"total_count": 2, "workflow_runs": good["runPages"][0]["workflow_runs"]}])
        short_jobs = dict(good, jobPages={"101": [{"total_count": 39, "jobs": matrix_jobs(2)}]})
        racing = dict(good, runPages=[
            {"total_count": 1, "workflow_runs": good["runPages"][0]["workflow_runs"]},
            {"total_count": 2, "workflow_runs": []},
        ])
        for name, state in (("runs", short_runs), ("jobs", short_jobs), ("racing pages", racing)):
            with self.subTest(name):
                self.reset_census()
                self.write_scenario(census=[state])
                _, output = self.census_wait(deadline=self.short_deadline())
                self.assertEqual(output["state"], "timed-out", name)
                self.assertGreater(output["metrics"]["retries"], 0, name)

    def test_all_workflows_also_gates_named_third_party_checks(self) -> None:
        workflows = census(workflow_run(101, matrix_jobs(2)))
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [check("Vercel", "IN_PROGRESS", None)]),
            census=[workflows],
        )
        _, output = self.census_wait("--check", "Vercel", deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out")
        self.reset_census()
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [check("Vercel", "COMPLETED", "SUCCESS")]),
            census=[workflows],
        )
        _, output = self.census_wait("--check", "Vercel")
        self.assertEqual(output["state"], "satisfied")
        self.assertEqual(output["observation"]["checks"][0]["name"], "Vercel")

    def test_all_workflows_judges_a_commit_status_nobody_named(self) -> None:
        # A Vercel preview reports through a commit status, which no workflow run shows.
        workflows = census(workflow_run(101, matrix_jobs(2)))
        failed = {"__typename": "StatusContext", "id": "status-Vercel", "context": "Vercel", "state": "FAILURE",
                  "targetUrl": "https://example.invalid", "createdAt": "2026-08-12T08:00:00Z"}
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [failed]), census=[workflows])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "changed", output["reason"])
        self.assertIn("check Vercel: failure", output["reason"])
        self.reset_census()
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [{**failed, "state": "PENDING"}]), census=[workflows])
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.reset_census()
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [{**failed, "state": "SUCCESS"}]), census=[workflows])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])

    def test_all_workflows_judges_other_apps_check_runs_and_leaves_actions_checks_to_the_jobs(self) -> None:
        workflows = census(workflow_run(101, matrix_jobs(2)))
        actions = check("build", "COMPLETED", "SUCCESS", app="github-actions", event="pull_request", suite_id=101)
        review = check("Agent Review", "COMPLETED", "NEUTRAL", app="vercel")
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [actions, review, check("Preview Comments", "QUEUED", None, app="vercel")]),
            census=[workflows],
        )
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.reset_census()
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [actions, review, check("Preview Comments", "COMPLETED", "SUCCESS", app="vercel")]),
            census=[workflows],
        )
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertIn("the checks Agent Review, Preview Comments on the head succeeded", output["reason"])
        self.assertEqual(sorted(item["name"] for item in output["observation"]["checks"]), ["Agent Review", "Preview Comments"])

    def test_a_status_named_like_an_actions_job_is_judged_and_the_job_left_to_its_run(self) -> None:
        workflows = census(workflow_run(101, matrix_jobs(2)))
        actions = check("build", "COMPLETED", "SUCCESS", app="github-actions", event="pull_request", suite_id=101)
        status = {"__typename": "StatusContext", "id": "status-build", "context": "build", "state": "PENDING",
                  "targetUrl": "https://example.invalid", "createdAt": "2026-08-12T08:00:00Z"}
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [actions, status]), census=[workflows])
        _, output = self.census_wait(deadline=self.short_deadline())
        self.assertEqual(output["state"], "timed-out", output["reason"])
        self.assertIn("checks are not terminal: build", output["reason"])
        self.reset_census()
        self.write_scenario(pull=pull("b111111111111111111111111111111111111111", [actions, {**status, "state": "SUCCESS"}]), census=[workflows])
        _, output = self.census_wait()
        self.assertEqual(output["state"], "satisfied", output["reason"])
        self.assertEqual([item["source"] for item in output["observation"]["checks"]], ["status"])

    def test_only_github_actions_checks_are_left_to_the_run_census(self) -> None:
        import delivery_wait
        self.assertTrue(delivery_wait.is_actions_check({"source": "github-actions/7/pull_request", "event": "pull_request"}))
        self.assertTrue(delivery_wait.is_actions_check({"source": "github-actions"}))
        # GraphQL gives no app for one the token cannot see; its run's event still marks it.
        self.assertTrue(delivery_wait.is_actions_check({"source": "7/pull_request", "event": "pull_request"}))
        self.assertFalse(delivery_wait.is_actions_check({"source": "status"}))
        self.assertFalse(delivery_wait.is_actions_check({"source": "vercel", "event": None}))
        self.assertFalse(delivery_wait.is_actions_check({"source": "github-actions-helper", "event": None}))
        self.assertFalse(delivery_wait.is_actions_check({"source": "", "event": None}))

    def test_all_workflows_reports_a_failed_named_check_at_once_and_once(self) -> None:
        self.write_scenario(
            pull=pull("b111111111111111111111111111111111111111", [
                check("Preview", "IN_PROGRESS", None),
                check("Review", "COMPLETED", "FAILURE", "2026-08-12T08:00:00Z"),
                check("Review", "COMPLETED", "FAILURE", "2026-08-12T08:00:02Z"),
            ]),
            census=[census(workflow_run(101, matrix_jobs(2)))],
        )
        _, output = self.census_wait("--check", "Preview", "--check", "Review")
        self.assertEqual(output["state"], "changed")
        self.assertEqual(output["metrics"]["observations"], 1)
        self.assertEqual(output["reason"].count("check Review: failure"), 1)
        self.assertNotIn("Preview", output["reason"])


class MissingGhTests(unittest.TestCase):
    """While `brew upgrade` relinks gh, gh is missing from PATH for a few seconds."""

    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.bin = Path(directory.name)
        path = unittest.mock.patch.dict(os.environ, {"PATH": str(self.bin)})
        path.start()
        self.addCleanup(path.stop)

    def link_gh(self, _seconds):
        gh = self.bin / "gh"
        gh.write_text("#!/bin/sh\necho '{\"ok\": true}'\n")
        gh.chmod(0o755)

    def link_broken_gh(self):
        # On PATH, but its interpreter is missing: a failure no wait mends.
        gh = self.bin / "gh"
        gh.write_text("#!/nonexistent/sh\n")
        gh.chmod(0o755)

    def gh(self):
        return kgr_github.Gh(kgr_github.Metrics(time.monotonic()))

    def test_gh_relinked_during_the_call_is_used(self):
        # Only the helper's own sleep: subprocess sleeps too while it reaps gh.
        with unittest.mock.patch.object(kgr_github, "time", wraps=time) as clock:
            clock.sleep.side_effect = self.link_gh
            self.assertEqual(self.gh().run(["api", "rate_limit"]), {"ok": True})
        clock.sleep.assert_called_once_with(kgr_github.MISSING_POLL)

    def test_absent_gh_fails_after_the_grace(self):
        with unittest.mock.patch.multiple(kgr_github, MISSING_GRACE=0.3, MISSING_POLL=0.05):
            started = time.monotonic()
            with self.assertRaisesRegex(kgr_github.WaitError, r"gh is not installed or not on PATH: still missing after 0.3s"):
                self.gh().run(["api", "rate_limit"])
        self.assertTrue(0.3 <= time.monotonic() - started < 5)

    def test_gh_on_path_that_cannot_start_fails_at_once(self):
        self.link_broken_gh()
        with unittest.mock.patch.object(kgr_github.time, "sleep", side_effect=AssertionError("no wait expected")):
            with self.assertRaisesRegex(kgr_github.WaitError, "gh could not run"):
                self.gh().run(["api", "rate_limit"])

    def test_a_stop_during_the_look_keeps_a_relinked_gh_from_starting(self):
        gh = self.gh()
        stopped = []
        gh.halt = lambda: bool(stopped)

        def stop_while_relinking(seconds):
            self.link_gh(seconds)
            stopped.append(True)

        with unittest.mock.patch.object(kgr_github.time, "sleep", side_effect=stop_while_relinking), \
                unittest.mock.patch.object(kgr_github.subprocess, "run", wraps=kgr_github.subprocess.run) as run:
            with self.assertRaisesRegex(kgr_github.TransientError, "gh is not on PATH"):
                gh.run(["api", "rate_limit"])
        self.assertEqual(run.call_count, 1)

    def test_a_stop_as_gh_is_relinked_keeps_it_from_starting(self):
        gh = self.gh()
        stopped = []
        gh.halt = lambda: bool(stopped)
        run = kgr_github.subprocess.run
        starts = []

        def missing_then_stopped(*args, **kwargs):
            starts.append(args)
            if len(starts) == 1:
                # gh is linked again and the stop arrives before the look goes on.
                self.link_gh(0)
                stopped.append(True)
                raise FileNotFoundError("gh")
            return run(*args, **kwargs)

        with unittest.mock.patch.object(kgr_github.subprocess, "run", side_effect=missing_then_stopped):
            with self.assertRaisesRegex(kgr_github.TransientError, "gh is not on PATH"):
                gh.run(["api", "rate_limit"])
        self.assertEqual(len(starts), 1)

    def test_wait_deadline_ends_the_look_for_a_missing_gh(self):
        gh = self.gh()
        started = time.monotonic()
        result = kgr_github.wait_for_transition(
            kind="checks-terminal", identity={}, observe=lambda: gh.run(["api", "rate_limit"]),
            classify=lambda _observation: ("satisfied", "read"), state_path=None,
            deadline=time.time() + 0.5, interval=0.1, metrics=gh.metrics, limits=gh,
        )
        self.assertEqual(result["state"], "timed-out")
        self.assertIn("gh is not on PATH", result["reason"])
        self.assertLess(time.monotonic() - started, 5)
        self.assertIsNone(gh.halt)

    def test_a_wait_with_no_gh_ends_at_its_deadline(self):
        started = time.monotonic()
        completed = subprocess.run(
            [sys.executable, str(DELIVERY), "wait", "checks-terminal", "--repo", "example-org/app",
             "--head", "3f786850e387550fdab836ed7e6dc881de23001b", "--all-workflows", "--deadline", "2s",
             "--state", str(self.bin / "state.json"), "--json"],
            capture_output=True, text=True, timeout=PROCESS_GUARD,
        )
        output = json.loads(completed.stdout)
        self.assertEqual((completed.returncode, output["state"]), (0, "timed-out"))
        self.assertIn("gh is not on PATH", output["reason"])
        self.assertLess(time.monotonic() - started, 30)


if __name__ == "__main__":
    unittest.main()
