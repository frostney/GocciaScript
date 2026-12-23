"""merged_worktrees.py against real repositories, with a fake `gh` that answers as GitHub would."""
import contextlib
import importlib.util
import io
import json
import os
import re
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from unittest import mock

SKILL = Path(__file__).resolve().parents[1]
SCRIPT = SKILL / "scripts/merged_worktrees.py"
SPEC = importlib.util.spec_from_file_location("merged_worktrees", SCRIPT)
helper = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = helper  # dataclasses look the module up by name through Python 3.14
SPEC.loader.exec_module(helper)

REPO = "example-org/app"
OLD = time.time() - 3 * 24 * 60 * 60

FAKE_GH = r'''
import json, os, sys, urllib.parse
state = json.load(open(os.environ["FAKE_GH_STATE"]))
with open(os.environ["FAKE_GH_LOG"], "a") as log:
    log.write(json.dumps(sys.argv[1:]) + "\n")
args = sys.argv[2:]
include = "--include" in args
path = [a for a in args if a != "--include"][0]
core = state.get("core", {"remaining": 5000, "limit": 5000, "reset": 4102444800})
with open(os.environ["FAKE_GH_LOG"]) as log:
    counted = sum(1 for line in log if "rate_limit" not in line)
remaining = max(0, core["remaining"] - counted)
if path == "rate_limit":
    print(json.dumps({"resources": {"core": {"remaining": remaining, "limit": core["limit"], "reset": core["reset"]}}}))
    sys.exit(0)

def answer(status, body, error=None):
    if include:
        print(f"HTTP/2.0 {status} X\r\nX-Ratelimit-Limit: {core['limit']}\r\nX-Ratelimit-Remaining: {remaining}\r\n"
              f"X-Ratelimit-Reset: {core['reset']}\r\nX-Ratelimit-Resource: core\r\n\r\n{json.dumps(body)}")
    else:
        print(json.dumps(body))
    if error:
        sys.stderr.write(error + "\n")
    sys.exit(1 if error else 0)

if state.get("fail"):
    sys.stderr.write(state["fail"] + "\n"); sys.exit(1)
if remaining == 0:
    answer(403, {"message": "API rate limit exceeded"}, "gh: API rate limit exceeded (HTTP 403)")
if state.get("refuse"):
    print('HTTP/2.0 429 X\r\nRetry-After: 120\r\n\r\n{"message": "secondary rate limit"}')
    sys.stderr.write("gh: You have exceeded a secondary rate limit (HTTP 429)\n"); sys.exit(1)
route, _, query = path.partition("?")
parts = route.split("/")
name = "/".join(parts[1:3])
if name not in state["repos"]:
    answer(404, {"message": "Not Found"}, "gh: Not Found (HTTP 404)")
if len(parts) == 3:
    answer(200, state["repos"][name])
if parts[3] == "pulls":
    owner, branch = urllib.parse.parse_qs(query)["head"][0].split(":", 1)
    answer(200, [p for p in state["pulls"] if p["base"] == name and p["head"]["ref"] == branch
                 and p["head"]["repo"]["full_name"].split("/")[0].lower() == owner.lower()])
if parts[3] == "compare":
    status = state.get("compare", {}).get(urllib.parse.unquote(parts[4]))
    if status is None:
        answer(404, {"message": "Not Found"}, "gh: Not Found (HTTP 404)")
    answer(200, {"status": status})
if parts[3] == "commits":
    sha = parts[4]
    if sha not in state.get("pushed", []):
        answer(422, {"message": "No commit found"}, f"gh: No commit found for SHA: {sha} (HTTP 422)")
    answer(200, [p for p in state["pulls"] if p["base"] == name and p["head"]["sha"] == sha])
sys.stderr.write("unexpected " + path + "\n"); sys.exit(1)
'''


def age(*tops):
    """Make every file and directory under each top look untouched for three days."""
    for top in tops:
        for directory, dirs, files in os.walk(top, topdown=False):
            for name in files + dirs:
                os.utime(os.path.join(directory, name), (OLD, OLD), follow_symlinks=False)
            os.utime(directory, (OLD, OLD))


class Fixture(unittest.TestCase):
    def setUp(self):
        # Resolved, as git records worktree paths: on macOS the temporary directory is reached through a symlink.
        self.temp = Path(tempfile.mkdtemp(prefix="merged-worktrees-")).resolve()
        self.addCleanup(shutil.rmtree, self.temp, True)
        bin_dir = self.temp / "bin"
        bin_dir.mkdir()
        gh = bin_dir / "gh"
        gh.write_text(f"#!{sys.executable}\n{FAKE_GH}", encoding="utf-8")
        gh.chmod(0o755)
        self.state = {"repos": {REPO: {"full_name": REPO, "default_branch": "main"}}, "pulls": [], "pushed": [],
                      "compare": {}}
        self.state_file, self.log = self.temp / "gh.json", self.temp / "gh.log"
        self.home = self.temp / "home"
        self.home.mkdir()
        self.env = {**os.environ, "PATH": f"{bin_dir}{os.pathsep}{os.environ['PATH']}", "HOME": str(self.home),
                    "XDG_CONFIG_HOME": str(self.home / ".config"), "XDG_CACHE_HOME": str(self.home / ".cache"),
                    "GIT_CONFIG_NOSYSTEM": "1",
                    # Each commit would otherwise start a detached `git maintenance run --auto`, whose
                    # objects/maintenance.lock can vanish while age() walks the fixture.
                    "GIT_CONFIG_COUNT": "1", "GIT_CONFIG_KEY_0": "maintenance.auto", "GIT_CONFIG_VALUE_0": "false",
                    "GIT_AUTHOR_NAME": "Test", "GIT_AUTHOR_EMAIL": "test@example.com",
                    "GIT_COMMITTER_NAME": "Test", "GIT_COMMITTER_EMAIL": "test@example.com",
                    "FAKE_GH_STATE": str(self.state_file), "FAKE_GH_LOG": str(self.log)}
        for key in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE"):
            self.env.pop(key, None)
        self.main = self.temp / "app"
        self.git(self.temp, "init", "-q", "-b", "main", str(self.main))
        (self.main / "a.txt").write_text("a\n")
        (self.main / ".gitignore").write_text(
            "node_modules/\nbuild/\n.env\n.env.local\n.agent/\n*.tsbuildinfo\n", encoding="utf-8")
        self.git(self.main, "add", ".")
        self.git(self.main, "commit", "-q", "-m", "first")
        self.git(self.main, "remote", "add", "origin", f"https://github.com/{REPO}.git")
        self.git(self.main, "update-ref", "refs/remotes/origin/main", "HEAD")
        self.number = 0

    def git(self, cwd, *args):
        result = subprocess.run(["git", *args], cwd=cwd, env=self.env, capture_output=True, text=True)
        self.assertEqual(result.returncode, 0, result.stderr)
        return result.stdout.strip()

    def worktree(self, name, branch=None, commit=True):
        """A linked worktree on BRANCH (detached when None) with one commit of its own."""
        path = self.temp / name
        args = ["worktree", "add", "-q"] + (["-b", branch, str(path)] if branch else ["--detach", str(path)])
        self.git(self.main, *args)
        if commit:
            (path / f"{name}.txt").write_text(name + "\n")
            self.git(path, "add", ".")
            self.git(path, "commit", "-q", "-m", name)
        return path, self.git(path, "rev-parse", "HEAD")

    def pull(self, branch, sha, state="merged"):
        self.number += 1
        self.state["pulls"].append({
            "number": self.number, "base": REPO, "state": "open" if state == "open" else "closed",
            "merged_at": "2026-12-01T00:00:00Z" if state == "merged" else None,
            "head": {"ref": branch, "sha": sha, "repo": {"full_name": REPO}}})
        return self.number

    def merged(self, name, branch=None):
        branch = branch or f"lane/{name}"
        path, sha = self.worktree(name, branch)
        number = self.pull(branch, sha)
        return path, sha, number

    def declaring(self, name, config, ignores):
        """A merged worktree whose own commit declares CONFIG in .github/merged-worktrees.json and ignores IGNORES."""
        branch = f"lane/{name}"
        path, _ = self.worktree(name, branch, commit=False)
        (path / ".github").mkdir()
        (path / ".github/merged-worktrees.json").write_text(json.dumps(config))
        (path / ".gitignore").write_text((path / ".gitignore").read_text() + "".join(f"{i}\n" for i in ignores))
        self.git(path, "add", ".")
        self.git(path, "commit", "-q", "-m", "declare")
        self.pull(branch, self.git(path, "rev-parse", "HEAD"))
        return path

    def write(self, root, *names):
        for name in names:
            (root / name).parent.mkdir(parents=True, exist_ok=True)
            (root / name).write_text("x")

    def age_all(self):
        age(*[p for p in self.temp.iterdir() if p.name not in ("bin", "home")])

    def helper(self, *args, cwd=None):
        self.state_file.write_text(json.dumps(self.state), encoding="utf-8")
        result = subprocess.run([sys.executable, str(SCRIPT), "--json", *args], cwd=cwd or self.home,
                                env=self.env, capture_output=True, text=True, timeout=120)
        try:
            report = json.loads(result.stdout)
        except json.JSONDecodeError:
            self.fail(f"no JSON (exit {result.returncode}): {result.stdout}\n{result.stderr}")
        report["exit"] = result.returncode
        report["by"] = {Path(w["path"]).name: w for w in report["worktrees"]}
        return report

    def in_process(self, *args, after_judge=None):
        """Run main() in this process, calling AFTER_JUDGE(path) once each worktree's check took its snapshot."""
        self.state_file.write_text(json.dumps(self.state), encoding="utf-8")
        judge = helper.Run.judge

        def judged(run, top, *rest):
            found = judge(run, top, *rest)
            if after_judge and found[1] is not None:
                after_judge(Path(top))
            return found

        out = io.StringIO()
        here = os.getcwd()
        os.chdir(self.home)
        try:
            with mock.patch.dict(os.environ, self.env, clear=True), mock.patch.object(helper.Run, "judge", judged), \
                    contextlib.redirect_stdout(out):
                code = helper.main(["--json", *args])
        finally:
            os.chdir(here)
        report = json.loads(out.getvalue())
        report["exit"] = code
        report["by"] = {Path(w["path"]).name: w for w in report["worktrees"]}
        return report

    def registered(self):
        return [Path(line.split(" ", 1)[1]).name for line in
                self.git(self.main, "worktree", "list", "--porcelain").splitlines() if line.startswith("worktree ")]

    def branch_exists(self, branch):
        result = subprocess.run(["git", "rev-parse", "--verify", "-q", f"refs/heads/{branch}"], cwd=self.main,
                                env=self.env, capture_output=True)
        return result.returncode == 0


class RemovalTests(Fixture):
    def test_a_merged_clean_worktree_is_removed_with_its_branch(self):
        path, sha, number = self.merged("done")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["exit"], 0, report)
        done = report["by"]["done"]
        self.assertEqual((done["outcome"], done["merged"], done["pullRequest"], done["head"]),
                         ("removed", True, number, sha))
        self.assertEqual(done["branchOutcome"], "deleted branch lane/done")
        self.assertFalse(path.exists())
        self.assertEqual(self.registered(), ["app"])
        self.assertFalse(self.branch_exists("lane/done"))
        self.assertFalse(report["dryRun"])

    def test_without_remove_nothing_changes(self):
        path, _, _ = self.merged("done")
        self.age_all()
        report = self.helper(str(self.main))
        self.assertEqual(report["by"]["done"]["outcome"], "would-remove")
        self.assertTrue(report["dryRun"])
        self.assertTrue(path.exists())
        self.assertTrue(self.branch_exists("lane/done"))

    def test_text_output_names_each_outcome(self):
        self.merged("done")
        self.worktree("open", "lane/open")
        self.pull("lane/open", self.git(self.temp / "open", "rev-parse", "HEAD"), state="open")
        self.age_all()
        self.state_file.write_text(json.dumps(self.state), encoding="utf-8")
        result = subprocess.run([sys.executable, str(SCRIPT), str(self.main)], cwd=self.home, env=self.env,
                                capture_output=True, text=True)
        self.assertEqual(result.returncode, 0, result.stderr)
        lines = sorted(result.stdout.splitlines())
        self.assertRegex(lines[0], r"^kept: .*/open \(open pull request #2 from lane/open\)$")
        self.assertRegex(lines[1], r"^would remove: .*/done \(merged in #1; would delete branch lane/done")

    def test_text_output_survives_a_name_that_is_not_utf8(self):
        self.merged("done")
        path, _, _ = self.merged("odd")
        (path / ".agent").mkdir()
        try:
            (path / ".agent" / os.fsdecode(b"n\xe9.md")).write_text("note\n")
        except (OSError, UnicodeError):
            self.skipTest("this filesystem takes only UTF-8 names")
        self.age_all()
        self.state_file.write_text(json.dumps(self.state), encoding="utf-8")
        result = subprocess.run([sys.executable, "-X", "utf8=0", str(SCRIPT), "--remove", str(self.main)],
                                cwd=self.home, env={**self.env, "LC_ALL": "C.UTF-8", "PYTHONIOENCODING": "utf-8"},
                                capture_output=True)
        self.assertEqual(result.returncode, 0, result.stderr)
        lines = sorted(result.stdout.decode().splitlines())
        self.assertRegex(lines[0], r"^kept: .*/odd \(ignored \.agent/n\\udce9\.md is an agent's note\)$")
        self.assertRegex(lines[1], r"^removed: .*/done ")

    def test_a_detached_worktree_the_default_branch_contains_is_removed(self):
        path, _ = self.worktree("detached", commit=False)
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["detached"]["outcome"], "removed", report)
        self.assertIsNone(report["by"]["detached"]["branchOutcome"])
        self.assertFalse(path.exists())

    def test_regenerable_ignored_files_and_delivery_wait_state_are_removed(self):
        path, _, _ = self.merged("built")
        self.write(path, "node_modules/pkg/.env", "build/out.js", "app.tsbuildinfo",
                   ".agent/waits/pr-merged-0123456789ab.json", ".agent/waits/pr-merged-0123456789ab.json.lock")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["built"]["outcome"], "removed", report)

    def test_delivery_wait_state_alone_is_removed(self):
        path, _, _ = self.merged("waited")
        (path / ".agent/waits").mkdir(parents=True)
        for name in ("checks-terminal-0123456789ab.json", "checks-terminal-0123456789ab.json.lock", "wait.x1y2.tmp"):
            (path / ".agent/waits" / name).write_text("{}")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["waited"]["outcome"], "removed", report)
        self.assertFalse(path.exists())

    def test_a_repository_declares_what_else_it_regenerates(self):
        path = self.declaring("declared", {"regenerable": [".pkg/", "pkg.cfg"]}, [".pkg/", "pkg.cfg"])
        self.write(path, ".pkg/archives/cli-1.0.tar.gz", "pkg.cfg")
        self.age_all()
        self.assertEqual(self.helper(str(self.main))["by"]["declared"]["outcome"], "would-remove")
        (path / ".pkg/.env").write_text("TOKEN=1\n")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["declared"]["reasons"],
                         ["ignored .pkg/.env is not build output or a copy of the main worktree's file"])

    def test_an_unusable_declaration_keeps_the_worktree(self):
        self.declaring("misdeclared", {"regenerable": [".agent/"]}, [])
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["misdeclared"]["reasons"],
                         ["its .github/merged-worktrees.json names .agent/, which is not a relative path outside .agent/"])

    def test_generated_code_named_after_a_secret_in_build_output_is_removed(self):
        self.git(self.main, "config", "core.excludesFile", str(self.home / "ignore"))
        (self.home / "ignore").write_text(".next/\ndist/\n")
        path, _, _ = self.merged("chunks")
        chunk = ".next/server/chunks/1q_modules_@aws-sdk_credential-provider-web-identity_dist-es_index_0p.js"
        self.write(path, chunk, f"{chunk}.map", ".next/server/chunks/src_server_sharedSecret_ts_1e._.js",
                   "build/secrets/client.mjs", "dist/credentials.d.ts", "dist/credentials.d.ts.map")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["chunks"]["outcome"], "removed", report)

    def test_a_declared_path_clears_generated_code_named_after_a_secret(self):
        path = self.declaring("declaredcode", {"regenerable": [".pkg/"]}, [".pkg/"])
        self.write(path, ".pkg/secret-store.cjs", ".pkg/secret-store.cjs.map")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["declaredcode"]["outcome"], "removed", report)

    def test_a_dependency_tree_counts_whole_built_in_or_declared(self):
        dbt = "transform/dbt_packages/dbt_utils/integration_tests/.env/bigquery.env"
        vendored = "transform/vendor_packages/utils/integration_tests/.env/postgres.env"
        path = self.declaring("deps", {"dependencies": ["transform/vendor_packages/"]},
                              ["transform/dbt_packages/", "transform/vendor_packages/"])
        self.write(path, dbt, vendored, "transform/dbt_packages/dbt_utils/supported_adapters.env")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["deps"]["outcome"], "removed", report)

    def test_delivery_wait_state_left_below_another_directory_is_removed(self):
        path, _, _ = self.merged("strayed")
        self.write(path, ".agents/skills/delivery-wait/.agent/waits/checks-terminal-0123456789ab.json",
                   ".agents/skills/delivery-wait/scripts/.agent/waits/pr-merged-0123456789ab.json.lock")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["strayed"]["outcome"], "removed", report)

    def test_an_ignored_file_identical_to_the_main_worktrees_is_a_copy(self):
        path, _, _ = self.merged("copied")
        (self.main / ".env.local").write_text("TOKEN=1\n")
        shutil.copy2(self.main / ".env.local", path / ".env.local")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["copied"]["outcome"], "removed", report)
        self.assertEqual((self.main / ".env.local").read_text(), "TOKEN=1\n")

    def test_a_worktree_this_run_just_merged_may_have_changed_today(self):
        path, _, _ = self.merged("fresh")
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["fresh"]["outcome"], "kept")
        self.assertRegex(report["by"]["fresh"]["reasons"][0], r"^changed in the last day: ")
        report = self.helper("--remove", "--just-merged", str(path), str(self.main))
        self.assertEqual(report["by"]["fresh"]["outcome"], "removed", report)

    def test_a_linked_worktree_path_judges_that_worktree_alone(self):
        one, _, _ = self.merged("one")
        two, _, _ = self.merged("two")
        self.age_all()
        report = self.helper("--remove", str(one))
        self.assertEqual(list(report["by"]), ["one"])
        self.assertFalse(one.exists())
        self.assertTrue(two.exists())

    def test_a_branch_tracking_the_default_branch_is_judged_by_its_own_name(self):
        path, sha = self.worktree("tracking", "lane/tracking")
        self.git(path, "branch", "--set-upstream-to", "origin/main")
        self.pull("lane/tracking", sha)
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["tracking"]["outcome"], "removed", report)

    def test_github_shows_containment_when_local_refs_cannot(self):
        path, sha = self.worktree("ahead", None)  # detached at a commit local origin/main lacks
        self.state["compare"][f"main...{sha}"] = "behind"
        other, other_sha = self.worktree("elsewhere", "lane/elsewhere")
        pushed_head = "f" * 40  # the pull request's head, which this clone never fetched
        self.state["pulls"].append({"number": 9, "base": REPO, "state": "closed", "merged_at": "2026-12-01T00:00:00Z",
                                    "head": {"ref": "lane/elsewhere", "sha": pushed_head, "repo": {"full_name": REPO}}})
        self.state["compare"][f"{pushed_head}...{other_sha}"] = "behind"
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["ahead"]["outcome"], "removed", report)
        self.assertEqual(report["by"]["elsewhere"]["outcome"], "removed", report)
        self.assertEqual(report["by"]["elsewhere"]["pullRequest"], 9)

    def test_a_bare_repository_path_judges_its_worktrees(self):
        bare = self.temp / "bare.git"
        self.git(self.temp, "clone", "-q", "--bare", str(self.main), str(bare))
        self.git(bare, "remote", "set-url", "origin", f"https://github.com/{REPO}.git")
        self.git(bare, "update-ref", "refs/remotes/origin/main", "main")
        path = self.temp / "from-bare"
        self.git(bare, "worktree", "add", "-q", "--detach", str(path), "main")
        self.age_all()
        report = self.helper("--remove", str(bare))
        self.assertEqual(report["by"]["from-bare"]["outcome"], "removed", report)
        self.assertFalse(path.exists())

    def test_an_upstream_with_an_open_pull_request_does_not_keep_a_merged_branch(self):
        path, sha, _ = self.merged("flow", "feat/flow")
        self.git(self.main, "update-ref", "refs/remotes/origin/develop", "main")
        self.git(path, "branch", "--set-upstream-to", "origin/develop")
        self.pull("develop", sha, state="open")
        self.age_all()
        self.assertEqual(self.helper("--remove", str(self.main))["by"]["flow"]["outcome"], "removed")

    def test_an_error_after_removal_still_reports_the_removal(self):
        path, _, _ = self.merged("half")
        self.age_all()
        with mock.patch.object(helper, "delete_branch_if_unmoved", side_effect=RuntimeError("boom")):
            report = self.in_process("--remove", str(self.main))
        self.assertEqual(report["exit"], 2)
        self.assertEqual(report["by"]["half"]["outcome"], "removed")
        self.assertIn("then failed: RuntimeError: boom", report["by"]["half"]["branchOutcome"])
        self.assertFalse(path.exists())

    def test_worktrees_with_relative_paths_are_removed(self):
        # worktree.useRelativePaths writes each .git file and gitdir file relative to the other's location.
        self.git(self.main, "config", "worktree.useRelativePaths", "true")
        present, _, _ = self.merged("relative")
        deleted, _, _ = self.merged("deleted")
        self.assertFalse(Path(self.main / ".git/worktrees/relative/gitdir").read_text().startswith("/"))
        shutil.rmtree(deleted)
        self.age_all()
        report = self.helper("--remove", "--checkout-deleted", str(deleted), str(self.main))
        self.assertEqual(report["by"]["relative"]["outcome"], "removed", report)
        self.assertEqual(report["by"]["deleted"]["outcome"], "removed", report)
        self.assertFalse(present.exists())
        self.assertEqual(self.registered(), ["app"])

    def test_a_deleted_checkout_named_through_a_symlink_is_removed(self):
        # On macOS /tmp and $TMPDIR are symlinks into /private, and git records the resolved path.
        deleted, _, _ = self.merged("linked")
        shutil.rmtree(deleted)
        alias = self.temp / "alias"
        alias.symlink_to(self.temp, target_is_directory=True)
        self.age_all()
        report = self.helper("--remove", "--checkout-deleted", str(alias / "linked"), str(self.main))
        self.assertEqual(report["errors"], [], report)
        self.assertEqual(report["by"]["linked"]["outcome"], "removed", report)
        self.assertEqual(self.registered(), ["app"])

    def test_a_path_that_resolves_to_two_missing_worktrees_names_neither(self):
        # After deletion, two is a symlink to one: both registered paths resolve to the same place.
        one, _, _ = self.merged("one")
        two, _, _ = self.merged("two")
        shutil.rmtree(one)
        shutil.rmtree(two)
        two.symlink_to(one, target_is_directory=True)
        alias = self.temp / "alias"
        alias.symlink_to(self.temp, target_is_directory=True)
        self.age_all()
        report = self.helper("--remove", "--checkout-deleted", str(alias / "one"), str(self.main))
        self.assertEqual(report["errors"], [], report)
        for name in ("one", "two"):
            self.assertEqual(report["by"][name]["outcome"], "kept", report)
            self.assertIn("another missing worktree matches", report["by"][name]["reasons"][0])
        # The path as git registered it names that worktree alone. A dry run: git refuses to remove a
        # registered path that is now a symlink, so only the selection is under test here.
        report = self.helper("--checkout-deleted", str(two), str(self.main))
        self.assertEqual(report["errors"], [], report)
        self.assertEqual(report["by"]["two"]["outcome"], "would-remove", report)
        self.assertEqual(report["by"]["one"]["outcome"], "kept", report)

    def test_a_path_that_resolves_to_missing_worktrees_of_two_repositories_names_neither(self):
        one, _, _ = self.merged("one")
        other = self.temp / "other"
        self.git(self.temp, "init", "-q", "-b", "main", str(other))
        (other / "o.txt").write_text("o\n")
        self.git(other, "add", ".")
        self.git(other, "commit", "-q", "-m", "other")
        elsewhere = self.temp / "elsewhere"
        self.git(other, "worktree", "add", "-q", "-b", "lane/elsewhere", str(elsewhere))
        shutil.rmtree(one)
        shutil.rmtree(elsewhere)
        elsewhere.symlink_to(one, target_is_directory=True)
        alias = self.temp / "alias"
        alias.symlink_to(self.temp, target_is_directory=True)
        self.age_all()
        # Not the path either repository registered: it resolves to both.
        report = self.helper("--remove", "--checkout-deleted", str(alias / "one"), str(self.main), str(other))
        self.assertEqual(report["errors"], [], report)
        for name in ("one", "elsewhere"):
            self.assertEqual(report["by"][name]["outcome"], "kept", report)
            self.assertIn("another missing worktree matches", report["by"][name]["reasons"][0])
        self.assertIn("one", self.registered())

    def test_missing_worktrees_of_two_repositories_at_one_path_are_each_judged(self):
        shared, _, _ = self.merged("shared")
        shutil.rmtree(shared)
        other = self.temp / "other"
        self.git(self.temp, "init", "-q", "-b", "main", str(other))
        (other / "o.txt").write_text("o\n")
        self.git(other, "add", ".")
        self.git(other, "commit", "-q", "-m", "other")
        self.git(other, "worktree", "add", "-q", "-b", "lane/shared", str(shared))
        shutil.rmtree(shared)
        self.age_all()
        report = self.helper("--remove", "--checkout-deleted", str(shared), str(self.main), str(other))
        self.assertEqual(report["errors"], [], report)
        judged = [w for w in report["worktrees"] if w["path"] == str(shared)]
        self.assertEqual(len(judged), 2, report)
        for outcome in judged:
            self.assertEqual(outcome["outcome"], "kept", report)
            self.assertIn("another missing worktree matches", outcome["reasons"][0])
            self.assertEqual(outcome["lock"], "locked it so git gc cannot prune it", report)

    def test_both_spellings_of_a_deleted_checkout_name_it(self):
        deleted, _, _ = self.merged("spelled")
        shutil.rmtree(deleted)
        alias = self.temp / "alias"
        alias.symlink_to(self.temp, target_is_directory=True)
        self.age_all()
        report = self.helper("--remove", "--checkout-deleted", str(deleted), "--checkout-deleted",
                             str(alias / "spelled"), str(self.main))
        self.assertEqual(report["errors"], [], report)
        self.assertEqual(report["exit"], 0, report)
        self.assertEqual(report["by"]["spelled"]["outcome"], "removed", report)
        self.assertEqual(self.registered(), ["app"])

    def test_a_branch_is_deleted_only_while_it_points_at_the_proven_head(self):
        _, first, _ = self.merged("moved")
        self.git(self.main, "worktree", "remove", str(self.temp / "moved"))
        self.assertEqual(helper.delete_branch_if_unmoved(str(self.main / ".git"), "lane/moved", "0" * 40),
                         f"kept branch lane/moved: it moved to {first[:12]} after the check")
        self.assertTrue(self.branch_exists("lane/moved"))
        self.assertEqual(helper.delete_branch_if_unmoved(str(self.main / ".git"), "lane/moved", first),
                         "deleted branch lane/moved")
        self.assertFalse(self.branch_exists("lane/moved"))


class KeptTests(Fixture):
    def assert_kept(self, name, pattern, *args):
        self.age_all()
        report = self.helper("--remove", *args, str(self.main))
        self.assertEqual(report["exit"], 0, report)
        found = report["by"][name]
        self.assertEqual(found["outcome"], "kept", found)
        self.assertTrue(any(re.search(pattern, r) for r in found["reasons"]), found["reasons"])
        self.assertIn(name, self.registered())
        return found

    def test_an_open_pull_request_keeps_it(self):
        path, sha = self.worktree("open", "lane/open")
        self.pull("lane/open", sha, state="open")
        found = self.assert_kept("open", r"^open pull request #1 from lane/open$")
        self.assertFalse(found["merged"])
        self.assertTrue(self.branch_exists("lane/open"))

    def test_a_closed_unmerged_pull_request_keeps_it(self):
        _, sha = self.worktree("closed", "lane/closed")
        self.pull("lane/closed", sha, state="closed")
        self.assert_kept("closed", r"^pull request #1 was closed unmerged, and origin/main here does not hold its change$")

    def test_the_default_branch_is_never_merged(self):
        self.git(self.main, "switch", "-q", "-c", "parking")
        self.git(self.main, "worktree", "add", "-q", str(self.temp / "trunk"), "main")
        self.assert_kept("trunk", r"^it is on the default branch$")

    def test_a_tracked_change_keeps_it(self):
        path, _, _ = self.merged("dirty")
        (path / "a.txt").write_text("changed\n")
        self.assert_kept("dirty", r"^changes or untracked files: ")

    def test_an_untracked_file_keeps_it_even_when_status_hides_them(self):
        path, _, _ = self.merged("untracked")
        self.git(self.main, "config", "status.showUntrackedFiles", "no")
        (path / "notes.md").write_text("mine\n")
        self.assert_kept("untracked", r"notes\.md")

    def test_an_ignored_env_file_that_is_not_a_copy_keeps_it(self):
        path, _, _ = self.merged("secret")
        (path / ".env").write_text("TOKEN=mine\n")
        self.assert_kept("secret", r"^ignored \.env is not build output")

    def test_an_ignored_env_file_that_differs_from_the_main_worktrees_keeps_it(self):
        path, _, _ = self.merged("changed")
        (self.main / ".env.local").write_text("TOKEN=1\n")
        (path / ".env.local").write_text("TOKEN=2\n")
        self.assert_kept("changed", r"^ignored \.env\.local ")

    def test_an_env_file_inside_build_output_keeps_it(self):
        path, _, _ = self.merged("buildenv")
        (path / "build").mkdir()
        (path / "build/.env").write_text("TOKEN=mine\n")
        self.assert_kept("buildenv", r"^ignored build/\.env ")

    def test_an_agent_note_keeps_it(self):
        path, _, _ = self.merged("noted")
        (path / ".agent/waits").mkdir(parents=True)
        (path / ".agent/waits/pr-merged-0123456789ab.json").write_text("{}")
        (path / ".agent/HANDOFF.md").write_text("next steps\n")
        self.assert_kept("noted", r"^ignored \.agent/HANDOFF\.md ")

    def test_secret_names_inside_build_output_keep_it(self):
        for number, name in enumerate(("dist/.envrc", "build/server.crt", "build/secrets/api.txt",
                                       "dist/clientsecret.json", "out/.npmrc", "build/prod.tfstate",
                                       "dist/AuthKey_X.p8", "build/app.db-wal")):
            with self.subTest(name=name):
                path, _, _ = self.merged(f"named{number}")
                (path / name).parent.mkdir(parents=True, exist_ok=True)
                (path / name).write_text("x")
                self.git(self.main, "config", "core.excludesFile", str(self.home / "ignore"))
                (self.home / "ignore").write_text("dist/\nout/\n")
                self.assert_kept(f"named{number}", rf"^ignored {name.replace('.', '[.]')} ")

    def test_secret_files_and_names_keep_it_outside_generated_code(self):
        self.git(self.main, "config", "core.excludesFile", str(self.home / "ignore"))
        (self.home / "ignore").write_text(".next/\nscripts/\n")
        for number, name in enumerate((".next/server/.env.js", "build/id_rsa.map", "build/secrets/client.mjs.txt",
                                       "scripts/secret-loader.js")):
            with self.subTest(name=name):
                path, _, _ = self.merged(f"kind{number}")
                self.write(path, name)
                self.assert_kept(f"kind{number}", rf"^ignored {name.replace('.', '[.]')} ")

    def test_a_declared_dependency_tree_needs_its_declaration(self):
        name = "transform/vendor_packages/utils/integration_tests/.env/postgres.env"
        path = self.declaring("undeclared", {"regenerable": []}, ["transform/vendor_packages/"])
        self.write(path, name)
        self.assert_kept("undeclared", rf"^ignored {name.replace('.', '[.]')} is not build output")

    def test_a_dependency_entry_that_is_not_a_directory_keeps_it(self):
        self.declaring("depfile", {"dependencies": ["vendor.lock"]}, [])
        self.assert_kept("depfile", r"^its \.github/merged-worktrees\.json names vendor\.lock as dependencies without "
                                    r"the / that marks a directory$")

    def test_a_nested_repository_named_like_wait_state_keeps_it(self):
        path, _, _ = self.merged("waitrepo")
        nested = path / "sub/.agent/waits/wait.research.tmp"
        self.git(self.temp, "init", "-q", str(nested))
        self.write(nested, "notes.md")
        self.git(nested, "add", ".")
        self.git(nested, "commit", "-q", "-m", "unpushed")
        self.assert_kept("waitrepo", r"^ignored sub/\.agent/waits/wait\.research\.tmp/ is an agent's note$")

    def test_an_agent_note_under_a_build_name_keeps_it(self):
        path, _, _ = self.merged("agentout")
        (path / ".agent/out").mkdir(parents=True)
        (path / ".agent/out/HANDOFF.md").write_text("next\n")
        self.assert_kept("agentout", r"^ignored \.agent/out/HANDOFF\.md is an agent's note$")

    def test_an_agent_directory_anywhere_keeps_it(self):
        for number, name in enumerate(("build/.agent/NOTES.md", ".agent/tools/node_modules/x/index.js")):
            with self.subTest(name=name):
                path, _, _ = self.merged(f"agentdeep{number}")
                (path / name).parent.mkdir(parents=True)
                (path / name).write_text("x")
                self.assert_kept(f"agentdeep{number}", rf"^ignored {name.replace('.', '[.]')} is an agent's note$")

    def test_an_editable_clone_in_a_virtualenv_keeps_it(self):
        path, _, _ = self.merged("venv")
        self.git(self.main, "config", "core.excludesFile", str(self.home / "ignore"))
        (self.home / "ignore").write_text(".venv/\n")
        package = path / ".venv/src/mypkg"
        package.mkdir(parents=True)
        self.git(self.temp, "init", "-q", str(package))
        (package / "m.py").write_text("x")
        self.git(package, "add", ".")
        self.git(package, "commit", "-q", "-m", "unpushed")
        self.assert_kept("venv", r"^ignored \.venv/src/mypkg/ hides its contents")

    def test_an_unfinished_git_operation_keeps_it(self):
        path, _, _ = self.merged("applying")
        patch = self.temp / "bad.patch"
        patch.write_text("From 0000000000000000000000000000000000000000 Mon Sep 17 00:00:00 2001\n"
                         "From: Test <test@example.com>\nSubject: [PATCH] bad\n\n---\n"
                         "diff --git a/missing.txt b/missing.txt\n--- a/missing.txt\n+++ b/missing.txt\n"
                         "@@ -1 +1 @@\n-nothing\n+something\n")
        subprocess.run(["git", "am", str(patch)], cwd=path, env=self.env, capture_output=True)
        self.assert_kept("applying", r"^an unfinished Git operation: rebase-apply$")

    def test_assume_unchanged_files_and_worktree_refs_keep_it(self):
        path, sha, _ = self.merged("assumed")
        self.git(path, "update-index", "--assume-unchanged", "a.txt")
        (path / "a.txt").write_text("local edit\n")
        self.assert_kept("assumed", r"^tracked files hidden from status .*: a\.txt$")
        path, sha, _ = self.merged("worktreeref")
        self.git(path, "update-ref", "refs/worktree/saved", sha)
        self.assert_kept("worktreeref", r"^refs of its own: refs/worktree/saved$")

    def test_a_nested_repository_in_build_output_keeps_it(self):
        path, _, _ = self.merged("nested")
        self.git(self.temp, "init", "-q", str(path / "build"))
        (path / "build/page.html").write_text("x")
        self.git(path / "build", "add", ".")
        self.git(path / "build", "commit", "-q", "-m", "unpushed")
        self.assert_kept("nested", r"^ignored build/ hides its contents")
        path, _, _ = self.merged("patched")
        package = path / "node_modules/foo"
        package.mkdir(parents=True)
        self.git(self.temp, "init", "-q", str(package))
        (package / "index.js").write_text("patched")
        self.git(package, "add", ".")
        self.git(package, "commit", "-q", "-m", "local patch")
        self.assert_kept("patched", r"^ignored node_modules/foo/ hides its contents")

    def test_files_in_an_uninitialised_submodule_path_keep_it(self):
        sha = self.git(self.main, "rev-parse", "HEAD")
        self.git(self.main, "update-index", "--add", "--cacheinfo", f"160000,{sha},vendor/lib")
        self.git(self.main, "commit", "-q", "-m", "submodule")
        self.git(self.main, "update-ref", "refs/remotes/origin/main", "HEAD")
        path, _, _ = self.merged("submodule")
        self.assertEqual(list((path / "vendor/lib").iterdir()), [])
        (path / "vendor/lib/notes.md").write_text("only here\n")
        self.assertEqual(self.git(path, "status", "--porcelain", "--ignored", "-uall"), "")
        self.assert_kept("submodule", r"^submodule paths hold files that status does not show: vendor/lib$")

    def test_a_file_hidden_from_status_keeps_it(self):
        path, _, _ = self.merged("hidden")
        self.git(path, "update-index", "--skip-worktree", "a.txt")
        (path / "a.txt").write_text("local edit\n")
        self.assert_kept("hidden", r"^tracked files hidden from status .*: a\.txt$")

    def test_a_recent_change_keeps_it(self):
        path, _, _ = self.merged("recent")
        self.age_all()
        (path / "build").mkdir()
        (path / "build/new.js").write_text("x")
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["recent"]["outcome"], "kept")
        self.assertEqual(report["by"]["recent"]["reasons"], ["changed in the last day: build"])

    def test_a_head_past_the_pull_request_head_keeps_it(self):
        path, sha, _ = self.merged("ahead")
        (path / "more.txt").write_text("more\n")
        self.git(path, "add", ".")
        self.git(path, "commit", "-q", "-m", "after the pull request")
        found = self.assert_kept("ahead", r"has commits merged pull request #1 does not contain")
        self.assertFalse(found["merged"])

    def test_a_lock_keeps_it(self):
        path, _, _ = self.merged("locked")
        self.git(self.main, "worktree", "lock", "--reason", "build tree scripts run from", str(path))
        self.assert_kept("locked", r"^locked \(build tree scripts run from\)$")

    def test_a_running_process_keeps_it(self):
        path, _, _ = self.merged("busy")
        process = subprocess.Popen([sys.executable, "-c", "import time; time.sleep(60)"], cwd=path)
        self.addCleanup(process.wait)
        self.addCleanup(process.kill)
        self.assert_kept("busy", rf"^process {process.pid} uses it \(cwd ")

    def test_the_worktree_the_helper_runs_in_is_kept(self):
        path, _, _ = self.merged("here")
        self.age_all()
        report = self.helper("--remove", str(self.main), cwd=path)
        self.assertIn("this helper runs inside it", report["by"]["here"]["reasons"])
        self.assertTrue(path.exists())

    def test_a_change_after_the_check_keeps_it(self):
        path, _, _ = self.merged("racing")
        self.age_all()
        report = self.in_process("--remove", str(self.main),
                                 after_judge=lambda top: (top / "new.txt").write_text("new\n"))
        self.assertEqual(report["by"]["racing"]["reasons"], ["changed after its check: its status changed"])
        self.assertTrue(path.exists())

    def test_a_branch_moved_after_the_check_keeps_it_and_its_branch(self):
        path, _, _ = self.merged("moving")
        self.age_all()

        def commit(top):
            (top / "late.txt").write_text("late\n")
            self.git(top, "add", ".")
            self.git(top, "commit", "-q", "-m", "late")
        report = self.in_process("--remove", str(self.main), after_judge=commit)
        self.assertEqual(report["by"]["moving"]["reasons"], ["changed after its check: its HEAD or branch moved"])
        self.assertTrue(self.branch_exists("lane/moving"))

    def test_a_deleted_checkout_that_comes_back_before_removal_is_kept(self):
        path, _, _ = self.merged("returning")
        saved = self.temp / "saved"
        shutil.copytree(path, saved, symlinks=True)
        shutil.rmtree(path)
        find = helper.admin_dir_of_missing

        def comes_back(*args):
            found = find(*args)
            shutil.copytree(saved, path, symlinks=True)
            return found
        with mock.patch.object(helper, "admin_dir_of_missing", side_effect=comes_back):
            report = self.in_process("--remove", "--checkout-deleted", str(path), str(self.main))
        self.assertEqual(report["by"]["returning"]["reasons"],
                         ["it changed after its check: its checkout is back, or its entry moved"])
        self.assertIn("returning", self.registered())

    def test_a_missing_checkout_is_locked_never_pruned_and_unlocked_once_back(self):
        path, _, _ = self.merged("gone")
        self.age_all()
        away = self.temp / "unmounted"
        path.rename(away)
        report = self.helper(str(self.main))
        self.assertEqual(report["by"]["gone"]["lock"], "would lock it so git gc cannot prune it")
        self.assertNotIn("locked", self.git(self.main, "worktree", "list", "--porcelain"))
        report = self.helper("--remove", str(self.main))
        gone = report["by"]["gone"]
        self.assertEqual((gone["outcome"], gone["reasons"]),
                         ("kept", ["its checkout is missing, with no evidence that it was deleted"]))
        self.assertIn(f"locked {helper.LOCK_REASON}", self.git(self.main, "worktree", "list", "--porcelain"))
        self.assertIn("gone", self.registered())
        away.rename(path)
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["gone"]["outcome"], "removed", report)
        self.assertEqual(report["by"]["gone"]["lock"], "unlocked: its checkout is back")
        self.assertFalse(path.exists())

    def test_a_deleted_checkout_is_removed_only_with_nothing_staged(self):
        clean, _, _ = self.merged("deleted")
        staged, _, _ = self.merged("staged")
        (staged / "s.txt").write_text("staged\n")
        self.git(staged, "add", "s.txt")
        shutil.rmtree(clean)
        shutil.rmtree(staged)
        report = self.helper("--remove", "--checkout-deleted", str(clean), "--checkout-deleted", str(staged),
                             str(self.main))
        self.assertEqual(report["by"]["deleted"]["outcome"], "removed", report)
        self.assertEqual(report["by"]["staged"]["reasons"], ["its saved index holds staged changes"])
        # Kept with its checkout missing, it is locked so git gc cannot prune it and its staged work.
        self.assertEqual(report["by"]["staged"]["lock"], "locked it so git gc cannot prune it", report)
        self.assertIn(f"locked {helper.LOCK_REASON}", self.git(self.main, "worktree", "list", "--porcelain"))
        self.assertEqual(self.registered(), ["app", "staged"])

    def test_a_copy_of_a_worktree_is_kept_and_its_entry_left_alone(self):
        # A checkout copied, or moved with its drive, keeps a .git file naming the original's entry.
        path, _, _ = self.merged("original")
        copy = self.temp / "elsewhere" / "original"
        shutil.copytree(path, copy, symlinks=True)
        self.age_all()
        report = self.helper("--remove", str(copy))
        self.assertEqual(report["exit"], 0, report)
        self.assertEqual([(w["path"], w["outcome"], w["reasons"]) for w in report["worktrees"]],
                         [(str(copy), "kept", [f"its .git names the worktree entry of {path}, not this checkout"])])
        self.assertEqual(self.registered(), ["app", "original"])
        self.assertTrue(copy.exists() and path.exists())

    def clean_pair(self, name):
        """A merged worktree NAME and a locked one, OTHER, on the same commit with clean trees: without the
        entry check each would pass every other rule, so only that check keeps NAME and exits 0."""
        path, sha = self.worktree(name, f"lane/{name}", commit=False)
        self.pull(f"lane/{name}", sha)
        other, _ = self.worktree("other", "lane/other", commit=False)
        self.git(self.main, "worktree", "lock", "--reason", "kept for the test", str(other))
        return path, other

    def test_a_worktree_whose_git_names_another_entry_is_kept(self):
        # git worktree list names a checkout by its entry's gitdir file, whatever entry its own .git names.
        path, other = self.clean_pair("crossed")
        (path / ".git").write_text((other / ".git").read_text())
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["exit"], 0, report)
        self.assertEqual(report["by"]["crossed"]["reasons"],
                         [f"its .git names the worktree entry of {other}, not this checkout"])
        self.assertIn("crossed", self.registered())
        self.assertTrue(path.exists())

    def test_a_worktree_whose_git_names_another_repositorys_entry_is_kept(self):
        path, sha = self.worktree("foreign", "lane/foreign", commit=False)
        self.pull("lane/foreign", sha)
        other = self.temp / "other-repo"
        self.git(self.temp, "clone", "-q", str(self.main), str(other))
        self.git(other, "worktree", "add", "-q", "--detach", str(self.temp / "other-wt"), sha)
        (path / ".git").write_text((self.temp / "other-wt" / ".git").read_text())
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["exit"], 0, report)
        admin = other / ".git" / "worktrees" / "other-wt"
        self.assertEqual(report["by"]["foreign"]["reasons"],
                         [f"its .git names {admin}, which is not a worktree entry of {self.main / '.git'}"])
        self.assertTrue(path.exists())

    def test_a_git_file_rewritten_after_the_check_keeps_it(self):
        path, other = self.clean_pair("moving")

        def rewrite(top):
            if top == path:  # a rewrite that keeps the old time, so only the entry check sees it
                (path / ".git").write_text((other / ".git").read_text())
                os.utime(path / ".git", (OLD, OLD))
        self.age_all()
        report = self.in_process("--remove", str(self.main), after_judge=rewrite)
        self.assertEqual(report["exit"], 0, report)
        self.assertEqual(report["by"]["moving"]["reasons"],
                         [f"changed after its check: its .git names the worktree entry of {other}, not this checkout"])
        self.assertIn("moving", self.registered())
        self.assertTrue(path.exists())

    def test_a_worktree_whose_git_is_not_a_gitfile_is_kept(self):
        path, _, _ = self.merged("linked")
        admin = Path(helper.admin_dir(str(path)))
        (path / ".git").unlink()
        (path / ".git").symlink_to(admin)
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["exit"], 0, report)
        self.assertEqual(report["by"]["linked"]["reasons"], ["its .git is not a file that names a worktree entry"])
        self.assertTrue(path.exists())

    def test_a_deleted_checkout_with_refs_of_its_own_is_kept(self):
        path, sha, _ = self.merged("saved")
        (path / "w.txt").write_text("unmerged\n")
        self.git(path, "add", ".")
        self.git(path, "commit", "-q", "-m", "unmerged")
        self.git(path, "update-ref", "refs/worktree/saved", "HEAD")
        self.git(path, "reset", "-q", "--hard", sha)
        shutil.rmtree(path)
        report = self.helper("--remove", "--checkout-deleted", str(path), str(self.main))
        self.assertEqual(report["by"]["saved"]["outcome"], "kept", report)
        self.assertEqual(report["by"]["saved"]["reasons"], ["refs of its own: refs/worktree/saved"])
        self.assertIn("saved", self.registered())


class CloneTests(Fixture):
    def setUp(self):
        super().setUp()
        remote = self.temp / "remote" / "app.git"
        self.git(self.temp, "init", "-q", "--bare", str(remote))
        self.git(self.main, "config", "url.file://%s/.insteadOf" % (self.temp / "remote"),
                 "https://github.com/example-org/")
        self.git(self.main, "push", "-q", "origin", "main")
        self.git(self.main, "switch", "-q", "-c", "lane/clone")
        (self.main / "c.txt").write_text("c\n")
        self.git(self.main, "add", ".")
        self.git(self.main, "commit", "-q", "-m", "clone work")
        self.git(self.main, "push", "-q", "-u", "origin", "lane/clone")
        self.pull("lane/clone", self.git(self.main, "rev-parse", "HEAD"))

    def test_a_merged_clean_clone_is_removed_whole(self):
        self.age_all()
        report = self.helper("--remove", "--include-clone", str(self.main))
        self.assertEqual(report["by"]["app"]["kind"], "clone")
        self.assertEqual(report["by"]["app"]["outcome"], "removed", report)
        self.assertFalse(self.main.exists())
        self.assertEqual([p.name for p in self.temp.iterdir() if p.name.startswith(".app")], [])

    def test_without_include_clone_the_clone_is_not_judged(self):
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["worktrees"], [])
        self.assertTrue(self.main.exists())

    def test_a_clone_with_unpushed_commits_on_another_branch_is_kept(self):
        self.git(self.main, "branch", "lane/other")
        self.git(self.main, "switch", "-q", "lane/other")
        (self.main / "o.txt").write_text("o\n")
        self.git(self.main, "add", ".")
        self.git(self.main, "commit", "-q", "-m", "unpushed")
        self.git(self.main, "switch", "-q", "lane/clone")
        self.age_all()
        report = self.helper("--remove", "--include-clone", str(self.main))
        self.assertEqual(report["by"]["app"]["reasons"],
                         ["refs/heads/lane/other has commits that no remote branch or merged pull request has"])
        self.assertTrue(self.main.exists())

    def test_a_clone_with_a_stash_is_kept(self):
        (self.main / "a.txt").write_text("stashed\n")
        self.git(self.main, "stash", "-q")
        self.age_all()
        report = self.helper("--remove", "--include-clone", str(self.main))
        self.assertIn("refs/stash has commits that no remote branch or merged pull request has",
                      report["by"]["app"]["reasons"])

    def test_a_clone_another_checkout_uses_as_a_remote_is_kept(self):
        self.git(self.temp, "init", "-q", str(self.temp / "user"))
        self.git(self.temp / "user", "remote", "add", "local", "../app")
        self.age_all()
        report = self.helper("--remove", "--include-clone", str(self.main))
        self.assertEqual(report["by"]["app"]["reasons"], [f"{self.temp / 'user'} uses it as a remote"])

    def test_a_clone_with_a_submodule_is_kept(self):
        library = self.temp / "library"
        self.git(self.temp, "init", "-q", str(library))
        (library / "l.txt").write_text("l\n")
        self.git(library, "add", ".")
        self.git(library, "commit", "-q", "-m", "library")
        self.git(self.main, "-c", "protocol.file.allow=always", "submodule", "add", "-q", str(library), "lib")
        self.git(self.main, "commit", "-q", "-m", "add lib")
        self.git(self.main, "push", "-q", "origin", "lane/clone")
        self.state["pulls"][0]["head"]["sha"] = self.git(self.main, "rev-parse", "HEAD")
        self.age_all()
        report = self.helper("--remove", "--include-clone", str(self.main))
        self.assertIn("it has submodule repositories, whose commits this check does not see",
                      report["by"]["app"]["reasons"])
        self.assertTrue(self.main.exists())

    def test_a_commit_only_a_remote_tag_holds_keeps_the_clone(self):
        self.git(self.main, "switch", "-q", "--detach")
        (self.main / "t.txt").write_text("t\n")
        self.git(self.main, "add", ".")
        self.git(self.main, "commit", "-q", "-m", "tagged only")
        self.git(self.main, "tag", "v-local")
        self.git(self.main, "push", "-q", "origin", "v-local")
        self.git(self.main, "switch", "-q", "lane/clone")
        self.age_all()
        report = self.helper("--remove", "--include-clone", str(self.main))
        self.assertIn("refs/tags/v-local has commits that no remote branch or merged pull request has",
                      report["by"]["app"]["reasons"])

    def test_a_remote_that_is_the_clone_itself_vouches_for_nothing(self):
        self.git(self.main, "remote", "add", "self", ".")
        self.git(self.main, "branch", "wip")
        self.git(self.main, "switch", "-q", "wip")
        (self.main / "w.txt").write_text("w\n")
        self.git(self.main, "add", ".")
        self.git(self.main, "commit", "-q", "-m", "unpushed")
        self.git(self.main, "switch", "-q", "lane/clone")
        self.age_all()
        report = self.helper("--remove", "--include-clone", str(self.main))
        self.assertIn("refs/heads/wip has commits that no remote branch or merged pull request has",
                      report["by"]["app"]["reasons"])

    def test_a_push_url_or_a_shared_bare_clone_beside_it_keeps_it(self):
        self.git(self.temp, "init", "-q", str(self.temp / "pusher"))
        self.git(self.temp / "pusher", "remote", "add", "up", "https://example.com/x.git")
        self.git(self.temp / "pusher", "remote", "set-url", "--push", "up", "../app")
        self.age_all()
        report = self.helper("--include-clone", str(self.main))
        self.assertEqual(report["by"]["app"]["reasons"], [f"{self.temp / 'pusher'} uses it as a remote"])
        shutil.rmtree(self.temp / "pusher")
        self.git(self.temp, "clone", "-q", "--bare", "--shared", str(self.main), str(self.temp / "borrower.git"))
        self.age_all()
        report = self.helper("--include-clone", str(self.main))
        self.assertEqual(report["by"]["app"]["reasons"], [f"{self.temp / 'borrower.git'} uses it as a remote"])

    def aliases(self):
        """A folder whose .git is a symlink to the clone's .git, and one whose .git is a gitfile naming it."""
        link = self.temp / "aliases" / "link"
        link.mkdir(parents=True)
        (link / ".git").symlink_to(self.main / ".git")
        gitfile = self.temp / "aliases" / "gitfile"
        gitfile.mkdir()
        (gitfile / ".git").write_text(f"gitdir: {self.main / '.git'}\n")
        return link, gitfile

    def assert_only_alias_kept(self, report, alias):
        self.assertEqual(report["exit"], 0, report)
        self.assertEqual([(w["path"], w["kind"], w["outcome"], w["reasons"]) for w in report["worktrees"]],
                         [(str(alias), "main", "kept", [f"its repository's main checkout is elsewhere: {self.main}"])])

    def test_a_folder_whose_git_links_to_this_clone_never_removes_the_clone(self):
        for alias in self.aliases():
            with self.subTest(alias=alias.name):
                self.age_all()
                self.assert_only_alias_kept(self.helper("--remove", "--include-clone", str(alias)), alias)
                self.assertTrue((self.main / "c.txt").exists())
                self.assertEqual([p.name for p in self.temp.iterdir() if p.name.startswith(".app")], [])

    def test_a_folder_whose_git_links_to_this_clone_judges_none_of_its_worktrees(self):
        path, _, _ = self.merged("lane")
        for alias in self.aliases():
            with self.subTest(alias=alias.name):
                self.age_all()
                self.assert_only_alias_kept(self.helper("--remove", str(alias)), alias)
                self.assertTrue(path.exists())
                self.assertEqual(self.registered(), ["app", "lane"])
        self.assertEqual(self.helper(str(self.main))["by"]["lane"]["outcome"], "would-remove")

    def test_a_separate_git_dir_clone_still_judges_its_worktrees(self):
        separate = self.temp / "separate"
        self.git(self.temp, "clone", "-q", "--separate-git-dir", str(self.temp / "separate.git"),
                 str(self.main), str(separate))
        self.git(separate, "remote", "set-url", "origin", f"https://github.com/{REPO}.git")
        self.git(separate, "update-ref", "refs/remotes/origin/main", "refs/remotes/origin/lane/clone")
        self.git(separate, "worktree", "add", "-q", "--detach", str(self.temp / "child"))
        self.age_all()
        report = self.helper("--remove", "--include-clone", str(separate))
        self.assertEqual(report["by"]["child"]["outcome"], "removed", report)
        self.assertEqual(report["by"]["separate.git"]["reasons"], ["its Git directory is outside it"])
        self.assertTrue((separate / "c.txt").exists())

    def test_a_worktree_added_after_the_check_keeps_the_clone(self):
        self.age_all()
        report = self.in_process("--remove", "--include-clone", str(self.main), after_judge=lambda top: self.git(
            top, "worktree", "add", "-q", "--detach", str(self.temp / "late")))
        self.assertRegex(report["by"]["app"]["reasons"][0], r"^changed after its check: other worktrees hang off it")
        self.assertTrue(self.main.exists())

    def test_a_clone_with_a_worktree_hanging_off_it_is_kept(self):
        self.worktree("child", "lane/child")
        self.age_all()
        report = self.helper("--include-clone", str(self.main))
        self.assertRegex(report["by"]["app"]["reasons"][0], r"^other worktrees hang off it: .*child$")


class ErrorTests(Fixture):
    def test_a_path_that_is_not_a_checkout_is_an_error_but_the_rest_still_runs(self):
        self.merged("done")
        self.age_all()
        report = self.helper("--remove", str(self.temp / "nowhere"), str(self.main))
        self.assertEqual(report["exit"], 2)
        self.assertRegex(report["errors"][0], r"nowhere: .* is not a directory$")
        self.assertEqual(report["by"]["done"]["outcome"], "removed")

    def test_a_subdirectory_is_refused(self):
        (self.main / "sub").mkdir()
        report = self.helper(str(self.main / "sub"))
        self.assertEqual(report["exit"], 2)
        self.assertRegex(report["errors"][0], r"is not the top of a checkout or a bare repository$")

    def test_github_failing_keeps_the_worktree_and_exits_2(self):
        path, _, _ = self.merged("unknown")
        self.age_all()
        self.state["fail"] = "error connecting to api.github.com"
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["exit"], 2)
        self.assertEqual(report["by"]["unknown"]["outcome"], "kept")
        self.assertRegex(report["by"]["unknown"]["reasons"][0], r"^could not check it: .*api\.github\.com")
        self.assertTrue(path.exists())

    def test_a_worktree_whose_repository_is_gone_is_kept_without_an_error(self):
        orphan = self.temp / "orphan"
        orphan.mkdir()
        (orphan / ".git").write_text(f"gitdir: {self.temp / 'deleted/.git/worktrees/orphan'}\n")
        report = self.helper("--remove", str(orphan))
        self.assertEqual(report["exit"], 0, report)
        self.assertRegex(report["by"]["orphan"]["reasons"][0], r"^its \.git file points to .*, which is not a directory$")
        self.assertTrue(orphan.exists())

    def test_a_list_github_may_have_cut_off_is_refused(self):
        _, sha = self.worktree("crowded", "lane/crowded")
        for _ in range(100):
            self.pull("lane/crowded", sha, state="closed")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["exit"], 2)
        self.assertRegex(report["by"]["crowded"]["reasons"][0], r"listed 100 pull requests or more")

    def test_a_never_pushed_branch_without_a_pull_request_is_simply_kept(self):
        self.worktree("local", "lane/local")
        self.age_all()
        report = self.helper(str(self.main))
        self.assertEqual(report["exit"], 0, report)
        self.assertEqual(report["by"]["local"]["reasons"], ["no merged pull request from lane/local"])


class LandedTests(Fixture):
    """A pull request closed unmerged after its change landed on the default branch another way."""

    def land(self, name):
        """A worktree whose pull request is closed unmerged, and a squash of its change on origin/main."""
        path, sha = self.worktree(name, f"lane/{name}")
        number = self.pull(f"lane/{name}", sha, state="closed")
        squash = self.git(self.main, "commit-tree", f"{sha}^{{tree}}", "-p", "main", "-m", f"{name} (#{number})")
        self.git(self.main, "update-ref", "refs/remotes/origin/main", squash)
        return path, sha, number, squash

    def test_a_closed_pull_request_whose_change_is_on_the_default_branch_counts_as_merged(self):
        path, _, number, squash = self.land("landed")
        self.state["compare"][f"main...{squash}"] = "identical"
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["exit"], 0, report)
        landed = report["by"]["landed"]
        self.assertEqual((landed["outcome"], landed["merged"], landed["landed"], landed["pullRequest"]),
                         ("removed", True, True, number))
        self.assertEqual(landed["branchOutcome"], "deleted branch lane/landed")
        self.assertFalse(path.exists())

    def test_a_local_default_branch_github_does_not_have_proves_nothing(self):
        _, _, number, squash = self.land("rewritten")
        self.state["compare"][f"main...{squash}"] = "diverged"
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["rewritten"]["outcome"], "kept")
        self.assertEqual(report["by"]["rewritten"]["reasons"],
                         [f"pull request #{number} was closed unmerged, and origin/main here holds its change, but "
                          f"GitHub's main does not contain that tip {squash[:12]}"])

    def test_a_closed_pull_request_whose_change_never_landed_keeps_it_in_a_clone_github_agrees_with(self):
        path, sha = self.worktree("unlanded", "lane/unlanded")
        number = self.pull("lane/unlanded", sha, state="closed")
        tip = self.git(self.main, "rev-parse", "refs/remotes/origin/main")
        self.state["compare"][f"main...{tip}"] = "identical"
        self.age_all()
        report = self.helper("--remove", str(self.main))
        found = report["by"]["unlanded"]
        self.assertEqual((found["outcome"], found["merged"], found["landed"]), ("kept", False, False), report)
        self.assertEqual(found["reasons"],
                         [f"pull request #{number} was closed unmerged, and origin/main here does not hold its change"])
        self.assertTrue(path.exists())
        self.assertTrue(self.branch_exists("lane/unlanded"))

    def test_a_run_after_the_fetch_removes_a_landed_worktree_the_merge_turn_kept(self):
        # The merge turn runs before the sync, when origin/main here does not hold the squash yet; that answer
        # rests on the local branch, so it is not saved, and the run after the fetch removes the worktree.
        path, sha = self.worktree("synced", "lane/synced")
        number = self.pull("lane/synced", sha, state="closed")
        before = self.helper("--remove", "--just-merged", str(path), str(self.main))
        self.assertEqual(before["by"]["synced"]["reasons"],
                         [f"pull request #{number} was closed unmerged, and origin/main here does not hold its change"])
        squash = self.git(self.main, "commit-tree", f"{sha}^{{tree}}", "-p", "main", "-m", f"synced (#{number})")
        self.git(self.main, "update-ref", "refs/remotes/origin/main", squash)
        self.state["compare"][f"main...{squash}"] = "identical"
        after = self.helper("--remove", "--just-merged", str(path), str(self.main))
        self.assertEqual((after["by"]["synced"]["outcome"], after["by"]["synced"]["landed"]), ("removed", True), after)
        self.assertFalse(path.exists())

    def test_a_head_past_the_closed_pull_request_keeps_it(self):
        path, _, _, squash = self.land("further")
        self.state["compare"][f"main...{squash}"] = "identical"
        (path / "more.txt").write_text("more\n")
        self.git(path, "add", ".")
        self.git(path, "commit", "-q", "-m", "after the pull request")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["further"]["outcome"], "kept")
        self.assertEqual(report["by"]["further"]["reasons"], ["no merged pull request from lane/further"])


    def test_a_merge_attribute_cannot_make_a_change_look_landed(self):
        # A merge=ours driver resolves the conflict to the tip's version, whose tree then looks as if it held HEAD.
        # Set in the tree and in the user's attributes file, which git reads wherever it runs.
        (self.main / "f.txt").write_text("base\n")
        (self.main / ".gitattributes").write_text("f.txt merge=ours\n")
        (self.home / ".config/git").mkdir(parents=True)
        (self.home / ".config/git/attributes").write_text("f.txt merge=ours\n")
        self.git(self.main, "config", "merge.ours.driver", "true")
        self.git(self.main, "add", ".")
        self.git(self.main, "commit", "-q", "-m", "attributes")
        path, sha = self.worktree("driven", "lane/driven", commit=False)
        (path / "f.txt").write_text("the change\n")
        self.git(path, "commit", "-q", "-am", "change")
        sha = self.git(path, "rev-parse", "HEAD")
        number = self.pull("lane/driven", sha, state="closed")
        (self.main / "f.txt").write_text("another change\n")
        self.git(self.main, "commit", "-q", "-am", "another")
        tip = self.git(self.main, "rev-parse", "HEAD")
        self.git(self.main, "update-ref", "refs/remotes/origin/main", tip)
        self.state["compare"][f"main...{tip}"] = "identical"
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["driven"]["reasons"],
                         [f"pull request #{number} was closed unmerged, and origin/main here does not hold its change"])
        self.assertTrue(path.exists())

    def test_a_merge_default_driver_leaves_it_unknown(self):
        # merge.default names the driver for every path with no merge attribute, which turning attributes off is.
        path, _, number, squash = self.land("defaulted")
        self.state["compare"][f"main...{squash}"] = "identical"
        self.git(self.main, "config", "merge.default", "keep")
        self.git(self.main, "config", "merge.keep.driver", "true")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["defaulted"]["outcome"], "kept")
        self.assertRegex(report["by"]["defaulted"]["reasons"][0],
                         rf"^pull request #{number} was closed unmerged, .*\(merge.default names the merge driver keep\)$")
        self.assertTrue(path.exists())

    def test_merge_attributes_in_the_git_directory_leave_it_unknown(self):
        path, _, number, squash = self.land("informed")
        self.state["compare"][f"main...{squash}"] = "identical"
        (self.main / ".git/info").mkdir(exist_ok=True)
        (self.main / ".git/info/attributes").write_text("*.lock merge=ours\n")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["by"]["informed"]["outcome"], "kept")
        self.assertRegex(report["by"]["informed"]["reasons"][0],
                         rf"^pull request #{number} was closed unmerged, .* could not be merged with HEAD .*"
                         r"info/attributes sets a merge attribute\)$")
        self.assertTrue(path.exists())

    def test_a_closed_pull_request_found_by_its_head_commit_counts_as_landed(self):
        path, sha = self.worktree("renamed", "local/renamed")
        number = self.pull("lane/renamed-on-github", sha, state="closed")
        self.state["pushed"].append(sha)
        squash = self.git(self.main, "commit-tree", f"{sha}^{{tree}}", "-p", "main", "-m", f"renamed (#{number})")
        self.git(self.main, "update-ref", "refs/remotes/origin/main", squash)
        self.state["compare"][f"main...{squash}"] = "identical"
        self.age_all()
        report = self.helper("--remove", str(self.main))
        found = report["by"]["renamed"]
        self.assertEqual((found["outcome"], found["landed"], found["pullRequest"]), ("removed", True, number), report)
        self.assertFalse(path.exists())

    def test_a_landed_pull_request_on_a_branch_name_an_earlier_one_merged_from_counts(self):
        first = self.git(self.main, "rev-parse", "HEAD")
        self.pull("lane/reused", first)  # merged from the same branch name before this work
        path, sha, number, squash = self.land("reused")
        self.state["compare"][f"main...{squash}"] = "identical"
        self.age_all()
        report = self.helper("--remove", str(self.main))
        found = report["by"]["reused"]
        self.assertEqual((found["outcome"], found["landed"], found["pullRequest"]), ("removed", True, number), report)


class BudgetTests(Fixture):
    """GitHub's REST core budget, which the helper shares with delivery-wait's waits."""

    def requests(self):
        """The REST requests the helper made, apart from the rate_limit reads, which GitHub does not count."""
        if not self.log.exists():
            return []
        return [json.loads(line) for line in self.log.read_text().splitlines() if "rate_limit" not in line]

    def test_a_worktree_kept_for_a_local_reason_costs_no_github_request(self):
        for index in range(12):
            path, _, _ = self.merged(f"dirty{index}")
            (path / "notes.txt").write_text("work in progress\n")
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["exit"], 0, report)
        self.assertEqual({w["outcome"] for w in report["worktrees"]}, {"kept"})
        self.assertEqual({w["merged"] for w in report["worktrees"]}, {None})
        self.assertEqual(report["by"]["dirty0"]["reasons"], ["changes or untracked files: notes.txt"])
        self.assertEqual(self.requests(), [])

    def test_an_answer_that_keeps_a_worktree_is_reused_by_the_next_run(self):
        for index in range(6):
            _, sha = self.worktree(f"open{index}", f"lane/open{index}")
            self.pull(f"lane/open{index}", sha, state="open")
        self.age_all()
        first = self.helper("--remove", str(self.main))
        asked = len(self.requests())
        self.assertGreater(asked, 0)
        second = self.helper("--remove", str(self.main))
        self.assertEqual(len(self.requests()), asked)
        self.assertEqual(second["by"]["open3"]["reasons"], first["by"]["open3"]["reasons"])
        self.assertEqual(second["by"]["open3"]["reasons"], ["open pull request #4 from lane/open3"])

    def test_a_worktree_this_run_just_merged_is_asked_again(self):
        path, sha = self.worktree("now", "lane/now")
        self.pull("lane/now", sha, state="open")
        self.age_all()
        self.assertEqual(self.helper("--remove", str(self.main))["by"]["now"]["outcome"], "kept")
        self.state["pulls"][0].update(state="closed", merged_at="2026-12-01T00:00:00Z")
        self.assertEqual(self.helper("--remove", str(self.main))["by"]["now"]["outcome"], "kept")
        report = self.helper("--remove", "--just-merged", str(path), str(self.main))
        self.assertEqual(report["by"]["now"]["outcome"], "removed", report)

    def test_an_earlier_answer_that_it_merged_is_asked_again_before_the_removal(self):
        path, _, _ = self.merged("recent")
        self.age_all()
        (path / "build").mkdir()
        (path / "build/new.js").write_text("x")
        self.assertEqual(self.helper("--remove", str(self.main))["by"]["recent"]["reasons"],
                         ["changed in the last day: build"])
        asked = len(self.requests())
        self.state["pulls"][0].update(state="open", merged_at=None)  # reopened since: the earlier answer is stale
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertGreater(len(self.requests()), asked)
        self.assertEqual(report["by"]["recent"]["outcome"], "kept")
        self.assertEqual(report["by"]["recent"]["reasons"], ["open pull request #1 from lane/recent"])
        self.assertTrue(path.exists())

    def test_a_budget_under_the_wait_reserve_asks_github_nothing(self):
        self.merged("waiting")
        self.state["core"] = {"remaining": 999, "limit": 5000, "reset": 4102444800}
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["exit"], 3, report)
        self.assertEqual(report["errors"], [])
        self.assertRegex(report["budgetLow"], r"999 requests left, under the 1000 kept for delivery waits")
        self.assertEqual(report["by"]["waiting"]["outcome"], "kept")
        self.assertRegex(report["by"]["waiting"]["reasons"][0], r"^not checked on GitHub: .*run the helper again then$")
        self.assertEqual(self.requests(), [])

    def test_a_run_spends_at_most_a_quarter_of_the_budget_above_the_reserve(self):
        for index in range(12):
            _, sha = self.worktree(f"open{index}", f"lane/open{index}")
            self.pull(f"lane/open{index}", sha, state="open")
        self.state["core"] = {"remaining": 1020, "limit": 5000, "reset": 4102444800}  # a share of 5 requests
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["exit"], 3, report)
        self.assertEqual(len(self.requests()), 5)
        self.assertRegex(report["budgetLow"], r"this run spent its share of GitHub's REST budget \(5 requests\)")
        unasked = [w for w in report["worktrees"] if w["reasons"][0].startswith("not checked on GitHub")]
        self.assertGreater(len(unasked), 0)
        self.assertEqual({w["outcome"] for w in report["worktrees"]}, {"kept"})

    def cached(self):
        return json.loads((self.home / ".cache/known-good-route/merged-worktrees.json").read_text())["answers"]

    def test_a_dry_run_saves_its_answers(self):
        _, sha = self.worktree("open", "lane/open")
        self.pull("lane/open", sha, state="open")
        self.age_all()
        self.assertEqual(self.helper(str(self.main))["by"]["open"]["outcome"], "kept")
        [answer] = self.cached().values()
        self.assertEqual((answer["merged"], answer["reason"]), (False, "open pull request #1 from lane/open"))

    def test_an_answer_that_keeps_a_worktree_expires_after_an_hour(self):
        path, sha = self.worktree("later", "lane/later")
        self.pull("lane/later", sha, state="open")
        self.age_all()
        self.assertEqual(self.helper("--remove", str(self.main))["by"]["later"]["outcome"], "kept")
        self.state["pulls"][0].update(state="closed", merged_at="2026-12-01T00:00:00Z")
        self.assertEqual(self.helper("--remove", str(self.main))["by"]["later"]["outcome"], "kept")
        cache = self.home / ".cache/known-good-route/merged-worktrees.json"
        found = json.loads(cache.read_text())
        for answer in found["answers"].values():
            answer["at"] -= helper.KEEP_ANSWER_SECONDS + 1
        cache.write_text(json.dumps(found))
        self.assertEqual(self.helper("--remove", str(self.main))["by"]["later"]["outcome"], "removed")
        self.assertFalse(path.exists())

    def test_a_deleted_checkout_is_asked_about_afresh(self):
        path, sha = self.worktree("gone", "lane/gone")
        self.pull("lane/gone", sha, state="open")
        self.age_all()
        self.assertEqual(self.helper("--remove", str(self.main))["by"]["gone"]["outcome"], "kept")
        self.state["pulls"][0].update(state="closed", merged_at="2026-12-01T00:00:00Z")
        shutil.rmtree(path)
        report = self.helper("--remove", "--checkout-deleted", str(path), str(self.main))
        self.assertEqual(report["by"]["gone"]["outcome"], "removed", report)
        self.assertEqual(self.registered(), ["app"])

    def test_saving_keeps_the_answers_another_run_saved_meanwhile(self):
        with mock.patch.dict(os.environ, {"XDG_CACHE_HOME": str(self.home / ".cache")}):
            one, two = helper.Answers(), helper.Answers()
            one.put("/repo", helper.Entry("/repo/one", "a" * 40, "lane/one"), helper.Merge(False, "open"))
            two.put("/repo", helper.Entry("/repo/two", "b" * 40, "lane/two"), helper.Merge(True, pull_request=2))
            one.save()
            two.save()
            three = helper.Answers()
        self.assertEqual(three.get("/repo", helper.Entry("/repo/one", "a" * 40, "lane/one")).reason, "open")
        self.assertEqual(three.get("/repo", helper.Entry("/repo/two", "b" * 40, "lane/two")).pull_request, 2)

    def test_an_error_outranks_a_low_budget_in_the_exit_status(self):
        self.merged("waiting")
        self.state["core"] = {"remaining": 999, "limit": 5000, "reset": 4102444800}
        plain = self.temp / "plain"
        plain.mkdir()
        self.age_all()
        report = self.helper("--remove", str(self.main), str(plain))
        self.assertTrue(report["budgetLow"], report)
        self.assertNotEqual(report["errors"], [])
        self.assertEqual(report["exit"], 2)

    def test_the_budget_matches_delivery_waits(self):
        sys.path.insert(0, str(SKILL.parent / "delivery-wait/scripts"))
        try:
            import kgr_github
        finally:
            sys.path.pop(0)
        self.assertEqual((helper.CORE_RESERVE, helper.RESERVE_SHARE, helper.CORE_SHARE, helper.SECONDARY_BACKOFF,
                          helper.RATE_LIMIT_MARKERS),
                         (kgr_github.CORE_RESERVE, kgr_github.RESERVE_SHARE, kgr_github.CORE_SHARE,
                          kgr_github.SECONDARY_BACKOFF, kgr_github.Gh.RATE_LIMIT_MARKERS))
        # The same responses give the same reserve, allowance and spending in both.
        responses = [
            {"x-ratelimit-limit": "1000", "x-ratelimit-remaining": "900", "x-ratelimit-reset": "100"},
            {"x-ratelimit-remaining": "899", "x-ratelimit-reset": "100"},  # no limit: the last one holds
            {"x-ratelimit-resource": "search", "x-ratelimit-remaining": "9", "x-ratelimit-reset": "50"},
            {"x-ratelimit-limit": "5000", "x-ratelimit-remaining": "4999", "x-ratelimit-reset": "200"},
            {"x-ratelimit-remaining": "4998", "x-ratelimit-reset": "200"},
        ]
        theirs, ours = kgr_github.Gh(kgr_github.Metrics(started=0.0)), helper.GitHub()
        for headers in responses:
            theirs.note_rate(headers)
            ours.note_headers(headers)
            if headers.get("x-ratelimit-resource", "core") == "core":
                self.assertEqual((ours.kept(), ours.allowance, ours.spent),
                                 (theirs.kept(), theirs.window["allowance"], theirs.window["spent"]), headers)

    def test_a_rate_limit_refusal_stops_every_request_after_it(self):
        for index in range(4):
            _, sha = self.worktree(f"held{index}", f"lane/held{index}")
            self.pull(f"lane/held{index}", sha)
        self.state["refuse"] = True
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual((report["exit"], report["errors"]), (3, []), report)
        self.assertEqual(len(self.requests()), 1)
        self.assertRegex(report["budgetLow"], r"refused .* for its rate limit \(429\) until ")
        self.assertEqual({w["outcome"] for w in report["worktrees"]}, {"kept"})

    def test_a_new_budget_window_starts_a_new_share(self):
        github = helper.GitHub()
        github.note(1100, 5000, 1000.0, spent=1)
        self.assertEqual((github.allowance, github.spent), (25.25, 1))
        github.note(4999, 5000, 2000.0, spent=1)
        self.assertEqual((github.allowance, github.spent), (1000.0, 1))

    def test_github_refusing_with_429_waits_out_its_retry_after(self):
        github = helper.GitHub()
        github.note(1500, 5000, 4102444800)
        refused = subprocess.CompletedProcess(
            [], 1, b"HTTP/2.0 429 Too Many Requests\r\nRetry-After: 600\r\n\r\n{}", b"gh: HTTP 429")
        with mock.patch.object(helper, "run", return_value=refused):
            with self.assertRaisesRegex(helper.BudgetLow, r"refused .* for its rate limit \(429\) until "):
                github.get("repos/example-org/app")
        self.assertGreater(github.refused[1], time.time() + 500)

    def test_the_worktree_this_run_merged_is_judged_first(self):
        for index in range(6):
            _, sha = self.worktree(f"open{index}", f"lane/open{index}")
            self.pull(f"lane/open{index}", sha, state="open")
        path, _, _ = self.merged("zz-merged")
        self.state["core"] = {"remaining": 1012, "limit": 5000, "reset": 4102444800}  # a share of 3 requests
        report = self.helper("--remove", "--just-merged", str(path), str(self.main))
        self.assertEqual(report["exit"], 3, report)
        self.assertEqual(report["by"]["zz-merged"]["outcome"], "removed", report)
        self.assertFalse(path.exists())

    def test_a_smaller_budget_keeps_a_share_of_its_limit(self):
        self.merged("token")
        self.state["core"] = {"remaining": 400, "limit": 1000, "reset": 4102444800}  # keeps 200, a share of 50
        self.age_all()
        report = self.helper("--remove", str(self.main))
        self.assertEqual(report["exit"], 0, report)
        self.assertEqual(report["by"]["token"]["outcome"], "removed")

    def test_github_refusing_for_its_rate_limit_is_a_low_budget_not_an_error(self):
        github = helper.GitHub()
        github.note(1500, 5000, 4102444800)
        refused = subprocess.CompletedProcess(
            [], 1, b"HTTP/2.0 403 Forbidden\r\nX-Ratelimit-Remaining: 0\r\nX-Ratelimit-Reset: 4102444800\r\n\r\n{}",
            b"gh: API rate limit exceeded (HTTP 403)")
        with mock.patch.object(helper, "run", return_value=refused):
            with self.assertRaisesRegex(helper.BudgetLow, r"refused .* for its rate limit \(403\)"):
                github.get("repos/example-org/app")


if __name__ == "__main__":
    unittest.main()
