import { afterEach, expect, test } from "bun:test";
import { spawnSync } from "node:child_process";
import { realpathSync } from "node:fs";
import { copyFile, mkdir, mkdtemp, readFile, realpath, rm, symlink, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const script = fileURLToPath(new URL("../scripts/delivery-settings.mjs", import.meta.url));
const directories: string[] = [];

afterEach(async () => {
  await Promise.all(directories.splice(0).map((path) => rm(path, { force: true, recursive: true })));
});

async function scratch() {
  const root = await realpath(await mkdtemp(join(tmpdir(), "kgr-delivery-settings-")));
  directories.push(root);
  return root;
}

// Git runs with no global or system configuration, and never looks above the
// scratch directory, so a test sees only the repositories it builds.
const gitEnv = {
  ...process.env,
  GIT_CONFIG_GLOBAL: "/dev/null",
  GIT_CONFIG_NOSYSTEM: "1",
  GIT_CEILING_DIRECTORIES: [...new Set([tmpdir(), realpathSync(tmpdir())])].join(":"),
  GIT_AUTHOR_NAME: "Test",
  GIT_AUTHOR_EMAIL: "test@example.test",
  GIT_COMMITTER_NAME: "Test",
  GIT_COMMITTER_EMAIL: "test@example.test",
};

function git(cwd: string, ...args: string[]) {
  const run = spawnSync("git", args, { cwd, encoding: "utf8", env: gitEnv });
  if (run.status !== 0) throw new Error(`git ${args.join(" ")} failed: ${run.stderr}`);
  return run.stdout.trim();
}

async function project(orchestration?: string) {
  const root = await scratch();
  if (orchestration !== undefined) await writeFile(join(root, "ORCHESTRATION.md"), orchestration);
  return root;
}

async function commitFiles(checkout: string, files: Record<string, string | null>, message: string) {
  for (const [path, content] of Object.entries(files)) {
    if (content === null) await rm(join(checkout, path), { force: true });
    else {
      await mkdir(dirname(join(checkout, path)), { recursive: true });
      await writeFile(join(checkout, path), content);
    }
  }
  git(checkout, "add", "--all");
  git(checkout, "commit", "--quiet", "--allow-empty", "-m", message);
}

// A bare remote whose default branch starts with `files`, a checkout cloned
// from it, and a second clone that moves the default branch on while the
// first checkout stays where it was, like a shared main checkout nobody pulled.
async function repository(files: Record<string, string>, branch = "main") {
  const root = await scratch();
  const remote = join(root, "remote.git");
  git(root, "init", "--quiet", "--bare", `--initial-branch=${branch}`, remote);
  const seed = join(root, "seed");
  git(root, "clone", "--quiet", remote, seed);
  git(seed, "checkout", "--quiet", "-b", branch);
  await commitFiles(seed, files, "Start");
  git(seed, "push", "--quiet", "origin", branch);
  const checkout = join(root, "checkout");
  git(root, "clone", "--quiet", remote, checkout);
  const advance = async (changes: Record<string, string | null>) => {
    await commitFiles(seed, changes, "Advance");
    git(seed, "push", "--quiet", "origin", branch);
    return git(seed, "rev-parse", "HEAD");
  };
  return { root, remote, checkout, advance };
}

function read(root: string, path = script) {
  const run = spawnSync("node", [path, root], { encoding: "utf8", env: gitEnv });
  return { status: run.status, stderr: run.stderr, settings: run.status === 0 && run.stdout ? JSON.parse(run.stdout) : null };
}

const readyToMerge = "---\nendpoint: ready-to-merge\n---\n";
const merged = "---\nendpoint: merged\n---\n";

// A consumer repository installs the skills into `.agents/skills` and links
// `.claude/skills -> ../.agents/skills`, so agents reach the script through
// that symlink. The installed copy also gets a symlinked file beside it.
async function installedThroughSymlinks() {
  const root = await project();
  const scripts = join(root, ".agents", "skills", "deliver", "scripts");
  await mkdir(scripts, { recursive: true });
  await copyFile(script, join(scripts, "delivery-settings.mjs"));
  await symlink("delivery-settings.mjs", join(scripts, "linked-settings.mjs"));
  await mkdir(join(root, ".claude"));
  await symlink(join("..", ".agents", "skills"), join(root, ".claude", "skills"));
  const linked = join(root, ".claude", "skills", "deliver", "scripts");
  return { directory: join(linked, "delivery-settings.mjs"), file: join(linked, "linked-settings.mjs") };
}

test("a stale checkout gets the settings at the fetched default branch's tip and is told which files differ", async () => {
  const repo = await repository({ "ORCHESTRATION.md": readyToMerge, "AGENTS.md": "# Agents\n\nMerge or deploy only when explicitly asked.\n" });
  const tip = await repo.advance({ "ORCHESTRATION.md": merged, "AGENTS.md": "# Agents\n" });
  expect(await readFile(join(repo.checkout, "ORCHESTRATION.md"), "utf8")).toBe(readyToMerge);
  expect(read(repo.checkout)).toEqual({
    status: 0,
    stderr: "",
    settings: { endpoint: "merged", "entry-points": "deliver", file: "ORCHESTRATION.md", defaulted: ["entry-points"], source: "origin/main", commit: tip, prefix: "", differs: ["ORCHESTRATION.md", "AGENTS.md"] },
  });
  // The fetch moved the remote-tracking branch, and left the checkout alone.
  expect(git(repo.checkout, "rev-parse", "origin/main")).toBe(tip);
  expect(git(repo.checkout, "rev-parse", "HEAD")).not.toBe(tip);
  expect(git(repo.checkout, "rev-parse", "--abbrev-ref", "HEAD")).toBe("main");
  expect(await readFile(join(repo.checkout, "ORCHESTRATION.md"), "utf8")).toBe(readyToMerge);
});

test("a checkout that matches the default branch reports no difference, and CRLF line ends alone are none", async () => {
  const repo = await repository({ "ORCHESTRATION.md": merged });
  await writeFile(join(repo.checkout, "ORCHESTRATION.md"), merged.replace(/\n/g, "\r\n"));
  expect(read(repo.checkout).settings).toMatchObject({ endpoint: "merged", source: "origin/main", differs: [] });
});

test("a branch that changes ORCHESTRATION.md is still governed by the default branch's copy", async () => {
  const repo = await repository({ "ORCHESTRATION.md": readyToMerge });
  git(repo.checkout, "checkout", "--quiet", "-b", "feature");
  await commitFiles(repo.checkout, { "ORCHESTRATION.md": merged }, "Let agents merge");
  expect(read(repo.checkout).settings).toMatchObject({ endpoint: "ready-to-merge", defaulted: ["entry-points"], differs: ["ORCHESTRATION.md"] });
  expect(git(repo.checkout, "rev-parse", "--abbrev-ref", "HEAD")).toBe("feature");
  // A branch that adds the file sets nothing until it is merged either.
  const bare = await repository({ "README.md": "# Project\n" });
  git(bare.checkout, "checkout", "--quiet", "-b", "feature");
  await commitFiles(bare.checkout, { "ORCHESTRATION.md": readyToMerge }, "Add settings");
  expect(read(bare.checkout).settings).toMatchObject({ endpoint: "merged", file: null, defaulted: ["endpoint", "entry-points"], differs: ["ORCHESTRATION.md"] });
});

test("an invalid working-tree copy does not block, and an invalid default-branch copy fails naming where it was read", async () => {
  const repo = await repository({ "ORCHESTRATION.md": merged });
  await writeFile(join(repo.checkout, "ORCHESTRATION.md"), "---\nendpoint: production\n---\n");
  expect(read(repo.checkout).settings).toMatchObject({ endpoint: "merged", differs: ["ORCHESTRATION.md"] });
  await repo.advance({ "ORCHESTRATION.md": "---\nendpoint: shipped\n---\n" });
  const invalid = read(repo.checkout);
  expect(invalid.status).toBe(1);
  expect(invalid.stderr).toContain('ORCHESTRATION.md on origin/main sets endpoint to "shipped"');
});

test("the default branch is the one the remote names, and a project root below the repository root reads its own path", async () => {
  const repo = await repository({ "service/ORCHESTRATION.md": readyToMerge, "service/AGENTS.md": "# Service\n" }, "trunk");
  const tip = await repo.advance({ "service/ORCHESTRATION.md": merged });
  expect(read(join(repo.checkout, "service")).settings).toMatchObject({ endpoint: "merged", source: "origin/trunk", commit: tip, prefix: "service/", differs: ["ORCHESTRATION.md"] });
});

test("a fork's clone reads the base repository GitHub CLI recorded, not the fork", async () => {
  const repo = await repository({ "ORCHESTRATION.md": readyToMerge });
  const tip = await repo.advance({ "ORCHESTRATION.md": merged });
  const fork = join(repo.root, "fork.git");
  git(repo.root, "clone", "--quiet", "--bare", repo.remote, fork);
  git(repo.root, "--git-dir", fork, "update-ref", "refs/heads/main", git(repo.checkout, "rev-parse", "HEAD"));
  git(repo.checkout, "remote", "set-url", "origin", fork);
  git(repo.checkout, "remote", "add", "upstream", repo.remote);
  git(repo.checkout, "config", "remote.upstream.gh-resolved", "base");
  expect(read(repo.checkout).settings).toMatchObject({ endpoint: "merged", source: "upstream/main", commit: tip });
});

test("an unreachable remote reads the default branch as last fetched, so a branch still cannot raise its own endpoint", async () => {
  const repo = await repository({ "ORCHESTRATION.md": readyToMerge });
  const lastFetched = git(repo.checkout, "rev-parse", "origin/main");
  git(repo.checkout, "checkout", "--quiet", "-b", "feature");
  await commitFiles(repo.checkout, { "ORCHESTRATION.md": merged }, "Let agents merge");
  git(repo.checkout, "remote", "set-url", "origin", join(repo.root, "gone.git"));
  const offline = read(repo.checkout);
  expect(offline.status).toBe(0);
  expect(offline.settings).toMatchObject({ endpoint: "ready-to-merge", source: "origin/main", commit: lastFetched, differs: ["ORCHESTRATION.md"] });
  expect(offline.settings.fallback).toStartWith("could not reach origin: fatal:");
  expect(offline.settings.fallback).toEndWith("; read origin/main as last fetched");
});

test("a clone with no recorded default branch records it when online, and offline reads the one conventional branch it fetched", async () => {
  const repo = await repository({ "ORCHESTRATION.md": readyToMerge });
  const plain = join(repo.root, "plain");
  git(repo.root, "init", "--quiet", "--initial-branch=feature", plain);
  git(plain, "remote", "add", "origin", repo.remote);
  // Git 2.48 and later record the remote's HEAD on fetch; an older clone, or
  // one whose record was deleted, has none.
  git(plain, "config", "remote.origin.followRemoteHEAD", "never");
  git(plain, "fetch", "--quiet", "origin");
  spawnSync("git", ["symbolic-ref", "--delete", "refs/remotes/origin/HEAD"], { cwd: plain, env: gitEnv });
  await commitFiles(plain, { "ORCHESTRATION.md": merged }, "Let agents merge");
  const unrecorded = spawnSync("git", ["symbolic-ref", "--quiet", "refs/remotes/origin/HEAD"], { cwd: plain, env: gitEnv });
  expect(unrecorded.status).not.toBe(0);
  // Offline with nothing recorded, origin/main is the only conventional branch fetched.
  git(plain, "remote", "set-url", "origin", join(repo.root, "gone.git"));
  const offline = read(plain).settings;
  expect(offline).toMatchObject({ endpoint: "ready-to-merge", source: "origin/main", differs: ["ORCHESTRATION.md"] });
  expect(offline.fallback).toEndWith("; read origin/main as last fetched");
  // Online, the run records the branch the remote names.
  git(plain, "remote", "set-url", "origin", repo.remote);
  expect(read(plain).settings).toMatchObject({ endpoint: "ready-to-merge", source: "origin/main" });
  expect(git(plain, "symbolic-ref", "refs/remotes/origin/HEAD")).toBe("refs/remotes/origin/main");
});

test("a partial clone that cannot fetch the settings file's content fails instead of reading the defaults", async () => {
  const repo = await repository({ "ORCHESTRATION.md": readyToMerge });
  git(repo.root, "--git-dir", repo.remote, "config", "uploadpack.allowFilter", "true");
  const partial = join(repo.root, "partial");
  git(repo.root, "clone", "--quiet", "--filter=blob:none", `file://${repo.remote}`, partial);
  await repo.advance({ "ORCHESTRATION.md": "---\nendpoint: ready-to-merge\nentry-points: stop\n---\n" });
  git(partial, "fetch", "--quiet", "origin");
  git(partial, "remote", "set-url", "origin", `file://${join(repo.root, "gone.git")}`);
  const offline = read(partial);
  expect(offline.status).toBe(1);
  // Git cannot fetch the missing content, so the read fails rather than
  // taking the file as absent and the endpoint as the default.
  expect(offline.stderr).toContain("from promisor remote");
});

test("an AGENTS.md that cannot be read at the tip counts as differing and does not block", async () => {
  const repo = await repository({ "ORCHESTRATION.md": merged, "README.md": "# Project\n" });
  await symlink(join("..", "outside.md"), join(repo.root, "seed", "AGENTS.md"));
  await repo.advance({});
  expect(read(repo.checkout).settings).toMatchObject({ endpoint: "merged", differs: ["AGENTS.md"] });
});

test("an unreachable remote with no fetched copy of the default branch falls back to the working tree and says why", async () => {
  const local = await project(readyToMerge);
  git(local, "init", "--quiet");
  git(local, "remote", "add", "origin", join(local, "gone.git"));
  const offline = read(local);
  expect(offline.status).toBe(0);
  expect(offline.settings).toMatchObject({ endpoint: "ready-to-merge", source: "working tree" });
  expect(offline.settings.fallback).toStartWith("could not reach origin: fatal:");
  expect(offline.settings).not.toHaveProperty("commit");
  expect(offline.settings).not.toHaveProperty("differs");
});

test("a remote that names no default branch is read at the default branch the clone recorded", async () => {
  const repo = await repository({ "ORCHESTRATION.md": readyToMerge });
  const tip = await repo.advance({ "ORCHESTRATION.md": merged });
  git(repo.root, "--git-dir", repo.remote, "symbolic-ref", "HEAD", "refs/heads/missing");
  expect(read(repo.checkout).settings).toMatchObject({ endpoint: "merged", source: "origin/main", commit: tip });
  expect(read(repo.checkout).settings).not.toHaveProperty("fallback");
});

test("several remotes with no origin and no recorded base fall back to the working tree and name them", async () => {
  const local = await project(readyToMerge);
  git(local, "init", "--quiet");
  git(local, "remote", "add", "one", join(local, "one.git"));
  git(local, "remote", "add", "two", join(local, "two.git"));
  expect(read(local).settings).toMatchObject({ source: "working tree", fallback: "no origin among the remotes one, two" });
});

test("a symlinked ORCHESTRATION.md is followed at the default branch's tip", async () => {
  const repo = await repository({ "docs/orchestration.md": merged, "README.md": "# Project\n" });
  await symlink(join("docs", "orchestration.md"), join(repo.root, "seed", "ORCHESTRATION.md"));
  await repo.advance({ "docs/orchestration.md": readyToMerge });
  git(repo.checkout, "pull", "--quiet", "--ff-only");
  expect(read(repo.checkout).settings).toMatchObject({ endpoint: "ready-to-merge", file: "ORCHESTRATION.md", differs: [] });
});

test("a repository with no remote, or a directory outside git, reads the working tree and says why", async () => {
  const local = await project(readyToMerge);
  git(local, "init", "--quiet");
  expect(read(local).settings).toEqual({ endpoint: "ready-to-merge", "entry-points": "deliver", file: "ORCHESTRATION.md", defaulted: ["entry-points"], source: "working tree", fallback: "the repository has no remote" });
  const outside = read(await project(readyToMerge)).settings;
  expect(outside).toMatchObject({ endpoint: "ready-to-merge", source: "working tree" });
  expect(outside.fallback).toStartWith("not a git repository");
});

test("a project without ORCHESTRATION.md continues entry points to merged", async () => {
  expect(read(await project()).settings).toMatchObject({ endpoint: "merged", "entry-points": "deliver", file: null, defaulted: ["endpoint", "entry-points"] });
});

test("a key the file leaves out keeps its default, and prose without frontmatter sets nothing", async () => {
  expect(read(await project("---\nendpoint: 'ready-to-merge' # a person merges\nowner: platform\n---\n\n# Policy\n")).settings).toMatchObject({
    endpoint: "ready-to-merge",
    "entry-points": "deliver",
    file: "ORCHESTRATION.md",
    defaulted: ["entry-points"],
  });
  expect(read(await project("# Policy\n\nendpoint: ready-to-merge\n")).settings).toMatchObject({
    endpoint: "merged",
    defaulted: ["endpoint", "entry-points"],
  });
});

test("a file that still says deployed reads as merged, and is not a defaulted key", async () => {
  expect(read(await project("---\nendpoint: deployed\n---\n")).settings).toMatchObject({
    endpoint: "merged",
    "entry-points": "deliver",
    file: "ORCHESTRATION.md",
    defaulted: ["entry-points"],
  });
});

test("both keys are read from CRLF frontmatter", async () => {
  expect(read(await project('---\r\nendpoint: merged\r\nentry-points: "stop"\r\n---\r\n')).settings).toMatchObject({
    endpoint: "merged",
    "entry-points": "stop",
    defaulted: [],
  });
});

test("an unknown value or unterminated frontmatter fails instead of guessing", async () => {
  const unknown = read(await project("---\nendpoint: production\n---\n"));
  expect(unknown.status).toBe(1);
  expect(unknown.stderr).toContain('sets endpoint to "production"');
  const unterminated = read(await project("---\nentry-points: stop\n"));
  expect(unterminated.status).toBe(1);
  expect(unterminated.stderr).toContain("no closing ---");
});

test("the script reads settings when reached through a symlinked skills directory or file", async () => {
  const paths = await installedThroughSymlinks();
  const repo = await repository({ "ORCHESTRATION.md": readyToMerge });
  const expected = { endpoint: "ready-to-merge", "entry-points": "deliver", file: "ORCHESTRATION.md", defaulted: ["entry-points"], source: "origin/main", differs: [] };
  for (const path of [paths.directory, paths.file]) {
    const run = read(repo.checkout, path);
    expect(run.status).toBe(0);
    expect(run.stderr).toBe("");
    expect(run.settings).toMatchObject(expected);
  }
  const invalid = read(await project("---\nendpoint: production\n---\n"), paths.directory);
  expect(invalid.status).toBe(1);
  expect(invalid.stderr).toContain('sets endpoint to "production"');
});
