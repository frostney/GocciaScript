#!/usr/bin/env npx tsx
/**
 * Self-test for the markdown discovery shared by the check-doc-*.ts scripts.
 *
 * Builds a throwaway git repository inside an enclosing repository, checks
 * which files findMarkdownFiles returns, then removes the inner .git and checks
 * the directory-walk fallback. Isolates git repository discovery from what lies
 * above the OS temp directory and clears caller git redirect variables. Needs
 * git and Unix symbolic-link support; CI runs it on ubuntu-latest.
 *
 * Usage:
 *   npx tsx scripts/doc-checks/markdown-files.self-test.ts
 */

import { mkdirSync, readFileSync, realpathSync, rmSync, symlinkSync, writeFileSync } from "fs";
import { spawnSync } from "child_process";
import { dirname, join, relative } from "path";
import { clean, mkdtemp } from "../test-cli/tmpdir";
import { findMarkdownFiles } from "./markdown-files";

// Environment variables that redirect git to another repository, index or
// object store (for example in a git hook); GIT_DIR also bypasses cwd and
// GIT_CEILING_DIRECTORIES.
const GIT_REDIRECT_VARS = [
  "GIT_DIR",
  "GIT_WORK_TREE",
  "GIT_INDEX_FILE",
  "GIT_COMMON_DIR",
  "GIT_OBJECT_DIRECTORY",
  "GIT_ALTERNATE_OBJECT_DIRECTORIES",
] as const;

/**
 * Runs `fn` with git stopped at `ceiling` and with no caller repository
 * overrides, restoring the process environment afterwards. Git walks up from
 * the physical working directory and stops only at a proper ancestor listed in
 * GIT_CEILING_DIRECTORIES, so `ceiling` must be a parent of the directory
 * under test and is canonicalized with realpathSync.
 */
const withIsolatedGitEnv = <T>(ceiling: string, fn: () => T): T => {
  const resolvedCeiling = realpathSync(ceiling);
  const keys = [...GIT_REDIRECT_VARS, "GIT_CEILING_DIRECTORIES"];
  const saved = new Map<string, string | undefined>();
  for (const key of keys) saved.set(key, process.env[key]);
  for (const key of GIT_REDIRECT_VARS) delete process.env[key];
  process.env.GIT_CEILING_DIRECTORIES = resolvedCeiling;
  try {
    return fn();
  } finally {
    for (const [key, value] of saved) {
      if (value === undefined) delete process.env[key];
      else process.env[key] = value;
    }
  }
};

const write = (root: string, path: string, content = "# doc\n"): void => {
  mkdirSync(dirname(join(root, path)), { recursive: true });
  writeFileSync(join(root, path), content);
};

const git = (root: string, ...args: string[]): void => {
  // Pass process.env explicitly: Bun's spawnSync ignores in-process edits to
  // process.env when env is omitted. Pin LC_ALL=C for English git errors.
  const result = spawnSync("git", args, { cwd: root, encoding: "utf8", env: { ...process.env, LC_ALL: "C" } });
  if (result.status !== 0) throw new Error(`git ${args.join(" ")} failed: ${result.stderr}`);
};

const discover = (root: string, dir = root): string[] =>
  findMarkdownFiles(root, dir).map((file) => relative(root, file).split("\\").join("/")).sort();

let failures = 0;
const expectFiles = (name: string, actual: string[], expected: string[]): void => {
  const want = [...expected].sort();
  if (JSON.stringify(actual) === JSON.stringify(want)) {
    console.log(`  PASS  ${name}`);
  } else {
    failures++;
    console.log(`  FAIL  ${name}\n        expected ${JSON.stringify(want)}\n        actual   ${JSON.stringify(actual)}`);
  }
};

const expectThrows = (name: string, run: () => unknown, pattern: RegExp): void => {
  try {
    const result = run();
    failures++;
    console.log(`  FAIL  ${name}\n        expected an error matching ${pattern}, got ${JSON.stringify(result)}`);
  } catch (error) {
    const message = error instanceof Error ? error.message : String(error);
    if (pattern.test(message)) {
      console.log(`  PASS  ${name}`);
    } else {
      failures++;
      console.log(`  FAIL  ${name}\n        expected an error matching ${pattern}, got ${JSON.stringify(message)}`);
    }
  }
};

const sandbox = mkdtemp("goccia-doc-files-");
try {
  withIsolatedGitEnv(sandbox, () => {
    // Make the parent itself a git repository so the "no git checkout" cases
    // always run beneath an enclosing repository, even on a clean host whose
    // OS temp directory holds no .git.
    git(sandbox, "init", "-q");

    const root = join(sandbox, "tree");
    mkdirSync(root);
    git(root, "init", "-q");
    write(root, ".gitignore", "tmp/\n");
    write(root, "README.md");
    write(root, "docs/guide.md");
    write(root, "docs/page.mdx");
    write(root, "docs/notes.txt", "not markdown\n");
    write(root, "website/content/docs/synced.md");
    write(root, "node_modules/pkg/README.md");
    write(root, "docs/deleted.md");
    git(root, "add", "-A");
    git(root, "add", "-f", "node_modules/pkg/README.md");
    rmSync(join(root, "docs/deleted.md"));
    write(root, "docs/untracked.md");
    write(root, "tmp/copy/README.md");
    write(root, "tmp/copy/docs/guide.md");
    symlinkSync(join(root, "docs/guide.md"), join(root, "docs/guide-link.md"));

    const inGit = ["README.md", "docs/guide.md", "docs/page.mdx", "docs/untracked.md"];
    expectFiles(
      "git checkout: tracked and untracked docs, without gitignored, IGNORE_DIRS, prefix-ignored, deleted or symlinked duplicates",
      discover(root),
      inGit,
    );
    expectFiles("git checkout: a subdirectory scans only its own files", discover(root, join(root, "docs")), [
      "docs/guide.md",
      "docs/page.mdx",
      "docs/untracked.md",
    ]);

    // The same tree reached through a symlinked path, as a temp directory under
    // macOS's /var is: a link's resolved target must still match the listed file.
    const linkedRoot = join(sandbox, "tree-linked");
    symlinkSync(root, linkedRoot, "dir");
    expectFiles(
      "git checkout: through a symlinked path the symlinked duplicate is still dropped",
      discover(linkedRoot),
      inGit,
    );

    // A git failure inside a work tree must not fall back to the walk, which
    // would scan the gitignored copy.
    const index = join(root, ".git", "index");
    const savedIndex = readFileSync(index);
    writeFileSync(index, "not an index");
    expectThrows("git checkout: a failing git ls-files throws instead of walking", () => discover(root), /git ls-files failed/);
    writeFileSync(index, savedIndex);

    rmSync(join(root, ".git"), { recursive: true, force: true });
    const walked = [...inGit, "tmp/copy/README.md", "tmp/copy/docs/guide.md"];
    expectFiles(
      "no git checkout: walks the tree, so the gitignored copy is included",
      discover(root),
      walked,
    );
    expectFiles("no git checkout: a gitignored subdirectory still walks the tree", discover(root, join(root, "tmp")), [
      "tmp/copy/README.md",
      "tmp/copy/docs/guide.md",
    ]);
    expectFiles(
      "no git checkout: through a symlinked path still walks the tree",
      discover(linkedRoot),
      walked,
    );

    expectThrows(
      "self-test isolation: git helper sees GIT_CEILING_DIRECTORIES",
      () => git(root, "rev-parse", "--git-dir"),
      /not a git repository/i,
    );

    // Caller git overrides (such as GIT_DIR / GIT_WORK_TREE from a git hook)
    // bypass GIT_CEILING_DIRECTORIES unless cleared before invoking git.
    process.env.GIT_DIR = join(sandbox, ".git");
    process.env.GIT_WORK_TREE = sandbox;
    process.env.GIT_INDEX_FILE = join(sandbox, ".git", "index");
    try {
      expectFiles(
        "self-test isolation: a caller GIT_DIR does not bypass the ceiling",
        withIsolatedGitEnv(sandbox, () => discover(root)),
        walked,
      );
    } finally {
      delete process.env.GIT_DIR;
      delete process.env.GIT_WORK_TREE;
      delete process.env.GIT_INDEX_FILE;
    }
  });
} finally {
  clean(sandbox);
}

console.log(failures === 0 ? "\nAll markdown discovery self-tests passed." : `\n${failures} markdown discovery self-test(s) failed.`);
process.exit(failures === 0 ? 0 : 1);
