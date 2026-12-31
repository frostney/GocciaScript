#!/usr/bin/env npx tsx
/**
 * Self-test for scripts/check-doc-length.ts's --base rule: a page the change
 * grows stays HEADROOM lines under its limit.
 *
 * Copies the check and the discovery it shares into a throwaway git
 * repository (the check reads the tree above its own scripts/ directory),
 * commits a few pages there, changes them and runs the check against HEAD as
 * the pre-commit hook does. Needs git; CI runs it on ubuntu-latest.
 *
 * Usage:
 *   npx tsx scripts/doc-checks/doc-length.self-test.ts
 */

import { copyFileSync, mkdirSync, readFileSync, realpathSync, renameSync, writeFileSync } from "fs";
import { spawnSync } from "child_process";
import { dirname, join } from "path";
import { clean, mkdtemp } from "../test-cli/tmpdir";

const HEADROOM = 40;
const LIMIT = 800; // the check's default

let failures = 0;

const check = (label: string, condition: boolean, detail: string): void => {
  if (condition) return;
  failures++;
  console.error(`FAIL ${label}\n${detail}`);
};

// A page the check counts as `lines` lines: split("\n") counts the empty
// string after the final newline as one.
const page = (lines: number, finalNewline = true): string =>
  "x\n".repeat(lines - 1) + (finalNewline ? "" : "x");

const parent = realpathSync(mkdtemp("goccia-doc-length-"));
try {
  const repo = join(parent, "repo");
  const scripts = join(__dirname, "..");
  for (const file of ["check-doc-length.ts", "doc-checks/markdown-files.ts"]) {
    mkdirSync(dirname(join(repo, "scripts", file)), { recursive: true });
    copyFileSync(join(scripts, file), join(repo, "scripts", file));
  }
  // Without the variables a git hook sets that point git at another repository
  const env: NodeJS.ProcessEnv = { ...process.env };
  for (const key of ["GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_COMMON_DIR", "GIT_OBJECT_DIRECTORY"]) delete env[key];
  Object.assign(env, {
    GIT_CEILING_DIRECTORIES: parent,
    GIT_AUTHOR_NAME: "t",
    GIT_AUTHOR_EMAIL: "t@example.invalid",
    GIT_COMMITTER_NAME: "t",
    GIT_COMMITTER_EMAIL: "t@example.invalid",
  });
  const git = (...args: string[]): void => {
    const result = spawnSync("git", args, { cwd: repo, encoding: "utf8", env });
    if (result.status !== 0) throw new Error(`git ${args.join(" ")}: ${result.stderr}`);
  };
  const write = (path: string, content: string): void => {
    mkdirSync(dirname(join(repo, path)), { recursive: true });
    writeFileSync(join(repo, path), content);
  };
  const run = (...args: string[]) => {
    const result = spawnSync(process.execPath, [...process.execArgv, join(repo, "scripts/check-doc-length.ts"), ...args], {
      cwd: repo,
      encoding: "utf8",
      env,
    });
    return { status: result.status, out: `${result.stdout}${result.stderr}` };
  };

  git("init", "-q");
  const roomy = LIMIT - HEADROOM - 10; // 750: ten lines of growth to spare
  write("docs/roomy.md", page(roomy));
  write("docs/full.md", page(LIMIT)); // at its limit, as some pages on main are
  write("docs/café.md", page(roomy));
  write("docs/tail.md", page(LIMIT - HEADROOM, false));
  git("add", "-A");
  git("commit", "-qm", "base");

  check("an unchanged page at its limit passes", run("--base", "HEAD").status === 0, run("--base", "HEAD").out);

  write("docs/roomy.md", page(LIMIT - HEADROOM));
  check("growing a page to limit - 40 passes", run("--base", "HEAD").status === 0, run("--base", "HEAD").out);
  write("docs/roomy.md", page(LIMIT - HEADROOM + 1));
  let r = run("--base", "HEAD");
  check("growing a page to limit - 39 fails", r.status === 1 && r.out.includes("docs/roomy.md"), r.out);
  r = run();
  check("without --base the same page passes", r.status === 0, r.out);
  write("docs/roomy.md", page(roomy));

  write("docs/café.md", page(LIMIT - HEADROOM + 1));
  r = run("--base", "HEAD");
  check("a page with a non-ASCII name is seen growing", r.status === 1 && r.out.includes("café.md"), r.out);
  write("docs/café.md", page(roomy));

  // Adding the missing final newline adds a line as the check counts lines
  write("docs/tail.md", page(LIMIT - HEADROOM + 1));
  r = run("--base", "HEAD");
  check("a final newline added to a page is growth", r.status === 1 && r.out.includes("docs/tail.md"), r.out);
  write("docs/tail.md", readFileSync(join(repo, "docs/tail.md"), "utf8").replace(/\n$/, "") + "y");
  r = run("--base", "HEAD");
  check("text after the last line without a newline is not growth", r.status === 0, r.out);
  write("docs/tail.md", page(LIMIT - HEADROOM, false));

  write("docs/new.md", page(LIMIT - HEADROOM + 1));
  git("add", "docs/new.md");
  r = run("--base", "HEAD");
  check("a new page counts as grown", r.status === 1 && r.out.includes("docs/new.md"), r.out);
  git("rm", "-q", "--cached", "docs/new.md");
  r = run("--base", "HEAD");
  check("an untracked page is held to its limit alone", r.status === 0, r.out);

  write("docs/full.md", page(LIMIT - 5));
  r = run("--base", "HEAD");
  check("shrinking a page at its limit passes", r.status === 0, r.out);
  write("docs/full.md", page(LIMIT));

  renameSync(join(repo, "docs/new.md"), join(repo, "notes.txt"));
  r = run("--base", "no-such-revision");
  check("an unknown base exits 2", r.status === 2, r.out);
} finally {
  clean(parent);
}

if (failures > 0) {
  console.error(`${failures} doc-length self-test check(s) failed`);
  process.exit(1);
}
console.log("doc-length self-test passed");
