#!/usr/bin/env npx tsx
/**
 * Self-test for scripts/check-doc-duplication.ts's arguments.
 *
 * Writes a throwaway tree of Markdown files outside any git repository (so the
 * checker walks it) and runs the checker on it as a contributor would: a
 * directory to scan, files that narrow the report, and arguments it refuses.
 * Needs Unix symbolic links and /dev/null; CI runs it on ubuntu-latest.
 *
 * Usage:
 *   npx tsx scripts/doc-checks/doc-duplication.self-test.ts
 */

import { mkdirSync, realpathSync, symlinkSync, writeFileSync } from "fs";
import { spawnSync } from "child_process";
import { dirname, join } from "path";
import { clean, mkdtemp } from "../test-cli/tmpdir";

const CHECKER = join(__dirname, "..", "check-doc-duplication.ts");

// Past the checker's 35-word threshold for an exact duplicate
const SHARED =
  "The collector walks every reachable object from the roots and marks it, then sweeps the heap " +
  "and returns each unmarked cell to the free list, so a program that drops its last reference " +
  "to a value gets that memory back at the next collection without any extra work.";

const OTHER =
  "Bundles keep their bytecode in a compact file that loads without parsing the source again, " +
  "and each one records the engine version it came from so that a mismatch is refused early.";

let failures = 0;

const check = (label: string, condition: boolean, detail: string): void => {
  if (condition) return;
  failures++;
  console.error(`FAIL ${label}\n${detail}`);
};

const write = (root: string, path: string, body: string): void => {
  mkdirSync(dirname(join(root, path)), { recursive: true });
  writeFileSync(join(root, path), `# ${path}\n\n${body}\n`);
};

const parent = realpathSync(mkdtemp("goccia-doc-dup-"));
try {
  const tree = join(parent, "tree");
  write(tree, "docs/a.md", SHARED);
  write(tree, "docs/guide/b.md", SHARED);
  write(tree, "docs/c.md", OTHER);
  write(parent, "outside.md", SHARED);
  symlinkSync(join(tree, "docs/guide"), join(tree, "guide-link"));
  // Prose of its own: naming it is what makes a run that finds other clones pass
  writeFileSync(join(tree, "--dashed.md"), `# dashed\n\nA page whose name starts with two dashes and whose text appears nowhere else.\n`);
  // A name with a space and a "#", which a suggested link has to encode
  write(parent, "names/a#b c.md", OTHER);
  write(parent, "names/sub/d.md", OTHER);
  // Enough copies that the JSON report is past a pipe's 64 KiB
  const many = join(parent, "many");
  for (let i = 0; i < 400; i++) write(many, `page-${i}.md`, SHARED);

  // The checker runs from the tree, with this process's own TypeScript loader
  // (its execArgv), since the tree has no packages to load one from.
  // GIT_CEILING_DIRECTORIES keeps git from finding a repository above the
  // temp directory, so the checker walks the tree.
  const run = (...args: string[]) => {
    const result = spawnSync(process.execPath, [...process.execArgv, CHECKER, ...args], {
      cwd: tree,
      encoding: "utf8",
      env: { ...process.env, GIT_CEILING_DIRECTORIES: parent, GIT_DIR: "" },
    });
    const out = `${result.stdout}${result.stderr}`;
    // Every run, a refused one included, prints the checker's own name first;
    // one that never reached it must not pass as a refusal or a failure.
    if (!out.includes("doc-duplication:")) {
      failures++;
      console.error(`FAIL the checker did not run for ${args.join(" ")}\n${out}`);
    }
    return { status: result.status, out, stdout: result.stdout };
  };

  const whole = run(".");
  check("a directory with a duplicate fails", whole.status === 1, whole.out);

  const named = run(".", "docs/a.md");
  check("a named file with a copy fails", named.status === 1 && named.out.includes("docs/a.md"), named.out);

  const unrelated = run(".", "docs/c.md");
  check("a named file with no copy passes", unrelated.status === 0, unrelated.out);

  const outside = run("docs", "../outside.md", "--json");
  check(
    "a named file outside the scanned tree is compared with it",
    outside.status === 1 && outside.stdout.includes("outside.md"),
    outside.out,
  );

  // guide-link/../a.md is docs/a.md through the link, not ./a.md (which does not exist)
  const throughLink = run(".", "guide-link/../c.md");
  check("a path through a symlink follows the link before ..", throughLink.status === 0, throughLink.out);
  const throughLinkCopy = run(".", "guide-link/../a.md");
  check("a path through a symlink names the file it reaches", throughLinkCopy.status === 1, throughLinkCopy.out);

  const dashed = run(".", "--", "--dashed.md");
  check("a path after -- is a path", dashed.status === 0 && dashed.out.includes("--dashed.md"), dashed.out);

  // docs/a.md sorts first, so it is the copy to keep and docs/guide/b.md links to it
  const suggested = run("docs", "docs/guide/b.md", "--json", "--suggest");
  const json = JSON.parse(suggested.stdout);
  const links = json.suggestions.flatMap((s: { replacements: { suggestedLink: string }[] }) =>
    s.replacements.map((r) => r.suggestedLink));
  check(
    "a suggested link is relative to the document it goes in",
    links.length > 0 && links.every((link: string) => link.includes("](../a.md")),
    JSON.stringify(json.suggestions, null, 2),
  );

  const encoded = run("../names", "--json", "--suggest");
  const encodedLinks = JSON.parse(encoded.stdout).suggestions.flatMap(
    (s: { replacements: { suggestedLink: string }[] }) => s.replacements.map((r) => r.suggestedLink));
  check(
    "a suggested link encodes a space and a # in a name",
    encodedLinks.length === 1 && encodedLinks[0].includes("](../a%23b%20c.md"),
    encoded.out,
  );

  // Through a pipe whose reader starts a second late, as a slow consumer
  // would: a checker that exits as soon as it has written loses all but the
  // first 64 KiB the pipe holds.
  const big = spawnSync(
    "sh",
    ["-c", '"$@" 2>/dev/null | (sleep 1; cat)', "sh", process.execPath, ...process.execArgv, CHECKER, "../many", "--json", "--suggest"],
    { cwd: tree, encoding: "utf8", maxBuffer: 16 * 1024 * 1024, env: { ...process.env, GIT_CEILING_DIRECTORIES: parent, GIT_DIR: "" } },
  );
  let parsed = false;
  try {
    parsed = JSON.parse(big.stdout).exact.length === 1;
  } catch {
    parsed = false;
  }
  check("a JSON report past 64 KiB reaches a slow pipe whole", big.stdout.length > 65536 && parsed, `${big.stdout.length} bytes`);

  for (const [label, args] of [
    ["a missing path", [".", "docs/missing.md"]],
    ["two directories", ["docs", "docs/guide"]],
    ["an unknown option", [".", "--jsn"]],
    ["a device", [".", "/dev/null"]],
  ] as const) {
    const refused = run(...args);
    check(`${label} is refused with exit 2`, refused.status === 2, refused.out);
  }
} finally {
  clean(parent);
}

if (failures > 0) {
  console.error(`${failures} doc-duplication self-test check(s) failed`);
  process.exit(1);
}
console.log("doc-duplication self-test passed");
