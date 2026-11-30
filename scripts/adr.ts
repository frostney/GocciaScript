#!/usr/bin/env -S npx tsx
/**
 * ADR numbers that parallel branches cannot share (docs/adr/README.md#numbering).
 *
 * A number is taken by creating the ref refs/adr/<NNNN> on the remote, pointing at a commit whose subject names the
 * ADR's file. A ref can be created only once: when two branches create the same one at the same time, the remote
 * accepts one and refuses the other with "reference already exists", and `new` moves on to the next number. So the
 * file is written with a number nobody else holds, and nothing is renamed later.
 *
 *   npx tsx scripts/adr.ts new "<title>" [--slug <slug>]
 *       reserves the next number and writes docs/adr/<NNNN>-<slug>.md from the template
 *   npx tsx scripts/adr.ts check [--offline]
 *       fails on two ADRs with one number and on an ADR after 0202 whose reservation is missing or names another file
 *   npx tsx scripts/adr.ts index
 *       prints the ADR index, generated from the files (scripts/lib/adr-index.ts); it is not committed
 *   npx tsx scripts/adr.ts --self-test
 *
 * --remote <name> (default origin) names the remote that holds the reservations. ADRs up to 0202 were numbered before
 * reservations and hold none. A reservation names the file, not the title: the title can change, and another file
 * name takes a new number.
 */

import { execFileSync, spawnSync } from "node:child_process";
import { randomBytes } from "node:crypto";
import { mkdirSync, mkdtempSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { ADR_DIR, ADR_FILE_NAME, adrIndexMarkdown } from "./lib/adr-index";

const REPO_ROOT = join(dirname(fileURLToPath(import.meta.url)), "..");
const RESERVATIONS = "refs/adr";
/** the last ADR numbered before reservations: every later one holds one */
const LAST_UNRESERVED = 202;
const MAX_ATTEMPTS = 50;

type Context = { root: string; remote: string };
type Adr = { number: number; file: string };

function git(ctx: Context, args: string[], input?: string): string {
  return execFileSync("git", args, { cwd: ctx.root, encoding: "utf8", input, stdio: ["pipe", "pipe", "pipe"] }).trim();
}

function pad(n: number): string {
  return String(n).padStart(4, "0");
}

function slugify(title: string): string {
  const words = title
    .toLowerCase()
    .normalize("NFKD")
    .replace(/[̀-ͯ]/g, "")
    .replace(/[^a-z0-9]+/g, " ")
    .trim()
    .split(/\s+/)
    .filter(Boolean);
  let slug = "";
  for (const word of words) {
    if (slug && slug.length + 1 + word.length > 72) break;
    slug = slug ? `${slug}-${word}` : word;
  }
  return slug;
}

function adrFiles(ctx: Context): { adrs: Adr[]; misnamed: string[] } {
  const adrs: Adr[] = [];
  const misnamed: string[] = [];
  for (const name of readdirSync(join(ctx.root, ADR_DIR)).sort()) {
    if (name === "README.md") continue;
    const m = ADR_FILE_NAME.exec(name);
    if (m) adrs.push({ number: Number(m[1]), file: `${ADR_DIR}/${name}` });
    else misnamed.push(`${ADR_DIR}/${name}`);
  }
  return { adrs, misnamed };
}

/** the numbers reserved on the remote, read live */
function remoteReservations(ctx: Context): Map<number, string> {
  const out = new Map<number, string>();
  for (const line of git(ctx, ["ls-remote", ctx.remote, `${RESERVATIONS}/*`]).split("\n")) {
    const m = /^([0-9a-f]+)\s+refs\/adr\/(\d+)$/.exec(line);
    if (m) out.set(Number(m[2]), m[1]);
  }
  return out;
}

/** the reservations with the file each names, fetched from the remote */
function fetchReservations(ctx: Context): Map<number, string> {
  git(ctx, ["fetch", "--quiet", "--no-tags", "--prune", ctx.remote, `+${RESERVATIONS}/*:${RESERVATIONS}/*`]);
  const out = new Map<number, string>();
  const listing = git(ctx, ["for-each-ref", "--format=%(refname) %(contents:subject)", RESERVATIONS]);
  for (const line of listing.split("\n")) {
    const m = /^refs\/adr\/(\d+) ADR \d+ (\S+)$/.exec(line);
    if (m) out.set(Number(m[1]), m[2]);
  }
  return out;
}

/** a commit naming the file, unique to this attempt: an identical commit already on the remote would push as "up to
    date" and pass for a second create of the same ref */
function reservationCommit(ctx: Context, n: number, file: string): string {
  const emptyTree = git(ctx, ["mktree"], "");
  const nonce = randomBytes(16).toString("hex");
  return git(ctx, ["commit-tree", emptyTree, "-m", `ADR ${pad(n)} ${file}`, "-m", `attempt ${nonce}`]);
}

/** creates refs/adr/<n> on the remote: True when this push created it, False when another holds it */
function pushReservation(ctx: Context, n: number, commit: string): boolean {
  const ref = `${RESERVATIONS}/${pad(n)}`;
  const push = spawnSync(
    "git",
    // the empty lease: the ref must not exist. No + on the refspec, which would force the update past the lease
    ["push", "--porcelain", `--force-with-lease=${ref}:`, ctx.remote, `${commit}:${ref}`],
    { cwd: ctx.root, encoding: "utf8" },
  );
  if (push.status === 0) return true;
  const holder = remoteReservations(ctx).get(n);
  if (holder === commit) return true;
  if (holder !== undefined) return false;
  throw new Error(`could not push ${ref}:\n${push.stdout}${push.stderr}`);
}

function template(title: string): string {
  const date = new Date().toISOString().slice(0, 10);
  return `# ${title}

**Date:** ${date}
**Area:** TODO
**Related:** TODO

## Context

TODO

## Decision

TODO

## Consequences

TODO
`;
}

function parseSlug(args: string[]): string | undefined {
  const i = args.indexOf("--slug");
  return i >= 0 ? args[i + 1] : undefined;
}

function create(ctx: Context, title: string, slugOption?: string): string {
  const slug = slugOption ?? slugify(title);
  if (!/^[a-z0-9]+(?:-[a-z0-9]+)*$/.test(slug)) throw new Error(`"${slug}" is not a slug: lower-case words joined by -`);
  const highestFile = Math.max(0, ...adrFiles(ctx).adrs.map((a) => a.number));
  const highestReserved = Math.max(0, ...remoteReservations(ctx).keys());
  let n = Math.max(highestFile, highestReserved, LAST_UNRESERVED) + 1;
  for (let attempt = 0; attempt < MAX_ATTEMPTS; attempt++, n++) {
    const fileName = `${pad(n)}-${slug}.md`;
    if (pushReservation(ctx, n, reservationCommit(ctx, n, `${ADR_DIR}/${fileName}`))) {
      writeFileSync(join(ctx.root, ADR_DIR, fileName), template(title));
      return `${ADR_DIR}/${fileName}`;
    }
  }
  throw new Error(`no free ADR number after ${MAX_ATTEMPTS} attempts`);
}

function check(ctx: Context, offline: boolean): string[] {
  const problems: string[] = [];
  const { adrs, misnamed } = adrFiles(ctx);
  for (const file of misnamed) problems.push(`${file}: an ADR file is named NNNN-slug.md`);

  const byNumber = new Map<number, string[]>();
  for (const adr of adrs) byNumber.set(adr.number, [...(byNumber.get(adr.number) ?? []), adr.file]);
  for (const [n, files] of byNumber) {
    if (files.length > 1) problems.push(`ADR ${pad(n)} is used by ${files.length} files: ${files.join(", ")}`);
  }


  if (!offline) {
    const reserved = fetchReservations(ctx);
    for (const adr of adrs) {
      if (adr.number <= LAST_UNRESERVED) continue;
      const holder = reserved.get(adr.number);
      if (holder === undefined) {
        problems.push(`${adr.file}: ADR ${pad(adr.number)} was never reserved; take a number with ` +
          `\`npx tsx scripts/adr.ts new "<title>"\` (docs/adr/README.md#numbering)`);
      } else if (holder !== adr.file) {
        problems.push(`${adr.file}: ADR ${pad(adr.number)} is reserved for ${holder}; take a number of your own with ` +
          `\`npx tsx scripts/adr.ts new "<title>"\` (docs/adr/README.md#numbering)`);
      }
    }
  }
  return problems;
}

function selfTest(): number {
  const dir = mkdtempSync(join(tmpdir(), "adr-self-test-"));
  let failures = 0;
  const expect = (ok: boolean, what: string) => {
    if (!ok) {
      failures++;
      console.error(`self-test: ${what}`);
    }
  };
  try {
    const remote = join(dir, "remote.git");
    execFileSync("git", ["init", "--quiet", "--bare", "--initial-branch=main", remote]);
    const clone = (name: string): Context => {
      const root = join(dir, name);
      execFileSync("git", ["clone", "--quiet", remote, root], { stdio: "ignore" });
      git({ root, remote: "origin" }, ["config", "user.name", "adr self-test"]);
      git({ root, remote: "origin" }, ["config", "user.email", "adr-self-test@example.invalid"]);
      return { root, remote: "origin" };
    };
    const seed = clone("seed");
    mkdirSync(join(seed.root, ADR_DIR), { recursive: true });
    const legacy = `${pad(LAST_UNRESERVED)}-the-last-legacy-decision.md`;
    writeFileSync(join(seed.root, ADR_DIR, legacy), "# The last legacy decision\n");
    git(seed, ["add", "."]);
    git(seed, ["commit", "--quiet", "-m", "seed"]);
    git(seed, ["push", "--quiet", "origin", "HEAD:main"]);

    // two branches that both scan the same files take different numbers
    const a = clone("a");
    const b = clone("b");
    const fileA = create(a, "Lane A decides");
    const fileB = create(b, "Lane B decides");
    expect(fileA === `${ADR_DIR}/${pad(LAST_UNRESERVED + 1)}-lane-a-decides.md`, `lane A took ${fileA}`);
    expect(fileB === `${ADR_DIR}/${pad(LAST_UNRESERVED + 2)}-lane-b-decides.md`, `lane B took ${fileB}`);
    expect(check(a, false).length === 0, `lane A's check: ${check(a, false).join("; ")}`);
    expect(check(b, false).length === 0, `lane B's check: ${check(b, false).join("; ")}`);

    // the index is generated from the files: every ADR once, in number order, titled by its heading
    writeFileSync(join(a.root, ADR_DIR, legacy), `# ${pad(LAST_UNRESERVED)} - The last legacy decision\n`);
    const index = adrIndexMarkdown(a.root);
    const expected =
      `- [${pad(LAST_UNRESERVED)} — The last legacy decision](${legacy})\n` +
      `- [${pad(LAST_UNRESERVED + 1)} — Lane A decides](${pad(LAST_UNRESERVED + 1)}-lane-a-decides.md)\n`;
    expect(index === expected, `lane A's index:\n${index}`);

    // a race for the same number: the remote accepts one create and refuses the other
    const n = LAST_UNRESERVED + 10;
    const first = pushReservation(a, n, reservationCommit(a, n, `${ADR_DIR}/${pad(n)}-x.md`));
    const second = pushReservation(b, n, reservationCommit(b, n, `${ADR_DIR}/${pad(n)}-y.md`));
    expect(first && !second, `a second create of refs/adr/${pad(n)} was accepted`);

    // a branch that picks the highest number in its own tree plus one takes lane A's number: the check fails
    const c = clone("c");
    const picked = `${pad(LAST_UNRESERVED + 1)}-lane-c-guesses.md`;
    writeFileSync(join(c.root, ADR_DIR, picked), "# Lane C guesses\n");
    const guessed = check(c, false);
    expect(guessed.some((p) => p.includes("is reserved for")), `a guessed number passed: ${guessed.join("; ")}`);

    // two files with one number
    writeFileSync(join(a.root, ADR_DIR, `${pad(LAST_UNRESERVED + 1)}-twin.md`), "# Twin\n");
    const twin = check(a, true);
    expect(twin.some((p) => p.includes("is used by 2 files")), `a duplicate number passed: ${twin.join("; ")}`);
    rmSync(join(a.root, ADR_DIR, `${pad(LAST_UNRESERVED + 1)}-twin.md`));

    // two attempts with one file name, identity and second still push different commits, so only one takes it
    const same = LAST_UNRESERVED + 20;
    const pinned = { GIT_AUTHOR_DATE: "2026-01-01T00:00:00Z", GIT_COMMITTER_DATE: "2026-01-01T00:00:00Z" };
    Object.assign(process.env, pinned);
    const sameFile = `${ADR_DIR}/${pad(same)}-same.md`;
    const one = pushReservation(a, same, reservationCommit(a, same, sameFile));
    const two = pushReservation(b, same, reservationCommit(b, same, sameFile));
    for (const key of Object.keys(pinned)) delete process.env[key];
    expect(one && !two, `two identical attempts both took refs/adr/${pad(same)}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
  return failures;
}

function main(argv: string[]): number {
  const remoteAt = argv.indexOf("--remote");
  const ctx: Context = { root: REPO_ROOT, remote: remoteAt >= 0 ? argv[remoteAt + 1] : "origin" };
  const [command, ...rest] = remoteAt < 0 ? argv : argv.filter((_, i) => i !== remoteAt && i !== remoteAt + 1);
  switch (command) {
    case "new": {
      if (!rest[0] || rest[0].startsWith("--")) break;
      console.log(create(ctx, rest[0], parseSlug(rest)));
      return 0;
    }
    case "check": {
      const problems = check(ctx, rest.includes("--offline"));
      for (const p of problems) console.error(p);
      if (problems.length) return 1;
      console.log("ADR numbers: every ADR has a number of its own");
      return 0;
    }
    case "index": {
      if (rest.length) break;
      process.stdout.write(adrIndexMarkdown(ctx.root));
      return 0;
    }
    case "--self-test": {
      const failures = selfTest();
      if (failures) return 1;
      console.log("ADR numbers: self-test passed");
      return 0;
    }
  }
  console.error('usage: adr.ts new "<title>" [--slug s] | check [--offline] | index | --self-test');
  return 2;
}

process.exit(main(process.argv.slice(2)));
