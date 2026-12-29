#!/usr/bin/env npx tsx
/**
 * check-doc-length.ts
 *
 * Ensures documentation files stay digestible for humans and AI agents.
 * Exits non-zero if any markdown file exceeds the configured line limit.
 *
 * Files can opt out with a frontmatter or HTML comment:
 *   <!-- doc-length-limit: 1600 -->
 *
 * Written in GocciaScript-compatible style (arrow functions, const/let,
 * for...of, no var, strict equality) so it can be bootstrapped later.
 *
 * With --base <rev>, a file the change grows since <rev> must also stay
 * HEADROOM lines under its limit. Pull requests are checked that way, against
 * their base, and main against the limit alone. Each pull request is checked
 * on its own merge with main, so two that grow one file can each pass and still
 * take it past its limit together; the headroom is what they share. Setting a
 * file's limit to exactly its length would leave them none.
 *
 * Usage:
 *   npx tsx scripts/check-doc-length.ts
 *   npx tsx scripts/check-doc-length.ts --base HEAD      # what a commit grows (the pre-commit hook)
 *   npx tsx scripts/check-doc-length.ts --verbose
 *   DOC_LENGTH_LIMIT=600 npx tsx scripts/check-doc-length.ts
 */

import { spawnSync } from "child_process";
import { readFileSync } from "fs";
import { join, relative, dirname } from "path";
import { fileURLToPath } from "url";
import { findMarkdownFiles } from "./doc-checks/markdown-files";

// ── Config ─────────────────────────────────────────────────────────────

const __dirname = dirname(fileURLToPath(import.meta.url));
const ROOT = join(__dirname, "..");
const DEFAULT_LIMIT = parseInt(process.env.DOC_LENGTH_LIMIT ?? "800", 10);
const VERBOSE = process.argv.includes("--verbose");
// About the 95th percentile of how much one merged pull request grew one
// document under docs/ in December 2026 (443 growths: median 3, 90th
// percentile 23, 95th 40 lines).
const HEADROOM = 40;
// Generated history files are expected to grow past the human-doc line budget.
const EXEMPT_FILES = new Set(["CHANGELOG.md"]);

// Files that are inherently large by nature (API references, test catalogs)
// get a higher limit.  The per-file override comment takes precedence.
const ELEVATED_LIMITS: Record<string, number> = {
  // All files currently fit within the default 800-line limit.
  // Add entries here if a file legitimately needs more space.
};

// ── Per-file limit override ────────────────────────────────────────────

const parseFileLimit = (content: string): number | null => {
  // Look for <!-- doc-length-limit: NNN --> in the first 10 lines
  const lines = content.split("\n").slice(0, 10);
  for (const line of lines) {
    const m = line.match(/<!--\s*doc-length-limit:\s*(\d+)\s*-->/);
    if (m) return parseInt(m[1], 10);
  }
  return null;
};

// ── Files the change grows ─────────────────────────────────────────────

const parseBase = (args: string[]): string | null => {
  const index = args.findIndex((a) => a === "--base" || a.startsWith("--base="));
  if (index < 0) return null;
  const base = args[index].startsWith("--base=") ? args[index].slice("--base=".length) : args[index + 1];
  if (!base) {
    console.error("--base needs a revision, such as HEAD or origin/main");
    process.exit(2);
  }
  return base;
};

// The repo-relative paths whose line count went up since `base`: added lines
// outnumber removed ones in git's count from `base` to the working tree. A
// renamed file counts as new, so it is checked as grown.
const grownSince = (base: string): Set<string> => {
  const result = spawnSync("git", ["diff", "--numstat", "--no-renames", base, "--", "*.md", "*.mdx"], {
    cwd: ROOT,
    encoding: "utf8",
    maxBuffer: 64 * 1024 * 1024,
  });
  if (result.error) throw result.error;
  if (result.status !== 0) {
    console.error(`git diff against ${base} failed (exit ${result.status}): ${result.stderr.trim()}`);
    process.exit(2);
  }
  const grown = new Set<string>();
  for (const line of result.stdout.split("\n")) {
    const [added, removed, path] = line.split("\t");
    if (path && Number(added) > Number(removed)) grown.add(path);
  }
  return grown;
};

// ── Main ───────────────────────────────────────────────────────────────

const main = (): void => {
  const base = parseBase(process.argv.slice(2));
  const grown = base === null ? new Set<string>() : grownSince(base);
  // Failures in files the change grows, whose fix has to leave the headroom
  let grownFailures = 0;
  const files = findMarkdownFiles(ROOT, ROOT);
  let failures = 0;
  let exemptCount = 0;
  const results: { file: string; lines: number; limit: number }[] = [];

  for (const file of files) {
    const rel = relative(ROOT, file).split("\\").join("/");
    if (EXEMPT_FILES.has(rel)) {
      exemptCount++;
      if (VERBOSE) {
        console.log(`  SKIP  ${rel}: exempt from doc length limit`);
      }
      continue;
    }

    const content = readFileSync(file, "utf-8");
    const lineCount = content.split("\n").length;

    // Priority: per-file comment > elevated limits map > default
    const fileLimit = parseFileLimit(content) ?? ELEVATED_LIMITS[rel] ?? DEFAULT_LIMIT;

    if (lineCount > fileLimit) {
      failures++;
      if (grown.has(rel)) grownFailures++;
      results.push({ file: rel, lines: lineCount, limit: fileLimit });
      console.log(`  FAIL  ${rel}: ${lineCount} lines (limit ${fileLimit})`);
    } else if (grown.has(rel) && lineCount > fileLimit - HEADROOM) {
      failures++;
      grownFailures++;
      results.push({ file: rel, lines: lineCount, limit: fileLimit });
      console.log(`  FAIL  ${rel}: grows to ${lineCount} lines, within ${HEADROOM} of its limit ${fileLimit}`);
    } else if (VERBOSE) {
      console.log(`  OK    ${rel}: ${lineCount}/${fileLimit}`);
    }
  }

  const evaluatedCount = files.length - exemptCount;
  console.log(
    `\nDiscovered ${files.length} files; exempt ${exemptCount}; checked ${evaluatedCount}; default limit ${DEFAULT_LIMIT} lines.`,
  );
  if (base !== null) {
    console.log(`${grown.size} file(s) grow since ${base}; each must stay ${HEADROOM} lines under its limit.`);
  }

  if (failures > 0) {
    console.log(`\n${failures} file(s) exceed their line limit.\n`);
    console.log("To fix: split large files into focused documents, or add a per-file override:");
    console.log("  <!-- doc-length-limit: 1200 -->\n");
    if (grownFailures > 0) {
      console.log(`A file this change grows keeps ${HEADROOM} lines under its limit, for the other open pull requests`);
      console.log(`that grow it too: an override for it is at least its new length plus ${HEADROOM}.\n`);
    }
    process.exit(1);
  } else {
    console.log("All files within limits.");
  }
};

main();
