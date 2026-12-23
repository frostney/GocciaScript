/**
 * Check that the site's source holds no new code Astryx has a component, a
 * prop or a token for.
 *
 * It takes the findings of `bunx astryx doctor --built src`: raw elements Astryx
 * has a component for, raw SVG icons, and class names, inline styles and
 * stylesheets where a prop or token would do. The site is older than that
 * check and is moved over page by page, so the findings it has are recorded in
 * `astryx-baseline.json`, per file and message with a count and no line
 * numbers. The check fails
 *
 *   - when a file has more findings of a message than the baseline records;
 *   - when a file has fewer, so that the baseline follows every page that is
 *     moved over. `--update` records the lower counts. It never records a
 *     higher one.
 *
 * A finding that only moved, such as with a renamed file or a message an
 * upgrade rewords, is moved in the baseline by hand. `--base <commit>` fails
 * when the baseline holds more findings of a message, over all files, than the
 * source has in that commit, so it can only shrink. Both are counted by the
 * installed version, so an upgrade that finds more in the same code is no
 * exception.
 *
 * The command names only the first five findings, so the check calls the scan
 * behind it. That scan is not part of the package's public interface. If an
 * upgrade moves it the import fails, and if an upgrade makes it find less the
 * check fails for having fewer findings, so neither passes unnoticed.
 *
 * It reads source files only, so it needs no build. CI's `website` job runs it
 * as part of `bun run test` (`src/__tests__/check-astryx.test.ts`), and
 * `--base` in a step of its own, where the commit to compare with is known.
 *
 * Usage: bun scripts/check-astryx.ts [--update | --base <commit>]
 * (from website/)
 */

import { spawnSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import { git } from "./check-site-paths";

export type Finding = { file: string; line: number; message: string };
/** How many findings of each message each file has. */
export type Baseline = Record<string, Record<string, number>>;

export const BASELINE_FILE = "astryx-baseline.json";

type Scan = {
  findings: Finding[];
  truncated: boolean;
  unreadFiles: string[];
};

/** Every finding in the source of the site at `site`, with paths from it. */
export async function astryxFindings(site: string): Promise<Finding[]> {
  const { scanBuilt } = (await import(
    new URL(
      "doctor/built-checks.mjs",
      import.meta.resolve("@astryxdesign/cli/api"),
    ).href
  )) as { scanBuilt: (target: string, packages: string[]) => Scan };
  const scan = scanBuilt(path.join(site, "src"), ["@astryxdesign/core"]);
  if (scan.truncated !== false || scan.unreadFiles.length > 0) {
    throw new Error(
      `The Astryx scan did not read every source file: ${scan.unreadFiles.join(", ") || "too many files"}`,
    );
  }
  return scan.findings.map((finding) => ({
    file: `src/${finding.file}`,
    line: finding.line,
    message: finding.message,
  }));
}

export function readBaseline(site: string): Baseline {
  const baseline = JSON.parse(
    readFileSync(path.join(site, BASELINE_FILE), "utf8"),
  ) as Baseline;
  for (const [file, messages] of Object.entries(baseline)) {
    for (const [message, recorded] of Object.entries(messages)) {
      // A count that is no number would compare as neither more nor fewer.
      if (!Number.isSafeInteger(recorded) || recorded < 1) {
        throw new Error(
          `${BASELINE_FILE}: ${file}: ${message}: not a count: ${JSON.stringify(recorded)}`,
        );
      }
    }
  }
  return baseline;
}

function count(findings: readonly Finding[]): Baseline {
  const counts: Baseline = {};
  for (const { file, message } of findings) {
    counts[file] ??= {};
    counts[file][message] = (counts[file][message] ?? 0) + 1;
  }
  return counts;
}

/** What differs between the findings and the baseline: `added` names the
 *  lines to look at, `fixed` what the baseline still records. */
export function compareWithBaseline(
  findings: readonly Finding[],
  baseline: Baseline,
): { added: string[]; fixed: string[] } {
  const counts = count(findings);
  const added: string[] = [];
  const fixed: string[] = [];
  for (const file of new Set([
    ...Object.keys(counts),
    ...Object.keys(baseline),
  ])) {
    for (const message of new Set([
      ...Object.keys(counts[file] ?? {}),
      ...Object.keys(baseline[file] ?? {}),
    ])) {
      const now = counts[file]?.[message] ?? 0;
      const recorded = baseline[file]?.[message] ?? 0;
      if (now > recorded) {
        const lines = findings
          .filter((each) => each.file === file && each.message === message)
          .map((each) => each.line);
        added.push(
          `${file}: ${message} (${now}, baseline ${recorded}; ${lines.length === 1 ? "line" : "lines"} ${lines.join(", ")})`,
        );
      } else if (now < recorded) {
        fixed.push(`${file}: ${message} (${now}, baseline ${recorded})`);
      }
    }
  }
  return { added, fixed };
}

/** The baseline with every count that went down, and none that went up. */
export function shrinkBaseline(
  findings: readonly Finding[],
  baseline: Baseline,
): Baseline {
  const counts = count(findings);
  const shrunk: Baseline = {};
  for (const file of Object.keys(baseline).sort()) {
    const messages = Object.entries(baseline[file])
      .map(
        ([message, recorded]) =>
          [message, Math.min(recorded, counts[file]?.[message] ?? 0)] as const,
      )
      .filter(([, lowered]) => lowered > 0)
      .sort(([a], [b]) => (a < b ? -1 : 1));
    if (messages.length > 0) shrunk[file] = Object.fromEntries(messages);
  }
  return shrunk;
}

/** The messages the baseline of the site at `site` records more findings of
 *  than its source had in the commit `base`. */
export async function baselineGrowth(
  site: string,
  base: string,
): Promise<string[]> {
  const before = mkdtempSync(path.join(tmpdir(), "goccia-astryx-"));
  const allowed = new Map<string, number>();
  try {
    const archive = path.join(before, "src.tar");
    git(site, ["archive", `--output=${archive}`, base, "src"]);
    const tar = spawnSync("tar", ["-xf", archive, "-C", before], {
      encoding: "utf8",
    });
    if (tar.status !== 0) throw new Error(`tar failed: ${tar.stderr}`);
    for (const { message } of await astryxFindings(before)) {
      allowed.set(message, (allowed.get(message) ?? 0) + 1);
    }
  } finally {
    rmSync(before, { recursive: true, force: true });
  }
  const recorded = new Map<string, number>();
  for (const messages of Object.values(readBaseline(site))) {
    for (const [message, each] of Object.entries(messages)) {
      recorded.set(message, (recorded.get(message) ?? 0) + each);
    }
  }
  return [...recorded]
    .filter(([message, now]) => now > (allowed.get(message) ?? 0))
    .map(
      ([message, now]) =>
        `${message} (${now}, ${allowed.get(message) ?? 0} at ${base})`,
    );
}

if (import.meta.main) {
  const site = path.join(import.meta.dir, "..");
  const [option, base] = process.argv.slice(2);
  if (option === "--base") {
    if (!base) {
      console.error("Usage: bun scripts/check-astryx.ts --base <commit>");
      process.exit(2);
    }
    const growth = await baselineGrowth(site, base);
    if (growth.length > 0) {
      console.error(
        `${BASELINE_FILE} can only shrink, and records more findings than the source had. Use Astryx's component, prop or token instead:\n  ${growth.join("\n  ")}`,
      );
    }
    process.exit(growth.length > 0 ? 1 : 0);
  }
  const findings = await astryxFindings(site);
  let baseline = readBaseline(site);
  if (option === "--update") {
    baseline = shrinkBaseline(findings, baseline);
    writeFileSync(
      path.join(site, BASELINE_FILE),
      `${JSON.stringify(baseline, null, 2)}\n`,
    );
  }
  const { added, fixed } = compareWithBaseline(findings, baseline);
  if (added.length > 0) {
    console.error(
      `New code Astryx has a component, a prop or a token for (bunx astryx component <Name> shows one):\n  ${added.join("\n  ")}`,
    );
  }
  if (fixed.length > 0) {
    console.error(
      `Fewer findings than ${BASELINE_FILE} records. Run bun scripts/check-astryx.ts --update:\n  ${fixed.join("\n  ")}`,
    );
  }
  if (added.length + fixed.length > 0) process.exit(1);
  console.log(`Astryx: ${findings.length} recorded findings, none new.`);
}
