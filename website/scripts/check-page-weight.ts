/**
 * After `next build`, check how much JavaScript and CSS each page loads at
 * first, in KB as Brotli sends it, against `page-weight.json`. A page fails
 * when it is more than 5% over what is recorded there: an upgrade of Astryx
 * once added 180 KB to every page, and nothing said so (#3316).
 *
 * It counts the scripts and stylesheets of the page and its layout, as Next's
 * manifests list them. Code a page asks for later, with `import()`, does not
 * count, so moving it there is one way to pass. `bunx next experimental-analyze`
 * shows what a page is made of. When a page is meant to grow, or has become
 * lighter, `--update` records what the pages weigh now.
 *
 * It fails for a page that is not recorded, or no longer there, and when it
 * finds no page, so a change in where Next writes its output cannot turn it
 * off.
 *
 * Usage: bun scripts/check-page-weight.ts [--update]
 * (from website/, after a build)
 */

import { readFileSync, writeFileSync } from "node:fs";
import path from "node:path";
import { brotliCompressSync } from "node:zlib";

/** KB of scripts and stylesheets a page loads at first. */
export type Weight = { js: number; css: number };
export type Weights = Record<string, Weight>;

/** The part of Next's client reference manifest that says what a page loads. */
type Manifest = {
  entryJSFiles: Record<string, string[]>;
  entryCSSFiles: Record<string, { path: string }[]>;
};

const WEIGHT_FILE = "page-weight.json";
const TOLERANCE = 1.05;

/** The files each page of the build at `next` loads at first. */
export function pageFiles(
  next: string,
): Record<string, { js: string[]; css: string[] }> {
  const json = (file: string) =>
    JSON.parse(readFileSync(path.join(next, file), "utf8"));
  const shared: string[] = json("build-manifest.json").rootMainFiles;
  const routes: Record<string, string> = json("app-path-routes-manifest.json");
  const pages: Record<string, { js: string[]; css: string[] }> = {};
  for (const [entry, route] of Object.entries(routes)) {
    if (!entry.endsWith("/page") || entry.startsWith("/_")) continue;
    const source = readFileSync(
      path.join(next, `server/app${entry}_client-reference-manifest.js`),
      "utf8",
    );
    // The file is a script that fills this global.
    const scope: { __RSC_MANIFEST?: Record<string, Manifest> } = {};
    new Function("globalThis", source)(scope);
    const manifest = scope.__RSC_MANIFEST?.[entry];
    if (!manifest) throw new Error(`the build has no manifest for ${entry}`);
    /** Whether an entry's file is this page or one around it. */
    const onPage = ([file]: [string, unknown]) => {
      const [, directory, name] =
        file.match(
          /\/src\/app(\/.*)?\/(page|layout|template|error|loading)$/,
        ) ?? [];
      return name === "page"
        ? `${directory ?? ""}/page` === entry
        : name !== undefined && entry.startsWith(`${directory ?? ""}/`);
    };
    const js = Object.entries(manifest.entryJSFiles).filter(onPage);
    const css = Object.entries(manifest.entryCSSFiles).filter(onPage);
    pages[route] = {
      js: [...new Set([...shared, ...js.flatMap(([, files]) => files)])],
      css: [
        ...new Set(css.flatMap(([, files]) => files.map((each) => each.path))),
      ],
    };
  }
  return pages;
}

export function pageWeights(next: string): Weights {
  const sizes = new Map<string, number>();
  const kilobytes = (files: string[]) => {
    let bytes = 0;
    for (const file of files) {
      let size = sizes.get(file);
      if (size === undefined) {
        size = brotliCompressSync(readFileSync(path.join(next, file))).length;
        sizes.set(file, size);
      }
      bytes += size;
    }
    return Math.round(bytes / 1024);
  };
  return Object.fromEntries(
    Object.entries(pageFiles(next))
      .sort(([a], [b]) => (a < b ? -1 : 1))
      .map(([route, { js, css }]) => [
        route,
        { js: kilobytes(js), css: kilobytes(css) },
      ]),
  );
}

/** Why the pages are not what `recorded` says; empty when they are. */
export function weightProblems(now: Weights, recorded: Weights): string[] {
  const problems = Object.keys(now).length === 0 ? ["no page found"] : [];
  for (const [route, weight] of Object.entries(now)) {
    const before = recorded[route];
    if (!before) {
      problems.push(`${route}: not recorded`);
      continue;
    }
    for (const kind of ["js", "css"] as const) {
      // A weight that is no number would compare as not too heavy.
      if (!(weight[kind] <= before[kind] * TOLERANCE)) {
        problems.push(
          `${route}: ${weight[kind]} KB of ${kind === "js" ? "JavaScript" : "CSS"}, recorded ${before[kind]}`,
        );
      }
    }
  }
  for (const route of Object.keys(recorded)) {
    if (!now[route]) problems.push(`${route}: recorded, but not in the build`);
  }
  return problems;
}

if (import.meta.main) {
  const site = path.join(import.meta.dir, "..");
  const file = path.join(site, WEIGHT_FILE);
  const now = pageWeights(path.join(site, ".next"));
  if (process.argv[2] === "--update") {
    writeFileSync(file, `${JSON.stringify(now, null, 2)}\n`);
  }
  for (const [route, { js, css }] of Object.entries(now)) {
    console.log(`${route}: ${js} KB of JavaScript, ${css} KB of CSS`);
  }
  const problems = weightProblems(now, JSON.parse(readFileSync(file, "utf8")));
  if (problems.length > 0) {
    console.error(
      `Pages differ from ${WEIGHT_FILE}. Find what made one heavier with bunx next experimental-analyze, or, if it is meant to be, run bun scripts/check-page-weight.ts --update:\n  ${problems.join("\n  ")}`,
    );
    process.exit(1);
  }
}
