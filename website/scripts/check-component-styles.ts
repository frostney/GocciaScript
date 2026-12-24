/**
 * After `next build`, check that every Astryx class the built code names has a
 * rule in the built stylesheets. `scripts/lib/used-astryx-styles.mjs` leaves
 * out the rules it finds no use for, by reading the source. This looks at what
 * was built instead, so a mistake there fails the build and not the page.
 *
 * Usage: bun scripts/check-component-styles.ts
 * (from website/, after a build)
 */

import { readdirSync, readFileSync } from "node:fs";
import path from "node:path";

const CLASS_RULE = /\.(x[0-9a-z]{4,8})\b/g;
const WORD = /\bx[0-9a-z]{4,8}\b/g;

function read(directory: string, extension: string): string[] {
  return readdirSync(directory, { recursive: true, withFileTypes: true })
    .filter((entry) => entry.isFile() && entry.name.endsWith(extension))
    .map((entry) =>
      readFileSync(path.join(entry.parentPath, entry.name), "utf8"),
    );
}

const rulesIn = (css: string) =>
  new Set([...css.matchAll(CLASS_RULE)].map(([, name]) => name));

/** The classes that the build at `next` names, that have a rule in Astryx's
 *  own stylesheet, `astryxCss`, and none in the build's. */
export function classesWithoutRule(next: string, astryxCss: string) {
  const known = rulesIn(astryxCss);
  const chunks = path.join(next, "static/chunks");
  const built = rulesIn(read(chunks, ".css").join("\n"));
  const named = new Set<string>();
  // The server's code has the components that send no JavaScript.
  for (const code of [
    ...read(chunks, ".js"),
    ...read(path.join(next, "server"), ".js"),
  ]) {
    for (const [name] of code.matchAll(WORD)) {
      if (known.has(name)) named.add(name);
    }
  }
  if (named.size === 0) throw new Error("the build names no Astryx class");
  return [...named].filter((name) => !built.has(name)).sort();
}

if (import.meta.main) {
  const site = path.join(import.meta.dir, "..");
  const missing = classesWithoutRule(
    path.join(site, ".next"),
    readFileSync(
      path.join(site, "node_modules/@astryxdesign/core/dist/astryx.css"),
      "utf8",
    ),
  );
  if (missing.length > 0) {
    console.error(
      `The built stylesheets lack the rules of ${missing.length} classes that components use (scripts/lib/used-astryx-styles.mjs left them out):\n  ${missing.join("\n  ")}`,
    );
    process.exit(1);
  }
}
