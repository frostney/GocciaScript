/**
 * After `next build`, check what each API route's function will carry: the
 * files its `.nft.json` lists. Vercel refuses a function over 250 MB
 * uncompressed, and an accidental whole-project trace (Turbopack's "the whole
 * project was traced unintentionally" warning) once carried `public/`'s
 * engines into `api/execute` and over that limit on some builds only (#2661).
 *
 * An API route's function needs only its own build output (`.next/`), its
 * dependencies (`node_modules/`), and the vendored engines (`vendor/`) or the
 * index of the docs search, through `outputFileTracingIncludes`. A route fails the check when its trace reaches
 * any other file of the project (the mark of a whole-project trace, whatever
 * `outputFileTracingExcludes` then removed from it), when a traced file is
 * missing, or when its files add up to more than FUNCTION_BUDGET_BYTES. The
 * check also fails when it finds no API route to check, so a change in where
 * Next writes its output cannot turn it off.
 *
 * Usage: bun scripts/check-function-traces.ts   (from website/, after a build)
 */

import { existsSync, readdirSync, readFileSync, statSync } from "node:fs";
import path from "node:path";

/** Well under Vercel's 250 MB, with room for the vendored engines to grow. */
export const FUNCTION_BUDGET_BYTES = 200 * 1000 * 1000;

/** The start of the path of each file an API route's function may carry. */
const API_TRACE_ROOTS = [
  "node_modules/",
  "vendor/",
  ".next/",
  "src/generated/docs-search.json",
];

/** A traced file, its path relative to the project root; `bytes` is null when it is missing. */
export type TracedFile = { path: string; bytes: number | null };
export type RouteTrace = { route: string; files: TracedFile[] };

/** Why the API routes' traces are not fit to deploy; empty when every route is. */
export function traceViolations(
  traces: readonly RouteTrace[],
  budget: number = FUNCTION_BUDGET_BYTES,
): string[] {
  if (traces.length === 0) {
    return [
      "no API route traces found under .next/server/app/api: nothing was checked",
    ];
  }
  const problems: string[] = [];
  for (const { route, files } of traces) {
    const stray = files.filter(
      (f) => !API_TRACE_ROOTS.some((root) => f.path.startsWith(root)),
    );
    if (stray.length > 0) {
      problems.push(
        `${route}: traces ${stray.length} file(s) outside ${API_TRACE_ROOTS.join(", ")}, such as ${stray[0].path}: the whole project was traced (a file-system or child_process call on a path Turbopack cannot bound)`,
      );
    }
    const missing = files.filter((f) => f.bytes === null);
    if (missing.length > 0) {
      problems.push(
        `${route}: ${missing.length} traced file(s) missing on disk, such as ${missing[0].path}`,
      );
    }
    const total = files.reduce((sum, f) => sum + (f.bytes ?? 0), 0);
    if (total > budget) {
      problems.push(
        `${route}: ${(total / 1e6).toFixed(1)} MB of traced files, over the ${(budget / 1e6).toFixed(0)} MB budget (Vercel's limit is 250 MB)`,
      );
    }
  }
  return problems;
}

/**
 * Every API route's trace under `<root>/.next/server/app/api`, its files'
 * paths relative to `root` (an `.nft.json` lists them relative to itself).
 */
export function readApiTraces(root: string): RouteTrace[] {
  const appDir = path.join(root, ".next", "server", "app");
  const apiDir = path.join(appDir, "api");
  const traces: RouteTrace[] = [];
  if (!existsSync(apiDir)) return traces;
  const walk = (dir: string) => {
    for (const entry of readdirSync(dir, { withFileTypes: true })) {
      const full = path.join(dir, entry.name);
      if (entry.isDirectory()) walk(full);
      else if (entry.name.endsWith(".js.nft.json")) {
        const nft = JSON.parse(readFileSync(full, "utf8")) as {
          files: string[];
        };
        const files = nft.files.map((rel) => {
          const abs = path.resolve(path.dirname(full), rel);
          const bytes = existsSync(abs) ? statSync(abs).size : null;
          return {
            path: path.relative(root, abs).split(path.sep).join("/"),
            bytes,
          };
        });
        const route = `/${path
          .relative(appDir, path.dirname(full))
          .split(path.sep)
          .join("/")}`;
        traces.push({ route, files });
      }
    }
  };
  walk(apiDir);
  return traces;
}

if (import.meta.main) {
  const traces = readApiTraces(process.cwd());
  const problems = traceViolations(traces);
  for (const problem of problems) {
    console.error(`[check-function-traces] ${problem}`);
  }
  if (problems.length > 0) process.exit(1);
  const largest = Math.max(
    ...traces.map((t) => t.files.reduce((s, f) => s + (f.bytes ?? 0), 0)),
  );
  console.log(
    `[check-function-traces] ${traces.length} API route(s); the largest traces ${(largest / 1e6).toFixed(1)} MB (budget ${(FUNCTION_BUDGET_BYTES / 1e6).toFixed(0)} MB)`,
  );
}
