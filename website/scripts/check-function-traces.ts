/**
 * After `next build`, check what each API route's function will carry: the
 * files its `.nft.json` lists. Vercel refuses a function over 250 MB
 * uncompressed, and an accidental whole-project trace (Turbopack's "the whole
 * project was traced unintentionally" warning) once carried `public/`'s
 * engines into `api/execute` and over that limit on some builds only (#2661).
 *
 * A route fails the check when its trace reaches `public/` or the Next.js
 * config (the mark of a whole-project trace), or when its files add up to more
 * than FUNCTION_BUDGET_BYTES, so a regression fails every build, not one in ten.
 *
 * Usage: bun scripts/check-function-traces.ts   (from website/, after a build)
 */

import { existsSync, readdirSync, readFileSync, statSync } from "node:fs";
import path from "node:path";

/** Well under Vercel's 250 MB, with room for the vendored engines to grow. */
export const FUNCTION_BUDGET_BYTES = 200 * 1000 * 1000;

export type TracedFile = { path: string; bytes: number };
export type RouteTrace = { route: string; files: TracedFile[] };

/** Why a route's trace is not fit to deploy; empty when every route is. */
export function traceViolations(
  traces: readonly RouteTrace[],
  budget: number = FUNCTION_BUDGET_BYTES,
): string[] {
  const problems: string[] = [];
  for (const { route, files } of traces) {
    const stray = files.filter(
      (f) =>
        /(^|\/)public\//.test(f.path) ||
        /(^|\/)next\.config\.[cm]?[jt]s$/.test(f.path) ||
        /(^|\/)next\.config\.d\.mts$/.test(f.path),
    );
    if (stray.length > 0) {
      problems.push(
        `${route}: traces ${stray.length} file(s) a route never reads, such as ${stray[0].path}: the whole project was traced (a file-system or child_process call on a path Turbopack cannot bound)`,
      );
    }
    const total = files.reduce((sum, f) => sum + f.bytes, 0);
    if (total > budget) {
      problems.push(
        `${route}: ${(total / 1e6).toFixed(1)} MB of traced files, over the ${(budget / 1e6).toFixed(0)} MB budget (Vercel's limit is 250 MB)`,
      );
    }
  }
  return problems;
}

/** Every API route's trace under `.next/server/app/api`, with file sizes. */
function readApiTraces(appDir: string): RouteTrace[] {
  const traces: RouteTrace[] = [];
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
          const bytes = existsSync(abs) ? statSync(abs).size : 0;
          return { path: path.relative(process.cwd(), abs), bytes };
        });
        const route = `/${path
          .relative(appDir, path.dirname(full))
          .split(path.sep)
          .join("/")}`;
        traces.push({ route, files });
      }
    }
  };
  walk(path.join(appDir, "api"));
  return traces;
}

if (import.meta.main) {
  const appDir = path.join(process.cwd(), ".next", "server", "app");
  if (!existsSync(path.join(appDir, "api"))) {
    console.error(
      `[check-function-traces] no build output at ${appDir}: run next build first`,
    );
    process.exit(1);
  }
  const traces = readApiTraces(appDir);
  const problems = traceViolations(traces);
  for (const problem of problems) {
    console.error(`[check-function-traces] ${problem}`);
  }
  if (problems.length > 0) process.exit(1);
  const largest = Math.max(
    ...traces.map((t) => t.files.reduce((s, f) => s + f.bytes, 0)),
  );
  console.log(
    `[check-function-traces] ${traces.length} API route(s); the largest traces ${(largest / 1e6).toFixed(1)} MB (budget ${(FUNCTION_BUDGET_BYTES / 1e6).toFixed(0)} MB)`,
  );
}
