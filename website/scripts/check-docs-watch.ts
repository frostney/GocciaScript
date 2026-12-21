/**
 * Check what the dev server's documentation watcher is asked to watch.
 *
 * `next dev` loads `next.config.mjs`, whose `createMDX()` (Fumadocs MDX)
 * starts a file watcher of its own in development, so that a documentation
 * file that is added or removed updates the generated index in `.source/`.
 * It watches `source.config.ts` and the directory of every collection with
 * everything below it, whatever the collection's `files` patterns say. With
 * the repository root as the collection's directory that was every file in
 * the repository, tens of thousands with `website/node_modules`. Under Node
 * the watcher (chokidar) holds a descriptor for each file on macOS, and a
 * process with that many open cannot start another: a docs page answered 500
 * with `spawn EBADF`. Under Bun, which `bun run dev` uses, setting those
 * watches up keeps the server's process busy for minutes, and a page is not
 * answered meanwhile (#3055).
 *
 * The check loads `next.config.mjs` the way `next dev` does: from the website
 * directory, in a process of its own with `NODE_ENV=development`. In that
 * process the watcher's `add` only records the paths it is given, so nothing
 * is watched and the process ends as soon as the plugin has asked. The check
 * fails when
 *
 *   - a recorded path is not `source.config.ts`, and neither one of `WATCHED`
 *     (the repository's `README.md` and `docs/`, which the documentation
 *     collection reads) nor a path below one;
 *   - nothing was recorded within the time limit. The plugin then starts no
 *     watcher, or not the one this check knows, so the check no longer sees
 *     what the dev server watches and has to follow the plugin.
 *
 * What it cannot see: what the bundler watches for itself (Turbopack, from
 * `turbopack.root` in `next.config.mjs`), and how many files a watched
 * directory holds.
 *
 * It needs the website's dependencies installed (`bun install`), as in CI's
 * `website` job, which runs it as part of `bun run test`
 * (`src/__tests__/docs-watch.test.ts`). Loading the configuration writes
 * `.source/` again, as every `next` command does.
 *
 * Usage: bun scripts/check-docs-watch.ts   (from website/)
 */

import { spawnSync } from "node:child_process";
import { realpathSync } from "node:fs";
import { createRequire } from "node:module";
import path from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

/** What the watcher may watch besides the collection's configuration, as
 *  paths from the repository root: the files the documentation collection
 *  reads. */
export const WATCHED = ["README.md", "docs"] as const;

/** The collection's configuration, in the website directory. The plugin
 *  watches it to load a changed configuration without a restart. */
export const COLLECTION_CONFIG = "source.config.ts";

/** How long the plugin gets to ask its watcher, in milliseconds. It asks once
 *  it has compiled the configuration and written `.source/`, which takes well
 *  under a second. */
export const RECORD_LIMIT_MS = 30_000;

/** The mark the plugin leaves in the environment of a process it has started
 *  in; with it set, `createMDX()` starts nothing. A test that loads
 *  `next.config.mjs` sets it for its whole `bun test` process, so the
 *  recording process must not inherit it. */
const PLUGIN_STARTED_MARK = "_FUMADOCS_MDX";

const RECORD_FLAG = "--record";
const RECORD_PREFIX = "docs-watch-paths:";

type Watcher = { add: (paths: string | readonly string[]) => unknown };

const sleep = (ms: number) =>
  new Promise<void>((resolve) => setTimeout(resolve, ms));

/** In the recording process: loads the Next.js configuration of the site at
 *  `site`, waits at most `limitMs` for the plugin to ask its watcher, and
 *  prints the paths it asked for. */
async function record(site: string, limitMs: number): Promise<void> {
  const fromSite = createRequire(path.join(site, "package.json"));
  // The watcher module as the plugin itself resolves it, so that this is the
  // class its `import("chokidar")` gets.
  const fromPlugin = createRequire(fromSite.resolve("fumadocs-mdx/next"));
  const chokidar = (await import(
    pathToFileURL(fromPlugin.resolve("chokidar")).href
  )) as { FSWatcher: { prototype: Watcher } };

  const asked: string[] = [];
  chokidar.FSWatcher.prototype.add = function (
    this: Watcher,
    paths: string | readonly string[],
  ) {
    asked.push(...[paths].flat());
    return this;
  };

  await import(pathToFileURL(path.join(site, "next.config.mjs")).href);

  // `createMDX()` starts the watcher without anyone waiting for it.
  const started = Date.now();
  while (asked.length === 0 && Date.now() - started < limitMs) await sleep(10);
  // The plugin asks for all its paths in one turn; a later turn has them all.
  if (asked.length > 0) await sleep(50);

  process.stdout.write(`${RECORD_PREFIX}${JSON.stringify(asked)}\n`, () =>
    process.exit(0),
  );
}

/** The paths the documentation watcher of the site at `siteDir` is asked to
 *  watch in development; none when the plugin asked for nothing within
 *  `limitMs`. */
export function recordWatchedPaths(
  siteDir: string,
  limitMs: number = RECORD_LIMIT_MS,
): string[] {
  const environment: NodeJS.ProcessEnv = {
    ...process.env,
    NODE_ENV: "development",
  };
  delete environment[PLUGIN_STARTED_MARK];
  const result = spawnSync(
    process.execPath,
    [fileURLToPath(import.meta.url), RECORD_FLAG, siteDir, String(limitMs)],
    {
      cwd: siteDir,
      encoding: "utf8",
      env: environment,
      timeout: limitMs + RECORD_LIMIT_MS,
    },
  );
  const line = result.stdout
    ?.split("\n")
    .find((candidate) => candidate.startsWith(RECORD_PREFIX));
  if (result.status !== 0 || line === undefined) {
    throw new Error(
      `Loading next.config.mjs in development failed (${result.error?.message ?? `exit ${result.status}`}): ${result.stderr}`,
    );
  }
  return JSON.parse(line.slice(RECORD_PREFIX.length)) as string[];
}

function real(file: string): string {
  try {
    return realpathSync(file);
  } catch {
    return path.resolve(file);
  }
}

/** Why the paths in `asked` are more than the dev server may watch; empty
 *  when they are not. `asked` defaults to what the site's own configuration
 *  asks for. */
export function docsWatchViolations(
  siteDir: string,
  asked: readonly string[] = recordWatchedPaths(siteDir),
): string[] {
  const site = real(siteDir);
  const repoRoot = path.dirname(site);
  const allowed = `${COLLECTION_CONFIG}, ${WATCHED.join(" and ")}`;
  if (asked.length === 0) {
    return [
      `the documentation plugin asked its file watcher for nothing, so this check no longer sees what the dev server watches (it may watch ${allowed})`,
    ];
  }
  const problems: string[] = [];
  for (const entry of asked) {
    const file = real(entry);
    if (file === path.join(site, COLLECTION_CONFIG)) continue;
    const name = path.relative(repoRoot, file).split(path.sep).join("/");
    if (WATCHED.some((ok) => name === ok || name.startsWith(`${ok}/`))) {
      continue;
    }
    problems.push(
      `${name === "" ? "the repository root" : name}: the dev server's documentation watcher is asked to watch it, with everything below it; it may watch ${allowed}`,
    );
  }
  return problems;
}

if (import.meta.main) {
  const [flag, site, limitMs] = process.argv.slice(2);
  if (flag === RECORD_FLAG) {
    await record(path.resolve(site), Number(limitMs));
  } else {
    const siteDir = path.resolve(import.meta.dir, "..");
    const asked = recordWatchedPaths(siteDir);
    const problems = docsWatchViolations(siteDir, asked);
    if (problems.length > 0) {
      console.error("The dev server would watch more than the docs:");
      for (const problem of problems) console.error(`  ${problem}`);
      process.exit(1);
    }
    const names = asked.map((entry) =>
      path.relative(path.dirname(real(siteDir)), real(entry)),
    );
    console.log(
      `The dev server's documentation watcher is asked to watch ${names.join(", ")}.`,
    );
  }
}
