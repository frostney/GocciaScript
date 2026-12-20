import { afterAll, describe, expect, test } from "bun:test";
import {
  mkdirSync,
  mkdtempSync,
  realpathSync,
  rmSync,
  symlinkSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";

import {
  docsWatchViolations,
  recordWatchedPaths,
} from "../../scripts/check-docs-watch";

/** In development the documentation plugin watches every file below a
 *  collection's directory. With the repository root as that directory the dev
 *  server watched the whole repository, `website/node_modules` included, and
 *  could not serve a docs page on macOS (#3055). The first cases are the
 *  check itself, on this site; the others run it on throwaway sites that load
 *  the same plugin, each with a collection of its own, and on paths given by
 *  hand. */

const SITE = path.join(import.meta.dir, "..", "..");
const REPO_ROOT = path.dirname(realpathSync(SITE));

/** The time a case that loads a configuration gets. It starts a process that
 *  loads the plugin and compiles the configuration: a fraction of a second on
 *  an idle machine, more on a busy one. */
const LOADS_A_CONFIGURATION_MS = 60_000;

describe("this repository", () => {
  test(
    "the dev server's documentation watcher is asked for nothing outside source.config.ts, README.md and docs/",
    () => {
      expect(docsWatchViolations(SITE)).toEqual([]);
    },
    LOADS_A_CONFIGURATION_MS,
  );

  test(
    "it is asked for docs/, so a docs file that is added or removed is seen",
    () => {
      expect(
        recordWatchedPaths(SITE).map((entry) => realpathSync(entry)),
      ).toContain(path.join(REPO_ROOT, "docs"));
    },
    LOADS_A_CONFIGURATION_MS,
  );
});

const repos: string[] = [];

afterAll(() => {
  for (const repo of repos) rmSync(repo, { recursive: true, force: true });
});

const WITH_THE_PLUGIN = [
  'import { createMDX } from "fumadocs-mdx/next";',
  "export default createMDX()({});",
  "",
].join("\n");

/** A throwaway repository with a README.md, a docs/ directory and a site in
 *  `website/` that has this site's dependencies, the given `source.config.ts`
 *  and the given `next.config.mjs`. Returns the site's directory. */
function siteRepo(sourceConfig: string, nextConfig = WITH_THE_PLUGIN): string {
  const repo = mkdtempSync(path.join(tmpdir(), "goccia-docs-watch-"));
  repos.push(repo);
  const site = path.join(repo, "website");
  mkdirSync(path.join(repo, "docs"));
  mkdirSync(site);
  writeFileSync(path.join(repo, "README.md"), "# Readme\n");
  writeFileSync(path.join(repo, "docs", "page.md"), "# Page\n");
  writeFileSync(path.join(site, "package.json"), "{}\n");
  writeFileSync(path.join(site, "source.config.ts"), sourceConfig);
  writeFileSync(path.join(site, "next.config.mjs"), nextConfig);
  symlinkSync(
    path.join(SITE, "node_modules"),
    path.join(site, "node_modules"),
    "junction",
  );
  return site;
}

function tooMuch(name: string): string {
  return `${name}: the dev server's documentation watcher is asked to watch it, with everything below it; it may watch source.config.ts, README.md and docs`;
}

describe("a site's own configuration", () => {
  test(
    "a collection whose directory is docs/, with README.md named from there, is within the docs",
    () => {
      const site = siteRepo(
        [
          'import { defineDocs } from "fumadocs-mdx/config";',
          "export const docs = defineDocs({",
          '  dir: "../docs",',
          '  docs: { files: ["../README.md", "**/*.md"] },',
          "});",
          "",
        ].join("\n"),
      );
      expect(docsWatchViolations(site)).toEqual([]);
    },
    LOADS_A_CONFIGURATION_MS,
  );

  test(
    "a collection whose directory is the repository root, as before #3055, watches the whole repository",
    () => {
      const site = siteRepo(
        [
          'import { defineDocs } from "fumadocs-mdx/config";',
          "export const docs = defineDocs({",
          '  dir: "..",',
          '  docs: { files: ["README.md", "docs/**/*.md"] },',
          '  meta: { files: ["docs/**/meta.json"] },',
          "});",
          "",
        ].join("\n"),
      );
      expect(docsWatchViolations(site)).toEqual([
        tooMuch("the repository root"),
      ]);
    },
    LOADS_A_CONFIGURATION_MS,
  );

  test(
    "README.md in a second collection still watches the whole repository: its directory is the root",
    () => {
      const site = siteRepo(
        [
          'import { defineCollections, defineDocs } from "fumadocs-mdx/config";',
          'export const docs = defineDocs({ dir: "../docs" });',
          "export const readme = defineCollections({",
          '  type: "doc",',
          '  dir: "..",',
          '  files: ["README.md"],',
          "});",
          "",
        ].join("\n"),
      );
      expect(docsWatchViolations(site)).toEqual([
        tooMuch("the repository root"),
      ]);
    },
    LOADS_A_CONFIGURATION_MS,
  );

  test(
    "a configuration that starts no watcher fails: the check would see nothing",
    () => {
      const site = siteRepo("export {};\n", "export default {};\n");
      expect(docsWatchViolations(site, recordWatchedPaths(site, 300))).toEqual([
        "the documentation plugin asked its file watcher for nothing, so this check no longer sees what the dev server watches (it may watch source.config.ts, README.md and docs)",
      ]);
    },
    LOADS_A_CONFIGURATION_MS,
  );
});

describe("paths given by hand", () => {
  const inRepo = (...names: string[]) => path.join(REPO_ROOT, ...names);

  test("source.config.ts, README.md, docs/ and paths below docs/ are within the docs", () => {
    expect(
      docsWatchViolations(SITE, [
        inRepo("website", "source.config.ts"),
        inRepo("README.md"),
        inRepo("docs"),
        inRepo("docs", "adr"),
        inRepo("docs", "built-ins.md"),
      ]),
    ).toEqual([]);
  });

  test("the directories #3055 names are not", () => {
    expect(
      docsWatchViolations(SITE, [
        inRepo("docs"),
        inRepo("website", "node_modules"),
        inRepo("tests"),
        inRepo("source"),
        inRepo("build"),
        inRepo("website"),
      ]),
    ).toEqual([
      tooMuch("website/node_modules"),
      tooMuch("tests"),
      tooMuch("source"),
      tooMuch("build"),
      tooMuch("website"),
    ]);
  });

  test("a name that only starts like an allowed one is not", () => {
    expect(
      docsWatchViolations(SITE, [
        inRepo("docs-old"),
        inRepo("README.md.orig"),
        inRepo("website", "source.config.ts.orig"),
      ]),
    ).toEqual([
      tooMuch("docs-old"),
      tooMuch("README.md.orig"),
      tooMuch("website/source.config.ts.orig"),
    ]);
  });

  test("a directory outside the repository is not", () => {
    expect(docsWatchViolations(SITE, [path.dirname(REPO_ROOT)])).toEqual([
      tooMuch(".."),
    ]);
  });
});
