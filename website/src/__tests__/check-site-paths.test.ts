import { afterAll, describe, expect, test } from "bun:test";
import { spawnSync } from "node:child_process";
import {
  mkdirSync,
  mkdtempSync,
  rmSync,
  symlinkSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";

import {
  readSitePaths,
  sitePathViolations,
} from "../../scripts/check-site-paths";
import { gitEnv } from "./git-env";

/** `site_paths` in `scripts/vercel-ignore.sh` decides which commits rebuild
 *  the site, so a file the site is built from that it does not name changes
 *  on `main` without reaching the site (#2875). The first case is the check
 *  itself, on this repository; the others run it on throwaway repositories
 *  that hold a small site, an ignore script with its own list, and the files
 *  the case needs. */

const SITE = path.join(import.meta.dir, "..", "..");

/** The list as it stood before #2875. */
const LIST_BEFORE_2875 = [
  ":(top)website",
  ":(top)README.md",
  ":(top)docs",
  ":(top)scripts/lib/adr-index.ts",
];

describe("this repository", () => {
  test("site_paths covers every file the site is built from", () => {
    expect(sitePathViolations(SITE)).toEqual([]);
  });

  test("the list before #2875 misses the files the playground bundles from scripts/lib/", () => {
    expect(sitePathViolations(SITE, LIST_BEFORE_2875)).toEqual(
      expect.arrayContaining([
        "scripts/lib/fetch-device-codec.mjs (referenced by website/src/lib/fetch-device.ts): the site is built from it, but no site_paths entry covers it",
        "scripts/lib/fetch-device-net.mjs (referenced by website/src/lib/fetch-device.ts): the site is built from it, but no site_paths entry covers it",
        "logo.png (referenced by README.md): the site is built from it, but no site_paths entry covers it",
      ]),
    );
  });
});

const repos: string[] = [];

afterAll(() => {
  for (const repo of repos) rmSync(repo, { recursive: true, force: true });
});

function git(cwd: string, ...args: string[]): void {
  const result = spawnSync("git", args, {
    cwd,
    encoding: "utf8",
    env: gitEnv(),
  });
  if (result.status !== 0) {
    throw new Error(`git ${args.join(" ")} failed: ${result.stderr}`);
  }
}

function ignoreScript(sitePaths: readonly string[]): string {
  return [
    "#!/usr/bin/env bash",
    "site_paths=(",
    ...sitePaths.map((entry) => `  "${entry}"`),
    ")",
    "",
  ].join("\n");
}

type Files = Record<string, string | { symlinkTo: string }>;

/** A throwaway repository with a site in `website/`, the given files
 *  (paths from the repository root) and an ignore script with `sitePaths`.
 *  Every file is added to git's index; `untracked` files are not. Returns the
 *  site's directory. */
function siteRepo(
  files: Files,
  sitePaths: readonly string[],
  {
    scripts = {},
    untracked = {},
  }: {
    scripts?: Record<string, string>;
    untracked?: Files;
  } = {},
): string {
  const repo = mkdtempSync(path.join(tmpdir(), "goccia-site-paths-"));
  repos.push(repo);
  const write = (all: Files) => {
    for (const [name, contents] of Object.entries(all)) {
      const file = path.join(repo, name);
      mkdirSync(path.dirname(file), { recursive: true });
      if (typeof contents === "string") writeFileSync(file, contents);
      else symlinkSync(contents.symlinkTo, file);
    }
  };
  write({
    "website/package.json": JSON.stringify({ scripts }),
    "website/scripts/vercel-ignore.sh": ignoreScript(sitePaths),
    ...files,
  });
  git(repo, "init", "-q");
  git(repo, "add", "-A");
  write(untracked);
  return path.join(repo, "website");
}

const COVERS_SITE = [":(top)website"];

function uncovered(file: string, referencedBy: string): string {
  return `${file} (referenced by ${referencedBy}): the site is built from it, but no site_paths entry covers it`;
}

describe("readSitePaths", () => {
  test("reads a list on one line", () => {
    const script = path.join(siteRepo({}, []), "one-line.sh");
    writeFileSync(script, 'site_paths=(":(top)website" ":(top)docs")\n');
    expect(readSitePaths(script)).toEqual([":(top)website", ":(top)docs"]);
  });

  test("reads a list over several lines, with comments between entries", () => {
    const script = path.join(siteRepo({}, []), "lines.sh");
    writeFileSync(
      script,
      [
        "site_paths=(",
        '  ":(top)website"',
        "  # Why the next one is there (with brackets).",
        '  ":(top)scripts/lib/a b.mjs"',
        ")",
        "echo after",
      ].join("\n"),
    );
    expect(readSitePaths(script)).toEqual([
      ":(top)website",
      ":(top)scripts/lib/a b.mjs",
    ]);
  });

  test("refuses a script with two assignments", () => {
    const script = path.join(siteRepo({}, []), "two.sh");
    writeFileSync(
      script,
      'site_paths=(":(top)website")\nsite_paths=(":(top)docs")\n',
    );
    expect(() => readSitePaths(script)).toThrow(
      "expected one site_paths=( assignment, found 2",
    );
  });
});

describe("sitePathViolations", () => {
  test("passes when the list covers what the site imports from outside website/", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts":
          'import { x } from "../../../scripts/lib/x.mjs";\nexport const a = x;\n',
        "scripts/lib/x.mjs": "export const x = 1;\n",
      },
      [...COVERS_SITE, ":(top)scripts/lib/x.mjs"],
    );
    expect(sitePathViolations(site)).toEqual([]);
  });

  test("reads the list from the site's own ignore script", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../scripts/lib/x.mjs";\n',
        "scripts/lib/x.mjs": "export {};\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/lib/x.mjs", "website/src/lib/a.ts"),
    ]);
  });

  test("names a file outside the list that a file outside website/ imports", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../scripts/lib/x.mjs";\n',
        "scripts/lib/x.mjs": 'import "./y.mjs";\n',
        "scripts/lib/y.mjs": 'import "../z/z.mjs";\n',
        "scripts/z/z.mjs": "export {};\n",
      },
      [...COVERS_SITE, ":(top)scripts/lib/x.mjs", ":(top)scripts/lib/y.mjs"],
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/z/z.mjs", "scripts/lib/y.mjs"),
    ]);
  });

  test("names a file that a site file imports through another site file", () => {
    // A file in website/scripts/ that no lifecycle script names is not a
    // starting file, so only the walk from page.tsx reaches it.
    const site = siteRepo(
      {
        "website/src/app/page.tsx":
          'import { b } from "../../scripts/b";\nexport default b;\n',
        "website/scripts/b.ts":
          'export { c as b } from "../../scripts/lib/c.mjs";\n',
        "scripts/lib/c.mjs": "export const c = 1;\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/lib/c.mjs", "website/scripts/b.ts"),
    ]);
  });

  test("follows every form that loads a module or a file", () => {
    const site = siteRepo(
      {
        "website/src/lib/forms.ts": [
          'export * from "../../../scripts/forms/export-star.mjs";',
          'const a = await import("../../../scripts/forms/dynamic.mjs");',
          "const b = await import(`../../../scripts/forms/template.mjs`);",
          'const c = require("../../../scripts/forms/require.cjs");',
          'const d = require.resolve("../../../scripts/forms/resolve.cjs");',
          'const e = import.meta.resolve("../../../scripts/forms/meta.mjs");',
          'const f = new URL("../../../scripts/forms/worker.mjs", import.meta.url);',
          "export { a, b, c, d, e, f };",
          "",
        ].join("\n"),
        "scripts/forms/export-star.mjs": "export {};\n",
        "scripts/forms/dynamic.mjs": "export {};\n",
        "scripts/forms/template.mjs": "export {};\n",
        "scripts/forms/require.cjs": "module.exports = {};\n",
        "scripts/forms/resolve.cjs": "module.exports = {};\n",
        "scripts/forms/meta.mjs": "export {};\n",
        "scripts/forms/worker.mjs": "export {};\n",
      },
      COVERS_SITE,
    );
    const from = "website/src/lib/forms.ts";
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/forms/dynamic.mjs", from),
      uncovered("scripts/forms/export-star.mjs", from),
      uncovered("scripts/forms/meta.mjs", from),
      uncovered("scripts/forms/require.cjs", from),
      uncovered("scripts/forms/resolve.cjs", from),
      uncovered("scripts/forms/template.mjs", from),
      uncovered("scripts/forms/worker.mjs", from),
    ]);
  });

  test("fails on a load whose target it cannot read", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts":
          'const name = "../../../scripts/lib/x.mjs";\nexport const x = await import(name);\n',
        "scripts/lib/x.mjs": "export {};\n",
      },
      [...COVERS_SITE, ":(top)scripts/lib/x.mjs"],
    );
    expect(sitePathViolations(site)).toEqual([
      "website/src/lib/a.ts:2: import() names its target in a form this check cannot read; write it as a string",
    ]);
  });

  test("fails on an import that does not resolve", () => {
    const site = siteRepo(
      { "website/src/lib/a.ts": 'import "../../../scripts/lib/gone.mjs";\n' },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([
      'website/src/lib/a.ts:1: "../../../scripts/lib/gone.mjs" does not resolve',
    ]);
  });

  test("an entry that is a prefix of the file's name does not cover it", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../scripts/lib/x.mjs";\n',
        "scripts/lib/x.mjs": "export {};\n",
      },
      [...COVERS_SITE, ":(top)scripts/lib/x"],
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/lib/x.mjs", "website/src/lib/a.ts"),
    ]);
  });

  test("an entry in another case does not cover the file", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../scripts/lib/x.mjs";\n',
        "scripts/lib/x.mjs": "export {};\n",
      },
      [...COVERS_SITE, ":(top)Scripts/lib/x.mjs"],
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/lib/x.mjs", "website/src/lib/a.ts"),
    ]);
  });

  test("an entry with .. segments does not cover the file", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../scripts/lib/x.mjs";\n',
        "scripts/lib/x.mjs": "export {};\n",
      },
      [...COVERS_SITE, ":(top)website/../scripts/lib/x.mjs"],
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/lib/x.mjs", "website/src/lib/a.ts"),
    ]);
  });

  test("an import with .. segments names the file it reaches", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts":
          'import "../../../website/../scripts/lib/x.mjs";\n',
        "scripts/lib/x.mjs": "export {};\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/lib/x.mjs", "website/src/lib/a.ts"),
    ]);
  });

  test("an import and an entry that both spell the file in another case fail", () => {
    // A case-insensitive file system, as macOS's, resolves the import to the
    // file's real name, which the entry does not match for git; on a
    // case-sensitive one, as the hosting service's and CI's, the import
    // does not resolve.
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../Scripts/lib/x.mjs";\n',
        "scripts/lib/x.mjs": "export {};\n",
      },
      [...COVERS_SITE, ":(top)Scripts/lib/x.mjs"],
    );
    const problems = sitePathViolations(site);
    expect(problems).toHaveLength(1);
    expect([
      uncovered("scripts/lib/x.mjs", "website/src/lib/a.ts"),
      'website/src/lib/a.ts:1: "../../../Scripts/lib/x.mjs" does not resolve',
    ]).toContain(problems[0]);
  });

  test("a symbolic link under website/ counts where it points", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "./link.mjs";\n',
        "website/src/lib/link.mjs": {
          symlinkTo: "../../../scripts/lib/x.mjs",
        },
        "scripts/lib/x.mjs": "export {};\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/lib/x.mjs", "website/src/lib/link.mjs"),
    ]);
  });

  test("follows a tsconfig path alias out of website/", () => {
    const site = siteRepo(
      {
        "website/tsconfig.json": JSON.stringify({
          compilerOptions: { paths: { "@net/*": ["../scripts/lib/*"] } },
        }),
        "website/src/lib/a.ts": 'import "@net/x.mjs";\n',
        "scripts/lib/x.mjs": "export {};\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/lib/x.mjs", "website/src/lib/a.ts"),
    ]);
  });

  /** A package outside website/, linked as `bun install` links a `file:` or
   *  workspace dependency, whose manifest is `exports`. */
  function packageSite(exports: unknown): string {
    return siteRepo(
      {
        "website/src/lib/a.ts": 'import "net-rules";\n',
        "packages/net-rules/package.json": JSON.stringify({
          name: "net-rules",
          exports,
        }),
        "packages/net-rules/rules.mjs": "export {};\n",
        "packages/net-rules/rules.cjs": "module.exports = {};\n",
        "packages/net-rules/browser.mjs": "export {};\n",
      },
      [...COVERS_SITE, ":(top)packages"],
      {
        untracked: {
          "website/node_modules/net-rules": {
            symlinkTo: "../../packages/net-rules",
          },
        },
      },
    );
  }

  test("fails on a package name that leads out of website/", () => {
    expect(sitePathViolations(packageSite({ ".": "./rules.mjs" }))).toEqual([
      'website/src/lib/a.ts:1: "net-rules" leads out of website/ by a package name, to packages/net-rules/rules.mjs; import the file by its relative path',
    ]);
  });

  test("fails on a package out of website/ whose exports pick a file by condition", () => {
    const site = packageSite({
      ".": {
        browser: "./browser.mjs",
        import: "./rules.mjs",
        require: "./rules.cjs",
      },
    });
    const problems = sitePathViolations(site);
    expect(problems).toHaveLength(1);
    expect(problems[0]).toStartWith(
      'website/src/lib/a.ts:1: "net-rules" leads out of website/ by a package name',
    );
  });

  test("fails on a relative import of a directory outside website/", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": [
          'import "../../../scripts/indexed";',
          'import "../../../scripts/manifest";',
          "",
        ].join("\n"),
        "scripts/indexed/index.mjs": "export {};\n",
        "scripts/manifest/package.json": JSON.stringify({ main: "main.mjs" }),
        "scripts/manifest/main.mjs": "export {};\n",
      },
      [...COVERS_SITE, ":(top)scripts"],
    );
    expect(sitePathViolations(site)).toEqual([
      'website/src/lib/a.ts:1: "../../../scripts/indexed" leads out of website/ through a directory, to scripts/indexed/index.mjs; import the file by its relative path',
      'website/src/lib/a.ts:2: "../../../scripts/manifest" leads out of website/ through a directory, to scripts/manifest/main.mjs; import the file by its relative path',
    ]);
  });

  test("follows a relative import outside website/ written without its extension", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../scripts/lib/x";\n',
        "scripts/lib/x.ts": "export {};\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/lib/x.ts", "website/src/lib/a.ts"),
    ]);
  });

  test("names a symbolic link outside website/ that an import passes through", () => {
    const files: Files = {
      "website/src/lib/a.ts": 'import "../../../links/x.mjs";\n',
      "links/x.mjs": { symlinkTo: "../scripts/lib/x.mjs" },
      "scripts/lib/x.mjs": "export {};\n",
    };
    const target = ":(top)scripts/lib/x.mjs";
    expect(
      sitePathViolations(siteRepo(files, [...COVERS_SITE, target])),
    ).toEqual([uncovered("links/x.mjs", "website/src/lib/a.ts")]);
    const named = [...COVERS_SITE, target, ":(top)links/x.mjs"];
    expect(sitePathViolations(siteRepo(files, named))).toEqual([]);
  });

  test("names a linked directory outside website/ on the way to a file", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../shared/lib/x.mjs";\n',
        shared: { symlinkTo: "scripts" },
        "scripts/lib/x.mjs": "export {};\n",
      },
      [...COVERS_SITE, ":(top)scripts/lib/x.mjs"],
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("shared", "website/src/lib/a.ts"),
    ]);
  });

  test("names each link of a chain outside website/", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../links/first.mjs";\n',
        "links/first.mjs": { symlinkTo: "second.mjs" },
        "links/second.mjs": { symlinkTo: "../website/src/lib/b.mjs" },
        "website/src/lib/b.mjs": "export {};\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("links/first.mjs", "website/src/lib/a.ts"),
      uncovered("links/second.mjs", "website/src/lib/a.ts"),
    ]);
  });

  test("does not follow a package inside website/node_modules/", () => {
    const site = siteRepo(
      { "website/src/lib/a.ts": 'import "dep";\n' },
      COVERS_SITE,
      {
        untracked: {
          "website/node_modules/dep/package.json": JSON.stringify({
            name: "dep",
            exports: "./index.mjs",
          }),
          "website/node_modules/dep/index.mjs":
            'import "../../../scripts/never.mjs";\n',
        },
      },
    );
    expect(sitePathViolations(site)).toEqual([]);
  });

  test("names a local image a Markdown page the site imports shows", () => {
    const site = siteRepo(
      {
        "website/src/lib/docs.ts":
          'import * as page from "../../../docs/page.md?collection=docs";\nexport { page };\n',
        "docs/page.md": [
          "# Page",
          "",
          "![logo](../logo.png)",
          "![remote](https://example.com/badge.svg)",
          "![public](/from-public.png)",
          "",
        ].join("\n"),
        "logo.png": "png\n",
      },
      [...COVERS_SITE, ":(top)docs"],
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("logo.png", "docs/page.md"),
    ]);
  });

  test("fails on an MDX file's import or export statement, not on one in a code block", () => {
    const site = siteRepo(
      {
        "website/src/lib/docs.ts":
          'import * as page from "../../../docs/page.mdx?collection=docs";\nexport { page };\n',
        "docs/page.mdx": [
          'import { Note } from "../scripts/note.tsx"',
          "",
          "# Page",
          "",
          "export const meta = { title: 'Page' }",
          "",
          "```js",
          'import x from "./x.mjs"',
          "```",
          "",
          "![logo](../logo.png)",
          "",
        ].join("\n"),
        "scripts/note.tsx": "export const Note = 1;\n",
        "logo.png": "png\n",
      },
      [...COVERS_SITE, ":(top)docs", ":(top)logo.png"],
    );
    expect(sitePathViolations(site)).toEqual([
      "docs/page.mdx:1: an MDX import or export statement, whose modules this check does not follow",
      "docs/page.mdx:5: an MDX import or export statement, whose modules this check does not follow",
    ]);
  });

  test("reads an MDX file with no statement for its images", () => {
    const site = siteRepo(
      {
        "website/src/lib/docs.ts":
          'import * as page from "../../../docs/page.mdx?collection=docs";\nexport { page };\n',
        "docs/page.mdx": "# Page\n\n![logo](../logo.png)\n",
        "logo.png": "png\n",
      },
      [...COVERS_SITE, ":(top)docs"],
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("logo.png", "docs/page.mdx"),
    ]);
  });

  test("names a file a stylesheet pulls in", () => {
    const site = siteRepo(
      {
        "website/src/app/site.css": [
          '@import "../../../styles/base.css";',
          "/* url(../../../styles/commented-out.woff2) */",
          'body { background: url("../../../styles/paper.png"); }',
          'a { background: url("data:image/png;base64,AAAA"); }',
          "",
        ].join("\n"),
        "styles/base.css": "p { margin: 0; }\n",
        "styles/paper.png": "png\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("styles/base.css", "website/src/app/site.css"),
      uncovered("styles/paper.png", "website/src/app/site.css"),
    ]);
  });

  test("does not follow type-only imports, which load nothing", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": [
          'import type { T } from "../../../scripts/lib/types.ts";',
          'export type { U } from "../../../scripts/lib/types.ts";',
          'import { type V, type W } from "../../../scripts/lib/types.ts";',
          'export { type X } from "../../../scripts/lib/types.ts";',
          "export const t: T | V | W | undefined = undefined;",
          "",
        ].join("\n"),
        "scripts/lib/types.ts": "export type T = 1;\nexport type U = 2;\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([]);
  });

  /** A site whose a.ts has `lines`, each importing from its own file. */
  function importSite(lines: string[], tsconfig?: object): string {
    const files: Files = {
      "website/src/lib/a.ts": `${lines.join("\n")}\n`,
    };
    lines.forEach((_, i) => {
      files[`scripts/lib/m${i}.ts`] =
        "export const v = 1;\nexport type T = 1;\n";
    });
    if (tsconfig) files["website/tsconfig.json"] = JSON.stringify(tsconfig);
    return siteRepo(files, COVERS_SITE);
  }
  const fromA = (i: number) =>
    uncovered(`scripts/lib/m${i}.ts`, "website/src/lib/a.ts");

  test("follows an import that loads a module beside its types", () => {
    const site = importSite([
      'import { type T, v } from "../../../scripts/lib/m0";',
      'import v1, { type T as T1 } from "../../../scripts/lib/m1";',
      'import * as m2 from "../../../scripts/lib/m2";',
      'import "../../../scripts/lib/m3";',
      'import {} from "../../../scripts/lib/m4";',
      'export { type T as T5, v as v5 } from "../../../scripts/lib/m5";',
      'export {} from "../../../scripts/lib/m6";',
    ]);
    expect(sitePathViolations(site)).toEqual([0, 1, 2, 3, 4, 5, 6].map(fromA));
  });

  test("follows `{ type A }` alone when the site's tsconfig sets verbatimModuleSyntax", () => {
    const site = importSite(
      [
        'import { type T } from "../../../scripts/lib/m0";',
        'export { type T } from "../../../scripts/lib/m1";',
        'import type { T as U } from "../../../scripts/lib/m2";',
      ],
      { compilerOptions: { verbatimModuleSyntax: true } },
    );
    expect(sitePathViolations(site)).toEqual([0, 1].map(fromA));
  });

  test("reads verbatimModuleSyntax through the tsconfig's extends", () => {
    const site = siteRepo(
      {
        "website/tsconfig.base.json": JSON.stringify({
          compilerOptions: { verbatimModuleSyntax: true },
        }),
        "website/tsconfig.json": JSON.stringify({
          extends: "./tsconfig.base.json",
        }),
        "website/src/lib/a.ts":
          'import { type T } from "../../../scripts/lib/m0";\n',
        "scripts/lib/m0.ts": "export type T = 1;\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([fromA(0)]);
  });

  test("does not follow what only the tests import", () => {
    const site = siteRepo(
      {
        "website/src/__tests__/a.test.ts":
          'import "../../../scripts/lib/only-tests.mjs";\n',
        "website/src/lib/b.spec.ts":
          'import "../../../scripts/lib/only-tests.mjs";\n',
        "scripts/lib/only-tests.mjs": "export {};\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([]);
  });

  test("follows a website script that a build step runs, not a maintenance one", () => {
    const site = siteRepo(
      {
        "website/scripts/fetch.ts": 'import "../../scripts/lib/build.mjs";\n',
        "website/scripts/backfill.ts":
          'import "../../scripts/lib/maintenance.mjs";\n',
        "scripts/lib/build.mjs": "export {};\n",
        "scripts/lib/maintenance.mjs": "export {};\n",
      },
      COVERS_SITE,
      {
        scripts: {
          prebuild: "bun scripts/fetch.ts",
          backfill: "bun scripts/backfill.ts",
        },
      },
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/lib/build.mjs", "website/scripts/fetch.ts"),
    ]);
  });

  test("fails when the list does not cover website/ itself", () => {
    const site = siteRepo(
      { "website/src/app/page.tsx": "export default 1;\n" },
      [":(top)docs"],
    );
    expect(sitePathViolations(site)).toEqual([
      "website/src/app/page.tsx: the build starts from it, but no site_paths entry covers it",
    ]);
  });

  test("reads the site's own repository whatever git variables the caller sets", () => {
    const other = siteRepo({}, [":(top)docs"]);
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../scripts/lib/x.mjs";\n',
        "scripts/lib/x.mjs": "export {};\n",
      },
      COVERS_SITE,
    );
    const otherGit = path.join(other, "..", ".git");
    const caller = {
      GIT_DIR: otherGit,
      GIT_WORK_TREE: path.join(other, ".."),
      GIT_INDEX_FILE: path.join(otherGit, "index"),
      GIT_CONFIG_COUNT: "1",
      GIT_CONFIG_KEY_0: "core.worktree",
      GIT_CONFIG_VALUE_0: path.join(other, ".."),
    };
    const saved = { ...process.env };
    Object.assign(process.env, caller);
    try {
      expect(sitePathViolations(site)).toEqual([
        uncovered("scripts/lib/x.mjs", "website/src/lib/a.ts"),
      ]);
    } finally {
      for (const name of Object.keys(caller)) {
        if (saved[name] === undefined) delete process.env[name];
        else process.env[name] = saved[name];
      }
    }
  });

  test("says so when the file it names is not tracked by git", () => {
    const site = siteRepo(
      { "website/src/lib/a.ts": 'import "../../../build/generated.mjs";\n' },
      [...COVERS_SITE, ":(top)build"],
      { untracked: { "build/generated.mjs": "export {};\n" } },
    );
    expect(sitePathViolations(site)).toEqual([
      `${uncovered("build/generated.mjs", "website/src/lib/a.ts")} (git does not track it)`,
    ]);
  });
});
