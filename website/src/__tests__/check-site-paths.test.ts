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
import { pathToFileURL } from "node:url";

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
        "scripts/lib/fetch-device-codec.mjs (referenced by packages/gocciascript/src/fetch-device.ts): the site is built from it, but no site_paths entry covers it",
        "scripts/lib/fetch-device-net.mjs (referenced by packages/gocciascript/src/fetch-device.ts): the site is built from it, but no site_paths entry covers it",
        "logo.svg (referenced by README.md): the site is built from it, but no site_paths entry covers it",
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

  test("refuses a script that sets or changes the list after its assignment", () => {
    const script = path.join(siteRepo({}, []), "later.sh");
    writeFileSync(
      script,
      [
        "# site_paths, in a comment, changes nothing.",
        'site_paths=(":(top)website")',
        // biome-ignore lint/suspicious/noTemplateCurlyInString: bash expands it.
        'git diff -- "${site_paths[@]}"',
        '  site_paths+=(":(top)docs")',
        "",
      ].join("\n"),
    );
    expect(() => readSitePaths(script)).toThrow(
      "site_paths may be set or changed outside its assignment, on line 4",
    );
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

  test("resolves an image as the bundler resolves the import Fumadocs writes for it", () => {
    const site = siteRepo(
      {
        "website/src/lib/docs.ts":
          'import * as page from "../../../docs/page.md?collection=docs";\nexport { page };\n',
        "docs/page.md": "written below, once the repository's path is known\n",
        "scripts/gen.ts": "export {};\n",
        "scripts/dir/index.ts": "export {};\n",
        "assets/by-url.png": "png\n",
      },
      [...COVERS_SITE, ":(top)docs", ":(top)scripts"],
    );
    const byUrl = pathToFileURL(path.join(site, "..", "assets", "by-url.png"));
    writeFileSync(
      path.join(site, "..", "docs", "page.md"),
      [
        "![code](../scripts/gen)",
        "",
        "![dir](../scripts/dir)",
        "",
        `![file](${byUrl.href})`,
        "",
      ].join("\n"),
    );
    expect(sitePathViolations(site)).toEqual([
      'docs/page.md:3: "../scripts/dir" leads out of website/ through a directory, to scripts/dir/index.ts; import the file by its relative path',
      uncovered("assets/by-url.png", "docs/page.md"),
    ]);
  });

  test("takes an image whose path starts with / from public/, as Fumadocs does", () => {
    const files: Files = {
      "website/src/lib/docs.ts":
        'import * as page from "../../../docs/page.md?collection=docs";\nexport { page };\n',
      "docs/page.md": [
        "![linked](/linked.png)",
        "",
        "![plain](/plain.png)",
        "",
        "![missing](/missing.png)",
        "",
        "![protocol-relative](//host/x.png)",
        "",
      ].join("\n"),
      "website/public/linked.png": { symlinkTo: "../../assets/logo.png" },
      "website/public/plain.png": "png\n",
      "assets/logo.png": "png\n",
    };
    const sitePaths = [...COVERS_SITE, ":(top)docs"];
    const unresolved = [
      'docs/page.md:5: "../website/public/missing.png" does not resolve',
      'docs/page.md:7: "../website/public/host/x.png" does not resolve',
    ];
    expect(sitePathViolations(siteRepo(files, sitePaths))).toEqual([
      ...unresolved,
      uncovered("assets/logo.png", "website/public/linked.png"),
    ]);
    const named = [...sitePaths, ":(top)assets/logo.png"];
    expect(sitePathViolations(siteRepo(files, named))).toEqual(unresolved);
  });

  test("counts where a link in public/ leads, whether or not a page shows it", () => {
    const site = siteRepo(
      {
        "website/public/logo.png": { symlinkTo: "../../assets/logo.png" },
        "assets/logo.png": "png\n",
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("assets/logo.png", "website/public/logo.png"),
    ]);
  });

  test("fails on an MDX file the walk reaches", () => {
    const site = siteRepo(
      {
        "website/src/lib/docs.ts":
          'import * as page from "../../../docs/page.mdx?collection=docs";\nexport { page };\n',
        "docs/page.mdx": "# Page\n\n{import('../scripts/note.mjs')}\n",
      },
      [...COVERS_SITE, ":(top)docs"],
    );
    expect(sitePathViolations(site)).toEqual([
      "docs/page.mdx: an MDX file, whose statements, expressions and <include> elements this check does not read",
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

  /** A site whose `website/src/app/site.css` is `css`. */
  function cssSite(css: string[], files: Files = {}): string {
    return siteRepo(
      { "website/src/app/site.css": `${css.join("\n")}\n`, ...files },
      COVERS_SITE,
    );
  }
  const fromCss = (file: string) => uncovered(file, "website/src/app/site.css");

  test("reads @import and url() in any letter case, as Lightning CSS does", () => {
    const site = cssSite(
      [
        '@IMPORT "../../../styles/a.css";',
        "@Import url('../../../styles/b.css');",
        ".x { background: URL(../../../styles/c.png); }",
        ".y { background: url(beside.png); }",
      ],
      {
        "website/src/app/beside.png": "png\n",
        "styles/a.css": "\n",
        "styles/b.css": "\n",
        "styles/c.png": "png\n",
      },
    );
    expect(sitePathViolations(site)).toEqual(
      ["styles/a.css", "styles/b.css", "styles/c.png"].map(fromCss),
    );
  });

  test("fails on an escape in a stylesheet's at-rule or function name, or in its path", () => {
    const site = cssSite(
      [
        '@im\\70ort "../../../styles/a.css";',
        ".x { background: u\\72 l(../../../styles/b.png); }",
        '.y { background: url("../../../styles/c\\2e png"); }',
        '.z::before { content: "\\201C"; }',
        ".hover\\:z:is(.a) { color: red; }",
        ".w { background: url(../../../styles/d\\ e.png); }",
        ".v { background: url(../../../styles/f\\2f g.png); }",
        '.u { background: url("../../../styles/h\\"i.png"); }',
      ],
      {
        "styles/a.css": "\n",
        "styles/b.png": "png\n",
        "styles/c.png": "png\n",
        "styles/d e.png": "png\n",
        "styles/f/g.png": "png\n",
        'styles/h"i.png': "png\n",
      },
    );
    expect(sitePathViolations(site)).toEqual([
      "website/src/app/site.css:1: an escape in an at-rule or function name; write it plainly",
      "website/src/app/site.css:2: an escape in an at-rule or function name; write it plainly",
      'website/src/app/site.css:3: "../../../styles/c\\2e png" holds an escape; write the path plainly',
      'website/src/app/site.css:6: "../../../styles/d\\ e.png" holds an escape; write the path plainly',
      'website/src/app/site.css:7: "../../../styles/f\\2f g.png" holds an escape; write the path plainly',
      'website/src/app/site.css:8: "../../../styles/h\\"i.png" holds an escape; write the path plainly',
    ]);
  });

  test("reads a reference with a comment between its tokens, as Lightning CSS and Tailwind do", () => {
    const site = cssSite(
      [
        '@import /* theme */ "../../../styles/a.css";',
        "@import/**/'../../../styles/b.css';",
        '@reference /* one */ /* two */ "../../../styles/c.css";',
        '@plugin /* plugin */ "../../../styles/plugin.mjs";',
        '@config /* config */ "../../../styles/config.mjs";',
        '.x { background: url("../../../styles/d.png" /* art */); }',
        '@source /* scanned */ "../../../docs";',
      ],
      {
        "styles/a.css": "\n",
        "styles/b.css": "\n",
        "styles/c.css": "\n",
        "styles/plugin.mjs": "export default {};\n",
        "styles/config.mjs": "export default {};\n",
        "styles/d.png": "png\n",
      },
    );
    expect(sitePathViolations(site)).toEqual([
      "website/src/app/site.css:7: @source names files for Tailwind to scan",
      ...[
        "styles/a.css",
        "styles/b.css",
        "styles/c.css",
        "styles/config.mjs",
        "styles/d.png",
        "styles/plugin.mjs",
      ].map(fromCss),
    ]);
  });

  test("reads nothing from an unquoted url() with white space in it, which is no URL", () => {
    const site = cssSite(
      [".x { background: url(../../../styles/not a url.png); }"],
      { "styles/not a url.png": "png\n" },
    );
    expect(sitePathViolations(site)).toEqual([]);
  });

  test("follows Tailwind's at-rules in lower case, and fails on what it scans", () => {
    const site = cssSite(
      [
        '@import "./local.css" source("../../../src");',
        '@reference "../../../styles/reference.css";',
        '@plugin "../../../styles/plugin.mjs";',
        '@config "../../../styles/config.mjs";',
        '@PLUGIN "../../../styles/not-read.mjs";',
        '@media screen { @import "../../../styles/nested.css"; }',
        '@source "../../../docs";',
        '@source not "../../../build";',
        '@source inline("underline");',
      ],
      {
        "website/src/app/local.css": "\n",
        "styles/reference.css": "\n",
        "styles/plugin.mjs": "export default {};\n",
        "styles/config.mjs": "export default {};\n",
        "styles/nested.css": "\n",
      },
    );
    expect(sitePathViolations(site)).toEqual([
      "website/src/app/site.css:1: source() names files for Tailwind to scan",
      "website/src/app/site.css:7: @source names files for Tailwind to scan",
      fromCss("styles/config.mjs"),
      fromCss("styles/nested.css"),
      fromCss("styles/plugin.mjs"),
      fromCss("styles/reference.css"),
    ]);
  });

  test("fails on a string in image-set(), and follows a url() in it", () => {
    const site = cssSite(
      [
        '.x { background: image-set("../../../styles/a.png" 1x); }',
        '.y { background: -webkit-image-set(url(../../../styles/b.png) type("image/png") 1x); }',
      ],
      { "styles/a.png": "png\n", "styles/b.png": "png\n" },
    );
    expect(sitePathViolations(site)).toEqual([
      "website/src/app/site.css:1: image-set() names an image as a string; write it as url()",
      fromCss("styles/b.png"),
    ]);
  });

  test("leaves to the browser what the bundler does, resolves what Tailwind does, and reads no comment or string", () => {
    const site = cssSite(
      [
        '.a::before { content: "/* url(../../../styles/in-string.png)"; }',
        '@import "../../../styles/after-string.css";',
        "/* @import '../../../styles/in-comment.css'; */",
        ".b { background: url(/in-public.png); }",
        ".c { background: url(//host/x.png); }",
        ".d { background: url(https://host/x.png); }",
        ".e { filter: url(#f); }",
        '@import "/at-root.css";',
      ],
      { "styles/after-string.css": "\n" },
    );
    expect(sitePathViolations(site)).toEqual([
      'website/src/app/site.css:8: "/at-root.css" does not resolve',
      fromCss("styles/after-string.css"),
    ]);
  });

  test("follows a file outside website/ written with the JavaScript extension Bun reads a TypeScript one for", () => {
    const pairs = [
      ["a.js", "a.ts"],
      ["b.js", "b.tsx"],
      ["c.js", "c.mts"],
      ["d.jsx", "d.tsx"],
      ["e.jsx", "e.ts"],
      ["f.mjs", "f.mts"],
    ];
    const files: Files = {
      "website/src/lib/a.ts": pairs
        .map(([written]) => `import "../../../scripts/lib/${written}";\n`)
        .join(""),
    };
    for (const [, file] of pairs) {
      files[`scripts/lib/${file}`] = "export {};\n";
    }
    expect(sitePathViolations(siteRepo(files, COVERS_SITE))).toEqual(
      pairs.map(([, file]) =>
        uncovered(`scripts/lib/${file}`, "website/src/lib/a.ts"),
      ),
    );
  });

  test("follows .cjs written for .cts where Bun reads it so", () => {
    // Bun 1.4 reads x.cts for ./x.cjs; Bun 1.3 does not resolve it.
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../scripts/lib/g.cjs";\n',
        "scripts/lib/g.cts": "export {};\n",
      },
      COVERS_SITE,
    );
    const problems = sitePathViolations(site);
    expect(problems).toHaveLength(1);
    expect([
      uncovered("scripts/lib/g.cts", "website/src/lib/a.ts"),
      'website/src/lib/a.ts:1: "../../../scripts/lib/g.cjs" does not resolve',
    ]).toContain(problems[0]);
  });

  test("still fails on a directory outside website/ written with a JavaScript extension", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../scripts/dir.js";\n',
        "scripts/dir.js/index.ts": "export {};\n",
      },
      [...COVERS_SITE, ":(top)scripts"],
    );
    expect(sitePathViolations(site)).toEqual([
      'website/src/lib/a.ts:1: "../../../scripts/dir.js" leads out of website/ through a directory, to scripts/dir.js/index.ts; import the file by its relative path',
    ]);
  });

  test("follows the files next/font/local reads, and fails on one it cannot read", () => {
    const site = siteRepo(
      {
        "website/src/lib/fonts.ts": [
          'import localFont from "next/font/local";',
          'const a = localFont({ src: "../../../fonts/a.woff2" });',
          "const b = localFont({",
          '  src: [{ path: "../../../fonts/b.woff2", weight: "400" }],',
          "});",
          "const name = `../../../fonts/c.woff2`;",
          "const c = localFont({ src: name });",
          "export { a, b, c };",
          "",
        ].join("\n"),
        "fonts/a.woff2": "font\n",
        "fonts/b.woff2": "font\n",
      },
      COVERS_SITE,
      {
        untracked: {
          "website/node_modules/next/package.json": '{ "name": "next" }\n',
          "website/node_modules/next/font/local.js": "export default {};\n",
        },
      },
    );
    expect(sitePathViolations(site)).toEqual([
      "website/src/lib/fonts.ts:7: next/font/local's src names its target in a form this check cannot read; write it as a string",
      uncovered("fonts/a.woff2", "website/src/lib/fonts.ts"),
      uncovered("fonts/b.woff2", "website/src/lib/fonts.ts"),
    ]);
  });

  test("counts a tsconfig.json outside website/ that the site's extends", () => {
    const site = siteRepo(
      {
        "website/tsconfig.json": JSON.stringify({
          extends: "../tsconfig.base.json",
        }),
        "tsconfig.base.json": JSON.stringify({ compilerOptions: {} }),
      },
      COVERS_SITE,
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("tsconfig.base.json", "website/tsconfig.json"),
    ]);
  });

  test("counts the tsconfig.json Bun reads for a file outside website/", () => {
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../scripts/lib/x.mjs";\n',
        "scripts/lib/x.mjs": "export {};\n",
        "scripts/tsconfig.json": JSON.stringify({ compilerOptions: {} }),
        "tsconfig.json": JSON.stringify({ compilerOptions: {} }),
      },
      [...COVERS_SITE, ":(top)scripts/lib/x.mjs"],
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/tsconfig.json", "scripts/lib/x.mjs"),
    ]);
  });

  test("reads a path alias in a file outside website/ from the tsconfig.json Bun reads for that file", () => {
    const site = siteRepo(
      {
        "website/tsconfig.json": JSON.stringify({
          compilerOptions: { paths: { "@/*": ["./src/*"] } },
        }),
        "website/src/lib/a.ts": 'import "../../../scripts/gen.ts";\n',
        "website/src/y.ts": "export {};\n",
        "scripts/gen.ts": 'import "@root/x";\nimport "@/y";\n',
        "tsconfig.json": JSON.stringify({
          compilerOptions: {
            paths: { "@root/*": ["./lib/*"], "@/*": ["./lib/*"] },
          },
        }),
        "lib/x.ts": "export {};\n",
        "lib/y.ts": { symlinkTo: "real-y.ts" },
        "lib/real-y.ts": "export {};\n",
      },
      [...COVERS_SITE, ":(top)scripts/gen.ts", ":(top)tsconfig.json"],
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("lib/real-y.ts", "scripts/gen.ts"),
      uncovered("lib/x.ts", "scripts/gen.ts"),
      uncovered("lib/y.ts", "scripts/gen.ts"),
    ]);
  });

  test("reads the aliases of a file outside website/ from tsconfig.json before jsconfig.json, as Bun does", () => {
    const paths = (dir: string) =>
      JSON.stringify({ compilerOptions: { paths: { "@lib/*": [dir] } } });
    const site = siteRepo(
      {
        "website/src/lib/a.ts": 'import "../../../scripts/gen.ts";\n',
        "scripts/gen.ts": 'import "@lib/y";\n',
        "scripts/tsconfig.json": paths("./ts/*"),
        "scripts/jsconfig.json": paths("./js/*"),
        "scripts/ts/y.ts": "export {};\n",
        "scripts/js/y.ts": "export {};\n",
      },
      [
        ...COVERS_SITE,
        ":(top)scripts/gen.ts",
        ":(top)scripts/tsconfig.json",
        ":(top)scripts/jsconfig.json",
      ],
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/ts/y.ts", "scripts/gen.ts"),
    ]);
  });

  test("reads no alias for a file outside website/ with no configuration above it", () => {
    const site = siteRepo(
      {
        "website/tsconfig.json": JSON.stringify({
          compilerOptions: { paths: { shared: ["../shared/index.ts"] } },
        }),
        "website/src/lib/a.ts": 'import "../../../scripts/gen.ts";\n',
        "scripts/gen.ts": 'import "shared";\n',
        "shared/package.json": JSON.stringify({
          name: "shared",
          main: "./index.ts",
        }),
        "shared/index.ts": "export {};\n",
      },
      [...COVERS_SITE, ":(top)scripts", ":(top)shared"],
      { untracked: { "node_modules/shared": { symlinkTo: "../shared" } } },
    );
    expect(sitePathViolations(site)).toEqual([
      'scripts/gen.ts:1: "shared" leads out of website/ by a package name, to shared/index.ts; import the file by its relative path',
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

  /** A site whose lifecycle `scripts` run files in website/scripts/, each
   *  importing its own file from scripts/lib/. */
  function lifecycleSite(
    scripts: Record<string, string>,
    names: string[],
  ): string {
    const files: Files = {};
    for (const name of names) {
      files[`website/scripts/${name}.ts`] =
        `import "../../scripts/lib/${name}.mjs";\n`;
      files[`scripts/lib/${name}.mjs`] = "export {};\n";
    }
    return siteRepo(files, COVERS_SITE, { scripts });
  }
  const fromScript = (name: string) =>
    uncovered(`scripts/lib/${name}.mjs`, `website/scripts/${name}.ts`);

  test("unquotes a lifecycle script's words as a shell does", () => {
    const site = lifecycleSite(
      {
        prebuild: `bun "scripts/double.ts" && bun 'scripts/single' ; bun scripts/"joined".ts`,
      },
      ["double", "joined", "single"],
    );
    expect(sitePathViolations(site)).toEqual(
      ["double", "joined", "single"].map(fromScript),
    );
  });

  test("follows a script a lifecycle script runs, with its pre and post scripts", () => {
    const site = lifecycleSite(
      {
        build: "bun run compile && npm run compile",
        compile: "bun scripts/compile.ts",
        precompile: "bun scripts/before.ts",
        postcompile: "bun scripts/after.ts",
        backfill: "bun scripts/backfill.ts",
      },
      ["after", "backfill", "before", "compile"],
    );
    expect(sitePathViolations(site)).toEqual(
      ["after", "before", "compile"].map(fromScript),
    );
  });

  test("reads each script once, however the scripts run each other", () => {
    const site = lifecycleSite(
      {
        build: "bun scripts/build.ts && bun run build && bun run again",
        again: "bun again && npm run build",
      },
      ["build"],
    );
    // In a child process with a time limit, so a loop fails the test rather
    // than hanging the run.
    const script = `
      import { sitePathViolations } from ${JSON.stringify(path.join(SITE, "scripts", "check-site-paths.ts"))};
      console.log(JSON.stringify(sitePathViolations(${JSON.stringify(site)})));
    `;
    const result = Bun.spawnSync([process.execPath, "--eval", script], {
      env: gitEnv(),
      timeout: 20_000,
    });
    expect(result.exitCode, result.stderr.toString()).toBe(0);
    expect(JSON.parse(result.stdout.toString())).toEqual([fromScript("build")]);
  }, 30_000);

  test("follows a file outside website/ that a lifecycle script runs", () => {
    const site = siteRepo(
      {
        "scripts/gen.ts": 'import "./lib/x.mjs";\n',
        "scripts/lib/x.mjs": "export {};\n",
      },
      COVERS_SITE,
      { scripts: { postinstall: "bun ../scripts/gen.ts" } },
    );
    expect(sitePathViolations(site)).toEqual([
      uncovered("scripts/gen.ts", "website/package.json"),
      uncovered("scripts/lib/x.mjs", "scripts/gen.ts"),
    ]);
  });

  test("names a symbolic link that a lifecycle script's word passes through", () => {
    const files: Files = {
      "scripts/build.ts": { symlinkTo: "real/gen.ts" },
      "scripts/real/gen.ts": "export {};\n",
      tools: { symlinkTo: "scripts" },
    };
    const target = [...COVERS_SITE, ":(top)scripts/real"];
    const run = (script: string, sitePaths = target) =>
      sitePathViolations(
        siteRepo(files, sitePaths, { scripts: { postinstall: script } }),
      );
    const link = uncovered("scripts/build.ts", "website/package.json");
    expect(run("bun ../scripts/build.ts")).toEqual([link]);
    expect(run("bun ../scripts/build")).toEqual([link]);
    expect(run("bun ../tools/real/gen.ts")).toEqual([
      uncovered("tools", "website/package.json"),
    ]);
    expect(
      run("bun ../scripts/build.ts", [...target, ":(top)scripts/build.ts"]),
    ).toEqual([]);
  });

  test("counts a link under website/ that a lifecycle script's word names as a file the build starts from", () => {
    const site = siteRepo(
      {
        "website/scripts/build.ts": { symlinkTo: "../../scripts/gen.ts" },
        "scripts/gen.ts": "export {};\n",
      },
      [":(top)scripts"],
      { scripts: { postinstall: "bun scripts/build.ts" } },
    );
    expect(sitePathViolations(site)).toEqual([
      "website/scripts/build.ts: the build starts from it, but no site_paths entry covers it",
    ]);
  });

  test("fails on a lifecycle script's word that names a directory outside website/", () => {
    const site = siteRepo(
      { "tools/index.ts": "export {};\n" },
      [...COVERS_SITE, ":(top)tools"],
      { scripts: { postinstall: "bun ../tools" } },
    );
    expect(sitePathViolations(site)).toEqual([
      'website/package.json: a lifecycle script\'s "../tools" names a directory out of website/, where a package.json or an index file picks the file; name the file',
    ]);
  });

  test("fails on a lifecycle script whose words only the shell can work out", () => {
    const site = lifecycleSite(
      {
        preinstall: "bun scripts/$NAME.ts",
        postinstall: "bun scripts/*.ts",
        prebuild: "cd .. && bun scripts/gen.ts",
        build: 'bun "scripts/$(name).ts"',
      },
      [],
    );
    const script = (name: string, what: string) =>
      `website/package.json: the "${name}" script holds ${what}, after which this check cannot tell which files it runs`;
    expect(sitePathViolations(site)).toEqual([
      script("preinstall", "`$`"),
      script("postinstall", "`*`"),
      script("prebuild", "`cd`"),
      script("build", '`"`'),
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
