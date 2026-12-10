/**
 * Check that `site_paths` in `scripts/vercel-ignore.sh` covers every file the
 * site is built from. The ignore step builds a commit only when it changes one
 * of those paths, so a file the build reads from outside them can change on
 * `main` without the live site picking it up (#2875: the playground bundles two
 * files from `scripts/lib/`, which the list did not name).
 *
 * What counts as a file the site is built from, found by following the build's
 * own references from what the build starts with:
 *
 *   - The starting files: every file under `website/` that git tracks and that
 *     the bundler or a build step reads as code or as a stylesheet
 *     (`CODE_EXTENSIONS`, `CSS_EXTENSIONS`), except the tests
 *     (`src/__tests__/`, `*.test.*`, `*.spec.*`), type declarations and
 *     `scripts/`. A file in `scripts/` starts the walk only when one of the
 *     install or build lifecycle scripts in `package.json` names it
 *     (`LIFECYCLE_SCRIPTS`); the others are maintenance commands.
 *   - From each code file, the modules it loads: `import` and `export ... from`
 *     (not `import type` or `export type`, which load nothing), `import()`,
 *     `require()`, `require.resolve()`, `import.meta.resolve()` and
 *     `new URL(..., import.meta.url)`, the last as a path. Each module is
 *     resolved as Bun resolves it, with `tsconfig.json` path aliases and
 *     package `exports` maps (a bare name that does not resolve is tried as
 *     Next.js' own copy, `next/dist/compiled/<name>`, as `server-only` is),
 *     and every file then to its real path, so a symbolic link counts where it
 *     points. A package whose real path is inside `website/node_modules/` is
 *     not followed; one whose real path is elsewhere in the repository is a
 *     file of the site like any other.
 *   - From each CSS file, its `@import` and `url()` references.
 *   - From each Markdown file (the documentation collection reaches the build
 *     as imports from Fumadocs' generated `.source/`), the local images it
 *     shows, which Fumadocs' image plugin bundles: `![...](path)`.
 *
 * The check fails, naming the file and the file that referenced it, when such
 * a file is not one that `git ls-files` lists for the script's own `site_paths`
 * (git's own pathspec matching, the matching the script's `git diff` uses), or
 * when a reference cannot be followed: a specifier that does not resolve, or a
 * load whose target is not written as a string (`import(name)`), so that a
 * form the walk cannot read fails instead of passing unseen.
 *
 * What it cannot see, so `site_paths` names it by hand with its reason: files
 * a build step opens by path at run time (the ADR index reads `docs/adr/` that
 * way; Tailwind's source scan reads the repository's `.gitignore`). Nor does
 * it see an alias that `next.config.mjs` sets for the bundler
 * (`turbopack.resolveAlias`), JSX `<img>` in MDX, or what a page fetches over
 * the network, which no commit changes. Imports that only tests make are not
 * followed: `next build` type-checks the tests and so reads them, but they
 * cannot change what the site serves.
 *
 * It needs the website's dependencies installed (`bun install`, whose
 * `postinstall` writes `.source/`), as in CI's `website` job, which runs it as
 * part of `bun run test` (`src/__tests__/check-site-paths.test.ts`).
 *
 * Usage: bun scripts/check-site-paths.ts   (from website/)
 */

import { spawnSync } from "node:child_process";
import { existsSync, readFileSync, realpathSync, statSync } from "node:fs";
import { isBuiltin } from "node:module";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { fromMarkdown } from "mdast-util-from-markdown";
import { gfmFromMarkdown } from "mdast-util-gfm";
import { gfm } from "micromark-extension-gfm";
import ts from "typescript";

/** The ignore step, relative to the website directory. */
export const IGNORE_SCRIPT = "scripts/vercel-ignore.sh";

/** The `package.json` scripts that run when the hosting service installs and
 *  builds the site (`vercel.json`: `bun install`, then `bun run build`). */
export const LIFECYCLE_SCRIPTS = [
  "preinstall",
  "install",
  "postinstall",
  "prepare",
  "prebuild",
  "build",
  "postbuild",
] as const;

const CODE_EXTENSIONS = new Set([
  ".ts",
  ".tsx",
  ".mts",
  ".cts",
  ".js",
  ".jsx",
  ".mjs",
  ".cjs",
]);
const CSS_EXTENSIONS = new Set([".css"]);
const MARKDOWN_EXTENSIONS = new Set([".md", ".mdx"]);

/** A file the site is built from, and the reference that reached it. Paths
 *  are relative to the repository root, with `/` separators. */
export type SiteInput = { file: string; referencedBy: string };

export type SiteInputs = {
  inputs: SiteInput[];
  /** References the walk could not follow, each naming its file. */
  unfollowed: string[];
};

function git(cwd: string, args: string[]): string {
  const result = spawnSync("git", args, { cwd, encoding: "utf8" });
  if (result.status !== 0) {
    throw new Error(`git ${args.join(" ")} failed: ${result.stderr.trim()}`);
  }
  return result.stdout;
}

/** The `site_paths` entries of an ignore script, as bash reads its
 *  assignment: one `site_paths=(...)` line, or the lines from `site_paths=(`
 *  to a line that is only `)`. */
export function readSitePaths(scriptPath: string): string[] {
  const lines = readFileSync(scriptPath, "utf8").split("\n");
  const starts = lines.flatMap((line, i) =>
    line.startsWith("site_paths=(") ? [i] : [],
  );
  if (starts.length !== 1) {
    throw new Error(
      `${scriptPath}: expected one site_paths=( assignment, found ${starts.length}`,
    );
  }
  const start = starts[0];
  const end = /\)\s*$/.test(lines[start])
    ? start
    : lines.findIndex((line, i) => i > start && line.trim() === ")");
  if (end < 0) {
    throw new Error(`${scriptPath}: site_paths=( has no closing ) line`);
  }
  const assignment = lines.slice(start, end + 1).join("\n");
  // biome-ignore lint/suspicious/noTemplateCurlyInString: bash expands it.
  const print = 'eval "$1" && printf "%s\\0" "${site_paths[@]}"';
  const result = spawnSync("bash", ["-c", print, "_", assignment], {
    encoding: "utf8",
  });
  if (result.status !== 0) {
    throw new Error(
      `${scriptPath}: bash could not read site_paths: ${result.stderr.trim()}`,
    );
  }
  return result.stdout.split("\0").slice(0, -1);
}

/** The tracked files the pathspecs match, relative to the repository root. */
export function filesCoveredBy(
  repoRoot: string,
  pathspecs: readonly string[],
): Set<string> {
  if (pathspecs.length === 0) return new Set();
  return new Set(
    git(repoRoot, ["ls-files", "-z", "--", ...pathspecs])
      .split("\0")
      .filter(Boolean),
  );
}

function toPosix(p: string): string {
  return p.split(path.sep).join("/");
}

function isInside(dir: string, file: string): boolean {
  const rel = path.relative(dir, file);
  return rel !== "" && rel.split(path.sep)[0] !== ".." && !path.isAbsolute(rel);
}

/** The files the build starts from, as absolute paths. */
export function startingFiles(siteDir: string): string[] {
  const tracked = git(siteDir, ["ls-files", "-z", "--", "."])
    .split("\0")
    .filter(Boolean);
  const isCode = (file: string) =>
    (CODE_EXTENSIONS.has(path.extname(file)) ||
      CSS_EXTENSIONS.has(path.extname(file))) &&
    !/\.d\.[cm]?ts$/.test(file);
  const isTest = (file: string) =>
    file.startsWith("src/__tests__/") || /\.(test|spec)\.[^/]+$/.test(file);

  const pkg = JSON.parse(
    readFileSync(path.join(siteDir, "package.json"), "utf8"),
  ) as { scripts?: Record<string, string> };
  const named = new Set(
    LIFECYCLE_SCRIPTS.flatMap((name) =>
      (pkg.scripts?.[name] ?? "").split(/[\s;&|()]+/),
    ).map((word) => path.posix.normalize(word)),
  );

  return tracked
    .filter(
      (file) =>
        isCode(file) &&
        !isTest(file) &&
        (!file.startsWith("scripts/") || named.has(file)),
    )
    .map((file) => path.join(siteDir, file));
}

/** A file a file refers to: `module` is resolved as a module specifier,
 *  `path` as a path relative to the referring file. */
type Reference = { specifier: string; line: number; how: "module" | "path" };
type Unreadable = { form: string; line: number };

function scriptKind(file: string): ts.ScriptKind {
  switch (path.extname(file)) {
    case ".tsx":
      return ts.ScriptKind.TSX;
    case ".jsx":
      return ts.ScriptKind.JSX;
    case ".js":
    case ".mjs":
    case ".cjs":
      return ts.ScriptKind.JS;
    default:
      return ts.ScriptKind.TS;
  }
}

function isImportMetaUrl(node: ts.Node): boolean {
  return (
    ts.isPropertyAccessExpression(node) &&
    node.name.text === "url" &&
    ts.isMetaProperty(node.expression) &&
    node.expression.keywordToken === ts.SyntaxKind.ImportKeyword
  );
}

/** What a call loads, when it is one of the forms that load a module. */
function loadingCall(node: ts.CallExpression): string | undefined {
  const callee = node.expression;
  if (callee.kind === ts.SyntaxKind.ImportKeyword) return "import()";
  if (ts.isIdentifier(callee) && callee.text === "require") return "require()";
  if (ts.isPropertyAccessExpression(callee) && callee.name.text === "resolve") {
    const target = callee.expression;
    if (ts.isIdentifier(target) && target.text === "require") {
      return "require.resolve()";
    }
    if (
      ts.isMetaProperty(target) &&
      target.keywordToken === ts.SyntaxKind.ImportKeyword
    ) {
      return "import.meta.resolve()";
    }
  }
  return undefined;
}

/** The modules a code file loads, and the loads whose target is not a
 *  string the walk can read. */
export function codeReferences(
  file: string,
  text: string,
): { references: Reference[]; unreadable: Unreadable[] } {
  const source = ts.createSourceFile(
    file,
    text,
    ts.ScriptTarget.Latest,
    true,
    scriptKind(file),
  );
  const references: Reference[] = [];
  const unreadable: Unreadable[] = [];
  const lineOf = (node: ts.Node) =>
    source.getLineAndCharacterOfPosition(node.getStart(source)).line + 1;
  const take = (
    form: string,
    arg: ts.Expression | undefined,
    at: ts.Node,
    how: Reference["how"] = "module",
  ) => {
    if (
      arg &&
      (ts.isStringLiteral(arg) || ts.isNoSubstitutionTemplateLiteral(arg))
    ) {
      references.push({ specifier: arg.text, line: lineOf(arg), how });
    } else {
      unreadable.push({ form, line: lineOf(at) });
    }
  };

  const visit = (node: ts.Node): void => {
    if (ts.isImportDeclaration(node)) {
      if (!node.importClause?.isTypeOnly) {
        take("import", node.moduleSpecifier, node);
      }
    } else if (ts.isExportDeclaration(node)) {
      if (node.moduleSpecifier && !node.isTypeOnly) {
        take("export ... from", node.moduleSpecifier, node);
      }
    } else if (
      ts.isImportEqualsDeclaration(node) &&
      ts.isExternalModuleReference(node.moduleReference) &&
      !node.isTypeOnly
    ) {
      take("import = require()", node.moduleReference.expression, node);
    } else if (ts.isCallExpression(node)) {
      const form = loadingCall(node);
      if (form) take(form, node.arguments[0], node);
    } else if (
      ts.isNewExpression(node) &&
      ts.isIdentifier(node.expression) &&
      node.expression.text === "URL" &&
      node.arguments?.length === 2 &&
      isImportMetaUrl(node.arguments[1])
    ) {
      take("new URL(..., import.meta.url)", node.arguments[0], node, "path");
    }
    ts.forEachChild(node, visit);
  };
  visit(source);
  return { references, unreadable };
}

/** The files a CSS file pulls in: `@import` (a package's stylesheet by its
 *  name, or a path) and `url()` that names a file. */
export function cssReferences(text: string): Reference[] {
  const references: Reference[] = [];
  const withoutComments = text.replace(/\/\*[\s\S]*?\*\//g, (comment) =>
    comment.replace(/[^\n]/g, " "),
  );
  const pattern =
    /@import\s+(?:url\(\s*)?["']([^"']+)["']|url\(\s*(?:"([^"]*)"|'([^']*)'|([^"')\s][^)\s]*))\s*\)/g;
  for (const match of withoutComments.matchAll(pattern)) {
    const specifier = match[1] ?? match[2] ?? match[3] ?? match[4] ?? "";
    if (/^(data:|[a-z][a-z0-9+.-]*:\/\/|\/\/|#)/i.test(specifier)) continue;
    const line = withoutComments.slice(0, match.index).split("\n").length;
    const how = match[1] !== undefined && !/^\.{0,2}\//.test(specifier);
    references.push({ specifier, line, how: how ? "module" : "path" });
  }
  return references;
}

/** The local images a Markdown file shows, as Fumadocs' image plugin finds
 *  them (`parseSrc` in its `remark-image`): each `image` node whose URL is a
 *  `file:` URL or a relative path. A web address is fetched, not bundled, and
 *  an absolute path names a file in `public/`. */
export function markdownImages(text: string): Reference[] {
  const tree = fromMarkdown(text, {
    extensions: [gfm()],
    mdastExtensions: [gfmFromMarkdown()],
  });
  const images: Reference[] = [];
  const visit = (node: {
    type: string;
    url?: string;
    position?: { start: { line: number } };
    children?: unknown[];
  }): void => {
    if (node.type === "image" && node.url) {
      let url = node.url;
      try {
        url = decodeURI(node.url);
      } catch {
        // The plugin would throw on it; the walk reports it as not found.
      }
      if (!/^https?:\/\//.test(url) && !url.startsWith("/")) {
        const line = node.position?.start.line ?? 0;
        images.push({ specifier: url, line, how: "path" });
      }
    }
    for (const child of node.children ?? []) visit(child as typeof node);
  };
  visit(tree);
  return images;
}

/** Where a reference leads: a file, a directory (which loads nothing), or
 *  nowhere. A module specifier is resolved as Bun resolves it, and a bare
 *  name that does not resolve is tried as Next.js' own copy of it, which is
 *  how Next.js serves `server-only` and its other built-in aliases. */
function resolveReference(
  { specifier, how }: Reference,
  fromFile: string,
): string | "directory" | null {
  const dir = path.dirname(fromFile);
  if (how === "path") {
    const file = specifier.startsWith("file:")
      ? fileURLToPath(specifier)
      : path.join(dir, specifier.replace(/[?#].*$/, ""));
    if (!existsSync(file)) return null;
    return statSync(file).isDirectory() ? "directory" : file;
  }
  const name = specifier.replace(/\?.*$/, "");
  const attempts = /^\.{0,2}\//.test(name)
    ? [name]
    : [name, `next/dist/compiled/${name}`];
  for (const attempt of attempts) {
    try {
      return Bun.resolveSync(attempt, dir);
    } catch {
      // Not this one.
    }
  }
  return null;
}

/** Every file outside the website directory that the site is built from, and
 *  the references the walk could not follow. */
export function findSiteInputs(siteDir: string): SiteInputs {
  const site = realpathSync(siteDir);
  const repoRoot = realpathSync(
    git(site, ["rev-parse", "--show-toplevel"]).trim(),
  );
  const packages = path.join(site, "node_modules");
  const rel = (file: string) => toPosix(path.relative(repoRoot, file));

  const inputs = new Map<string, SiteInput>();
  const unfollowed: string[] = [];
  const seen = new Set<string>();
  const queue: string[] = [];

  const reach = (target: string, from: string) => {
    const real = realpathSync(target);
    if (isInside(packages, real)) return;
    if (!isInside(site, real) && !inputs.has(real)) {
      inputs.set(real, { file: rel(real), referencedBy: rel(from) });
    }
    if (!seen.has(real)) {
      seen.add(real);
      queue.push(real);
    }
  };

  // A starting file that is a symbolic link reaches where it points.
  for (const file of startingFiles(site)) reach(file, file);

  for (let i = 0; i < queue.length; i++) {
    const file = queue[i];
    if (!isInside(repoRoot, file)) {
      unfollowed.push(`${file}: outside the repository`);
      continue;
    }
    const extension = path.extname(file);
    const kind = CODE_EXTENSIONS.has(extension)
      ? "code"
      : CSS_EXTENSIONS.has(extension)
        ? "css"
        : MARKDOWN_EXTENSIONS.has(extension)
          ? "markdown"
          : null;
    if (!kind) continue;
    const text = readFileSync(file, "utf8");
    let references: Reference[];
    if (kind === "code") {
      const found = codeReferences(file, text);
      references = found.references;
      for (const { form, line } of found.unreadable) {
        unfollowed.push(
          `${rel(file)}:${line}: ${form} names its target in a form this check cannot read; write it as a string`,
        );
      }
    } else if (kind === "css") {
      references = cssReferences(text);
    } else {
      references = markdownImages(text);
    }
    for (const reference of references) {
      const { specifier, line, how } = reference;
      if (
        how === "module" &&
        (isBuiltin(specifier) || /^bun:/.test(specifier))
      ) {
        continue;
      }
      const target = resolveReference(reference, file);
      if (target === "directory") continue;
      if (target) {
        reach(target, file);
      } else {
        unfollowed.push(
          `${rel(file)}:${line}: "${specifier}" does not resolve`,
        );
      }
    }
  }

  return {
    inputs: [...inputs.values()].sort((a, b) => a.file.localeCompare(b.file)),
    unfollowed,
  };
}

/** Why `site_paths` does not cover what the site is built from; empty when
 *  it does. `sitePaths` defaults to the ignore script's own list. */
export function sitePathViolations(
  siteDir: string,
  sitePaths: readonly string[] = readSitePaths(
    path.join(siteDir, IGNORE_SCRIPT),
  ),
): string[] {
  const site = realpathSync(siteDir);
  const repoRoot = realpathSync(
    git(site, ["rev-parse", "--show-toplevel"]).trim(),
  );
  const covered = filesCoveredBy(repoRoot, sitePaths);
  const tracked = filesCoveredBy(repoRoot, [":(top)"]);
  const { inputs, unfollowed } = findSiteInputs(site);
  const problems = [...unfollowed];
  for (const file of startingFiles(site)) {
    const name = toPosix(path.relative(repoRoot, file));
    if (!covered.has(name)) {
      problems.push(
        `${name}: the build starts from it, but no site_paths entry covers it`,
      );
    }
  }
  for (const { file, referencedBy } of inputs) {
    if (!covered.has(file)) {
      const untracked = tracked.has(file) ? "" : " (git does not track it)";
      problems.push(
        `${file} (referenced by ${referencedBy}): the site is built from it, but no site_paths entry covers it${untracked}`,
      );
    }
  }
  return problems;
}

if (import.meta.main) {
  const siteDir = path.resolve(import.meta.dir, "..");
  const problems = sitePathViolations(siteDir);
  if (problems.length > 0) {
    console.error(
      `site_paths in ${IGNORE_SCRIPT} does not cover what the site is built from:`,
    );
    for (const problem of problems) console.error(`  ${problem}`);
    process.exit(1);
  }
  console.log(
    `site_paths in ${IGNORE_SCRIPT} covers what the site is built from.`,
  );
}
