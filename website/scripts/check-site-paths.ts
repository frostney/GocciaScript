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
 *   - From each code file, the modules it loads: `import` and
 *     `export ... from`, `import()`, `require()`, `require.resolve()`,
 *     `import.meta.resolve()` and `new URL(..., import.meta.url)`, the last as
 *     a path. Not `import type`, `export type`, nor an `import { type A }` or
 *     `export { type A } from` whose names are all marked `type`, which load
 *     nothing unless the site's `tsconfig.json` (read as TypeScript reads it)
 *     sets `verbatimModuleSyntax`. Each module is resolved as Bun resolves
 *     it, and a bare name that does not resolve is tried as Next.js' own
 *     copy, `next/dist/compiled/<name>`, as `server-only` is. A module whose
 *     real path is inside `website/node_modules/` is not followed. Out of
 *     `website/`, a module is followed only to the file its path names,
 *     written as a path (`./`, `../`, `/`) or through a `tsconfig.json` path
 *     alias, with or without its extension.
 *   - From each CSS file, its `@import` and `url()` references.
 *   - From each Markdown file (the documentation collection reaches the build
 *     as imports from Fumadocs' generated `.source/`), the local images it
 *     shows, which Fumadocs' image plugin bundles: `![...](path)`.
 *
 * Each file counts at its real path, and beside it each symbolic link outside
 * `website/` that the reference passes through: the file it names, a
 * directory on the way to it, or a link another link leads to. Git records
 * where a link leads under the link's own path.
 *
 * The check fails, naming the file and the file that referenced it, when such
 * a file is not one that `git ls-files` lists for the script's own `site_paths`
 * (git's own pathspec matching, the matching the script's `git diff` uses, in
 * the repository of the website directory whatever the caller's `GIT_DIR`,
 * `GIT_WORK_TREE`, `GIT_INDEX_FILE` or `GIT_CONFIG_COUNT` say). It also
 * fails, naming the file and line, on each reference it does not follow, so
 * that a form the walk cannot read fails instead of passing unseen:
 * a specifier that does not resolve; a load whose target is not written as a
 * string (`import(name)`); a module out of `website/` reached by a package
 * name or through a directory, where a `package.json` (`exports` and its
 * `import`, `require` or `browser` conditions, or `main`) or an index file
 * picks the file; and a line of an `.mdx` file outside a code block that
 * starts with `import ` or `export `, which MDX can read as a statement.
 *
 * What it cannot see, so `site_paths` names it by hand with its reason: files
 * a build step opens by path at run time (the ADR index reads `docs/adr/` that
 * way; Tailwind's source scan reads the repository's `.gitignore`). Nor does
 * it see an alias that `next.config.mjs` sets for the bundler
 * (`turbopack.resolveAlias`), JSX `<img>` or an `import()` in an MDX
 * expression, or what a page fetches over the network, which no commit
 * changes. Imports that only tests make are not followed: `next build`
 * type-checks the tests and so reads them, but they cannot change what the
 * site serves.
 *
 * It needs the website's dependencies installed (`bun install`, whose
 * `postinstall` writes `.source/`), as in CI's `website` job, which runs it as
 * part of `bun run test` (`src/__tests__/check-site-paths.test.ts`).
 *
 * Usage: bun scripts/check-site-paths.ts   (from website/)
 */

import { spawnSync } from "node:child_process";
import {
  existsSync,
  lstatSync,
  readdirSync,
  readFileSync,
  readlinkSync,
  realpathSync,
  statSync,
} from "node:fs";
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

/** Variables that point git at another repository, index or configuration
 *  than the directory a command runs in, as a caller such as a git hook sets
 *  them. */
const GIT_CALLER_VARIABLES = [
  "GIT_DIR",
  "GIT_WORK_TREE",
  "GIT_INDEX_FILE",
  "GIT_COMMON_DIR",
  "GIT_OBJECT_DIRECTORY",
  "GIT_CONFIG_PARAMETERS",
  "GIT_CONFIG_COUNT",
];

/** This process's environment without those variables, plus `extra`: git
 *  then reads the repository of the directory it runs in. */
export function gitEnvironment(
  extra: Record<string, string> = {},
): NodeJS.ProcessEnv {
  return {
    ...Object.fromEntries(
      Object.entries(process.env).filter(
        ([name]) => !GIT_CALLER_VARIABLES.includes(name),
      ),
    ),
    NODE_ENV: process.env.NODE_ENV,
    ...extra,
  };
}

function git(cwd: string, args: string[]): string {
  const env = gitEnvironment();
  const result = spawnSync("git", args, { cwd, encoding: "utf8", env });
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
  verbatimModuleSyntax = false,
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

  // `import { type A } from` and `export { type A } from` load nothing, as
  // `import type` does, unless `verbatimModuleSyntax` keeps them.
  const typesOnly = (
    named: ts.NamedImportBindings | ts.NamedExportBindings | undefined,
  ) =>
    !verbatimModuleSyntax &&
    named !== undefined &&
    (ts.isNamedImports(named) || ts.isNamedExports(named)) &&
    named.elements.length > 0 &&
    named.elements.every((element) => element.isTypeOnly);

  const visit = (node: ts.Node): void => {
    if (ts.isImportDeclaration(node)) {
      const clause = node.importClause;
      if (
        !clause?.isTypeOnly &&
        !(clause && !clause.name && typesOnly(clause.namedBindings))
      ) {
        take("import", node.moduleSpecifier, node);
      }
    } else if (ts.isExportDeclaration(node)) {
      if (
        node.moduleSpecifier &&
        !node.isTypeOnly &&
        !typesOnly(node.exportClause)
      ) {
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

type MarkdownNode = {
  type: string;
  url?: string;
  position?: { start: { line: number }; end: { line: number } };
  children?: MarkdownNode[];
};

/** A Markdown file's local images, as Fumadocs' image plugin finds them
 *  (`parseSrc` in its `remark-image`): each `image` node whose URL is a
 *  `file:` URL or a relative path. A web address is fetched, not bundled, and
 *  an absolute path names a file in `public/`. With `mdx`, also the lines
 *  that MDX may read as an `import` or `export` statement: each line outside a
 *  code block that starts with `import ` or `export `, the start MDX's
 *  `mdxjsEsm` construct takes. */
export function markdownReferences(
  text: string,
  mdx = false,
): { images: Reference[]; statements: number[] } {
  const tree = fromMarkdown(text, {
    extensions: [gfm()],
    mdastExtensions: [gfmFromMarkdown()],
  });
  const images: Reference[] = [];
  const inCode = new Set<number>();
  const visit = (node: MarkdownNode): void => {
    if (node.type === "code" && node.position) {
      const { start, end } = node.position;
      for (let line = start.line; line <= end.line; line++) inCode.add(line);
    }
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
    for (const child of node.children ?? []) visit(child);
  };
  visit(tree as MarkdownNode);
  const statements = mdx
    ? text
        .split(/\r\n|\r|\n/)
        .flatMap((line, i) =>
          /^(import|export) /.test(line) && !inCode.has(i + 1) ? [i + 1] : [],
        )
    : [];
  return { images, statements };
}

/** Where a path written from the real directory `from` leads, as the file
 *  system follows it, and each symbolic link it passes through on the way:
 *  one the path names, as the file or as a directory, and one a link leads
 *  to. Null when nothing is there. */
function follow(
  from: string,
  written: string,
): { file: string; links: string[] } | null {
  const links: string[] = [];
  let at = path.isAbsolute(written) ? path.parse(written).root : from;
  const parts = written.split(/[\\/]/);
  while (parts.length > 0) {
    const part = parts.shift() ?? "";
    if (part === "" || part === ".") continue;
    if (part === "..") {
      at = path.dirname(at);
      continue;
    }
    const next = path.join(at, part);
    if (!existsSync(next)) return null;
    if (!lstatSync(next).isSymbolicLink()) {
      at = next;
      continue;
    }
    links.push(next);
    const target = readlinkSync(next);
    if (path.isAbsolute(target)) at = path.parse(target).root;
    parts.unshift(...target.split(/[\\/]/));
  }
  return { file: realpathSync(at), links };
}

/** The links a module path written from `from` passes through on the way to
 *  `resolved`, the file it resolves to, and whether it names that file, as
 *  written or with an extension added, rather than a directory whose index
 *  file or `package.json` picks it. */
function writtenWay(
  from: string,
  written: string,
  resolved: string,
): { links: string[]; direct: boolean } {
  const parent = follow(from, path.posix.dirname(written));
  const base = path.posix.basename(written);
  if (parent && statSync(parent.file).isDirectory()) {
    for (const name of readdirSync(parent.file)) {
      if (name !== base && !name.startsWith(`${base}.`)) continue;
      const entry = follow(parent.file, name);
      if (entry?.file === resolved) {
        return { links: [...parent.links, ...entry.links], direct: true };
      }
    }
  }
  return { links: follow(from, written)?.links ?? [], direct: false };
}

/** The paths the `tsconfig.json` aliases whose pattern matches a specifier
 *  map it to: every one, since the walk keeps the one that leads to the file
 *  the specifier resolves to. */
function aliasTargets(options: ts.CompilerOptions, specifier: string) {
  return Object.entries(options.paths ?? {}).flatMap(([pattern, targets]) => {
    const [prefix, suffix] = pattern.split("*");
    const matches =
      suffix === undefined
        ? pattern === specifier
        : specifier.length >= prefix.length + suffix.length &&
          specifier.startsWith(prefix) &&
          specifier.endsWith(suffix);
    const end = specifier.length - (suffix?.length ?? 0);
    const star = specifier.slice(prefix.length, end);
    return matches ? targets.map((target) => target.replace("*", star)) : [];
  });
}

/** A file a reference leads to, the links on the way, and why the check
 *  refuses to follow it, if it does. */
type Target = { file: string; links: string[]; refused?: string };

/** Where a reference leads: a file, a directory (which loads nothing), or
 *  nowhere. A module specifier is resolved as Bun resolves it, and a bare
 *  name that does not resolve is tried as Next.js' own copy of it, which is
 *  how Next.js serves `server-only` and its other built-in aliases. Out of
 *  `website/`, a module is followed only to the file its path names, written
 *  relative or through a `tsconfig.json` alias: by a package name or a
 *  directory, a manifest and the build's conditions pick the file, and the
 *  check refuses it. */
function resolveReference(
  { specifier, how }: Reference,
  fromFile: string,
  site: string,
  options: ts.CompilerOptions,
): Target | "directory" | null {
  const dir = path.dirname(fromFile);
  if (how === "path") {
    const found = specifier.startsWith("file:")
      ? follow("/", fileURLToPath(specifier))
      : follow(dir, specifier.replace(/[?#].*$/, ""));
    if (!found) return null;
    return statSync(found.file).isDirectory() ? "directory" : found;
  }
  const name = specifier.replace(/\?.*$/, "");
  const relative = /^\.{0,2}\//.test(name);
  const written = relative ? [name] : aliasTargets(options, name);
  const attempts =
    written.length > 0 ? [name] : [name, `next/dist/compiled/${name}`];
  let resolved: string | undefined;
  for (const attempt of attempts) {
    try {
      resolved = realpathSync(Bun.resolveSync(attempt, dir));
      break;
    } catch {
      // Not this one.
    }
  }
  if (!resolved) return null;
  const outside = !isInside(site, resolved);
  if (written.length === 0) {
    const refused = outside ? "by a package name" : undefined;
    return { file: resolved, links: [], refused };
  }
  const base = relative
    ? dir
    : realpathSync(
        options.baseUrl ??
          (options as { pathsBasePath?: string }).pathsBasePath ??
          site,
      );
  const ways = written.map((w) => writtenWay(base, w, resolved));
  const way = ways.find((w) => w.direct) ?? ways[0];
  const refused = !way?.direct && outside ? "through a directory" : undefined;
  return { file: resolved, links: way?.links ?? [], refused };
}

/** The site's `tsconfig.json` options, as TypeScript reads the file,
 *  `extends` included. */
function siteCompilerOptions(site: string): ts.CompilerOptions {
  const file = path.join(site, "tsconfig.json");
  if (!existsSync(file)) return {};
  const { config, error } = ts.readConfigFile(file, ts.sys.readFile);
  if (error) {
    throw new Error(ts.flattenDiagnosticMessageText(error.messageText, "\n"));
  }
  // Only the options: no need to list the files it includes.
  const host = { ...ts.sys, readDirectory: () => [] };
  return ts.parseJsonConfigFileContent(config, host, site).options;
}

/** Every file outside the website directory that the site is built from, and
 *  the references the walk could not follow. */
export function findSiteInputs(siteDir: string): SiteInputs {
  const site = realpathSync(siteDir);
  const repoRoot = realpathSync(
    git(site, ["rev-parse", "--show-toplevel"]).trim(),
  );
  const packages = path.join(site, "node_modules");
  const options = siteCompilerOptions(site);
  const rel = (file: string) => toPosix(path.relative(repoRoot, file));

  const inputs = new Map<string, SiteInput>();
  const unfollowed: string[] = [];
  const seen = new Set<string>();
  const queue: string[] = [];

  // A symbolic link on the way is a file the site is built from too: git
  // records where it leads under its own path.
  const reach = ({ file: real, links }: Target, from: string) => {
    for (const link of links) {
      if (!isInside(site, link) && !inputs.has(link)) {
        inputs.set(link, { file: rel(link), referencedBy: rel(from) });
      }
    }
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
  for (const file of startingFiles(site)) {
    const found = follow(site, path.relative(site, file));
    if (found) reach(found, file);
    else unfollowed.push(`${rel(file)}: does not resolve`);
  }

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
      const found = codeReferences(file, text, options.verbatimModuleSyntax);
      references = found.references;
      for (const { form, line } of found.unreadable) {
        unfollowed.push(
          `${rel(file)}:${line}: ${form} names its target in a form this check cannot read; write it as a string`,
        );
      }
    } else if (kind === "css") {
      references = cssReferences(text);
    } else {
      const found = markdownReferences(text, extension === ".mdx");
      references = found.images;
      for (const line of found.statements) {
        unfollowed.push(
          `${rel(file)}:${line}: an MDX import or export statement, whose modules this check does not follow`,
        );
      }
    }
    for (const reference of references) {
      const { specifier, line, how } = reference;
      if (
        how === "module" &&
        (isBuiltin(specifier) || /^bun:/.test(specifier))
      ) {
        continue;
      }
      const target = resolveReference(reference, file, site, options);
      if (target === "directory") continue;
      if (target?.refused) {
        unfollowed.push(
          `${rel(file)}:${line}: "${specifier}" leads out of website/ ${target.refused}, to ${rel(target.file)}; import the file by its relative path`,
        );
      } else if (target) {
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
