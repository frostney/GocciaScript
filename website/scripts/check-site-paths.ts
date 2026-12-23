/**
 * Check that `site_paths` in `scripts/vercel-ignore.sh` covers every file the
 * site is built from. The ignore step skips a commit unless it changes one of
 * those paths, the live site lacks the newest stable release (or either side
 * of that comparison cannot be read), or a commit to compare cannot be worked
 * out or fetched. So a file the build reads from outside them can
 * change on `main` without the live site picking it up (#2875: the playground
 * bundles two files from `scripts/lib/`, which the list did not name).
 *
 * The walk starts from:
 *
 *   - the files under `website/` that git tracks and the bundler reads as code
 *     or as a stylesheet (`CODE_EXTENSIONS`, `CSS_EXTENSIONS`), except the
 *     tests (`src/__tests__/`, `*.test.*`, `*.spec.*`), type declarations and
 *     `scripts/`;
 *   - every file in `public/`, which the site serves as it is;
 *   - each file that a relative word of an install or build lifecycle script
 *     (`LIFECYCLE_SCRIPTS` in `package.json`) names, resolved from `website/`
 *     as `bun <file>` resolves it, with the symbolic links the word passes
 *     through. The words are a POSIX shell's, unquoted.
 *     Any word that names a script of the same `package.json` adds that
 *     script and its `pre` and `post` scripts, once, as `bun run <name>`,
 *     `npm run <name>` and `bun <name>` run them; so `build` in `next build`
 *     adds the `build` script, which only reads more.
 *
 * From each file it reaches, it follows what the build loads for it:
 *
 *   - code: `import`, `export ... from`, `import()`, `require()`,
 *     `require.resolve()` and `import.meta.resolve()`, and as paths
 *     `new URL(..., import.meta.url)` and a `next/font/local` call's `src`
 *     (but no URL with a scheme). Not `import type` or `export type`, which
 *     load nothing whatever the configuration, nor an `import { type A }` or
 *     `export { type A } from` whose names are all marked `type`, which load
 *     nothing unless the site's `tsconfig.json` sets `verbatimModuleSyntax`;
 *   - a stylesheet: what Lightning CSS (the bundler's CSS parser) and
 *     Tailwind's PostCSS plugin load, `@import` and `url()` in any letter case
 *     and Tailwind's `@reference`, `@plugin` and `@config`, with white space
 *     or comments where a stylesheet may have them (a path without
 *     its query, and a `url()` also without its fragment), but no URL with a
 *     scheme (a web address, `data:`) or that is only a fragment, nor a
 *     `url()` that starts with `/`, which the bundler leaves to the browser;
 *   - Markdown (the documentation collection reaches the build as imports
 *     from Fumadocs' generated `.source/`): the import Fumadocs' image plugin
 *     writes for each `![...](path)` that is not a web address, taking a path
 *     that starts with `/` from `public/`;
 *   - configuration: the files TypeScript reads for the site's
 *     `tsconfig.json` (its `extends`), and for a code file outside `website/`
 *     the nearest `tsconfig.json` or `jsconfig.json` above it (the first of
 *     the two where a directory holds both), which Bun resolves the file's
 *     imports with: its path aliases are the ones that file's imports are
 *     read by.
 *
 * A module is resolved as Bun resolves it, and a bare name that does not
 * resolve is tried as Next.js' own copy, `next/dist/compiled/<name>`, as
 * `server-only` is. A module whose real path is inside
 * `website/node_modules/` is not followed. Out of `website/`, a module is
 * followed only to the file its path names, written as a path (`./`, `../`,
 * `/`) or through a `tsconfig.json` path alias: as written, with an extension
 * added, or with a TypeScript extension that Bun reads for a JavaScript one
 * (`TS_FOR_JS`). Each file counts at its real path, and beside it each
 * symbolic link in the repository outside `website/` that the reference
 * passes through: the file it names, a directory on the way to it, or a link
 * another link leads to. Git records where a link leads under the link's own
 * path.
 *
 * The check fails when a starting file under `website/`, or a file outside
 * `website/` that the walk reaches (named with the file that referenced it),
 * is not one that `git ls-files` lists for the script's own `site_paths`:
 * git's own pathspec matching, the matching the script's `git diff` uses, in
 * the repository of the website directory whatever the caller's `GIT_DIR`,
 * `GIT_WORK_TREE`, `GIT_INDEX_FILE` or `GIT_CONFIG_COUNT` say. It fails when
 * a line of the script outside its one `site_paths=(` assignment names
 * `site_paths` other than as `"${site_paths[@]}"` or in a comment line. And
 * it fails, naming where it is, on what it does not follow, so that a form
 * it cannot read fails instead of passing unseen:
 *
 *   - a specifier that does not resolve, and a load whose target is not
 *     written as a string (`import(name)`);
 *   - a module out of `website/` reached by a package name or through a
 *     directory, where a `package.json` (`exports` and its conditions, or
 *     `main`) or an index file picks the file;
 *   - in a stylesheet, an escape in an at-rule or function name or in a path,
 *     a string in `image-set()`, and Tailwind's `@source "..."` and
 *     `source("...")`, which name files for it to scan;
 *   - an `.mdx` file, whose statements, expressions and `<include>` elements
 *     load files this check does not read;
 *   - a lifecycle script whose words only the shell can work out (`$`, a
 *     backtick, a backslash, a glob, parentheses, braces, `~`, a quote left
 *     open), that changes directory (`DIRECTORY_CHANGES`), or that names a
 *     directory out of `website/`, where a `package.json` or an index file
 *     picks the file.
 *
 * What it cannot see, so `site_paths` names it by hand with its reason: files
 * a build step opens by path at run time (the ADR index reads `docs/adr/`
 * that way; Tailwind's source scan reads the repository's `.gitignore`), what
 * `next.config.mjs` sets for the bundler or for tracing
 * (`turbopack.resolveAlias`, `outputFileTracingIncludes`), JSX `<img>`, and
 * what a page fetches over the network, which no commit changes. Imports that
 * only tests make are not followed: `next build` type-checks the tests and so
 * reads them, but they cannot change what the site serves.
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

/** Words of a lifecycle script after which the rest runs in another
 *  directory. */
const DIRECTORY_CHANGES = new Set(["cd", "pushd", "--cwd", "--prefix", "-C"]);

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

/** The extensions Bun's resolver reads in place of a JavaScript one, when no
 *  file has the name as written. */
const TS_FOR_JS: Record<string, string[]> = {
  ".js": [".ts", ".tsx", ".mts"],
  ".jsx": [".ts", ".tsx", ".mts"],
  ".mjs": [".mts"],
  ".cjs": [".cts"],
};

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

/** What a git command prints when run in `cwd`. */
export function git(cwd: string, args: string[]): string {
  const env = gitEnvironment();
  const result = spawnSync("git", args, { cwd, encoding: "utf8", env });
  if (result.status !== 0) {
    throw new Error(`git ${args.join(" ")} failed: ${result.stderr.trim()}`);
  }
  return result.stdout;
}

/** The `site_paths` entries of an ignore script, as bash reads its
 *  assignment: one `site_paths=(...)` line, or the lines from `site_paths=(`
 *  to a line that is only `)`. Any other line that names `site_paths`, other
 *  than a comment and `"${site_paths[@]}"`, could set or change the list. */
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
  const elsewhere = lines.flatMap((line, i) =>
    (i < start || i > end) &&
    !/^\s*#/.test(line) &&
    // biome-ignore lint/suspicious/noTemplateCurlyInString: bash expands it.
    line.replaceAll('"${site_paths[@]}"', "").includes("site_paths")
      ? [i + 1]
      : [],
  );
  if (elsewhere.length > 0) {
    throw new Error(
      `${scriptPath}: site_paths may be set or changed outside its assignment, on line ${elsewhere.join(", ")}`,
    );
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

/** A shell command's pieces: what separates words (white space, `;`, `&`,
 *  `|`, `<`, `>`, and `=`, which ends an assignment's or option's name), a
 *  single- or double-quoted string, plain text, and any other character,
 *  which leaves the words to the shell to work out: an expansion, a glob,
 *  parentheses, braces, `~`, a backslash or a quote left open. */
const SHELL_PIECES =
  /([\s;&|<>=])|'([^']*)'|"([^"$`\\]*)"|([^\s;&|<>='"$`\\*?[\]{}()~]+)|([\s\S])/g;

/** The words of the lifecycle scripts and of the scripts they run, as a
 *  POSIX shell splits and unquotes them, and the scripts it cannot read. */
function lifecycleWords(scripts: Record<string, string>): {
  words: string[];
  refused: string[];
} {
  const words: string[] = [];
  const refused: string[] = [];
  // A Set reaches each name once, so scripts that run each other end.
  const queue = new Set<string>(LIFECYCLE_SCRIPTS);
  for (const name of queue) {
    if (!Object.hasOwn(scripts, name)) continue;
    const found: string[] = [];
    let word: string | undefined;
    let blocker: string | undefined;
    for (const [piece, separator, ...text] of `${scripts[name]} `.matchAll(
      SHELL_PIECES,
    )) {
      const part = text[0] ?? text[1] ?? text[2];
      if (part !== undefined) word = (word ?? "") + part;
      else if (separator === undefined) blocker ??= piece;
      else if (word !== undefined) {
        found.push(word);
        if (DIRECTORY_CHANGES.has(word)) blocker ??= word;
        word = undefined;
      }
    }
    if (blocker !== undefined) {
      refused.push(
        `website/package.json: the "${name}" script holds \`${blocker}\`, after which this check cannot tell which files it runs`,
      );
      continue;
    }
    for (const word of found) {
      words.push(word);
      if (Object.hasOwn(scripts, word)) {
        for (const next of [word, `pre${word}`, `post${word}`]) queue.add(next);
      }
    }
  }
  return { words, refused };
}

/** The files the build starts from, as absolute paths, the symbolic links
 *  a lifecycle script's word passes through on the way to its file, and the
 *  lifecycle scripts the check cannot read. `siteDir` is the website
 *  directory's real path. */
export function startingFiles(siteDir: string): {
  files: string[];
  links: string[];
  refused: string[];
} {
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
  const { words, refused } = lifecycleWords(pkg.scripts ?? {});
  const named = new Set<string>();
  const links = new Set<string>();
  for (const word of words) {
    if (path.isAbsolute(word)) continue;
    let file: string;
    try {
      file = realpathSync(Bun.resolveSync(path.join(siteDir, word), siteDir));
    } catch {
      continue;
    }
    // Bun answers with the file's real path, so the links on the way to it
    // are read from the word as it is written.
    const way = writtenWay(siteDir, word, file);
    if (!way.direct && !isInside(siteDir, file)) {
      refused.push(
        `website/package.json: a lifecycle script's "${word}" names a directory out of website/, where a package.json or an index file picks the file; name the file`,
      );
      continue;
    }
    named.add(toPosix(path.relative(siteDir, file)));
    for (const link of way.links) links.add(link);
  }

  const files = tracked.filter(
    (file) =>
      (isCode(file) && !isTest(file) && !file.startsWith("scripts/")) ||
      file.startsWith("public/") ||
      named.has(file),
  );
  const outside = [...named].filter((file) => file.startsWith(".."));
  return {
    files: [...files, ...outside].map((file) => path.join(siteDir, file)),
    links: [...links],
    refused,
  };
}

/** A file a file refers to: `module` is resolved as a module specifier,
 *  `path` as a path relative to the referring file. */
type Reference = { specifier: string; line: number; how: "module" | "path" };
/** A reference the walk cannot follow, and why. */
type Unreadable = { line: number; why: string };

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

/** The value of an object literal's property `name`, if it has one. */
function property(node: ts.Node | undefined, name: string) {
  if (!node || !ts.isObjectLiteralExpression(node)) return undefined;
  const found = node.properties.find(
    (p) =>
      ts.isPropertyAssignment(p) &&
      (ts.isIdentifier(p.name) || ts.isStringLiteral(p.name)) &&
      p.name.text === name,
  );
  return found && ts.isPropertyAssignment(found)
    ? found.initializer
    : undefined;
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
      const why = `${form} names its target in a form this check cannot read; write it as a string`;
      unreadable.push({ line: lineOf(at), why });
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

  // The names `next/font/local`'s loader is imported under.
  const fontLoaders = new Set<string>();

  const visit = (node: ts.Node): void => {
    if (ts.isImportDeclaration(node)) {
      const clause = node.importClause;
      if (
        !clause?.isTypeOnly &&
        !(clause && !clause.name && typesOnly(clause.namedBindings))
      ) {
        take("import", node.moduleSpecifier, node);
      }
      if (
        clause?.name &&
        ts.isStringLiteral(node.moduleSpecifier) &&
        node.moduleSpecifier.text === "next/font/local"
      ) {
        fontLoaders.add(clause.name.text);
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
      else if (
        ts.isIdentifier(node.expression) &&
        fontLoaders.has(node.expression.text)
      ) {
        // Next.js requires literal options: `src` is a path, or a list of
        // `{ path }`.
        const src = property(node.arguments[0], "src");
        const paths =
          src && ts.isArrayLiteralExpression(src)
            ? src.elements.map((element) => property(element, "path"))
            : [src];
        for (const p of paths) take("next/font/local's src", p, node, "path");
      }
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

/** What may stand between two tokens of a stylesheet: white space and
 *  comments. */
const CSS_GAP = String.raw`(?:\s|\/\*[\s\S]*?\*\/)*`;

/** A stylesheet's string in either quote, with its text (two groups),
 *  escapes included: the check refuses a path that holds one. */
const CSS_STRING = String.raw`(?:"((?:[^"\\\n]|\\[\s\S])*)"|'((?:[^'\\\n]|\\[\s\S])*)')`;

/** A stylesheet's comments and strings, which load nothing, and its
 *  references: `@import` or a Tailwind at-rule with a string (1: its name,
 *  2 or 3: the string), `url()` with a string (4 or 5) or with the text of an
 *  unquoted URL up to its `)`, escapes and white space included (6), and the
 *  forms the check refuses: a string at the top of `image-set()`,
 *  `source("...")`, and an escape in an at-rule or function name. */
const CSS_PIECES = new RegExp(
  [
    String.raw`\/\*[\s\S]*?(?:\*\/|$)`,
    String.raw`@(import|reference|plugin|config|source)${CSS_GAP}(?:url\(\s*)?${CSS_STRING}`,
    String.raw`\burl\(\s*(?:${CSS_STRING}${CSS_GAP}\)|((?:[^"'()\\]|\\[\s\S])*)\))`,
    String.raw`(?:-webkit-)?image-set\((?:[^()"']|\([^()]*\))*["']`,
    String.raw`\bsource\(\s*["']`,
    String.raw`@[\w-]*\\`,
    String.raw`[\w-]*(?:\\(?:[\da-f]{1,6}\s?|[^\n])[\w-]*)+\(`,
    String.raw`"(?:[^"\\\n]|\\[\s\S])*"`,
    String.raw`'(?:[^'\\\n]|\\[\s\S])*'`,
  ].join("|"),
  "gi",
);

/** The files a stylesheet loads, and the forms the walk cannot read.
 *  Lightning CSS matches `@import` and `url()` in any letter case and reads
 *  escapes in names; Tailwind, which runs first, reads its at-rules, `@import`
 *  included, only in lower case. */
export function cssReferences(text: string): {
  references: Reference[];
  unreadable: Unreadable[];
} {
  const references: Reference[] = [];
  const unreadable: Unreadable[] = [];
  for (const match of text.matchAll(CSS_PIECES)) {
    const [piece, at] = match;
    const specifier =
      match[2] ?? match[3] ?? match[4] ?? match[5] ?? match[6]?.trim();
    const line = text.slice(0, match.index).split("\n").length;
    const refuse = (why: string) => unreadable.push({ line, why });
    if (
      /^(\/\*|["'])/.test(piece) ||
      (at && at !== at.toLowerCase() && at.toLowerCase() !== "import")
    ) {
      continue;
    }
    if (at === "source") {
      refuse("@source names files for Tailwind to scan");
    } else if (specifier?.includes("\\")) {
      refuse(`"${specifier}" holds an escape; write the path plainly`);
    } else if (match[6] !== undefined && /\s/.test(specifier ?? "")) {
      // White space inside an unquoted url() makes it no URL: it loads nothing.
    } else if (specifier !== undefined) {
      // A web address, a fragment, and a url() that starts with `/`, which
      // the bundler leaves to the browser; Tailwind resolves `@import "/x"`.
      const skip = at
        ? /^([a-z][a-z\d+.-]*:|#)/i
        : /^([a-z][a-z\d+.-]*:|\/|#)/i;
      if (!skip.test(specifier)) {
        references.push({ specifier, line, how: at ? "module" : "path" });
      }
    } else if (/image-set/i.test(piece)) {
      refuse("image-set() names an image as a string; write it as url()");
    } else if (/^source/i.test(piece)) {
      refuse("source() names files for Tailwind to scan");
    } else {
      refuse("an escape in an at-rule or function name; write it plainly");
    }
  }
  return { references, unreadable };
}

type MarkdownNode = {
  type: string;
  url?: string;
  position?: { start: { line: number } };
  children?: MarkdownNode[];
};

/** The images a Markdown file at `file` shows, each as the import Fumadocs'
 *  image plugin writes for it (`parseSrc` and `getImportPath` in its
 *  `remark-image`): every `image` node whose URL, decoded, is not a web
 *  address. A `file:///` URL names its file, a path that starts with `/` one
 *  in `publicDir`, and any other path one beside the page. */
function markdownImages(
  file: string,
  text: string,
  publicDir: string,
): Reference[] {
  const dir = path.dirname(file);
  const images: Reference[] = [];
  const visit = (node: MarkdownNode): void => {
    if (node.type === "image" && node.url !== undefined) {
      let url = node.url;
      try {
        url = decodeURI(node.url);
      } catch {
        // The plugin would throw on it; the walk reports it as not found.
      }
      if (!/^https?:\/\//.test(url)) {
        const target = url.startsWith("file:///")
          ? fileURLToPath(url)
          : path.join(url.startsWith("/") ? publicDir : dir, url);
        const relative = toPosix(path.relative(dir, target));
        images.push({
          specifier: relative.startsWith("../") ? relative : `./${relative}`,
          line: node.position?.start.line ?? 0,
          how: "module",
        });
      }
    }
    for (const child of node.children ?? []) visit(child);
  };
  visit(
    fromMarkdown(text, {
      extensions: [gfm()],
      mdastExtensions: [gfmFromMarkdown()],
    }) as MarkdownNode,
  );
  return images;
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
 *  written, with an extension added or with a TypeScript extension for its
 *  JavaScript one (`TS_FOR_JS`), rather than a directory whose index file or
 *  `package.json` picks it. */
function writtenWay(
  from: string,
  written: string,
  resolved: string,
): { links: string[]; direct: boolean } {
  const parent = follow(from, path.posix.dirname(written));
  const base = path.posix.basename(written);
  const extension = path.posix.extname(base);
  const stem = base.slice(0, base.length - extension.length);
  const names = new Set([
    base,
    ...(TS_FOR_JS[extension] ?? []).map((e) => stem + e),
  ]);
  if (parent && statSync(parent.file).isDirectory()) {
    for (const name of readdirSync(parent.file)) {
      if (!names.has(name) && !name.startsWith(`${base}.`)) continue;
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
 *  relative or through a path alias of `options`, the configuration Bun
 *  reads for `fromFile`: by a package name or a directory, a manifest and
 *  the build's conditions pick the file, and the check refuses it. */
function resolveReference(
  { specifier, how }: Reference,
  fromFile: string,
  site: string,
  options: ts.CompilerOptions,
): Target | "directory" | null {
  const dir = path.dirname(fromFile);
  if (how === "path") {
    const found = follow(dir, specifier.replace(/[?#].*$/, ""));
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

/** The options of a `tsconfig.json` or `jsconfig.json` as TypeScript reads
 *  the file, `extends` included, and every file it read for them. */
function compilerOptions(file: string): {
  options: ts.CompilerOptions;
  read: string[];
} {
  if (!existsSync(file)) return { options: {}, read: [] };
  const read = [file];
  const { config, error } = ts.readConfigFile(file, ts.sys.readFile);
  if (error) {
    throw new Error(ts.flattenDiagnosticMessageText(error.messageText, "\n"));
  }
  // Only the options: no need to list the files it includes.
  const host = {
    ...ts.sys,
    readDirectory: () => [],
    readFile: (name: string) => {
      read.push(name);
      return ts.sys.readFile(name);
    },
  };
  const { options } = ts.parseJsonConfigFileContent(
    config,
    host,
    path.dirname(file),
  );
  return { options, read };
}

/** Every file outside the website directory that the site is built from, and
 *  the references the walk could not follow. */
export function findSiteInputs(siteDir: string): SiteInputs {
  const site = realpathSync(siteDir);
  const repoRoot = realpathSync(
    git(site, ["rev-parse", "--show-toplevel"]).trim(),
  );
  const packages = path.join(site, "node_modules");
  const publicDir = path.join(site, "public");
  const rel = (file: string) => toPosix(path.relative(repoRoot, file));

  const inputs = new Map<string, SiteInput>();
  const unfollowed: string[] = [];
  const seen = new Set<string>();
  const queue: string[] = [];

  // A symbolic link on the way in the repository is a file the site is built
  // from too: git records where it leads under its own path.
  const reachLinks = (links: readonly string[], from: string) => {
    for (const link of links) {
      const recorded = isInside(repoRoot, link) && !isInside(site, link);
      if (recorded && !inputs.has(link)) {
        inputs.set(link, { file: rel(link), referencedBy: rel(from) });
      }
    }
  };
  const reach = ({ file: real, links }: Target, from: string) => {
    reachLinks(links, from);
    if (isInside(packages, real)) return;
    if (!isInside(site, real) && !inputs.has(real)) {
      inputs.set(real, { file: rel(real), referencedBy: rel(from) });
    }
    if (!seen.has(real)) {
      seen.add(real);
      queue.push(real);
    }
  };
  // Each file TypeScript read for a configuration, at its real path.
  const reachConfig = (configFile: string, from: string) => {
    const config = compilerOptions(configFile);
    for (const file of config.read) {
      const found = follow("/", file);
      if (found) reach(found, from);
    }
    return config.options;
  };

  const siteConfig = path.join(site, "tsconfig.json");
  const options = reachConfig(siteConfig, siteConfig);

  // A starting file that is a symbolic link reaches where it points; a file
  // outside website/ is one a lifecycle script names.
  const starting = startingFiles(site);
  unfollowed.push(...starting.refused);
  reachLinks(starting.links, path.join(site, "package.json"));
  for (const file of starting.files) {
    const from = isInside(site, file) ? file : path.join(site, "package.json");
    const found = follow(site, path.relative(site, file));
    if (found) reach(found, from);
    else unfollowed.push(`${rel(file)}: does not resolve`);
  }

  for (let i = 0; i < queue.length; i++) {
    const file = queue[i];
    if (!isInside(repoRoot, file)) {
      unfollowed.push(`${file}: outside the repository`);
      continue;
    }
    const extension = path.extname(file);
    let references: Reference[] = [];
    let unreadable: Unreadable[] = [];
    // The configuration whose path aliases the file's imports are read by.
    let own = options;
    if (CODE_EXTENSIONS.has(extension)) {
      ({ references, unreadable } = codeReferences(
        file,
        readFileSync(file, "utf8"),
        options.verbatimModuleSyntax,
      ));
      // Bun resolves the imports of a file outside website/ with the nearest
      // tsconfig.json or jsconfig.json above it, the first of the two where
      // a directory holds both, and with no configuration where none is.
      let dir = file;
      if (!isInside(site, file)) own = {};
      while (!isInside(site, file) && isInside(repoRoot, dir)) {
        dir = path.dirname(dir);
        const configs = ["tsconfig.json", "jsconfig.json"]
          .map((name) => path.join(dir, name))
          .filter((name) => existsSync(name));
        const read = configs.map((name) => reachConfig(name, file));
        if (read.length > 0) {
          own = read[0];
          break;
        }
      }
    } else if (CSS_EXTENSIONS.has(extension)) {
      ({ references, unreadable } = cssReferences(readFileSync(file, "utf8")));
    } else if (extension === ".md") {
      references = markdownImages(file, readFileSync(file, "utf8"), publicDir);
    } else if (extension === ".mdx") {
      unfollowed.push(
        `${rel(file)}: an MDX file, whose statements, expressions and <include> elements this check does not read`,
      );
    }
    for (const { line, why } of unreadable) {
      unfollowed.push(`${rel(file)}:${line}: ${why}`);
    }
    for (const reference of references) {
      const { specifier, line, how } = reference;
      if (
        (how === "module" &&
          (isBuiltin(specifier) || /^bun:/.test(specifier))) ||
        (how === "path" && /^[a-z][a-z\d+.-]*:/i.test(specifier))
      ) {
        continue;
      }
      const target = resolveReference(reference, file, site, own);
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
  const starting = startingFiles(site);
  for (const file of [...starting.files, ...starting.links]) {
    const name = toPosix(path.relative(repoRoot, file));
    if (isInside(site, file) && !covered.has(name)) {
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
