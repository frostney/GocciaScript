#!/usr/bin/env bun
/**
 * Enforces the JavaScript test-suite layout rules documented in
 * docs/testing.md. The checks intentionally stay structural: they catch
 * reliable signs of catch-all files, misplaced prototype-method suites,
 * parser rejection assertions hidden behind dynamic code generation, suites
 * inside helpers/ or fixtures/ (which the test runner does not collect), and
 * helpers outside them (which it would run as test files).
 *
 * Usage:
 *   bun run scripts/check-test-structure.ts
 *   bun run scripts/check-test-structure.ts --verbose
 *   bun run scripts/check-test-structure.ts --self-test
 */

import { existsSync, readFileSync, readdirSync } from "node:fs";
import { basename, dirname, join, relative } from "node:path";
import { fileURLToPath } from "node:url";

const SCRIPT_DIRECTORY = dirname(fileURLToPath(import.meta.url));
const ROOT = join(SCRIPT_DIRECTORY, "..");
const TEST_ROOT = join(ROOT, "tests");
const VERBOSE = process.argv.includes("--verbose");

type AllowlistEntry = {
  reason: string;
};

type Finding = {
  file: string;
  line?: number;
  message: string;
};

const CATCH_ALL_NAME_PATTERN =
  /^(?:edge-cases|error-cases|methods|misc|prototype-methods|removed-methods|static-methods)\.js$/;

// These names describe multiple independently testable built-in operations.
// Keep the paths here after the files are split so recreating one fails CI.
const PROHIBITED_COMBINED_FILES = new Map<string, string>([
  [
    "tests/built-ins/Atomics/load-store-compare-exchange.js",
    "split Atomics.load, store, and compareExchange into their own files",
  ],
  [
    "tests/built-ins/Atomics/read-modify-write.js",
    "split each Atomics read-modify-write method into its own file",
  ],
  [
    "tests/built-ins/Atomics/wait-notify.js",
    "split Atomics.wait and Atomics.notify into their own files",
  ],
  [
    "tests/built-ins/BigInt/prototype-methods.js",
    "put each BigInt prototype method under BigInt/prototype/",
  ],
  [
    "tests/built-ins/Date/methods.js",
    "split Date static and prototype methods by operation",
  ],
  [
    "tests/built-ins/Intl/Locale/locale-info-methods.js",
    "split each Intl.Locale information method into its own file",
  ],
  [
    "tests/built-ins/Math/hyperbolic.js",
    "split each Math hyperbolic method into its own file",
  ],
  [
    "tests/built-ins/Math/logarithmic.js",
    "split each Math logarithmic method into its own file",
  ],
  [
    "tests/built-ins/Math/misc.js",
    "split each Math method into its own file",
  ],
  [
    "tests/built-ins/Math/rounding.js",
    "split each Math rounding method into its own file",
  ],
  [
    "tests/built-ins/Promise/error-cases.js",
    "co-locate each failure case with the Promise operation it exercises",
  ],
  [
    "tests/built-ins/Symbol/symbol.js",
    "split Symbol constructor, registry, and prototype behavior by operation",
  ],
  [
    "tests/built-ins/constructors/require-new.js",
    "co-locate the new-required contract with each constructor",
  ],
]);

// These files intentionally span methods because the shared cross-surface
// invariant is itself the behavior under test. Entries are exact and must
// remain present; stale entries fail the check.
const CROSS_SURFACE_CONTRACT_ALLOWLIST = new Map<string, AllowlistEntry>([
  [
    "tests/built-ins/URL/wpt-setters.js",
    {
      reason:
        "one generated web-platform-tests contract that every URL setter gives the attributes setters_tests.json expects, as WPT's url-setters.any.js checks it",
    },
  ],
  [
    "tests/built-ins/URL/wpt-urltestdata.js",
    {
      reason:
        "one generated web-platform-tests contract that the URL constructor gives every attribute and the origin urltestdata.json expects, as WPT's url-constructor.any.js and url-origin.any.js check it",
    },
  ],
  [
    "tests/built-ins/URL/wpt-idna.js",
    {
      reason:
        "one generated web-platform-tests IDNA contract that a host gets the same UTS #46 result through the URL constructor and the host and hostname setters, as WPT's toascii.window.js checks it",
    },
  ],
  [
    "tests/built-ins/Goccia/gc/native-memory/dictionary-shapes.js",
    {
      reason:
        "one memory-limit contract that dictionary shapes are freed with their objects, across wide objects, freeze and proxies",
    },
  ],
  [
    "tests/built-ins/Goccia/gc/native-memory/deletes.js",
    {
      reason:
        "one memory-limit contract that deleting properties costs memory in proportion to what it removes, across wide objects, objects used as caches and Object.prototype",
    },
  ],
  [
    "tests/built-ins/Goccia/gc/native-memory/index-keys.js",
    {
      reason:
        "one memory-limit contract that reading or serializing an array makes no permanent key per index, across join and JSON.stringify",
    },
  ],
  [
    "tests/built-ins/Goccia/gc/native-memory/regexp-patterns.js",
    {
      reason:
        "one memory-limit contract that a compiled RegExp pattern lives exactly as long as something uses it, across construction, compile() and string patterns",
    },
  ],
  [
    "tests/built-ins/Goccia/gc/native-memory/refusals.js",
    {
      reason:
        "one memory-limit contract that script-sized allocations are refused before they are made, across the builtins that make them",
    },
  ],
  [
    "tests/built-ins/Temporal/removed-methods.js",
    {
      reason:
        "one proposal-version absence contract spanning methods removed together",
    },
  ],
  [
    "tests/built-ins/Error/error-prototype-constructor.js",
    {
      reason:
        "one constructor-family invariant across Error and NativeError prototypes",
    },
  ],
  [
    "tests/built-ins/global-properties/annex-b-globals-absent.js",
    {
      reason:
        "one default-profile absence contract for escape and unescape, which compat-annex-b installs together",
    },
  ],
  [
    "tests/built-ins/ShadowRealm/annex-b-globals-absent.js",
    {
      reason:
        "one new-realm absence contract for escape and unescape, which compat-annex-b installs together",
    },
  ],
  [
    "tests/built-ins/ShadowRealm/annex-b/escape-unescape-in-new-realm.js",
    {
      reason:
        "one new-realm installation contract for escape and unescape under compat-annex-b",
    },
  ],
  [
    "tests/built-ins/Iterator/extensibility.js",
    {
      reason:
        "one contract that built-in iterators, generators and async generators are ordinary extensible objects that stay iterable once made non-extensible, across every iterator kind and preventExtensions, seal and freeze",
    },
  ],
  [
    "tests/built-ins/Iterator/next-not-callable.js",
    {
      reason:
        "one IteratorStep contract that stepping a user iterator whose next is not callable reports \"iterator.next is not a function\" (Headers with its Web IDL prefix), across the built-ins that step one and for await's async-from-sync wrapper",
    },
  ],
  [
    "tests/built-ins/Iterator/not-iterable.js",
    {
      reason:
        "one GetIterator contract that syntax and the built-ins taking an iterable report a value without a callable @@iterator with the catalogue's texts",
    },
  ],
  [
    "tests/built-ins/Iterator/return-not-callable.js",
    {
      reason:
        "one GetMethod contract that a user iterator's return that is not callable reports the catalogue's text, across syntax (for...of, for await, destructuring, yield*), a Set method, an iterator helper and an async iterator's disposal",
    },
  ],
  [
    "tests/built-ins/Date/prototype/receiver-branding.js",
    {
      reason:
        "one shared Date internal-slot receiver contract across registered prototype methods",
    },
  ],
  [
    "tests/built-ins/Generator/prototype/receiver-branding.js",
    {
      reason:
        "one [[GeneratorBrand]] receiver contract (GeneratorValidate) shared by Generator.prototype.next, return and throw",
    },
  ],
  [
    "tests/built-ins/Intl/Locale/prototype/receiver-branding.js",
    {
      reason:
        "one shared Intl.Locale internal-slot receiver contract across information methods",
    },
  ],
  [
    "tests/built-ins/WeakMap/prototype/absent-enumeration-apis.js",
    {
      reason:
        "one weak-collection non-enumerability contract spanning APIs absent together",
    },
  ],
  [
    "tests/built-ins/WeakSet/prototype/absent-enumeration-apis.js",
    {
      reason:
        "one weak-collection non-enumerability contract spanning APIs absent together",
    },
  ],
]);

// Dynamic rejection assertions are limited to the API contract and the two
// explicitly requested language early-error matrices. Other malformed source
// belongs in the CLI parser/lexer suites.
const DYNAMIC_REJECTION_ALLOWLIST = [
  {
    prefix: "tests/language/declaration-early-errors/lexical-declarations.js",
    reason: "#1951 requires a language-level matrix of declaration-scope errors and legal neighbours",
  },
  {
    prefix: "tests/language/declaration-early-errors/use-strict-parameters.js",
    reason: "#1952 requires a language-level matrix of directive/parameter early errors and legal neighbours",
  },
  {
    prefix: "tests/built-ins/Function/",
    reason: "the dynamic-code API itself is the operation under test",
  },
];

const toRepositoryPath = (path: string): string =>
  relative(ROOT, path).split("\\").join("/");

const escapeRegularExpression = (value: string): string =>
  value.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");

// The directories GocciaTestRunner's directory discovery never collects from
// (TEST_DISCOVERY_EXCLUDED_DIRECTORIES in source/app/GocciaTestRunner.dpr),
// and the extensions it collects. A committed node_modules tree is a
// module-resolution fixture whose files are third-party-shaped package
// sources: no rule here applies to it. helpers/ and fixtures/ hold the modules
// and data the tests beside them import or read, so a suite there would never
// run, and a module outside them runs as a test file of its own.
const EXCLUDED_DIRECTORY_NAMES = new Set(["node_modules"]);
const SUPPORT_DIRECTORY_NAMES = new Set(["helpers", "fixtures"]);
const SCRIPT_EXTENSIONS = [".js", ".jsx", ".ts", ".tsx", ".mjs", ".mts"];

type ScriptFile = { path: string; inSupportDirectory: boolean };

const walkScripts = (
  directory: string,
  inSupportDirectory: boolean,
  output: ScriptFile[],
): void => {
  for (const entry of readdirSync(directory, { withFileTypes: true })) {
    const path = join(directory, entry.name);
    if (entry.isDirectory()) {
      if (EXCLUDED_DIRECTORY_NAMES.has(entry.name)) continue;
      walkScripts(
        path,
        inSupportDirectory || SUPPORT_DIRECTORY_NAMES.has(entry.name),
        output,
      );
    } else if (SCRIPT_EXTENSIONS.some((extension) => entry.name.endsWith(extension))) {
      output.push({ path, inSupportDirectory });
    }
  }
};

// The source with the contents of comments and of string and template literals
// blanked to spaces, offsets and lines kept, so a word in one is not code. A
// quoted string ends at its line's end, so an unclosed quote (in a regular
// expression literal, or a fixture made to fail to parse) blanks one line at
// most.
const codeOnly = (text: string): string => {
  const out = text.split("");
  const blank = (index: number) => {
    if (out[index] !== "\n") out[index] = " ";
  };
  // the brace depths at which an open template's ${ ... } substitutions resume it
  const templates: number[] = [];
  let braces = 0;
  let index = 0;
  const skipTemplateText = (): void => {
    while (index < text.length) {
      const character = text[index];
      if (character === "\\") {
        blank(index);
        blank(index + 1);
        index += 2;
      } else if (character === "`") {
        index++;
        return;
      } else if (character === "$" && text[index + 1] === "{") {
        templates.push(braces);
        braces++;
        index += 2;
        return;
      } else {
        blank(index);
        index++;
      }
    }
  };
  while (index < text.length) {
    const character = text[index];
    const next = text[index + 1];
    if (character === "/" && next === "/") {
      while (index < text.length && text[index] !== "\n") blank(index++);
    } else if (character === "/" && next === "*") {
      const close = text.indexOf("*/", index + 2);
      const stop = close < 0 ? text.length : close + 2;
      while (index < stop) blank(index++);
    } else if (character === "'" || character === '"') {
      index++;
      while (index < text.length && text[index] !== character && text[index] !== "\n") {
        if (text[index] === "\\") blank(index++);
        blank(index++);
      }
      index++;
    } else if (character === "`") {
      index++;
      skipTemplateText();
    } else if (character === "{") {
      braces++;
      index++;
    } else if (character === "}") {
      braces--;
      index++;
      if (templates.length > 0 && templates[templates.length - 1] === braces) {
        templates.pop();
        skipTemplateText();
      }
    } else {
      index++;
    }
  }
  return out.join("");
};

// Whether the file registers a test: a call of describe, test or it, with any
// modifiers (test.runIf(...)(...), describe.each(...)(...), a tagged
// test.each`...`), also through a namespace or an alias imported from
// goccia:test or vitest. A method definition named like one (a snapshot
// serializer's test(value) { ... }) and a method call on another object
// (pattern.test(text)) are not.
const declaresTests = (text: string): boolean => {
  const code = codeOnly(text);
  const names = new Set(["describe", "test", "it"]);
  const namespaces: string[] = [];
  for (const match of text.matchAll(
    /import\s*(?:\*\s*as\s+([\w$]+)|\{([^}]*)\})\s*from\s*["'](?:goccia:test|vitest)["']/g,
  )) {
    if (match[1]) namespaces.push(match[1]);
    for (const specifier of (match[2] ?? "").split(",")) {
      const alias = /^\s*(describe|test|it)\s+as\s+([\w$]+)\s*$/.exec(specifier);
      if (alias) names.add(alias[2]);
    }
  }
  const owner = namespaces.length > 0
    ? `(?:(?:${namespaces.map(escapeRegularExpression).join("|")})\\s*\\.\\s*)?`
    : "";
  const call = new RegExp(
    `(?<![\\w$.])${owner}(?:${[...names].map(escapeRegularExpression).join("|")})` +
      "((?:\\s*\\.\\s*[\\w$]+)*)\\s*([(`])",
    "g",
  );
  for (const match of code.matchAll(call)) {
    if (match[2] === "`") {
      if (match[1]) return true; // a tagged table: test.each`...`
      continue;
    }
    let depth = 0;
    let index = (match.index ?? 0) + match[0].length - 1;
    for (; index < code.length; index++) {
      if (code[index] === "(") depth++;
      else if (code[index] === ")" && --depth === 0) break;
    }
    let after = index + 1;
    while (/\s/.test(code[after] ?? "")) after++;
    // `name(...) {` or `name(...): Type {` defines a method or function
    if (code[after] !== "{" && code[after] !== ":") return true;
  }
  return false;
};

const selfTest = (): number => {
  const cases: [string, boolean, string][] = [
    ["a suite", true, 'describe("x", () => {\n  test("y", () => {});\n});\n'],
    ["a title on the next line", true, 'test(\n  "x",\n  () => {},\n);\n'],
    ["a computed title", true, "for (const c of cases) {\n  test(c.id, () => {});\n}\n"],
    ["a conditional suite", true, 'describe.runIf(ok)("x", () => {});\n'],
    ["a table", true, 'test.each([[1], [2]])("x %d", (n) => {});\n'],
    ["a tagged table", true, "test.each`\n  a | b\n  ${1} | ${2}\n`(\"$a\", () => {});\n"],
    ["a namespace import", true, 'import * as testing from "goccia:test";\ntesting.test("x", () => {});\n'],
    ["an aliased import", true, 'import { test as check } from "goccia:test";\ncheck("x", () => {});\n'],
    ["a module", false, "export const answer = 42;\n"],
    ["a call in a string", false, 'export const expected = "test(example)";\n'],
    ["a call in a template", false, "export const expected = `describe(${name})`;\n"],
    ["a call in a comment", false, '// test("x", () => {})\n/* describe("y") */\nexport {};\n'],
    ["a method call", false, "export const matches = (s) => /a/.test(s);\n"],
    ["a serializer's methods", false, "export default {\n  test(value) {\n    return true;\n  },\n  serialize(value) {\n    return String(value);\n  },\n};\n"],
    ["a typed method", false, "class A {\n  describe(): string {\n    return \"a\";\n  }\n}\n"],
    ["a function declaration", false, "export function test(value) {\n  return value;\n}\n"],
    ["a file made not to parse", false, 'export const broken = "unterminated;\nexport const x = (;\n'],
  ];
  let failures = 0;
  for (const [name, expected, source] of cases) {
    if (declaresTests(source) !== expected) {
      failures++;
      console.error(`self-test: "${name}" should ${expected ? "" : "not "}count as declaring tests`);
    }
  }
  if (failures === 0) console.log(`self-test: ${cases.length} cases passed`);
  return failures === 0 ? 0 : 1;
};

const lineAt = (text: string, index: number): number =>
  text.slice(0, index).split("\n").length;

const findClosingParenthesis = (
  text: string,
  openingIndex: number,
): number | undefined => {
  let depth = 0;
  let quote: "'" | '"' | "`" | undefined;
  let lineComment = false;
  let blockComment = false;

  for (let index = openingIndex; index < text.length; index++) {
    const character = text[index];
    const next = text[index + 1];

    if (lineComment) {
      if (character === "\n") lineComment = false;
      continue;
    }
    if (blockComment) {
      if (character === "*" && next === "/") {
        blockComment = false;
        index++;
      }
      continue;
    }
    if (quote) {
      if (character === "\\") {
        index++;
      } else if (character === quote) {
        quote = undefined;
      }
      continue;
    }
    if (character === "/" && next === "/") {
      lineComment = true;
      index++;
      continue;
    }
    if (character === "/" && next === "*") {
      blockComment = true;
      index++;
      continue;
    }
    if (character === "'" || character === '"' || character === "`") {
      quote = character;
      continue;
    }
    if (character === "(") {
      depth++;
    } else if (character === ")") {
      depth--;
      if (depth === 0) return index;
    }
  }
  return undefined;
};

const findDynamicCodeCall = (text: string): number | undefined => {
  let quote: "'" | '"' | "`" | undefined;
  let lineComment = false;
  let blockComment = false;

  for (let index = 0; index < text.length; index++) {
    const character = text[index];
    const next = text[index + 1];

    if (lineComment) {
      if (character === "\n") lineComment = false;
      continue;
    }
    if (blockComment) {
      if (character === "*" && next === "/") {
        blockComment = false;
        index++;
      }
      continue;
    }
    if (quote) {
      if (character === "\\") {
        index++;
      } else if (character === quote) {
        quote = undefined;
      }
      continue;
    }
    if (character === "/" && next === "/") {
      lineComment = true;
      index++;
      continue;
    }
    if (character === "/" && next === "*") {
      blockComment = true;
      index++;
      continue;
    }
    if (character === "'" || character === '"' || character === "`") {
      quote = character;
      continue;
    }

    for (const name of ["Function", "eval"]) {
      if (!text.startsWith(name, index)) continue;
      const previous = text[index - 1];
      const afterName = text[index + name.length];
      if (
        (previous && /[\w$]/.test(previous)) ||
        (afterName && /[\w$]/.test(afterName))
      )
        continue;

      let parenthesisIndex = index + name.length;
      while (/\s/.test(text[parenthesisIndex] ?? ""))
        parenthesisIndex++;
      if (text[parenthesisIndex] === "(") return index;
    }
  }

  return undefined;
};

const dynamicRejectionLocations = (text: string): number[] => {
  const locations: number[] = [];
  const expectPattern = /\bexpect\s*\(/g;

  for (const match of text.matchAll(expectPattern)) {
    const openingIndex = (match.index ?? 0) + match[0].lastIndexOf("(");
    const closingIndex = findClosingParenthesis(text, openingIndex);
    if (closingIndex === undefined) continue;

    const matcher = text.slice(closingIndex + 1, closingIndex + 100);
    if (!/^\s*(?:\.rejects)?\.toThrow(?:Error)?\s*\(/.test(matcher))
      continue;

    const expectation = text.slice(openingIndex + 1, closingIndex);
    const dynamicCall = findDynamicCodeCall(expectation);
    if (dynamicCall !== undefined)
      locations.push(openingIndex + 1 + dynamicCall);
  }

  return locations;
};

const builtInNamesForFile = (file: string): string[] => {
  const prefix = "tests/built-ins/";
  if (!file.startsWith(prefix)) return [];

  const segments = file.slice(prefix.length).split("/");
  segments.pop();
  const prototypeIndex = segments.indexOf("prototype");
  const ownerSegments =
    prototypeIndex === -1 ? segments : segments.slice(0, prototypeIndex);

  return ownerSegments.map((_, index) =>
    ownerSegments.slice(0, index + 1).join("."),
  );
};

const findMisplacedPrototypeContract = (
  text: string,
  file: string,
): number | undefined => {
  const operationPatterns = builtInNamesForFile(file).map((name) => {
    const escapedName = escapeRegularExpression(name);
    return new RegExp(
      `\\b${escapedName}\\.prototype(?:` +
        `\\.[A-Za-z_$][\\w$]*|` +
        `\\[Symbol\\.[A-Za-z_$][\\w$]*\\]|` +
        `\\s+(?:has\\b|methods?\\b)` +
        `)`,
    );
  });
  if (operationPatterns.length === 0) return undefined;

  const titleAt = (openingIndex: number): string | undefined => {
    let index = openingIndex + 1;
    while (/\s/.test(text[index] ?? "")) index++;
    const quote = text[index];
    if (quote !== "'" && quote !== '"' && quote !== "`") return undefined;

    let title = "";
    for (index++; index < text.length; index++) {
      const character = text[index];
      if (character === "\\") {
        title += character + (text[index + 1] ?? "");
        index++;
      } else if (character === quote) {
        return title;
      } else if (character === "\n") {
        return undefined;
      } else {
        title += character;
      }
    }
    return undefined;
  };

  const locations: number[] = [];
  const declarationPattern = /\b(?:describe|test|it)(?:\.\w+)*/g;
  for (const match of text.matchAll(declarationPattern)) {
    let openingIndex = (match.index ?? 0) + match[0].length;
    while (/\s/.test(text[openingIndex] ?? "")) openingIndex++;
    if (text[openingIndex] !== "(") continue;

    let title = titleAt(openingIndex);
    if (title === undefined) {
      const closingIndex = findClosingParenthesis(text, openingIndex);
      if (closingIndex === undefined) continue;
      openingIndex = closingIndex + 1;
      while (/\s/.test(text[openingIndex] ?? "")) openingIndex++;
      if (text[openingIndex] !== "(") continue;
      title = titleAt(openingIndex);
    }

    if (
      title !== undefined &&
      operationPatterns.some((pattern) => pattern.test(title))
    )
      locations.push(match.index ?? 0);
  }

  const metadataPattern = /^description:\s*([^\r\n]*)/gm;
  for (const match of text.matchAll(metadataPattern)) {
    if (operationPatterns.some((pattern) => pattern.test(match[1])))
      locations.push(match.index ?? 0);
  }

  return locations.length > 0 ? Math.min(...locations) : undefined;
};

if (process.argv.includes("--self-test")) process.exit(selfTest());

const scripts: ScriptFile[] = [];
walkScripts(TEST_ROOT, false, scripts);
scripts.sort((a, b) => a.path.localeCompare(b.path));
const texts = new Map(scripts.map(({ path }) => [path, readFileSync(path, "utf8")]));
const files = scripts
  .filter(({ path }) => path.endsWith(".js"))
  .map(({ path }) => path);

const findings: Finding[] = [];
let allowlistedChecks = 0;
const presentCrossSurfaceContracts = new Set<string>();

for (const path of files) {
  const file = toRepositoryPath(path);
  const text = texts.get(path) ?? "";
  const crossSurfaceContract = CROSS_SURFACE_CONTRACT_ALLOWLIST.get(file);

  if (crossSurfaceContract) {
    presentCrossSurfaceContracts.add(file);
    allowlistedChecks++;
    if (VERBOSE)
      console.log(
        `allowlisted cross-surface contract: ${file} (${crossSurfaceContract.reason})`,
      );
  }

  if (CATCH_ALL_NAME_PATTERN.test(basename(path))) {
    if (!crossSurfaceContract) {
      findings.push({
        file,
        message:
          "catch-all filename; use one operation per file and co-locate its edge cases",
      });
    }
  }

  const prohibitedReason = PROHIBITED_COMBINED_FILES.get(file);
  if (prohibitedReason && !CATCH_ALL_NAME_PATTERN.test(basename(path))) {
    findings.push({ file, message: prohibitedReason });
  }

  if (
    file.startsWith("tests/built-ins/") &&
    !file.includes("/prototype/")
  ) {
    const declarationIndex = findMisplacedPrototypeContract(text, file);
    if (declarationIndex !== undefined) {
      if (!crossSurfaceContract) {
        findings.push({
          file,
          line: lineAt(text, declarationIndex),
          message:
            "prototype member contract must live in the built-in's prototype/ directory",
        });
      }
    }
  }

  const dynamicAllowlist = DYNAMIC_REJECTION_ALLOWLIST.find(({ prefix }) =>
    file.startsWith(prefix),
  );
  const rejectionLocations = dynamicRejectionLocations(text);
  if (dynamicAllowlist) {
    if (rejectionLocations.length > 0) {
      allowlistedChecks++;
      if (VERBOSE)
        console.log(
          `allowlisted dynamic rejection: ${file} (${dynamicAllowlist.reason})`,
        );
    }
  } else {
    for (const location of rejectionLocations) {
      findings.push({
        file,
        line: lineAt(text, location),
        message:
          "parser rejection via Function/eval belongs in scripts/test-cli-parser.ts or test-cli-lexer.ts",
      });
    }
  }
}

for (const { path, inSupportDirectory } of scripts) {
  const file = toRepositoryPath(path);
  const declares = declaresTests(texts.get(path) ?? "");
  if (inSupportDirectory && declares) {
    findings.push({
      file,
      message:
        "declares tests inside a helpers/ or fixtures/ directory, which GocciaTestRunner does not collect; move the suite out of it so it runs",
    });
  } else if (!inSupportDirectory && !declares) {
    findings.push({
      file,
      message:
        "declares no tests, yet GocciaTestRunner runs it as a test file; move a module the tests import into a helpers/ directory",
    });
  }
}

// Every prelude (source/engine/prelude) has a tripwire test that runs its built-ins with every replaceable
// intrinsic instrumented (tests/built-ins/prelude-intrinsics, docs/adding-built-in-types.md#captured-intrinsics):
// one named after it, one listed here as covering it, or a reason the test runner cannot run it.
const PRELUDE_DIRECTORY = join(ROOT, "source", "engine", "prelude");
const PRELUDE_TRIPWIRE_DIRECTORY = join(TEST_ROOT, "built-ins", "prelude-intrinsics");
const PRELUDE_TRIPWIRE_COVERED_BY = new Map<string, string>([
  ["datatree.js", "data-modules.js"],
  ["delimited.js", "data-modules.js"],
  ["json5.js", "data-modules.js"],
  ["jsonl.js", "data-modules.js"],
  ["semver.js", "data-modules.js"],
]);
const PRELUDE_TRIPWIRE_EXEMPT = new Map<string, AllowlistEntry>([
  ["microbench.js", { reason: "installed only by GocciaBenchmarkRunner" }],
  ["sandbox.js", { reason: "installed only in GocciaRunner's sandbox mode" }],
  ["test262host.js", { reason: "a test262 harness script, installed only by the test262 runner" }],
]);
for (const entry of readdirSync(PRELUDE_DIRECTORY)) {
  if (!entry.endsWith(".js")) continue;
  if (PRELUDE_TRIPWIRE_EXEMPT.has(entry)) {
    allowlistedChecks++;
    continue;
  }
  const test = PRELUDE_TRIPWIRE_COVERED_BY.get(entry) ?? entry;
  if (!existsSync(join(PRELUDE_TRIPWIRE_DIRECTORY, test))) {
    findings.push({
      file: toRepositoryPath(join(PRELUDE_TRIPWIRE_DIRECTORY, test)),
      message: `the ${entry} prelude has no tripwire test; add one that runs each of its built-ins under installTripwire()`,
    });
  }
}

for (const file of CROSS_SURFACE_CONTRACT_ALLOWLIST.keys()) {
  if (!presentCrossSurfaceContracts.has(file)) {
    findings.push({
      file,
      message:
        "stale cross-surface allowlist entry; remove it or restore the documented contract",
    });
  }
}

if (findings.length > 0) {
  console.error("JavaScript test-suite structure violations:\n");
  for (const finding of findings) {
    const location = finding.line
      ? `${finding.file}:${finding.line}`
      : finding.file;
    console.error(`  ${location}: ${finding.message}`);
  }
  console.error(
    "\nSee docs/testing.md. Add an allowlist entry only for a narrowly " +
      "justified single cross-surface contract, with its reason.",
  );
  process.exit(1);
}

console.log(
  `${scripts.length} script file(s) under tests/ placed; ` +
    `${files.length} JavaScript test file(s) checked; ` +
    `${allowlistedChecks} justified structural exception(s).`,
);
