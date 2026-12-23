#!/usr/bin/env bun
/**
 * test-cli-lexer.ts
 *
 * Lexer-level CLI tests: lexical syntax errors and loader error envelopes.
 */

import { assertSyntaxError, runLoaderJson, sourceInputs } from "./test-cli/assertions";
import { clean, mkdtemp } from "./test-cli/tmpdir";

// -- Numeric separator rejection (9 cases) --------------------------------------

console.log("Numeric separator rejection...");
{
  const cases: [string, string][] = [
    ["1_000_", "trailing underscore"],
    ["0x_FF", "leading underscore after 0x"],
    ["0b_10", "leading underscore after 0b"],
    ["0o_77", "leading underscore after 0o"],
    ["1__000", "consecutive underscores"],
    ["0_1", "underscore after leading 0"],
    ["1._0", "underscore after decimal point"],
    ["1_.0", "underscore before decimal point"],
    ["1e_10", "underscore after exponent"],
  ];

  for (const [literal, desc] of cases) {
    assertSyntaxError(`${literal};\n`, `Numeric separator "${literal}" (${desc})`);
  }
}

// -- String literal line terminator rejection (LF, CR) ----------------------------

console.log("String line terminator rejection...");
{
  const cases: [string, string][] = [
    ['"hello\nworld"', "LF in double-quoted string"],
    ["'hello\nworld'", "LF in single-quoted string"],
    ['"hello\rworld"', "CR in double-quoted string"],
    ["'hello\rworld'", "CR in single-quoted string"],
    ['"hello\r\nworld"', "CRLF in double-quoted string"],
    ["'hello\r\nworld'", "CRLF in single-quoted string"],
  ];

  for (const [source, desc] of cases) {
    assertSyntaxError(source + ";\n", `String "${desc}"`);
  }
}

// -- LS/PS allowed in string literals (ES2019 proposal-json-superset) -------------

console.log("String allows LS/PS (ES2019)...");
{
  const ls = " ";
  const ps = " ";
  const cases: [string, string][] = [
    [`"hello${ls}world"`, "LS in double-quoted string"],
    [`'hello${ps}world'`, "PS in single-quoted string"],
  ];

  for (const [source, desc] of cases) {
    const { exitCode, stderr } = runLoaderJson(source + ";\n");
    if (exitCode !== 0) {
      throw new Error(`String "${desc}" should succeed, but failed: ${stderr.trim()}`);
    }
  }
}

// -- Line continuation still valid ------------------------------------------------

console.log("String line continuation...");
{
  const { exitCode, json } = runLoaderJson('"hello\\\nworld";\n', ["--print", "--compat-asi"]);
  if (exitCode !== 0) {
    throw new Error(`Line continuation should succeed, but failed`);
  }
  const result = json.files?.[0]?.result;
  if (result !== "helloworld") {
    throw new Error(`Line continuation should produce "helloworld", got ${JSON.stringify(result)}`);
  }
}

// -- Large padded braced Unicode escapes ----------------------------------------

console.log("String braced Unicode escapes with large padding...");
{
  const padding = "0".repeat(65536);
  const cases: [string, string][] = [
    [`"\\u{${padding}1234}".charCodeAt(0);\n`, "string literal"],
  ];

  for (const [source, desc] of cases) {
    const { exitCode, json, stderr } = runLoaderJson(source, ["--print"], { timeout: 10000 });
    if (exitCode !== 0) {
      throw new Error(`Large padded ${desc} escape should succeed, but failed: ${stderr.trim()}`);
    }
    const result = json.files?.[0]?.result;
    if (result !== 0x1234) {
      throw new Error(`Large padded ${desc} escape should produce 0x1234, got ${JSON.stringify(result)}`);
    }
  }
}

// -- Lexer errors surface as SyntaxError (#626) ---------------------------------

console.log("Lexer errors are SyntaxError...");
{
  const cases: [string, string][] = [
    ["'unterminated", "unterminated single-quoted string"],
    ['"unterminated', "unterminated double-quoted string"],
    ["`unterminated", "unterminated template literal"],
    ["'\\xZZ'", "invalid hex escape"],
    ["'\\u{ZZZZ}'", "invalid unicode escape"],
  ];

  for (const [source, desc] of cases) {
    assertSyntaxError(source + "\n", `Lexer error "${desc}"`);
  }
}

// -- Template literal lexer/parser errors surface as SyntaxError -----------------

console.log("Template literal errors are SyntaxError...");
{
  const cases: [string, string][] = [
    ["`head ${1", "missing close brace after interpolation expression"],
    ["`head ${1} tail", "unterminated template continuation"],
    ["`head ${} tail`", "empty interpolation expression"],
    ["`head ${/unterminated} tail`", "unterminated regex inside interpolation"],
    ["`head ${`inner ${1}`", "unterminated outer template after nested template"],
  ];

  for (const [source, desc] of cases) {
    assertSyntaxError(source + "\n", `Template literal error "${desc}"`);
  }
}

// -- HTML-like comments (ES2026 B.1.1, ADR 0222) ----------------------------------

console.log("HTML-like comments...");
{
  // Read in Script code under --compat-annex-b: an explicit Script and a
  // detected one alike.
  const scriptCases: [string, string[], string][] = [
    ["const a = 1; <!-- a comment\na;\n", ["--source-type=script"], "<!-- in an explicit Script"],
    ["const a = 2;\n--> a comment\na;\n", ["--source-type=script"], "--> in an explicit Script"],
    ["const a = 3; <!-- a comment\na;\n", [], "<!-- in a detected Script"],
    ["/* a\n*/ --> a comment\n4;\n", [], "--> after a multi-line comment in a detected Script"],
  ];
  const expected = [1, 2, 3, 4];
  scriptCases.forEach(([source, args, desc], i) => {
    const { exitCode, json, stderr } = runLoaderJson(source, ["--print", "--compat-annex-b", ...args]);
    if (exitCode !== 0) throw new Error(`HTML-like comment ${desc} should succeed, but failed: ${stderr.trim()}`);
    const result = json.files?.[0]?.result;
    if (result !== expected[i])
      throw new Error(`HTML-like comment ${desc} should produce ${expected[i]}, got ${JSON.stringify(result)}`);
  });

  // Without the flag no Script reads them; a Module never does (B.1.1 leaves
  // out the Module goal). A detected entry that settles on Module is parsed
  // again without them, so --> at the start of a line is a SyntaxError there.
  // Each source has its --> on line 2, where the error is reported.
  const rejected: [string, string[], string][] = [
    ["const a = 1;\n--> a comment\n", ["--source-type=script"], "--> in a Script without --compat-annex-b"],
    ["const a = 1;\n--> a comment\n", [], "--> in a detected Script without --compat-annex-b"],
    ["const a = 1;\n--> a comment\n", ["--source-type=module", "--compat-annex-b"], "--> in a Module under --compat-annex-b"],
    ["const a = 1;\n--> a comment\nexport {};\n", ["--compat-annex-b"], "--> in a detected Module under --compat-annex-b"],
    ["const a = 1;\n--> a comment\nexport {};\n", ["--compat-annex-b", "--compat-non-strict-mode"], "--> in a detected Module under --compat-annex-b and --compat-non-strict-mode"],
  ];
  for (const [source, args, desc] of rejected) {
    assertSyntaxError(source, `HTML-like comment ${desc}`, args, { line: 2 });
  }

  // A detected entry whose Script reading fails after <!-- is read again as a
  // Module, where `b <!--b` is `b < !--b`, and runs as one when that reading
  // parses and has module syntax (ADR 0227).
  const fallback = runLoaderJson("let b = 1;\nif (b <!--b) {}\nexport {};\nb;\n", ["--print", "--compat-annex-b"]);
  if (fallback.exitCode !== 0)
    throw new Error(`a Module reading after a failed Script reading should run, but failed: ${fallback.stderr.trim()}`);
  if (fallback.json.files?.[0]?.result !== 0)
    throw new Error(`a Module reading should read <!-- as operators, got ${JSON.stringify(fallback.json.files?.[0]?.result)}`);
  // Otherwise the Script reading's error stands: the source is invalid as a
  // Module too (whose error would be on line 1), or has no module syntax.
  assertSyntaxError("<!-- a comment\nif (1 {}\nexport {};\n", "HTML-like comment in an entry invalid either way",
    ["--compat-annex-b"], { line: 2, messageIncludes: "after if condition" });
  assertSyntaxError("let b = 1;\nif (b <!--b) {}\n", "HTML-like comment failing a Script reading with no module syntax",
    ["--compat-annex-b"], { messageIncludes: "after if condition" });
}

// -- A # without a name right after it (#2691) -----------------------------------

console.log("A # without a name right after it...");
{
  // ES2026 §12.7: PrivateIdentifier is one token, so nothing may stand between
  // the # and its name.
  const between: [string, string][] = [
    [" ", "a space"],
    ["\u00a0", "a no-break space"],
    ["\ufeff", "a byte order mark"],
    ["\u2028", "a line separator"],
    ["/**/", "a comment"],
  ];
  for (const [text, desc] of between) {
    for (const name of ["in", "value"]) {
      assertSyntaxError(`class C { #${text}${name}; }\n`, `${desc} before the declared name ${name}`,
        [], { messageIncludes: "Unexpected character: #" });
      assertSyntaxError(`class C { #${name}; m() { return this.#${text}${name}; } }\n`,
        `${desc} before the read name ${name}`, [], { messageIncludes: "Unexpected character: #" });
    }
  }
  for (const [source, desc] of [
    ["class C { #'in'; }\n", "a string after #"],
    ["class C { #1; }\n", "a number after #"],
    ["class C { #\\x69n; }\n", "a hexadecimal escape after #"],
  ])
    assertSyntaxError(source, desc, [], { messageIncludes: "Unexpected character: #" });
}

// -- A character outside the Basic Multilingual Plane named whole ------------------

console.log("A character outside the Basic Multilingual Plane named whole...");
{
  // A regular expression literal's modifier flag names the whole character,
  // not the first of its two UTF-16 code units, on standard input and from a
  // .js or .ts file; a two- and a three-byte character keep their names. The
  // column counts code units, so a character in the string before the second
  // literal moves it by its length in code units.
  const characters: [string, string][] = [
    ["\u00a9", "a two-byte modifier flag"],
    ["\u2603", "a three-byte modifier flag"],
    ["\u{1F600}", "a modifier flag outside the Basic Multilingual Plane"],
  ];
  const tmp = mkdtemp("goccia-lexer-astral-");
  try {
    for (const [character, desc] of characters) {
      const message = `Invalid regular expression: /(?i${character}:a)/: Invalid regular expression: '${character}' is not a valid modifier flag`;
      for (const { where, stdin, args } of sourceInputs(tmp, `const r = /(?i${character}:a)/;\n`))
        assertSyntaxError(stdin, `${desc} (${where})`, args, { message, line: 1, column: 11 });
      for (const { where, stdin, args } of sourceInputs(tmp, `const s = "${character}", r = /(?i${character}:a)/;\n`))
        assertSyntaxError(stdin, `${desc} after one in a string (${where})`, args,
          { message, line: 1, column: 19 + character.length });
    }
  } finally {
    clean(tmp);
  }
}

console.log("\nAll test-cli-lexer.ts tests passed.");
