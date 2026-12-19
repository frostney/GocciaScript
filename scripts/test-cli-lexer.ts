#!/usr/bin/env bun
/**
 * test-cli-lexer.ts
 *
 * Lexer-level CLI tests: lexical syntax errors and loader error envelopes.
 */

import { writeFileSync } from "fs";
import { join } from "path";
import { RUNNER } from "./test-cli/binaries";
import { assertSyntaxError, normalizeLineEndings, runLoaderJson } from "./test-cli/assertions";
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

// -- An invalid escape is reported at its backslash (#2935) ---------------------

console.log("Invalid escapes are reported at their backslash...");
{
  // An escape that is not valid in a string, an identifier or an untagged
  // template is a SyntaxError at the escape's backslash, on whichever line of
  // the literal the escape is.
  const CODE_POINT = "Invalid unicode code point";
  const UNICODE = "Invalid unicode escape";
  const UNTERMINATED = "Unterminated unicode escape";
  const HEX = "Invalid hex escape";
  const IDENTIFIER = "Invalid identifier escape";
  const TEMPLATE = "Invalid escape sequence in template literal";
  const LS = String.fromCharCode(0x2028);
  const H = "let y = 0;\n"; // so the literal under test starts on line 2
  const rows: [string, string, string, number, number][] = [
    ["a string's code point above U+10FFFF", 'let x = "\\u{110000}";\n', CODE_POINT, 1, 10],
    ["a string's \\x with letters", 'let x = "ab\\xZZ";\n', HEX, 1, 12],
    ["a string's \\u with two digits", 'let x = "ab\\u12";\n', UNICODE, 1, 12],
    ["a string's escape on the line after a line continuation", H + 'let x = "A\\\n\\u{110000}";\n', CODE_POINT, 3, 1],
    ["a string's escape after two line continuations", 'let x = "a\\\nb\\\nc\\xZZ";\n', HEX, 3, 2],
    ["a string's escape after a raw U+2028", 'let x = "a' + LS + '\\xZZ";\n', HEX, 2, 1],
    ["a single-quoted string's escape", "let x = 'ab\\u{110000}';\n", CODE_POINT, 1, 12],
    ["a string's \\u{ that no brace closes", 'let x = "\\u{12";\nlet y = 1;\n', UNTERMINATED, 1, 10],
    ["a string's empty \\u{}", 'let x = "\\u{}";\n', UNICODE, 1, 10],
    ["a string's \\x at the end of the input", 'let x = "\\x', HEX, 1, 10],
    ["a string's escape after a braced lead surrogate", 'let x = "\\u{D800}\\u{110000}";\n', CODE_POINT, 1, 18],
    ["an identifier's code point above U+10FFFF", "let a\\u{110000} = 1;\n", CODE_POINT, 1, 6],
    ["an identifier's escape on a later line", H + "let a\\u{110000} = 1;\n", CODE_POINT, 2, 6],
    ["an identifier's escape for a digit at its start", "let \\u{31}a = 1;\n", IDENTIFIER, 1, 5],
    ["an identifier's escape for a space", "let a\\u{20} = 1;\n", IDENTIFIER, 1, 6],
    ["an identifier's \\u{ that no brace closes", "let \\u{12 = 1;\n", UNTERMINATED, 1, 5],
    ["a private name's code point above U+10FFFF", "class A { #\\u{110000} = 1; }\n", CODE_POINT, 1, 12],
    ["a private name's escape for a space", "class A { #a\\u{20} = 1; }\n", IDENTIFIER, 1, 13],
    ["a template's \\x with letters", "let x = `ab\\xZZ`;\n", TEMPLATE, 1, 12],
    ["a template's escape on its second line", H + "let x = `A\n\\u{110000}`;\n", TEMPLATE, 3, 1],
    ["a template's escape after a line continuation", "let x = `A\\\n  \\xZZ`;\n", TEMPLATE, 2, 3],
    ["a template's escape after CR LF", "let x = `a\r\n\\xZZ`;\n", TEMPLATE, 2, 1],
    ["a template's escape after a raw U+2028", "let x = `a" + LS + "\\xZZ`;\n", TEMPLATE, 2, 1],
    ["an escape in a template's middle part", "let x = `a${1}b\\xZZ${2}c`;\n", TEMPLATE, 1, 16],
    ["an escape on the second line of a template's last part", H + "let t = `a${1}\n\\u{110000}`;\n", TEMPLATE, 3, 1],
    ["an escape in a nested template", "let x = `a${`b\n\\xZZ`}c`;\n", TEMPLATE, 2, 1],
    ["an escape in an untagged template inside a tagged one", "let t = (s) => s;\nlet x = t`a${`b\\xZZ`}c`;\n",
      TEMPLATE, 2, 16],
    ["a template's \\0 before a digit", "let x = `ab\\01`;\n", TEMPLATE, 1, 12],
    ["a template's legacy octal escape", "let x = `ab\\1`;\n", TEMPLATE, 1, 12],
    ["a template's \\8", "let x = `ab\\8`;\n", TEMPLATE, 1, 12],
    ["a template's \\u{ that no brace closes", "let x = `ab\\u{12`;\n", TEMPLATE, 1, 12],
    ["the first of two invalid escapes in a template", "let x = `\\xZZ\\u{110000}`;\n", TEMPLATE, 1, 10],
    ["an invalid escape after a valid one in a template", "let x = `\\n\\xZZ`;\n", TEMPLATE, 1, 12],
  ];
  for (const [desc, source, message, line, column] of rows)
    assertSyntaxError(source, `SyntaxError at ${desc}`, [], { messageIncludes: message, line, column });

  // The caret under the displayed source line is at the escape too.
  const carets: [string, string, string][] = [
    ["a string's escape after a line continuation", H + 'let x = "A\\\n\\u{110000}";\n', '   3 | \\u{110000}";\n     | ^\n'],
    ["a template's escape on its second line", H + "let x = `A\n\\u{110000}`;\n", "   3 | \\u{110000}`;\n     | ^\n"],
  ];
  for (const [desc, source, expected] of carets) {
    const shown = Bun.spawnSync([RUNNER], { stdin: new TextEncoder().encode(source), stdout: "pipe", stderr: "pipe" });
    const out = normalizeLineEndings(shown.stdout.toString() + shown.stderr.toString());
    if (shown.exitCode !== 1 || !out.includes(expected))
      throw new Error(`The caret at ${desc} should be under its backslash, got:\n${out}`);
  }

  // A string in a type annotation, and literals in source the JSX transformer
  // rewrote, whose positions the source map translates back.
  const tmp = mkdtemp("goccia-lexer-escapes-");
  try {
    const files: [string, string, string, string, number, number][] = [
      ["a string in a type annotation", "annotation.ts", 'let x: "ab\\xZZ" = "a";\n', HEX, 1, 11],
      ["a string inside a JSX element", "string.jsx", 'const a = <div>\n  {"ab\\xZZ"}\n</div>;\n', HEX, 2, 7],
      ["a template inside a JSX element", "template.jsx", "const a = <div>\n  {`a\n\\xZZ`}\n</div>;\n", TEMPLATE, 3, 1],
    ];
    for (const [desc, name, source, message, line, column] of files) {
      const file = join(tmp, name);
      writeFileSync(file, source);
      assertSyntaxError("", `SyntaxError at ${desc}`, [file], { messageIncludes: message, line, column });
    }
  } finally {
    clean(tmp);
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

console.log("\nAll test-cli-lexer.ts tests passed.");
