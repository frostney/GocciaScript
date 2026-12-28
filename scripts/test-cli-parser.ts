#!/usr/bin/env bun
/**
 * test-cli-parser.ts
 *
 * Parser-level CLI tests: error display (caret, suggestions, JSON fields).
 */

import { realpathSync, writeFileSync } from "fs";
import { join, resolve } from "path";
import { RUNNER, TESTRUNNER } from "./test-cli/binaries";
import { assertSyntaxError, containsLine, normalizeLineEndings, runLoaderJson, runLoaderText, sourceInputs } from "./test-cli/assertions";
import { clean, mkdtemp } from "./test-cli/tmpdir";
import { $, spawnSync } from "./test-cli/spawn";
import { expectGrowsLinearly, parseWork, type NestedText } from "./test-cli/growth";

// How a failure names the flags a source ran with.
const mode = (flags: string[]) => flags.join(" ") || "no flags";

/**
 * Asserts that `source` is the SyntaxError `expected` under `flags`, on
 * standard input and, when `dir` is given, also as the files `case.js` and
 * `case.ts` that {@link sourceInputs} writes into it.
 */
const refused = (
  desc: string,
  source: string,
  flags: string[],
  expected: { message: string; line: number; column: number },
  dir?: string,
) => {
  const inputs = dir == null ? [{ where: "stdin", stdin: source, args: [] as string[] }] : sourceInputs(dir, source);
  for (const { where, stdin, args } of inputs)
    assertSyntaxError(stdin, `${desc}: ${JSON.stringify(source)} (${where}, ${mode(flags)})`, [...flags, ...args], expected);
};

// -- Error display (SyntaxError with caret and suggestion) ----------------------

console.log("Error display (SyntaxError with caret and suggestion)...");
{
  const res = await $`printf '%s\n' 'const x = 1' 'const y = x +' | ${RUNNER} 2>&1`.nothrow();
  const out = res.text();
  if (res.exitCode === 0) throw new Error("Expected syntax error exit code");
  if (!out.includes("SyntaxError")) throw new Error(`Expected SyntaxError, got: ${out}`);
  if (!out.includes("^")) throw new Error(`Expected caret in error display, got: ${out}`);
  const lower = out.toLowerCase();
  if (!lower.includes("suggest") && !lower.includes("expect") && !lower.includes("unexpected")) {
    throw new Error(`Expected suggestion/expectation hint in error display`);
  }
}

// -- Error display (JSON error output with line/column) -------------------------

console.log("Error display (JSON error output)...");
{
  const { exitCode, json } = runLoaderJson("const x = ;\n");
  if (exitCode !== 1) throw new Error(`Syntax error exit code should be 1, got ${exitCode}`);
  if (json.ok !== false) throw new Error(`JSON error ok should be false`);
  if (json.error?.type !== "SyntaxError") throw new Error(`Expected SyntaxError, got ${json.error?.type}`);
  if (typeof json.error?.line !== "number") throw new Error(`JSON error should include numeric line, got ${json.error?.line}`);
  if (typeof json.error?.column !== "number") throw new Error(`JSON error should include numeric column, got ${json.error?.column}`);
}

// -- Malformed optional private field access ------------------------------------

console.log("Malformed optional private field access...");
{
  const source = "class Box { #value = 1; read(obj) { return obj?.#; } }\n";
  assertSyntaxError(source, "optional private access without name");
}

// -- Malformed literal class accessors ------------------------------------------

console.log("Malformed literal class accessors...");
{
  for (const [source, desc] of [
    ['class C { get "dash-key" = 1; }\n', "string-named getter field"],
    ["class C { get 1 = 1; }\n", "numeric-named getter field"],
    ["class C { get class = 1; }\n", "keyword-named getter field"],
    ['class C { set "dash-key" = 1; }\n', "string-named setter field"],
    ["class C { set 1; }\n", "numeric-named setter declaration"],
    ["class C { set class = 1; }\n", "keyword-named setter field"],
  ] as const) {
    assertSyntaxError(source, desc);
  }
}

// -- Accessor properties are invalid destructuring assignment targets -----------

console.log("Accessor properties are invalid destructuring assignment targets...");
{
  for (const [source, desc] of [
    ["let obj = {}; ({ get x() { return 1; } } = obj);\n", "getter destructuring target"],
    ["let obj = {}; ({ set x(value) {} } = obj);\n", "setter destructuring target"],
    ["let obj = {}; ({ get ['x']() { return 1; } } = obj);\n", "computed getter destructuring target"],
    ["let obj = {}; ({ set ['x'](value) {} } = obj);\n", "computed setter destructuring target"],
  ] as const) {
    assertSyntaxError(source, desc);
  }
}

// -- Function parameter-list early errors ---------------------------------------

console.log("Function parameter-list early errors...");
{
  const cases = [
    {
      desc: "async function parameter default containing await",
      source: "async function f(a = await 1) {}\n",
      args: ["--compat-function"],
    },
    {
      desc: "async arrow parameter default containing await",
      source: "const f = async (a = await 1) => a;\n",
      args: [],
    },
    {
      desc: "async function parameter binding named await",
      source: "async function f(await) {}\n",
      args: ["--compat-function"],
    },
    {
      desc: "async arrow rest binding named await",
      source: "const f = async (...await) => {};\n",
      args: [],
    },
    {
      desc: "generator function rest binding named yield",
      source: "function* g(...yield) {}\n",
      args: ["--compat-function"],
    },
    {
      desc: "arrow duplicate parameter names",
      source: "const f = (a, a) => a;\n",
      args: [],
    },
    {
      desc: "object method duplicate parameter names",
      source: "const obj = { m(a, a) {} };\n",
      args: [],
    },
    {
      desc: "class method duplicate parameter names",
      source: "class C { m(a, a) {} }\n",
      args: [],
    },
    {
      desc: "function duplicate binding with rest parameter",
      source: "function f(a, ...a) {}\n",
      args: ["--compat-function"],
    },
    {
      desc: "function duplicate binding with default parameter",
      source: "function f(a = 0, a) {}\n",
      args: ["--compat-function"],
    },
  ] as const;

  for (const { desc, source, args } of cases) {
    assertSyntaxError(source, desc, [...args]);
  }

  // A duplicate far from the name it repeats, in a list of thousands.
  const names = Array.from({ length: 5000 }, (_, i) => `a${i}`).join(", ");
  const longCases = [
    { desc: "long arrow list repeating its first name last", source: `const f = (${names}, a0) => 0;\n`, args: [] },
    { desc: "long object method list repeating a name", source: `const o = { m(${names}, a4999) {} };\n`, args: [] },
    { desc: "long class method list repeating a name", source: `class C { m(a0, ${names}) {} }\n`, args: [] },
    { desc: "long function list repeating a name", source: `function f(${names}, a2500) {}\n`, args: ["--compat-function"] },
    { desc: "long list whose pattern repeats a name", source: `const f = (${names}, { x: [a4999] }) => 0;\n`, args: [] },
    { desc: "long object pattern parameter repeating a name", source: `const f = ({ ${names} }, a0) => 0;\n`, args: [] },
    {
      desc: "long non-simple non-strict function list repeating a name",
      source: `function f(${names}, a0 = 1) {}\n`,
      args: ["--compat-function", "--compat-non-strict-mode"],
    },
    {
      desc: "long non-strict function list repeating a name under use strict",
      source: `function f(${names}, a0) { "use strict"; }\n`,
      args: ["--compat-function", "--compat-non-strict-mode"],
    },
    { desc: "long async arrow list repeating a name", source: `const f = async (${names}, a1) => 0;\n`, args: [] },
    {
      desc: "long non-strict function list repeating a name in a rest parameter",
      source: `function f(${names}, ...a0) {}\n`,
      args: ["--compat-function", "--compat-non-strict-mode"],
    },
    {
      desc: "long non-strict function list repeating a name in a pattern",
      source: `function f(${names}, [a4999]) {}\n`,
      args: ["--compat-function", "--compat-non-strict-mode"],
    },
    {
      desc: "long non-strict function pattern repeating a name inside it",
      source: `function f({ x: a0, y: [${names}] }) {}\n`,
      args: ["--compat-function", "--compat-non-strict-mode"],
    },
  ] as const;

  for (const { desc, source, args } of longCases) {
    assertSyntaxError(source, desc, [...args], { messageIncludes: "Duplicate parameter name" });
  }

  // Lists without a repeated name are accepted in every form.
  for (const [source, args] of [
    [`const f = (${names}) => 0;\n`, []],
    [`class C { m(${names}, ...rest) {} }\n`, []],
    [`function f({ ${names} }, [b0], b1 = 1) {}\n`, ["--compat-function"]],
    [`function f(${names}, a0) { return a0; }\n`, ["--compat-function", "--compat-non-strict-mode"]],
  ] as const) {
    const { exitCode, json } = runLoaderJson(source, [...args]);
    if (exitCode !== 0 || json.ok !== true)
      throw new Error(`A long parameter list should be accepted, got exit ${exitCode}: ${JSON.stringify(json.error)}`);
  }
}

console.log("Names a long pattern binds are checked against later declarations...");
{
  const names = Array.from({ length: 5000 }, (_, i) => `b${i}`).join(", ");
  const cases = [
    {
      desc: "top-level const naming a pattern's last binding again",
      source: `const { ${names} } = {};\nconst b4999 = 1;\n`,
      args: [],
      message: "has already been declared",
    },
    {
      desc: "top-level let naming a pattern's first binding again",
      source: `let [${names}] = [];\nlet b0;\n`,
      args: [],
      message: "has already been declared",
    },
    {
      desc: "static block let naming a pattern's binding again",
      source: `class C { static { const { ${names} } = {}; let b4999; } }\n`,
      args: [],
      message: "has already been declared",
    },
    {
      desc: "for statement let naming a pattern's binding again",
      source: `for (let { ${names} } = {}, b0 = 1; false; ) {}\n`,
      args: ["--compat-traditional-for-loop"],
      message: "Duplicate lexical binding",
    },
  ] as const;

  for (const { desc, source, args, message } of cases) {
    assertSyntaxError(source, desc, [...args], { messageIncludes: message });
  }
}

console.log("Strict mode code rejects static as a pattern or for-head binding...");
{
  const cases = [
    { desc: "static as an array-pattern element", source: "const [static] = [1];\n" },
    { desc: "static as a rest element", source: "const [...static] = [1];\n" },
    { desc: "static as an object-pattern target", source: "const { a: static } = { a: 1 };\n" },
    { desc: "static as a for...of binding", source: "for (const static of [1]) {}\n" },
  ] as const;

  for (const { desc, source } of cases) {
    assertSyntaxError(source, desc, [], {
      messageIncludes: "must not bind reserved word 'static'",
    });
  }
}

console.log("Match patterns preserve binding early errors...");
for (const pattern of [
  "{ a: const x, b: const x }",
  "{ a: const x } or { b: const y }",
  "{ a: const x } or { b: let x }",
  "not { a: const x }",
  "{ a: const café, b: const café }",
]) {
  assertSyntaxError(`const f = (value) => value is ${pattern};\n`,
    `match pattern ${pattern}`);
}

// -- Migrated language early-error coverage ------------------------------------

console.log("Language early errors use the CLI parser...");
{
  const cases = [
    {
      desc: "await without an operand in an async arrow body",
      source: "const fn = async () => { await; };\n",
      args: [],
    },
    {
      desc: "await in an async function expression parameter default",
      source: "const fn = async function(value = await 1) {};\n",
      args: ["--compat-function"],
    },
    {
      desc: "await in an async object method parameter default",
      source: "const value = { async method(value = await 1) {} };\n",
      args: [],
    },
    {
      desc: "await in an async class method parameter default",
      source: "class Value { async method(value = await 1) {} }\n",
      args: [],
    },
    {
      desc: "reserved word used as an object-pattern binding",
      source: "const { if } = { if: 1 };\n",
      args: [],
    },
    {
      desc: "unicode escape with an invalid identifier-start character",
      source: "const \\u0031 = 7;\n",
      args: [],
    },
    {
      desc: "escaped reserved word in a declaration binding",
      source: "const \\u0069f = 7;\n",
      args: [],
    },
    {
      desc: "escaped reserved word in an identifier reference",
      source: "const read = () => \\u0069f;\n",
      args: [],
    },
    {
      desc: "escaped reserved word in an arrow parameter",
      source: "const read = (\\u0069f) => 1;\n",
      args: [],
    },
    {
      desc: "escaped reserved word in a class binding",
      source: "class \\u0069f {}\n",
      args: [],
    },
    {
      desc: "escaped new in new.target",
      source: "const read = () => n\\u0065w.target;\n",
      args: [],
    },
    {
      desc: "escaped target in new.target",
      source: "const read = function() { return new.\\u0074arget; };\n",
      args: ["--compat-function"],
    },
    {
      desc: "escaped of in for-of",
      source: "for (let value o\\u0066 [1]) {}\n",
      args: [],
    },
    {
      desc: "escaped in in for-in",
      source: "for (let value i\\u006e [1]) {}\n",
      args: ["--compat-for-in-loop"],
    },
    {
      desc: "escaped get in an object accessor",
      source: "const value = ({ g\\u0065t property() { return 1; } });\n",
      args: [],
    },
    {
      desc: "escaped reserved word in a function-expression binding",
      source: "const value = function \\u0069f() {};\n",
      args: ["--compat-function"],
    },
    {
      desc: "escaped reserved word in a generator-expression binding",
      source: "const value = function* \\u0069f() {};\n",
      args: ["--compat-function"],
    },
    {
      desc: "escaped reserved word in a class-expression binding",
      source: "const value = class \\u0069f {};\n",
      args: [],
    },
    {
      desc: "unicode escape with an invalid identifier-continuation character",
      source: "const a\\u0020 = 7;\n",
      args: [],
    },
    {
      desc: "unicode escape with an invalid property identifier character",
      source: "const value = { a: 1 }; value.\\u0020;\n",
      args: [],
    },
    {
      desc: "continue to a non-iteration label",
      source: "block: { continue block; }\n",
      args: ["--compat-label"],
    },
    {
      desc: "unlabeled break in a labeled block outside a loop or switch",
      source: "block: { break; }\n",
      args: ["--compat-label"],
    },
    {
      desc: "label targeting a lexical declaration",
      source: "label: let value = 1;\n",
      args: ["--compat-label", "--compat-non-strict-mode"],
    },
    {
      desc: "label targeting a class declaration",
      source: "label: class Value {}\n",
      args: ["--compat-label", "--compat-non-strict-mode"],
    },
    {
      desc: "strict let label",
      source: '"use strict"; let: {}\n',
      args: ["--compat-label", "--compat-non-strict-mode"],
    },
    {
      desc: "strict static label",
      source: '"use strict"; static: {}\n',
      args: ["--compat-label", "--compat-non-strict-mode"],
    },
    {
      desc: "let label in default strict code",
      source: "let: {}\n",
      args: ["--compat-label"],
    },
    {
      desc: "enum label in sloppy code",
      source: "enum: {}\n",
      args: ["--compat-label", "--compat-non-strict-mode"],
    },
    {
      desc: "escaped enum label in sloppy code",
      source: "en\\u0075m: {}\n",
      args: ["--compat-label", "--compat-non-strict-mode"],
    },
    {
      desc: "escaped let label in strict code",
      source: '"use strict"; l\\u0065t: {}\n',
      args: ["--compat-label", "--compat-non-strict-mode"],
    },
    {
      desc: "break crossing an arrow-function boundary",
      source: "outer: while (true) { const fn = () => { break outer; }; }\n",
      args: ["--compat-label", "--compat-while-loops"],
    },
    {
      desc: "same-line labeled lexical binding pattern",
      source: "label: let [value] = [1];\n",
      args: ["--compat-label", "--compat-non-strict-mode"],
    },
    {
      desc: "newline before a labeled lexical binding pattern",
      source: "if (false) { label: let\n[value] = [1]; }\n",
      args: ["--compat-label", "--compat-non-strict-mode", "--compat-asi"],
    },
    {
      desc: "strict let identifier expression",
      source: '"use strict"; let + 1;\n',
      args: ["--compat-non-strict-mode"],
    },
    {
      desc: "strict labeled let identifier expression",
      source: '"use strict"; if (false) { label: let\nvalue = 1; }\n',
      args: ["--compat-label", "--compat-non-strict-mode", "--compat-asi"],
    },
    {
      desc: "strict let identifier expression in a function",
      source: 'const fn = function() { "use strict"; let + 1; };\n',
      args: ["--compat-function", "--compat-non-strict-mode"],
    },
    {
      desc: "strict let identifier expression in an arrow",
      source: 'const fn = () => { "use strict"; let + 1; };\n',
      args: ["--compat-non-strict-mode"],
    },
    {
      desc: "let identifier expression in a class method",
      source: "class Value { method() { let + 1; } }\n",
      args: ["--compat-non-strict-mode"],
    },
    {
      desc: "let identifier expression in a static class method",
      source: "class Value { static method() { let + 1; } }\n",
      args: ["--compat-non-strict-mode"],
    },
    {
      desc: "let identifier expression in a class getter",
      source: "class Value { get property() { let + 1; } }\n",
      args: ["--compat-non-strict-mode"],
    },
    {
      desc: "let identifier expression in a class setter",
      source: "class Value { set property(value) { let + 1; } }\n",
      args: ["--compat-non-strict-mode"],
    },
    {
      desc: "let identifier expression in a static block",
      source: "class Value { static { let + 1; } }\n",
      args: ["--compat-non-strict-mode"],
    },
    {
      desc: "let identifier expression in a class field initializer",
      source: "class Value { property = let + 1; }\n",
      args: ["--compat-non-strict-mode"],
    },
    {
      desc: "type assertion without a type before is",
      source: "const value = 1; value as is 1;\n",
      args: [],
    },
    {
      desc: "chained as assertion without a type",
      source: '"value" as string as;\n',
      args: [],
    },
    {
      desc: "satisfies suffix without a type",
      source: '"value" as string satisfies;\n',
      args: [],
    },
    {
      desc: "asserted unary expression as the base of an exponentiation",
      source: "const value = 3; -value as number ** 2;\n",
      args: [],
    },
    {
      desc: "pattern-filtered for-of without of",
      source: "for (const item is _ items) {}\n",
      args: [],
    },
    {
      desc: "catch annotation without a type",
      source: "try { throw 1; } catch (error:) {}\n",
      args: [],
    },
    {
      desc: "strict function parameter named arguments",
      source: '"use strict"; function echo(arguments) { return arguments; }\n',
      args: ["--compat-function"],
    },
    {
      desc: "strict string decimal escape",
      source: '"use strict"; "\\1";\n',
      args: ["--compat-non-strict-mode"],
    },
    {
      desc: "decimal escape before a later use strict directive",
      source: '"\\145"; "use strict";\n',
      args: ["--compat-non-strict-mode"],
    },
    {
      desc: "decimal escape before a later use strict directive in a nested function",
      source: 'function nested() { "\\8"; "use strict"; }\n',
      args: ["--compat-function", "--compat-non-strict-mode"],
    },
    {
      desc: "newline after throw",
      source: 'throw\nnew Error("unreachable");\n',
      args: ["--compat-asi"],
    },
  ] as const;

  for (const { source, desc, args } of cases)
    assertSyntaxError(source, desc, [...args]);

  // ES2026 §13.1: `yield` is not a LabelIdentifier inside a generator, so
  // `yield: 1;` is a SyntaxError at `yield` in every mode, including
  // `--warning-unsupported-features` (invalid ECMAScript must not run).
  const yieldLabelInGenerator = "const o = {\n  *g() { yield: 1; },\n};\n";
  for (const [desc, args] of [
    ["yield label inside a generator (default)", []],
    ["yield label inside a generator (--compat-label)", ["--compat-label"]],
    ["yield label inside a generator (--warning-unsupported-features)", ["--warning-unsupported-features"]],
    [
      "yield label inside a generator (--compat-label --warning-unsupported-features)",
      ["--compat-label", "--warning-unsupported-features"],
    ],
  ] as [string, string[]][]) {
    assertSyntaxError(yieldLabelInGenerator, desc, args, {
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 2,
      column: 10,
    });
  }
}

// -- Annex B labelled-function early errors -----------------------------------

console.log("Annex B labelled-function early errors...");
{
  const baseArgs = ["--compat-label", "--compat-function", "--compat-non-strict-mode"] as const;
  const cases = [
    {
      desc: "strict direct labelled function",
      source: '"use strict"; label: function value() {}\n',
      args: baseArgs,
    },
    {
      desc: "strict nested labelled function",
      source: '"use strict"; outer: inner: function value() {}\n',
      args: baseArgs,
    },
    {
      desc: "labelled function as an if consequent",
      source: "if (true) label: function value() {}\n",
      args: baseArgs,
    },
    {
      desc: "labelled function as an else consequent",
      source: "if (false) {} else label: function value() {}\n",
      args: baseArgs,
    },
    {
      desc: "labelled function as a with body",
      source: "with ({}) label: function value() {}\n",
      args: baseArgs,
    },
    {
      desc: "labelled function as a while body",
      source: "while (false) label: function value() {}\n",
      args: [...baseArgs, "--compat-while-loops"],
    },
    {
      desc: "labelled function as a do-while body",
      source: "do label: function value() {} while (false);\n",
      args: [...baseArgs, "--compat-while-loops"],
    },
    {
      desc: "labelled function as a traditional for body",
      source: "for (let index = 0; index < 0; index++) label: function value() {}\n",
      args: [...baseArgs, "--compat-traditional-for-loop"],
    },
    {
      desc: "labelled function as a for-in body with a declaration",
      source: "for (const key in {}) label: function value() {}\n",
      args: [...baseArgs, "--compat-for-in-loop"],
    },
    {
      desc: "labelled function as a for-in body with an assignment",
      source: "let key; for (key in {}) label: function value() {}\n",
      args: [...baseArgs, "--compat-for-in-loop"],
    },
    {
      desc: "labelled function as a for-of body",
      source: "for (const value of []) label: function nested() {}\n",
      args: baseArgs,
    },
  ] as const;

  for (const { source, desc, args } of cases)
    assertSyntaxError(source, desc, [...args]);
}

// -- Class static block declaration early errors (#1329) -----------------------

console.log("Class static block declaration early errors...");
{
  // ES2026 §15.7.1: a static block's LexicallyDeclaredNames must be unique and
  // must not occur in its VarDeclaredNames, which take var declarations at any
  // depth and the block's top-level function declarations.
  const args = ["--compat-var", "--compat-function"];
  const rejected = [
    ["class C { static { let a; let a; } }\n", "duplicate let in a static block"],
    ["class C { static { const a = 1; class a {} } }\n", "const and class with one name in a static block"],
    ["class C { static { let a; var a; } }\n", "let and var with one name in a static block"],
    ["class C { static { var a; let a; } }\n", "var before let with one name in a static block"],
    ["class C { static { let a; { var a; } } }\n", "let and a nested-block var in a static block"],
    ["class C { static { let a; for (var a of []) {} } }\n", "let and a for-of var head in a static block"],
    ["class C { static { let a; try { var a; } catch {} } }\n", "let and a var in a try block in a static block"],
    ["class C { static { let f; function f() {} } }\n", "let and a function declaration in a static block"],
  ] as const;
  for (const [source, desc] of rejected)
    assertSyntaxError(source, desc, args, { messageIncludes: "has already been declared" });
  // The error points at the second declaration of the name.
  assertSyntaxError(
    "class C {\n  static {\n    let a;\n    var a;\n  }\n}\n",
    "var after let reported at the var",
    args,
    { messageIncludes: "has already been declared", line: 4 },
  );

  const accepted = [
    ["class C { static { var a; var a; function f() {} function f() {} var f; } }\n", "repeated var and function names"],
    ["class C { static { var a; { let a; } } }\n", "a var and a nested-block let"],
    ["class C { static { let a; } static { var a; } }\n", "let and var in separate static blocks"],
    ["class C { static { let a; (() => { var a; }); } }\n", "let and a var inside a nested function"],
  ] as const;
  for (const [source, desc] of accepted) {
    const res = runLoaderJson(source, args);
    if (res.exitCode !== 0)
      throw new Error(`${desc}: should parse, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
  }
}

// -- Decorators before and after export (#2368) --------------------------------

console.log("Decorators before and after export early errors...");
{
  // proposal-decorators (tc39/ecma262#2417), Exports, Static Semantics: Early
  // Errors: a class's decorators come before `export` or after it, not both,
  // and decorators before `export` decorate a ClassDeclaration. The error is
  // reported at the token that breaks the rule, on its own line here.
  const args = ["--source-type=module"];
  const bothSides = 'Decorators cannot appear both before and after "export"';
  const rejected = [
    ["const d = (c) => c;\n@d export\n@d class C {}\n", "decorators on both sides of export", bothSides],
    ["const d = (c) => c;\n@d export default\n@d class C {}\n", "decorators on both sides of export default", bothSides],
    ["const d = (c) => c;\n@d export\nconst x = 1;\n", "decorators before export on a lexical declaration", "Decorators can only be applied to class declarations"],
    ["const d = (c) => c;\n@d export default\n1;\n", "decorators before export default on an expression", 'Decorators before "export default" can only be applied to a class declaration'],
  ] as const;
  for (const [source, desc, message] of rejected)
    assertSyntaxError(source, desc, args, { messageIncludes: message, line: 3 });
}

// -- What a decorator may be (#3471) --------------------------------------------

console.log("What a decorator may be...");
{
  // tc39/ecma262#2417, Decorators: a decorator is `@` and an
  // IdentifierReference, names and private names joined by `.`, one call of
  // that, or `( Expression )`. A token after the `@` that starts none of these
  // is refused where it stands, and so is a token that would go on with an
  // expression past the end of one: `.`, `?.`, `(`, a template, and a `[`
  // where it starts no computed member name. Babel's parser (decorators
  // 2023-11 with allowCallParenthesized off, its reading of the grammar)
  // refuses each row at the same token. Each row runs through stdin, `.js`
  // and `.ts`, on a class declaration, and two of them in every other place
  // a decorator stands.
  const grammar = 'A decorator is a name, names joined by ".", one call of them, or an expression in parentheses';
  const after = 'console.log("after");\n';
  // The decorator after its `@`, and the offset of the refused token in it.
  const decorators: [string, number][] = [
    ["1", 0], ['"s"', 0], ["[d]", 0], ["/re/", 0], ["new d()", 0], ["this", 0], ["this.d", 0], ["super.d", 0],
    ["import.meta", 0], ["d?.e", 1], ["d`x`", 1], ["d()()", 3], ["d().e", 3], ["d.e().f", 5], ["(d)()", 3],
    ["(d).e", 3], ["(d)`x`", 3], ["(d)?.e", 3], ["d()`x`", 3],
  ];
  // Where a decorator stands: the text before its `@` on line 2 and after it.
  const places: { where: string; before: string; after: string; flags: string[] }[] = [
    { where: "on a class declaration", before: "", after: " class C {}", flags: [] },
    { where: "on a class expression", before: "const K = ", after: " class {};", flags: [] },
    { where: "before export", before: "", after: " export class C {}", flags: ["--source-type=module"] },
    { where: "after export", before: "export ", after: " class C {}", flags: ["--source-type=module"] },
    { where: "after export default", before: "export default ", after: " class {}", flags: ["--source-type=module"] },
    { where: "on a method", before: "class C { ", after: " m() {} }", flags: [] },
    { where: "on a static field", before: "class C { ", after: " static x = 1; }", flags: [] },
    { where: "on an accessor", before: "class C { ", after: " accessor x = 1; }", flags: [] },
    { where: "on a getter", before: "class C { ", after: " get g() { return 1; } }", flags: [] },
    { where: "on a private method", before: "class C { ", after: " #p() {} }", flags: [] },
  ];
  const tmp = mkdtemp("goccia-decorator-grammar-");
  try {
    // Every place reads a decorator through one routine, so each row runs on a
    // class declaration, and one row that is refused at its first token and
    // one refused past its end run in every other place.
    const everywhere = new Set(["1", "d().e"]);
    for (const [decorator, offset] of decorators)
      for (const place of places) {
        if (place !== places[0] && !everywhere.has(decorator)) continue;
        const source = `const d = (c) => c;\n${place.before}@${decorator}${place.after}\n${after}`;
        refused(`@${decorator} ${place.where}`, source, place.flags,
          { message: grammar, line: 2, column: place.before.length + 2 + offset }, tmp);
      }
    // A `[` after a decorator starts a computed member name in a class body,
    // and nothing outside one.
    for (const place of places.slice(0, 5)) {
      const source = `const d = (c) => c;\n${place.before}@d[0]${place.after}\n${after}`;
      refused(`@d[0] ${place.where}`, source, place.flags,
        { message: grammar, line: 2, column: place.before.length + 3 }, tmp);
    }
    // In an async function `await` is no name, and in a generator `yield` is
    // none.
    refused("@await in an async method", `class A { async g() { @await class C {} } }\n${after}`, [],
      { message: grammar, line: 1, column: 24 }, tmp);
    refused("@yield in a generator method", `class A { *g() { @yield class C {} } }\n${after}`, [],
      { message: grammar, line: 1, column: 19 }, tmp);
    // The report says what to do with any other expression.
    const shown = runLoaderText(`const d = (c) => c;\n@d().e class C {}\n`, []);
    if (shown.exitCode !== 1 || !normalizeLineEndings(shown.text).includes(
          "Suggestion: Wrap any other expression in parentheses: @(expression)"))
      throw new Error(`a refused decorator should suggest parentheses, got: ${shown.text}`);
    // A refused decorator stops the file before any of it runs.
    const runsNothing = runLoaderJson(`console.log("before");\nconst d = (c) => c;\n@1 class C {}\n`, []);
    if (runsNothing.json.output?.length)
      throw new Error(`a refused decorator should stop the file before it runs, got ${JSON.stringify(runsNothing.json.output)}`);
  } finally {
    clean(tmp);
  }
}

// -- A body that warning mode skips (#3477) -------------------------------------

console.log("A body that warning mode skips...");
{
  // A body that --warning-unsupported-features skips is read by the parser
  // as it reads one that runs, which the tests under
  // tests/language/statements/unsupported-features and
  // tests/language/asi/unsupported-features check. The step stays linear: one
  // parse of a body eight times as long takes about as long as eight of the
  // shorter one, in one process (scripts/test-cli/growth.ts). Function()
  // parses with the warning policy of the run and skips a `for (;;)` or
  // `while` loop there; a function declaration it reads instead, so the nest
  // of skipped functions is read through a ShadowRealm, which skips it. On
  // x86_64 Linux the four checks below gave ratios from 0.50 to 1.15 (#3585);
  // a read that grows with the square of its size gives about 8. None was
  // measured on the macOS Intel runner.
  const tmp = mkdtemp("goccia-skipped-body-");
  try {
    expectGrowsLinearly("a body that warning mode skips", tmp, {
      source: `const prepare = (size) =>
  "for (;;) {\\n" + "a = b / 2; b /= 2; /[/{]/.test(\`\${a / 2}}\`); if (a) {} /}/.test(b); (function* g() { yield /{/ });\\n".repeat(size) + "}\\n";
const work = (text) => Function("a", "b", text);`,
      unit: "lines",
      run: "parse",
      runs: "parses",
      args: ["--warning-unsupported-features", "--unsafe-function-constructor"],
    }, 500, { bound: 2.5, timeout: 180_000 });
    // A class expression's `extends` clause may hold another class, whose own
    // clause holds another, and the parse reads each from its `class` to the
    // `}` of its body once (#3547): a nest of classes in `extends` clauses,
    // each level one more class, after which a `/` divides. The nest stays
    // under the parser's nesting limit, which a skipped body meets as one that
    // runs does.
    expectGrowsLinearly("a nest of classes in extends clauses in a skipped body", tmp, {
      source: `const prepare = (size) =>
  "for (;;) { const C = " + "class extends ".repeat(size) + "Object" + " {}".repeat(size) + " / 2 }\\n";
const work = (text) => Function(text);`,
      unit: "classes",
      run: "parse",
      runs: "parses",
      args: ["--warning-unsupported-features", "--unsafe-function-constructor"],
    }, 60, { bound: 2.5, timeout: 180_000 });
    // A skipped statement is read once, with its option on, so one skipped
    // inside another is not read again for each statement around it (#3585):
    // a nest of function declarations and a nest of `while` loops, each
    // skipped at its outermost statement.
    expectGrowsLinearly("a nest of skipped function declarations", tmp, {
      source: `const prepare = (size) => "function g() { ".repeat(size) + "}".repeat(size);
const realm = new ShadowRealm();
const work = (text) => realm.evaluate(text);`,
      unit: "functions",
      run: "parse",
      runs: "parses",
      args: ["--warning-unsupported-features", "--unsafe-shadowrealm"],
    }, 50, { bound: 2.5, timeout: 180_000 });
    expectGrowsLinearly("a nest of skipped while loops", tmp, {
      source: `const prepare = (size) => "while (a) ".repeat(size) + "a--;";
const work = (text) => Function("a", text);`,
      unit: "loops",
      run: "parse",
      runs: "parses",
      args: ["--warning-unsupported-features", "--unsafe-function-constructor"],
    }, 50, { bound: 2.5, timeout: 180_000 });
  } finally {
    clean(tmp);
  }
}

// -- A skipped statement is read as the parser reads it (#3585, #3589, #3630, #3637, #3083) --

console.log("A skipped statement is read as the parser reads it...");
{
  // Under --warning-unsupported-features a statement of a kind that is off is
  // read as the parser reads it with the options of the kinds it skips on,
  // and dropped: where that parse refuses the source, warning recovery gives
  // the same SyntaxError at the same place, and nothing of the source runs.
  const compat = ["--compat-var", "--compat-function", "--compat-traditional-for-loop",
    "--compat-for-in-loop", "--compat-while-loops", "--compat-label"];
  for (const [desc, source, compatExtra, message, line, column] of [
    ["a for(;;) body that begins no statement (#3637)",
      'const o = {};\nfor (;;) ) {}\nconsole.log("after");\n', [], "Expected expression", 2, 10],
    ["a for...in body that begins no statement (#3637)",
      'const o = {};\nfor (const k in o) ) {}\nconsole.log("after");\n', [], "Expected expression", 2, 20],
    ["a with body that begins no statement (#3637)",
      'const o = {};\nwith (o) ]\nconsole.log("after");\n', ["--compat-non-strict-mode"],
      "Expected expression", 2, 10],
    ["a var statement that runs on into the next line without ASI",
      'console.log("before");\nconst o = { n: 8 };\nvar a = o.n! / 2\nconsole.log("after");\n', [],
      'Expected ";" after variable declaration', 4, 1],
    ["a skipped function whose parameter list does not close",
      'function f(a = () => { if (a) {} /)/.test("x"); ) {}\n', [], "Expected expression", 1, 49],
    ["a name declared twice in a skipped function", "function f() { let a; let a; }\n", [],
      "Identifier 'a' has already been declared", 1, 27],
    ["a duplicate parameter in a skipped strict function", 'function f(a, a) { "use strict"; }\n', [],
      "Duplicate parameter name not allowed", 1, 15],
    ["a return outside a function in a skipped with statement", "with ({}) { return; }\n",
      ["--compat-non-strict-mode"], "Illegal return statement", 1, 13],
    ["an undeclared private name in a skipped function",
      "class A { #x; m() { function g() { return this.#y; } } }\n", [],
      "Private field '#y' must be declared in an enclosing class", 1, 49],
    ["a lexical declaration after a stripped label", "L: let z = 1;\n", [],
      "Invalid labeled declaration", 1, 1],
    ["a skipped function declaration after a stripped label in strict code", "L: function f() {}\n", [],
      "Invalid labeled declaration", 1, 1],
    ["a skipped function declaration as a skipped loop's body", "for (const x of []) function f() {}\n", [],
      "Function declarations cannot be used as unbraced statement bodies", 1, 1],
    ["a yield after its line break in a skipped generator",
      'function* g(s) {\n  yield\n  class D {} /}/.test(s);\n}\nconsole.log("after");\n', [],
      "Expected expression", 3, 15],
  ] as const) {
    for (const [what, args] of [
      ["--warning-unsupported-features", ["--warning-unsupported-features"]],
      ["the --compat-* flags", [...compat, ...compatExtra]],
    ] as const) {
      const { exitCode, json } = runLoaderJson(source, [...args]);
      if (exitCode !== 1 || json.error?.type !== "SyntaxError" || json.error?.message !== message ||
          json.error?.line !== line || json.error?.column !== column || json.output?.length)
        throw new Error(`${desc} (${what}) should be "${message}" at ${line}:${column} before anything runs, got exit=${exitCode} json=${JSON.stringify({ output: json.output, error: json.error })}`);
    }
  }

  // A skipped statement ends where the parse ends it, so the code after it
  // runs and none of its own text does: a regular expression after the `)`
  // of a head (#3630), in a parameter's default (#3589), and a division after
  // a type or a non-null `!` in a loop's body (#3083).
  for (const [desc, source, path, output] of [
    ["a regular expression after an if head in a skipped var (#3630)",
      'const H = () => { console.log("HIT") }; const f = (...c) => c;\nconst r = f(() => { var g = () => { if (1) /}}, H(), () => {{1/ - 1; }; });\nconsole.log(r.length);\n',
      "case.js", "1\n"],
    ["a regular expression after a block in a skipped function's default (#3589)",
      'function f(p = () => { if (p) {} /[/]/.test("x"); }) {}\nfunction g(p = () => { function h() {} /=/.test("x"); }) {}\nconsole.log("after");\n',
      "case.js", "after\n"],
    ["a division after a type in a skipped loop's body (#3083)",
      'const a: any = 8;\nfor (let j = 0; j < 1; j++) { const y = a as Array<number> / 2; }\nfor (const x in {}) { const y = a as Array<number> / 2; }\nconsole.log("after");\n',
      "case.ts", "after\n"],
  ] as const) {
    const tmp = mkdtemp("goccia-skipped-read-");
    try {
      const file = join(tmp, path);
      writeFileSync(file, source);
      const { exitCode, json } = runLoaderJson("", ["--warning-unsupported-features", file]);
      if (exitCode !== 0 || json.ok !== true || normalizeLineEndings(json.output) !== output)
        throw new Error(`${desc} should print ${JSON.stringify(output)}, got exit=${exitCode} json=${JSON.stringify({ output: json.output, error: json.error })}`);
    } finally {
      clean(tmp);
    }
  }

  // A jump whose label warning recovery stripped is the jump without its
  // label where that leaves the same statement (#3585), and otherwise an error
  // that names labels and --compat-label: the program never runs with another
  // meaning than --compat-label gives it.
  for (const [desc, source, output, extra] of [
    ["a break to the innermost loop", "L: for (const x of [1, 2]) { console.log(x); break L; }\n", "1\n"],
    ["a continue to the innermost loop", "L: for (const x of [1, 2]) { console.log(x); continue L; }\n", "1\n2\n"],
    ["a continue to the loop around a switch",
      "L: for (const x of [1, 2]) { switch (x) { case 1: continue L; } console.log(x); }\n", "2\n"],
    ["a break to a switch", "L: switch (1) { case 1: console.log(1); break L; }\n", "1\n"],
    ["a jump to either of two labels", "A: B: for (const x of [1, 2]) { console.log(x); continue A; }\n", "1\n2\n"],
    ["a jump to a contextual keyword label", "async: for (const x of [1, 2]) { console.log(x); break async; }\n", "1\n"],
    // The loop runs nothing under warning recovery, and with --compat-label
    // runs only with its own option on as well.
    ["a jump inside a skipped loop", "L: for (const x of [1]) { while (0) { break L; } console.log(x); }\n", "1\n",
      ["--compat-while-loops"]],
  ] as const) {
    for (const args of [["--warning-unsupported-features"], ["--compat-label", ...(extra ?? [])]]) {
      const { exitCode, json } = runLoaderJson(source, args);
      if (exitCode !== 0 || json.ok !== true || normalizeLineEndings(json.output) !== output)
        throw new Error(`${desc} (${args[0]}) should print ${JSON.stringify(output)}, got exit=${exitCode} json=${JSON.stringify({ output: json.output, error: json.error })}`);
    }
  }
  for (const [desc, source, jump, line, column] of [
    ["a break out of a labelled block", "L: { console.log(1); break L; }\n", "break L", 1, 28],
    ["a break out of an inner loop",
      "L: for (const x of [1]) { for (const y of [1]) { break L; } }\n", "break L", 1, 56],
    ["a continue of an outer loop",
      "L: for (const x of [1]) { for (const y of [1]) { continue L; } }\n", "continue L", 1, 59],
    ["a break out of a switch to the loop around it",
      "L: for (const x of [1]) { switch (x) { case 1: break L; } }\n", "break L", 1, 54],
    ["a continue of the outer of two nested labelled loops",
      "A: for (const x of [1]) B: for (const y of [1]) { continue A; }\n", "continue A", 1, 60],
  ] as const) {
    const { exitCode, json } = runLoaderJson(source, ["--warning-unsupported-features"]);
    const [keyword, label] = jump.split(" ");
    const innermost = keyword === "break" ? "loop or switch" : "loop";
    if (exitCode !== 1 || json.error?.type !== "SyntaxError" || json.output?.length ||
        json.error?.message !== `'${jump}' needs labeled statements (--compat-label): '${label}' is not a label of the innermost ${innermost} around it` ||
        json.error?.line !== line || json.error?.column !== column)
      throw new Error(`${desc} should be refused at ${line}:${column} with an error that names labels and --compat-label, got exit=${exitCode} json=${JSON.stringify({ output: json.output, error: json.error })}`);
    const labelled = runLoaderJson(source, ["--compat-label"]);
    if (labelled.exitCode !== 0 || labelled.json.ok !== true)
      throw new Error(`${desc} should run with --compat-label, got exit=${labelled.exitCode} json=${JSON.stringify(labelled.json.error)}`);
  }
  // `break` at the end of a line takes no label, with and without ASI, as
  // --compat-label reads it.
  for (const args of [[], ["--compat-asi"]]) {
    const source = "L: for (const x of [1, 2]) { console.log(x); break\nL; }\n";
    const warned = runLoaderJson(source, ["--warning-unsupported-features", ...args]);
    const labelled = runLoaderJson(source, ["--compat-label", ...args]);
    if (JSON.stringify([warned.exitCode, warned.json.output, warned.json.error?.message, warned.json.error?.line,
      warned.json.error?.column]) !==
        JSON.stringify([labelled.exitCode, labelled.json.output, labelled.json.error?.message, labelled.json.error?.line,
          labelled.json.error?.column]))
      throw new Error(`break at the end of a line (${args.join(" ") || "no ASI"}) should read as --compat-label reads it, got ${JSON.stringify(warned.json)} and ${JSON.stringify(labelled.json)}`);
  }

  // A stripped label keeps the checks --compat-label gives it, and a
  // function in an unbraced `if` keeps the parser's own check: warning
  // recovery gives the same result as the options, error and place included.
  for (const [desc, source, warned, compatible] of [
    ["yield as a label in strict code", "yield: for (const x of [1]) { break yield; }\n", [], ["--compat-label"]],
    ["a label on an async function", "L: async function f() {}\n", [], ["--compat-label", "--compat-function"]],
    ["a label on a generator in non-strict code", "L: function* g() {}\n", ["--compat-non-strict-mode"],
      ["--compat-label", "--compat-function", "--compat-non-strict-mode"]],
    ["a break across a function boundary", "L: for (const x of [1]) { (() => { break L; })(); }\n", [],
      ["--compat-label"]],
    ["a continue to a labelled block", "L: { continue L; }\n", [], ["--compat-label"]],
    ["a continue to a labelled switch", "L: switch (1) { case 1: for (const x of [1]) { continue L; } }\n", [],
      ["--compat-label"]],
    ["await as a label in a source detected as a module", 'export {};\nawait: for (const x of [1]) { break await; }\n',
      [], ["--compat-label"]],
    ["a function as an unbraced if body in strict code", "if (true) function f() {}\n", [], ["--compat-function"]],
    ["a function as an unbraced else body in strict code", "if (false) {} else function f() {}\n", [],
      ["--compat-function"]],
  ] as const) {
    const a = runLoaderJson(source, ["--warning-unsupported-features", ...warned]);
    const b = runLoaderJson(source, [...compatible]);
    const shown = (r: typeof a) =>
      JSON.stringify([r.exitCode, r.json.output, r.json.error?.message, r.json.error?.line, r.json.error?.column]);
    if (b.exitCode !== 1 || shown(a) !== shown(b))
      throw new Error(`${desc}: warning recovery should give the SyntaxError the options give, got ${shown(a)} and ${shown(b)}`);
  }
  // An overload signature, which has no body, declares no function, so it may
  // stand where a function declaration may not, as with --compat-function.
  for (const [desc, source] of [
    ["a loop body", 'for (const k of [1]) function f(a);\nconsole.log("after");\n'],
    ["an unbraced if body", 'if (1) function f(a);\nconsole.log("after");\n'],
    ["a labelled statement", 'L: function f(a);\nconsole.log("after");\n'],
  ] as const) {
    const warned = runLoaderJson(source, ["--warning-unsupported-features"]);
    const compatible = runLoaderJson(source, ["--compat-function", "--compat-label"]);
    if (warned.exitCode !== 0 || normalizeLineEndings(warned.json.output) !== "after\n" ||
        compatible.exitCode !== 0 || normalizeLineEndings(compatible.json.output) !== "after\n")
      throw new Error(`an overload signature as ${desc} should run on as with --compat-function, got ${JSON.stringify(warned.json.error)} and ${JSON.stringify(compatible.json.error)}`);
  }
  // A skipped statement is not compiled and declares nothing, so these
  // exceptions to the options' result are skipped (ADR 0373).
  for (const [desc, source] of [
    ["new.target in a skipped loop", 'while (0) { new.target; }\nconsole.log("after");\n'],
    ["super in a skipped var initializer", 'var f = () => super.x;\nconsole.log("after");\n'],
    ["a var that a let around it declares too", 'let x; var x = 1;\nconsole.log("after");\n'],
  ] as const) {
    const { exitCode, json } = runLoaderJson(source, ["--warning-unsupported-features"]);
    if (exitCode !== 0 || normalizeLineEndings(json.output) !== "after\n")
      throw new Error(`${desc} should be skipped, got exit=${exitCode} json=${JSON.stringify(json)}`);
  }
  // A skipped `for` loop's head is read before the loop is known to be
  // skipped, as warning recovery reads code that runs (ADR 0373): a label in
  // a function there is stripped, and a `var` there is skipped.
  {
    const refused = runLoaderJson("for (const k in (() => { a: { break a; } return {}; })()) {}\n",
      ["--warning-unsupported-features"]);
    if (refused.exitCode !== 1 || !String(refused.json.error?.message).startsWith("'break a' needs labeled statements") ||
        refused.json.error?.line !== 1 || refused.json.error?.column !== 37)
      throw new Error(`a stripped label in a skipped for-in head should be refused at 1:37, got ${JSON.stringify(refused.json.error)}`);
    const skipped = runLoaderJson('for (let i = (() => { let a; var a; })(); false;) {}\nconsole.log("after");\n',
      ["--warning-unsupported-features"]);
    if (skipped.exitCode !== 0 || normalizeLineEndings(skipped.json.output) !== "after\n")
      throw new Error(`a var in a skipped for(;;) head should be skipped, got ${JSON.stringify(skipped.json)}`);
  }
  // A skipped statement meets the parser's nesting limit as code that runs
  // does: 3,000 nested functions are the nesting error under both.
  {
    const source = "function g() { ".repeat(3000) + "}".repeat(3000) + "\n";
    const warned = runLoaderJson(source, ["--warning-unsupported-features"]);
    const compatible = runLoaderJson(source, ["--compat-function"]);
    const shown = (r: typeof warned) => JSON.stringify([r.exitCode, r.json.error?.message, r.json.error?.line,
      r.json.error?.column]);
    if (warned.exitCode !== 1 || !String(warned.json.error?.message).startsWith("Nesting exceeds") ||
        shown(warned) !== shown(compatible))
      throw new Error(`3,000 nested skipped functions should be the nesting error --compat-function gives, got ${shown(warned)} and ${shown(compatible)}`);
  }
  // Without warning recovery a source with a `with` statement is refused for
  // it while the goal is detected, and what its body holds does not change
  // that goal: a body that does not parse, a top-level `await` or an
  // `import.meta` in it.
  for (const source of ["with ({}) ]\n", "with ({}) { return; }\n", "with ({}) { let a = ; }\n",
    "with ({}) { await 1; }\n", "with ({}) { import.meta; }\n"]) {
    const { exitCode, json } = runLoaderJson(source, []);
    if (exitCode !== 1 || json.error?.message !== "'with' statements require --compat-non-strict-mode" ||
        json.error?.line !== 1 || json.error?.column !== 1)
      throw new Error(`${JSON.stringify(source)} without flags should be refused for its with statement at 1:1, got exit=${exitCode} json=${JSON.stringify(json.error)}`);
  }
  // The refusal names the source's first `with`, when a later one's body
  // does not parse.
  for (const [source, message] of [
    ["with ({}) {}\nwith ({}) { ) }\n", "'with' statements require --compat-non-strict-mode"],
    ["with ({}) {}\nexport const z = 1;\nwith ({}) { ) }\n", "'with' statements are not allowed in strict mode"],
  ] as const) {
    const { exitCode, json } = runLoaderJson(source, []);
    if (exitCode !== 1 || json.error?.message !== message || json.error?.line !== 1 || json.error?.column !== 1)
      throw new Error(`${JSON.stringify(source)} without flags should be refused at its first with, 1:1, got exit=${exitCode} json=${JSON.stringify(json.error)}`);
  }
  // A stripped label and a skipped function are checked as their options
  // check them, so a source those refuse is refused, where main ran it.
  for (const [source, flags] of [
    ["a: { a: {} }\nconsole.log(\"after\");\n", ["--compat-label"]],
    ["function f() { do { } while (0) f(); }\nconsole.log(\"after\");\n", ["--compat-function", "--compat-while-loops"]],
  ] as const) {
    const warned = runLoaderJson(source, ["--warning-unsupported-features"]);
    const compatible = runLoaderJson(source, [...flags]);
    const shown = (r: typeof warned) => JSON.stringify([r.exitCode, r.json.error?.message, r.json.error?.line,
      r.json.error?.column]);
    if (warned.exitCode !== 1 || shown(warned) !== shown(compatible))
      throw new Error(`${JSON.stringify(source)} should be refused as ${flags.join(" ")} refuses it, got ${shown(warned)} and ${shown(compatible)}`);
  }

  // One warning stands for each skipped statement, at its first token, in
  // source order: what is inside a skipped statement adds none.
  const warned = runLoaderText(
    'function f() { var a = 1; while (0) {} }\nvar b = 1;\nL: for (const x of [1]) { break L; }\n' +
      'while (0) { var c; for (;;) {} 1 == 1; }\ndo { var d; } while (0);\nconsole.log("after");\n',
    ["--warning-unsupported-features"]);
  const places = normalizeLineEndings(warned.text).split("\n")
    .filter((l) => l.trim().startsWith("-->")).map((l) => l.trim().replace(/^--> .*:(\d+:\d+)$/, "$1"));
  if (warned.exitCode !== 0 || JSON.stringify(places) !== JSON.stringify(["1:1", "2:1", "3:1", "4:1", "5:1"]) ||
      !containsLine(warned.text, "after"))
    throw new Error(`a skipped function, var, label, while and do should give one warning each, at 1:1 to 5:1, got exit=${warned.exitCode} places=${JSON.stringify(places)} text=${warned.text}`);
}

// -- Strict-mode legacy octal literal rejection ---------------------------------

console.log("Strict-mode legacy octal literal rejection...");
{
  const source = '"use strict";\n01;\n';
  assertSyntaxError(source, "legacy octal literal in strict code", [
    "--compat-non-strict-mode",
  ]);
}

// -- ASI at EOF -----------------------------------------------------------------

console.log("ASI at EOF...");
{
  const asiRes = runLoaderJson("const value = 42", ["--compat-asi"]);
  if (asiRes.exitCode !== 0) throw new Error(`ASI should accept a final declaration at EOF without a semicolon`);
  if (asiRes.json.ok !== true)
    throw new Error(`ASI EOF declaration should succeed, got: ${JSON.stringify(asiRes.json)}`);

  const noAsiRes = runLoaderJson("const value = 42", []);
  if (noAsiRes.exitCode !== 0)
    throw new Error(`Non-ASI should accept a final declaration at EOF without a semicolon`);
  if (noAsiRes.json.ok !== true)
    throw new Error(`Non-ASI EOF declaration should succeed, got: ${JSON.stringify(noAsiRes.json)}`);
}

// -- ASI after do...while --------------------------------------------------------

console.log("ASI after do...while...");
{
  const sameLine = runLoaderJson(
    "do {} while (false) console.log('bad');\n",
    ["--compat-asi", "--compat-while-loops"],
  );
  if (sameLine.exitCode !== 0)
    throw new Error(`do...while same-line continuation should apply ASI, got: ${JSON.stringify(sameLine.json)}`);
  if (normalizeLineEndings(sameLine.json.output) !== "bad\n")
    throw new Error(`Expected do...while same-line ASI output bad, got: ${sameLine.json.output}`);

  const newline = runLoaderJson(
    "do {} while (false)\nconsole.log('after');\n",
    ["--compat-asi", "--compat-while-loops"],
  );
  if (newline.exitCode !== 0)
    throw new Error(`do...while followed by newline should apply ASI, got: ${JSON.stringify(newline.json)}`);
  if (normalizeLineEndings(newline.json.output) !== "after\n")
    throw new Error(`Expected do...while newline ASI output after, got: ${newline.json.output}`);
}

// -- ASI and line breaks inside a token ---------------------------------------

console.log("ASI and line breaks inside a token...");
{
  // ES2026 §12.10 rule 1 needs a LineTerminator between the offending token
  // and the one before it. A string's LineContinuation is inside the token,
  // so a string that starts on the same line is still an offending token.
  assertSyntaxError(
    'const a = 1 "x\\\ny";\n',
    "string with a line continuation after an expression on its line",
    ["--compat-asi"],
    { messageIncludes: "Expected \";\"" },
  );

  const separated = runLoaderJson('const a = 1\n"x\\\ny";\nconsole.log(a);\n', ["--compat-asi"]);
  if (separated.exitCode !== 0 || separated.json.ok !== true)
    throw new Error(`A string on the next line should end the statement by ASI, got: ${JSON.stringify(separated.json)}`);
  if (normalizeLineEndings(separated.json.output) !== "1\n")
    throw new Error(`Expected ASI before a string on the next line to print 1, got: ${separated.json.output}`);

  // `throw` followed on its own line by a template that spans lines throws the
  // template; the error points at the throw statement, not at a line break.
  const thrown = runLoaderJson("throw `a\nb`;\n", ["--compat-asi"]);
  if (thrown.exitCode !== 1 || thrown.json.ok !== false || thrown.json.error?.type === "SyntaxError")
    throw new Error(`throw with a multi-line template should throw the template, got: ${JSON.stringify(thrown.json)}`);
}

// -- Tokens that span lines ----------------------------------------------------

console.log("Tokens that span lines...");
{
  // A string with a LineContinuation or a raw U+2028 or U+2029, and a template
  // literal with a line break, start on one line and end on a later one. An
  // error at such a token is reported where it starts, and the source text of
  // the string is read from its opening quote.
  const LS = String.fromCharCode(0x2028);
  const PS = String.fromCharCode(0x2029);
  const T = "`A\nB`"; // a template on lines 2 and 3
  const S = '"A\\\nB"'; // a string with a line continuation on lines 2 and 3
  const H = "let y = 0;\n"; // so the token under test starts on line 2
  const positions: [string, string, string, number, number, string[]][] = [
    ["a string on one line", H + 'let x = 1 "A";\n', 'Expected ";"', 2, 11, []],
    ["a string with a line continuation", H + 'let x = 1 "A\\\n";\n', 'Expected ";"', 2, 11, []],
    ["a string with two line continuations", H + 'let x = 1 "A\\\nB\\\nC";\n', 'Expected ";"', 2, 11, []],
    ["a string continued by CR LF", H + 'let x = 1 "A\\\r\nB";\n', 'Expected ";"', 2, 11, []],
    ["a string continued by CR", H + 'let x = 1 "A\\\rB";\n', 'Expected ";"', 2, 11, []],
    ["a string continued by U+2029", H + `let x = 1 "A\\${PS}B";\n`, 'Expected ";"', 2, 11, []],
    ["a string holding U+2028", H + `let x = 1 "A${LS}B";\n`, 'Expected ";"', 2, 11, []],
    ["a template in a class body", H + `class C { ${T} }\n`, "Expected method or property name", 2, 11, []],
    ["a string after an object property", H + `const o = { a: 1 ${S} };\n`, 'Expected "}"', 2, 18, []],
    ["a template as an object key", H + `const o = { ${T}: 1 };\n`, "Expected property name", 2, 13, []],
    ["a string in a parameter list", H + `const f = (a ${S}) => a;\n`, 'Expected ")"', 2, 14, []],
    ["a string after an import name", H + `import { a ${S} } from "./m.js";\n`, 'Expected "}"', 2, 12,
      ["--source-type=module"]],
    ["a template as an import name", H + `import { ${T} } from "./m.js";\n`, "Expected import name", 2, 10,
      ["--source-type=module"]],
    ["a string as a local export name", H + `export { ${S} };\n`, "String-literal local exports", 2, 10,
      ["--source-type=module"]],
    ["a repeated enum member named by a string", H + 'enum E { ab = 1, "a\\\nb" = 2 }\n', "Duplicate enum member 'ab'",
      2, 18, []],
    ["a template as an enum member name", H + `enum E { ${T} = 1 }\n`, "Expected enum member name", 2, 10, []],
    ["a template after continue", H + `for (const x of [1]) { continue ${T} }\n`, 'Expected ";"', 2, 33,
      ["--compat-asi"]],
    ["an untagged template with an invalid escape on its second line", H + "let x = `A\n\\u{110000}`;\n",
      "Invalid escape sequence in template literal", 2, 9, []],
    // The part of a template after a substitution is a token of its own, which starts after the `}`.
    ["an invalid escape on the second line of a template's part after a substitution",
      H + "let t = `a${1}\n\\u{110000}`;\n", "Invalid escape sequence in template literal", 2, 15, []],
    // Positions that were right before: the literal's own node, and an error
    // inside a substitution on a template's later line.
    ["a string as an assignment target", H + `${S} = 1;\n`, "Invalid assignment target", 2, 1, []],
    ["a template as an assignment target", H + `${T} = 1;\n`, "Invalid assignment target", 2, 1, []],
    ["an error in a substitution on a template's second line", H + "let t = `A\nB${ 1 + }`;\n",
      "Expected expression", 3, 9, []],
  ];
  for (const [desc, source, message, line, column, args] of positions)
    assertSyntaxError(source, `SyntaxError at ${desc}`, args, { messageIncludes: message, line, column });

  // ES2026 §12.9.4.1: a LegacyOctalEscapeSequence or a
  // NonOctalDecimalEscapeSequence is an early error in strict code, wherever a
  // line continuation is in the string. The error names the string's start.
  // One escape of each kind: a legacy octal one, a 0 before a digit, \8.
  const DECIMAL = "Strict mode string literals must not contain decimal escapes";
  const terminators: [string, string][] = [
    ["LF", "\n"], ["CR LF", "\r\n"], ["CR", "\r"], ["U+2028", LS], ["U+2029", PS],
  ];
  for (const [name, terminator] of terminators) {
    for (const escape of ["1", "09", "8"]) {
      assertSyntaxError(`const s = "a\\${escape}b\\${terminator}c";\n`,
        `\\${escape} before a line continuation by ${name}`, [], { messageIncludes: DECIMAL, line: 1, column: 11 });
      assertSyntaxError(`const s = "a\\${terminator}b\\${escape}c";\n`,
        `\\${escape} after a line continuation by ${name}`, [], { messageIncludes: DECIMAL, line: 1, column: 11 });
    }
  }
  assertSyntaxError(`const s = "a${LS}\\1";\n`, "\\1 after a raw U+2028", [],
    { messageIncludes: DECIMAL, line: 1, column: 11 });
  assertSyntaxError(`const s = "a${PS}\\8";\n`, "\\8 after a raw U+2029", [],
    { messageIncludes: DECIMAL, line: 1, column: 11 });
  assertSyntaxError('"\\1\\\n";\n', "a directive-like string with \\1 and a line continuation", [],
    { messageIncludes: DECIMAL, line: 1, column: 1 });
  assertSyntaxError('function f() {\n  "a\\1\\\n";\n  "use strict";\n}\n',
    "a directive with \\1 and a line continuation before use strict",
    ["--compat-function", "--compat-non-strict-mode"],
    { messageIncludes: "Strict mode directive prologues must not contain decimal escapes", line: 4, column: 3 });

  // A line terminator separates two tokens when the earlier one ends on a line
  // before the one the later one starts on. A token that ends on the line the
  // next one starts on leaves no line terminator between them.
  const sameLine: [string, string, string, number, number][] = [
    ["a declaration after a template on its last line", `const a = ${T} let b = 1;\n`, 'Expected ";"', 2, 4],
    ["a method after a field named by a string on its last line", `class K { ${S} m() { return 2; } }\n`,
      'Expected "(" for method', 2, 4],
    ["a method after a field initialized with a template on its last line",
      `class K { a = ${T} m() { return 2; } }\n`, 'Expected ";" after property', 2, 4],
    ["++ after a template on its last line", `let x = 1;\nconst a = ${T} ++x;\n`,
      "Invalid target for increment/decrement", 3, 4],
    ["++ after a string on its last line", `let x = 1;\nconst a = ${S} ++x;\n`,
      "Invalid target for increment/decrement", 3, 4],
  ];
  for (const [desc, source, message, line, column] of sameLine)
    assertSyntaxError(source, desc, ["--compat-asi"], { messageIncludes: message, line, column });
  assertSyntaxError(`const f = (a = ${S})\n=> a;\n`, "a line break before => after a string default", ["--compat-asi"],
    { messageIncludes: 'Line break before "=>"', line: 3, column: 1 });
  assertSyntaxError(`try {\n  throw\n${T}\n} catch (e) {}\n`, "a line break after throw before a template",
    ["--compat-asi"], { messageIncludes: "Illegal newline after throw", line: 2, column: 3 });
}

// -- Strict-mode escapes in a string that names something -----------------------

console.log("Strict-mode escapes in a string that names something...");
{
  // ES2026 §12.9.4.1: in strict code no StringLiteral holds a
  // LegacyOctalEscapeSequence or a NonOctalDecimalEscapeSequence, wherever the
  // grammar uses one: LiteralPropertyName (§13.2.5), ModuleSpecifier,
  // ModuleExportName, AttributeKey and an attribute's value (§16.2), and an
  // enum member name. The error names the string's first character, as for a
  // string expression.
  const DECIMAL = "Strict mode string literals must not contain decimal escapes";
  const MODULE = ["--source-type=module"];
  const NON_STRICT = ["--compat-non-strict-mode"];
  const rows: [string, string, number, string[]][] = [
    ["an object literal key", 'const o = { "a\\1b": 1 };\n', 13, []],
    ["an object literal key with \\8", 'const o = { "\\8": 1 };\n', 13, []],
    ["an object literal key with \\0 before a digit", 'const o = { "\\08": 1 };\n', 13, []],
    ["an object literal key with \\07", 'const o = { "\\07": 1 };\n', 13, []],
    ["an object literal key with \\1 after a line continuation", 'const o = { "a\\\nb\\1": 1 };\n', 13, []],
    ["an object literal method name", 'const o = { "a\\1b"() { return 1; } };\n', 13, []],
    ["an object literal getter name", 'const o = { get "a\\1b"() { return 1; } };\n', 17, []],
    ["an object literal setter name", 'const o = { set "a\\1"(v) {} };\n', 17, []],
    ["a class method name", 'class C { "a\\1b"() { return 1; } }\n', 11, []],
    ["a class getter name", 'class C { get "a\\1"() { return 1; } }\n', 15, []],
    ["a static async generator method name", 'class C { static async *"a\\1"() {} }\n', 25, []],
    ["a static field name", 'class C { static "a\\7" = 1; }\n', 18, []],
    ["a field name after a private field", 'class C { #p = 1; "a\\9" = 2; }\n', 19, []],
    ["an accessor name", 'class C { accessor "a\\1" = 1; }\n', 20, []],
    ["an arrow parameter's destructuring key", 'const f = ({ "a\\1b": q }) => q;\n', 14, []],
    ["a declaration's destructuring key", 'const { "a\\1": q } = {};\n', 9, []],
    ["a for-of head's destructuring key", 'for (const { "a\\1": q } of []) {}\n', 14, []],
    ["an assignment pattern's key", 'let q; ({ "a\\1": q } = {});\n', 11, []],
    ["a key in an is pattern", 'const v = {}; const r = v is { "a\\1": 1 };\n', 32, []],
    ["a key in a match pattern", 'const v = {}; const r = match (v) { { "a\\1": 1 }: 1, default: 2 };\n', 39, []],
    ["an enum member name", 'enum E { "a\\1b" = 1 }\n', 10, []],
    ["an import name", 'import { "a\\1b" as x } from "./dep.mjs";\n', 10, MODULE],
    ["an import name without as", 'import { "a\\1" } from "./m.mjs";\n', 10, MODULE],
    ["an export name", 'const v = 1; export { v as "a\\1b" };\n', 28, MODULE],
    ["a namespace export name", 'export * as "n\\1" from "./dep.mjs";\n', 13, MODULE],
    ["a re-exported name", 'export { "a\\1" as b } from "./m.mjs";\n', 10, MODULE],
    ["a re-export's export name", 'export { b as "a\\1" } from "./m.mjs";\n', 15, MODULE],
    ["an import's module specifier", 'import x from "./m2\\60dep.mjs";\n', 15, MODULE],
    ["a bare import's module specifier", 'import "./m\\1.mjs";\n', 8, MODULE],
    ["a namespace import's module specifier", 'import * as ns from "./m\\1.mjs";\n', 21, MODULE],
    ["a deferred import's module specifier", 'import defer * as ns from "./m\\1.mjs";\n', 27, MODULE],
    ["a source import's module specifier", 'import source s from "./m\\1.wasm";\n', 22, MODULE],
    ["a re-export's module specifier", 'export { x } from "./m\\1.mjs";\n', 19, MODULE],
    ["an export star's module specifier", 'export * from "./m\\1.mjs";\n', 15, MODULE],
    ["an import attribute key", 'import d from "./d.json" with { "ty\\160e": "json" };\n', 33, MODULE],
    ["an import attribute value", 'import d from "./d.json" with { type: "js\\157n" };\n', 39, MODULE],
    ["an export star's attribute key", 'export * from "./d.json" with { "t\\1": "json" };\n', 33, MODULE],
    ["an export star's attribute value", 'export * from "./d.json" with { type: "j\\1" };\n', 39, MODULE],
    // A class is strict code in non-strict code: its heritage and its body.
    ["a class method name in non-strict code", 'class C { "a\\1b"() {} }\n', 11, NON_STRICT],
    ["a key in a class heritage in non-strict code", 'class C extends ({ "a\\1": 1 }).constructor {}\n', 20,
      NON_STRICT],
    ["a key in a class field's initializer in non-strict code",
      'const C = class { static x = { "a\\1": 1 }; };\n', 32, NON_STRICT],
    // A function whose body says "use strict" is strict code in non-strict code.
    ["a key in a strict function in non-strict code", 'function f() { "use strict"; return { "a\\1": 1 }; }\n',
      39, [...NON_STRICT, "--compat-function"]],
    ["a destructuring key in a strict function in non-strict code",
      'function f() { "use strict"; const { "a\\1": q } = {}; }\n', 38, [...NON_STRICT, "--compat-function"]],
  ];
  for (const [desc, source, column, args] of rows)
    assertSyntaxError(source, `\\1, \\8 or \\9 in ${desc}`, args, { messageIncludes: DECIMAL, line: 1, column });
}

// -- A string module export name that is not well-formed Unicode -------------

console.log("A string module export name that is not well-formed Unicode...");
{
  // ES2026 §16.2.1.1: a ModuleExportName that is a StringLiteral whose SV is
  // not well-formed Unicode (a lone surrogate) is a Syntax Error. A data
  // module's namespace lists such a key (#3012); source text cannot name it.
  // These rows are guards: main already gave this error at each place; they
  // pin that a data module's namespace listing such keys leaves it so.
  const MESSAGE = "String-literal module export names must be well-formed Unicode";
  const MODULE = ["--source-type=module"];
  const rows: [string, string, number][] = [
    ["an import name that is a lone lead surrogate", 'import { "\\ud800" as x } from "./d.json";\n', 10],
    ["an import name after a default import that is a lone lead surrogate", 'import d, { "\\ud800" as x } from "./d.json";\n', 13],
    ["an export name that is a lone trail surrogate", 'const v = 1; export { v as "\\udc00" };\n', 28],
    ["a namespace export name that is a lone lead surrogate", 'export * as "\\ud800" from "./d.json";\n', 13],
    ["a re-exported name that ends in a lead surrogate", 'export { "a\\ud800" as b } from "./d.json";\n', 10],
    ["a re-export's export name that is a reversed pair", 'export { b as "\\udc00\\ud800" } from "./d.json";\n', 15],
  ];
  for (const [desc, source, column] of rows)
    assertSyntaxError(source, desc, MODULE, { messageIncludes: MESSAGE, line: 1, column });

  // The suggestion says what a surrogate lacks (#3132). It gave the range of code points, which these names meet.
  const { text } = runLoaderText(rows[0][1], MODULE);
  if (!containsLine(text, '  Suggestion: A surrogate (U+D800 to U+DFFF) in an export name needs the other half of its pair, e.g., "\\ud83d\\ude00"'))
    throw new Error(`a lone surrogate as an export name: expected the suggestion about its pair, got ${text}`);
}

// -- [no LineTerminator here] restrictions ------------------------------------

console.log("[no LineTerminator here] restrictions...");
{
  // ES2026 §15.5, §15.3, §15.9, §15.8 and §15.6: a line break is not allowed
  // between `yield` and `*`, before an arrow's `=>`, or after the `async` of
  // a method. The restriction holds with and without ASI.
  const yieldStar = "const o = { *g() { yield\n* [1]; } };\n";
  const beforeArrow: [string, string][] = [
    ["const f = (a)\n=> 1;\n", "parenthesized arrow parameters"],
    ["const f = ()\n=> 1;\n", "empty arrow parameters"],
    ["const f = (a): number\n=> 1;\n", "arrow return type"],
    ["const f = async (a)\n=> 1;\n", "async arrow parameters"],
    ["const f = async x\n=> 1;\n", "async arrow binding identifier"],
  ];
  for (const flags of [[], ["--compat-asi"]]) {
    const mode = flags.length > 0 ? " with --compat-asi" : "";
    assertSyntaxError(yieldStar, `line break between yield and *${mode}`, flags, {
      messageIncludes: 'Line break between "yield" and "*"',
      line: 2,
    });
    for (const [source, desc] of beforeArrow)
      assertSyntaxError(source, `line break before => after ${desc}${mode}`, flags, {
        messageIncludes: 'Line break before "=>"',
        line: 2,
      });
    // After a line break `async` is a property name, so the object literal is
    // missing a comma.
    assertSyntaxError(
      "const o = { async\nm() { return 1; } };\n",
      `line break after async in an object method${mode}`,
      flags,
      { line: 2 },
    );
    assertSyntaxError(
      "const o = { async\n*m() {} };\n",
      `line break after async in an object generator method${mode}`,
      flags,
      { line: 2 },
    );
  }

  // In a class, `async` followed by a line break is a field: ASI ends it
  // (tests/language/asi/class-members.js); without ASI it needs a semicolon.
  assertSyntaxError(
    "class C { async\nm() { return 1; } }\n",
    "line break after async in a class method without ASI",
    [],
    { line: 2 },
  );

  // What is invalid after `static` stays a SyntaxError. ES2026 §15.7 puts no
  // [no LineTerminator here] restriction after `static`, `get` or `set`, so
  // under ASI a line break ends none of them as a field name: after `static`,
  // a second `static` is the member's name and cannot be followed by `x = 1`
  // or a block, and a `get` or `set` takes the next line's `x` as its name
  // and then lacks its `(`. A decorator cannot be applied to a static block,
  // and none can follow `static` (decorators proposal): on the same line
  // under ASI, and after a line break without ASI, where nothing ends the
  // field named `static`.
  assertSyntaxError(
    "class C {\nstatic\nstatic x = 1\n}\n",
    "static followed by line break and static x = 1 under ASI",
    ["--compat-asi"],
    {
      messageIncludes:
        'Expected "(" for method, "=" for property assignment, or ";" for property declaration',
      line: 3,
      column: 8,
    },
  );
  assertSyntaxError(
    "class C {\nstatic\nstatic\n{}\n}\n",
    "static followed by line break, static, line break, and static block under ASI",
    ["--compat-asi"],
    {
      messageIncludes: "Expected method or property name",
      line: 4,
      column: 1,
    },
  );
  assertSyntaxError(
    "class C {\nstatic\nget\nx = 1\n}\n",
    "static followed by line break, get, line break, and field initializer under ASI",
    ["--compat-asi"],
    {
      messageIncludes: 'Expected "(" after getter name',
      line: 4,
      column: 3,
    },
  );
  assertSyntaxError(
    "class C {\nstatic\nset\nx = 1\n}\n",
    "static followed by line break, set, line break, and field initializer under ASI",
    ["--compat-asi"],
    {
      messageIncludes: 'Expected "(" after setter name',
      line: 4,
      column: 3,
    },
  );
  assertSyntaxError(
    "const dec = (v) => v;\nclass C {\n@dec\nstatic\n{}\n}\n",
    "decorator before static across line breaks on a static block under ASI",
    ["--compat-asi"],
    {
      messageIncludes: "Decorators cannot be applied to static blocks",
      line: 5,
      column: 1,
    },
  );
  assertSyntaxError(
    "const dec = (v) => v;\nclass C {\nstatic @dec x = 1\n}\n",
    "static followed by decorator on same line under ASI",
    ["--compat-asi"],
    {
      messageIncludes: "Expected method or property name",
      line: 3,
      column: 8,
    },
  );
  assertSyntaxError(
    "const dec = (v) => v;\nclass C {\nstatic\n@dec\nx = 1\n}\n",
    "static followed by line break and decorator without ASI",
    [],
    {
      messageIncludes: "Expected method or property name",
      line: 4,
      column: 1,
    },
  );
  assertSyntaxError(
    "class C {\naccessor\ny = 2;\n}\n",
    "accessor followed by line break and field without ASI",
    [],
    {
      messageIncludes:
        'Expected "(" for method, "=" for property assignment, or ";" for property declaration',
      line: 3,
      column: 1,
    },
  );
  assertSyntaxError(
    "const dec = (v) => v;\nclass C {\naccessor @dec x = 1;\n}\n",
    "accessor followed by decorator on same line under ASI",
    ["--compat-asi"],
    {
      messageIncludes: "Expected method or property name",
      line: 3,
      column: 10,
    },
  );
  assertSyntaxError(
    "const dec = (v) => v;\nclass C {\npublic static @dec x = 1;\n}\n",
    "public static followed by decorator on same line under ASI",
    ["--compat-asi"],
    {
      messageIncludes: "Expected method or property name",
      line: 3,
      column: 15,
    },
  );
  assertSyntaxError(
    "const dec = (v) => v;\nclass C {\npublic static\n@dec\nx = 1;\n}\n",
    "public static followed by line break and decorator without ASI",
    [],
    {
      messageIncludes: "Expected method or property name",
      line: 4,
      column: 1,
    },
  );
  assertSyntaxError(
    "class C { public static {} }\n",
    "public static followed by static block",
    [],
    {
      messageIncludes: "Expected method or property name",
      line: 1,
      column: 25,
    },
  );

  // ES2026 §15.5 and §12.10.1: under ASI, a bare yield ends at the line break,
  // so tokens that cannot start a statement (and binary + / - where no
  // statement can end, such as inside parentheses or brackets) are SyntaxErrors
  // at the token on the next line. On any line, a yield is never the operand
  // of a unary or binary operator or of `await`, nor a conditional's test
  // (§13.5 - §13.14, §15.8): the last three cases have no line break.
  const yieldLineBreakRejections: [string, string, string[], string, number, number][] = [
    [
      "const o = { *g() { (yield\n+1) } };\n",
      "parenthesized bare yield followed by +1 across line under ASI",
      ["--compat-asi"],
      'Expected ")" after expression',
      2,
      1,
    ],
    [
      "const o = { *g() { (yield\n-1) } };\n",
      "parenthesized bare yield followed by -1 across line under ASI",
      ["--compat-asi"],
      'Expected ")" after expression',
      2,
      1,
    ],
    [
      "const o = { *g() { [yield\n+1] } };\n",
      "array element bare yield followed by +1 across line under ASI",
      ["--compat-asi"],
      'Expected "]" after array elements',
      2,
      1,
    ],
    [
      "const o = { *g() { ({ a: yield\n+1 }) } };\n",
      "object property bare yield followed by +1 across line under ASI",
      ["--compat-asi"],
      'Expected "}" after object properties',
      2,
      1,
    ],
    [
      "const o = { *g() { f(yield\n+1) } };\n",
      "call argument bare yield followed by +1 across line under ASI",
      ["--compat-asi"],
      'Expected ")" after arguments',
      2,
      1,
    ],
    [
      "const o = { *g() { return `${yield\n+1}` } };\n",
      "template interpolation bare yield followed by +1 across line under ASI",
      ["--compat-asi"],
      'Expected "}" after template expression',
      2,
      1,
    ],
    [
      "const o = { *g() { for (yield\n+1; ; ) {} } };\n",
      "for-head bare yield followed by +1 across line under ASI",
      ["--compat-asi", "--compat-traditional-for-loop"],
      "Expected ';' after for-init expression",
      2,
      1,
    ],
    [
      "const o = { *g() { yield\n% 2 } };\n",
      "bare yield followed by % across line under ASI",
      ["--compat-asi"],
      "Expected expression",
      2,
      1,
    ],
    [
      "const o = { *g() { yield\n** 2 } };\n",
      "bare yield followed by ** across line under ASI",
      ["--compat-asi"],
      "Expected expression",
      2,
      1,
    ],
    [
      "const o = { *g() { yield\nin x } };\n",
      "bare yield followed by in across line under ASI",
      ["--compat-asi"],
      "Expected expression",
      2,
      1,
    ],
    [
      "const o = { *g() { yield\n= 1 } };\n",
      "bare yield followed by = across line under ASI",
      ["--compat-asi"],
      "Expected expression",
      2,
      1,
    ],
    [
      "const o = { *g() { yield\n? 1 : 2 } };\n",
      "bare yield followed by ? across line under ASI",
      ["--compat-asi"],
      "Expected expression",
      2,
      1,
    ],
    [
      "const o = { *g() { yield ? 1 : 2; } };\n",
      "bare yield followed by ? on the same line",
      [],
      "Expected expression",
      1,
      26,
    ],
    [
      "const o = { *g() { return 1 + yield 2; } };\n",
      "unparenthesized yield as binary operand",
      [],
      "An arrow function or yield expression must be parenthesized to be an operand",
      1,
      31,
    ],
    [
      "const o = { async *g() { return await yield; } };\n",
      "unparenthesized yield as await operand",
      [],
      "An arrow function or yield expression must be parenthesized to be an operand",
      1,
      39,
    ],
  ];
  for (const [source, desc, flags, messageIncludes, line, column] of yieldLineBreakRejections) {
    assertSyntaxError(source, desc, flags, { messageIncludes, line, column });
  }
}

// -- Unsupported/default-disabled syntax errors by default ----------------------

console.log("Unsupported/default-disabled syntax errors by default...");
{
  const cases = [
    {
      desc: "var declaration",
      source: 'var skipped = 1;\nconsole.log("after");\n',
      message: "'var' declarations are not supported",
      expectedWarningOutput: "after\n",
    },
    {
      desc: "function declaration",
      source: 'function skipped() { return 1; }\nconsole.log("after");\n',
      message: "'function' declarations are not supported",
      expectedWarningOutput: "after\n",
    },
    {
      desc: "loose equality",
      source: "console.log(1 == 1);\n",
      message: "'==' (loose equality) is not supported",
      expectedWarningOutput: "undefined\n",
    },
    {
      desc: "loose inequality",
      source: "console.log(1 != 1);\n",
      message: "'!=' (loose inequality) is not supported",
      expectedWarningOutput: "undefined\n",
    },
    {
      desc: "traditional for-loop",
      source: 'for (let i = 0; i < 1; i++) { console.log("skip"); }\nconsole.log("after");\n',
      message: "Traditional 'for(;;)' loops are not supported",
      expectedWarningOutput: "after\n",
    },
    {
      desc: "for-in loop",
      source: 'for (const key in { a: 1 }) { console.log(key); }\nconsole.log("after");\n',
      message: "'for...in' loops are not supported",
      expectedWarningOutput: "after\n",
    },
    {
      desc: "while loop",
      source: 'while (false) { console.log("skip"); }\nconsole.log("after");\n',
      message: "'while' loops are not supported",
      expectedWarningOutput: "after\n",
    },
    {
      desc: "do-while loop",
      source: 'do { console.log("skip"); } while (false);\nconsole.log("after");\n',
      message: "'do...while' loops are not supported",
      expectedWarningOutput: "after\n",
    },
    {
      desc: "with statement",
      source: 'with ({ value: 1 }) { console.log(value); }\nconsole.log("after");\n',
      message: "'with' statements require --compat-non-strict-mode",
      expectedWarningOutput: "after\n",
    },
    {
      desc: "label statement",
      source: 'label: console.log("skip");\nconsole.log("after");\n',
      message: "Labeled statements are not supported",
      expectedWarningOutput: "skip\nafter\n",
    },
  ];

  for (const { desc, source, message, expectedWarningOutput } of cases) {
    const defaultRes = runLoaderJson(source);
    if (defaultRes.exitCode === 0)
      throw new Error(`${desc}: unsupported syntax should fail by default`);
    if (defaultRes.json.ok !== false || defaultRes.json.error?.type !== "SyntaxError")
      throw new Error(`${desc}: expected SyntaxError JSON, got ${JSON.stringify(defaultRes.json.error)}`);
    if (!String(defaultRes.json.error?.message ?? "").includes(message))
      throw new Error(`${desc}: expected message containing ${message}, got ${defaultRes.json.error?.message}`);

    const warningRes = runLoaderJson(source, ["--warning-unsupported-features"]);
    if (warningRes.exitCode !== 0)
      throw new Error(`${desc}: --warning-unsupported-features should recover, got exit ${warningRes.exitCode}`);
    if (warningRes.json.ok !== true)
      throw new Error(`${desc}: warning recovery should succeed, got ${JSON.stringify(warningRes.json.error)}`);
    if (normalizeLineEndings(warningRes.json.output) !== expectedWarningOutput)
      throw new Error(
        `${desc}: expected warning recovery output ${JSON.stringify(expectedWarningOutput)}, got ${JSON.stringify(warningRes.json.output)}`,
      );
  }

  const sourceBeforeDeclaration = [
    "var skipped = 1",
    "const after = 2;",
    "console.log(after);",
    "",
  ].join("\n");
  const warningAsiRes = runLoaderJson(sourceBeforeDeclaration, ["--warning-unsupported-features", "--compat-asi"]);
  if (warningAsiRes.exitCode !== 0)
    throw new Error(`warning recovery with ASI should preserve the following declaration`);
  if (normalizeLineEndings(warningAsiRes.json.output) !== "2\n")
    throw new Error(`Expected warning ASI recovery output 2, got: ${warningAsiRes.json.output}`);

  // `asserts` at the end of a line begins no assertion: its operand goes on
  // its line, as TypeScript reads it, so the nested return-typed arrow ends
  // there and the conditional around it is refused, with or without ASI
  // (#3608). The other type operators read on across the line break
  // (tests/language/types-as-comments/conditional-arrow-return-types.ts).
  for (const flags of [[], ["--compat-asi"]]) {
    assertSyntaxError("const c = 1, a = 2;\nconst v = c ? (p): unknown => c ? (q): asserts\nq => a : 1 : 2;\n",
      `a nested return type ending its line with asserts (${flags.join(" ") || "no options"})`, flags, { line: 3 });
  }

  // The return type after a `:` is read once for the type operators that end
  // its lines, not once for each (#3608): one read of 4,000 such lines takes
  // about as long as eight reads of 500 (scripts/test-cli/growth.ts), 0.8 to 1.1
  // times in five checks on Linux x86_64. On a build that reads the type at each
  // line it took 9.7 times as long, in two checks there.
  const returnTypeTmp = mkdtemp("goccia-return-type-growth-");
  try {
    expectGrowsLinearly("a nested return type with a type operator at the end of each line", returnTypeTmp,
      parseWork({ before: "const v = c ? (p): unknown => c ? (q): ", open: "keyof\n", inner: "T", close: "", after: " => a : 1 : 2;\n" },
        { fileName: "t.ts" }),
      500, { bound: 3, timeout: 180_000 });
  } finally {
    clean(returnTypeTmp);
  }

  const warningAsiOperatorNameRes = runLoaderJson("var a = keyof\nconsole.log(\"next\")\n", [
    "--warning-unsupported-features",
    "--compat-asi",
  ]);
  if (warningAsiOperatorNameRes.exitCode !== 0)
    throw new Error(`warning recovery with ASI after var initializer named keyof should succeed`);
  if (normalizeLineEndings(warningAsiOperatorNameRes.json.output) !== "next\n")
    throw new Error(
      `Expected warning ASI recovery output "next" after keyof, got: ${warningAsiOperatorNameRes.json.output}`,
    );

  const nonNullVarSource = [
    "const o = { n: 8 };",
    "let ran = false;",
    "var a = o.n! / 2",
    "ran = true;",
    "console.log(ran);",
    "",
  ].join("\n");
  const nonNullVarAsiRes = runLoaderJson(nonNullVarSource, [
    "--warning-unsupported-features",
    "--compat-asi",
  ]);
  if (nonNullVarAsiRes.exitCode !== 0)
    throw new Error(`warning recovery with ASI after var non-null division should succeed`);
  if (normalizeLineEndings(nonNullVarAsiRes.json.output) !== "true\n")
    throw new Error(
      `Expected warning ASI recovery output "true" after non-null division, got: ${nonNullVarAsiRes.json.output}`,
    );

  const nonNullVarNoAsiRes = runLoaderJson(nonNullVarSource, [
    "--warning-unsupported-features",
  ]);
  // Without ASI the skipped `var` is read as --compat-var reads it, which
  // needs a `;` before the next line (#3585).
  if (nonNullVarNoAsiRes.exitCode !== 1 || nonNullVarNoAsiRes.json.output?.length ||
      nonNullVarNoAsiRes.json.error?.message !== 'Expected ";" after variable declaration' ||
      nonNullVarNoAsiRes.json.error?.line !== 4 || nonNullVarNoAsiRes.json.error?.column !== 1)
    throw new Error(
      `warning recovery without ASI after var non-null division should be the --compat-var SyntaxError at 4:1, got exit=${nonNullVarNoAsiRes.exitCode} json=${JSON.stringify(nonNullVarNoAsiRes.json)}`,
    );

  const compatVarAsiRes = runLoaderJson(sourceBeforeDeclaration, ["--compat-asi", "--compat-var"]);
  if (compatVarAsiRes.exitCode !== 0)
    throw new Error(`compat-var with ASI should parse var without an explicit semicolon`);
  if (compatVarAsiRes.json.ok !== true)
    throw new Error(`compat-var with ASI should succeed, got: ${JSON.stringify(compatVarAsiRes.json)}`);
  if (normalizeLineEndings(compatVarAsiRes.json.output) !== "2\n")
    throw new Error(`Expected compat-var ASI output 2, got: ${compatVarAsiRes.json.output}`);

  const compatVarNoAsiRes = runLoaderJson(sourceBeforeDeclaration, ["--compat-var"]);
  if (compatVarNoAsiRes.exitCode === 0)
    throw new Error(`compat-var without ASI should require a semicolon before the following declaration`);
  if (compatVarNoAsiRes.json.ok !== false)
    throw new Error(`compat-var without ASI should fail, got: ${JSON.stringify(compatVarNoAsiRes.json)}`);
  if (compatVarNoAsiRes.json.error?.type !== "SyntaxError")
    throw new Error(`Expected SyntaxError without ASI, got: ${compatVarNoAsiRes.json.error?.type}`);
}

// -- await outside [+Await] code (ADR 0230 for await using) --------------------

// ES2027 §14.3.1 / §14.7.5: an await using declaration and a
// for (await using ...) head are [+Await] grammar only. Script code refuses
// them outside async functions, in a block too, and a class static block
// refuses them in every goal (§15.7.1); a synchronous function has no await.
// ES2026 §15.8 / §14.7.5: an await expression and a for await head are the
// same. Script code can name a variable `await`, so there an await expression
// is refused where the token after `await` cannot go on after a name; module
// code cannot, so there any operand shows that the operator was meant.
// Each is the parser's SyntaxError at the `await`, with its caret and
// suggestion, not the compiler's internal error nor a missing `;` or `)`.
console.log("await outside [+Await] code...");
{
  const SCRIPT_HINT = "Wrap it in an async function, or run the file as a module";
  const SYNC_HINT = "Wrap in an async function or use 'using' for synchronous disposal";
  const ASYNC_HINT = "Make the enclosing function async (a constructor, getter or setter cannot be)";
  const BODY_HINT = "Await the value in the body of an async function";
  const AWAIT_SYNC = "'await' is only valid in async functions and at the top level of modules";
  const FOR_AWAIT_SYNC = "'for await' is only valid in async functions and at the top level of modules";
  const SCRIPT = ["--source-type=script"];
  const MODULE = ["--source-type=module"];
  // In a synchronous function, every operand that cannot follow a name
  const operands = [
    "1", "1n", "'s'", "true", "false", "null", "this", "new Map()", "class {}", "import('./x.js')", "{}",
    "typeof 1", "void 0", "~1", "delete box.x", "#x in box", "load()", "from()", "async () => {}", "x => x",
    "await load()",
  ].flatMap((operand) =>
    [[], MODULE].map((args) =>
      [`await ${operand} in a synchronous function (${mode(args)})`, `const f = () => {\n  await ${operand};\n};\n`,
        args, AWAIT_SYNC, 2, 3, ASYNC_HINT] as const));
  // Wherever the expression stands, the `await` is reported and not what the
  // code around it misses
  const positions = ([
    ["an initializer", "const f = () => { const r = await load(); };\n", 29],
    ["a return value", "const f = () => { return await load(); };\n", 26],
    ["a concise body", "const f = () => await load();\n", 17],
    ["an argument", "const f = () => { use(await load()); };\n", 23],
    ["a condition", "const f = () => { if (await load()) {} };\n", 23],
    ["a template", "const f = () => `${await load()}`;\n", 20],
    ["a for-of iterable", "const f = () => { for (const x of await load()) {} };\n", 35],
    ["a binary operand", "const f = () => 1 + await load();\n", 21],
    ["a method", "class C { m() { await load(); } }\n", 17],
    ["a statement in a constructor", "class C { constructor() { await load(); } }\n", 27],
    ["a statement in a getter", "const o = { get x() { return await load(); } };\n", 30],
    ["a statement in a setter", "const o = { set x(v) { await load(); } };\n", 24],
    ["a callback in an async function", "const f = async () => { xs.forEach((x) => { await load(x); }); };\n", 45],
    ["a statement in a function in a class field initializer", "class C { x = () => { await load(); }; }\n", 23],
    ["a statement in a function in a parameter default", "const f = (a = () => { await load(); }) => a;\n", 24],
  ] as const).map(([where, source, column]) =>
    [`an await expression as ${where}`, source, [], AWAIT_SYNC, 1, column, ASYNC_HINT] as const);
  // These two have no await in a module or an async function either, so the
  // message names them
  const constructs = ([
    ["a class field initializer", "class C { x = await load(); }\n", 15],
    ["a class field initializer", "const f = async () => { class C { static #x = [await load()]; } };\n", 48],
    ["a class field initializer", "const f = (a = class { x = await load(); }) => a;\n", 28],
    ["function parameters", "const f = (a = await load()) => a;\n", 16],
    ["function parameters", "const f = ({ a = await load() }) => a;\n", 18],
    ["function parameters", "const o = { m(a = await load()) {} };\n", 19],
    ["function parameters", "class C { x = (a = await load()) => a; }\n", 20],
    // a setter's parameter is the setter's own code, whatever is around it (#2841)
    ["function parameters", "const o = { set x(a = await 1) {} };\n", 23],
    ["function parameters", "class C { set x(a = await 1) {} }\n", 21],
    ["function parameters", "class C { static set x({ a = await 1 }) {} }\n", 30],
    ["function parameters", "class C { x = { set y(a = await 1) {} }; }\n", 27],
    ["function parameters", "class C { static { ({ set x(a = await 1) {} }); } }\n", 33],
    ["function parameters", "const f = async () => ({ set x(a = await 1) {} });\n", 36],
  ] as const).flatMap(([where, source, column]) =>
    [[], SCRIPT, MODULE].map((args) =>
      [`await in ${where}: ${JSON.stringify(source)} (${mode(args)})`, source, args,
        `await is not allowed in ${where}`, 1, column, BODY_HINT] as const));
  for (const [desc, source, args, message, line, column, hint] of [
    ...operands,
    ...positions,
    ...constructs,
    ["a for await without a parenthesis in a synchronous function", "const f = () => { for await x; };\n", [],
      FOR_AWAIT_SYNC, 1, 23, ASYNC_HINT],
    ["a for await in a synchronous function", "const f = () => {\n  for await (const x of xs) {}\n};\n", [],
      FOR_AWAIT_SYNC, 2, 7, ASYNC_HINT],
    ["a for await in a static block in a synchronous function",
      "const f = () => { class C { static { for await (const x of xs) {} } } };\n", [],
      "await is not allowed in a class static block", 1, 42, ""],
    ["a top-level await in a Script", "await load();\n", SCRIPT,
      "'await' is only valid in async functions and modules", 1, 1, SCRIPT_HINT],
    // valid in a Script, which can name a variable `await`
    ["await (x) in a Module's synchronous function", "const f = () => { await (load()); };\n", MODULE,
      AWAIT_SYNC, 1, 19, ASYNC_HINT],
    ["await [x] after an import", "import 'goccia';\nconst f = () => { await [load()]; };\n", [],
      AWAIT_SYNC, 2, 19, ASYNC_HINT],
    ["await and an operand on the next line in a Module", "const f = () => { await\nload(); };\n", MODULE,
      AWAIT_SYNC, 1, 19, ASYNC_HINT],
    // a setter's parameter takes no yield from the generator around it (#2841)
    ["yield and an operand in a setter's parameter in a generator",
      "const o = { *g() { return { set x(a = yield 1) {} }; } };\n", [],
      "Expected \")\" after setter parameter", 1, 45, ""],
    // no operand: a Module is told that `await` cannot be a name
    ["await as a name in a setter's parameter in an async function in a Module",
      "const f = async () => ({ set x(a = await) {} });\n", MODULE,
      "Module code must not use await as an identifier", 1, 36, ""],
    ["await as a name in a Module", "const f = () => { use(await); };\n", MODULE,
      "Module code must not use await as an identifier", 1, 23, ""],
    ["a top-level await using in a Script", "await using r = null;\n", ["--source-type=script"],
      "'await using' is only valid in async functions and modules", 1, 1, SCRIPT_HINT],
    ["an await using in a Script's block", "{ await using r = null; }\n", ["--source-type=script"],
      "'await using' is only valid in async functions and modules", 1, 3, SCRIPT_HINT],
    ["a for (await using ...) head in a Script's block", "{ for (await using r of []) {} }\n", ["--source-type=script"],
      "'for (await using ...)' is only valid in async functions and modules", 1, 8, SCRIPT_HINT],
    ["an await using in a class static block", "class C { static { await using r = null; } }\n", [],
      "await is not allowed in a class static block", 1, 20, ""],
    ["an await using in a synchronous function", "const f = () => {\n  await using r = null;\n};\n",
      ["--source-type=module"],
      "'await using' is only valid in async functions and at the top level of modules", 2, 3, SYNC_HINT],
  ] as const) {
    const { exitCode, json } = runLoaderJson(source, [...args]);
    if (exitCode !== 1 || json.error?.type !== "SyntaxError" || json.error?.message !== message ||
        json.error?.line !== line || json.error?.column !== column)
      throw new Error(`${desc} should be "${message}" at ${line}:${column}, got ${JSON.stringify(json.error)}`);
    const text = spawnSync([RUNNER, ...args, "-"], {
      stdin: new TextEncoder().encode(source),
      stdout: "pipe",
      stderr: "pipe",
    });
    const out = normalizeLineEndings(text.stdout.toString() + text.stderr.toString());
    if (text.exitCode === 0 || !out.includes("^") || (hint !== "" && !out.includes(`Suggestion: ${hint}`)))
      throw new Error(`${desc} should show a caret${hint ? ` and the suggestion "${hint}"` : ""}, got: ${out}`);
  }
}

// -- Statement-leading await/async before `/` (#2707) -------------------------
console.log("Statement-leading await/async before `/`...");
{
  for (const [desc, source, args, message, line, column] of [
    ["await / 2 in an async arrow body", "const f = async () => { await / 2; };\n", [],
      "Unterminated regular expression literal", 1, 38],
    ["await / 2 in a module with export", "export {}; await / 2;\n", [],
      "Unterminated regular expression literal", 1, 22],
    ["await / 2 with explicit --source-type=module", "await / 2;\n", ["--source-type=module"],
      "Unterminated regular expression literal", 1, 11],
    ["malformed export async / 2 reports export syntax error, not unterminated regex",
      "export async / 2;\n", ["--source-type=module"],
      'Expected "{", "const", "let", or "var" after "export"', 1, 8],
    // A line that starts with `/` continues the awaited expression, so this
    // awaits `using / 2 /`, which has no right operand.
    ["await using, a line break, then /2/; in an async arrow body",
      "const f = async () => {\n  await using\n  /2/;\n};\n", [],
      "Expected expression", 3, 6],
    // In a Script `await` is a name, so `await of` starts a for-of head whose
    // target is that name, and the `;` is where an expression is missing.
    ["for (await of; false; ) at the top level of an explicit Script",
      "for (await of; false; ) {}\n", ["--source-type=script", "--compat-traditional-for-loop"],
      "Expected expression", 1, 14],
  ] as const) {
    const { exitCode, json } = runLoaderJson(source, [...args]);
    if (exitCode !== 1 || json.error?.type !== "SyntaxError" || json.error?.message !== message ||
        json.error?.line !== line || json.error?.column !== column)
      throw new Error(`${desc} should be "${message}" at ${line}:${column}, got ${JSON.stringify(json.error)}`);
  }

  // Inside a class static block, `await` is an operator (then rejected as a
  // static-block early error, ES2026 §15.7.1), so `for (await of; false; ) {}`
  // must stay a traditional for-head whose init is `await of`, not a for-of
  // head that fails with "Expected expression" at `;`.
  for (const [desc, source, args] of [
    ["for (await of; false; ) in a top-level static block with --source-type=script",
      "class C { static { for (await of; false; ) {} } }\n",
      ["--source-type=script", "--compat-traditional-for-loop"]],
    ["for (await of; false; ) in a static block inside a synchronous function",
      "const f = () => { class C { static { for (await of; false; ) {} } } };\n",
      ["--source-type=script", "--compat-traditional-for-loop"]],
  ] as const) {
    const { exitCode, json } = runLoaderJson(source, [...args]);
    if (exitCode !== 1 || json.error?.type !== "SyntaxError" ||
        json.error?.message !== "await is not allowed in a class static block")
      throw new Error(`${desc} should be "await is not allowed in a class static block", got ${JSON.stringify(json.error)}`);
  }

  // With --warning-unsupported-features, a traditional for(;;) header starting
  // with `await` followed by `/` must skip the loop with its warning and run
  // the code after it, in both [+Await] (regex) and Script/sync-function
  // (division) contexts.
  const traditionalForWarning =
    "Warning: Traditional 'for(;;)' loops are not supported by default in GocciaScript";
  for (const [desc, source, args] of [
    ["for (await /x/g; false;) in an async arrow",
      'const f = async () => { for (await /x/g; false;) {} console.log("after"); }; f();\n', []],
    ["for (await /[)]/; false;) in an async arrow",
      'const f = async () => { for (await /[)]/; false;) {} console.log("after"); }; f();\n', []],
    ["for (await /x/.test(s); false;) in an async arrow",
      'const s = "x"; const f = async () => { for (await /x/.test(s); false;) {} console.log("after"); }; f();\n', []],
    ["for (await newline /x/g; false;) in an async arrow",
      'const f = async () => { for (await\n/x/g; false;) {} console.log("after"); }; f();\n', []],
    ["for (await /x/g; false;) in an async function",
      'const f = async function() { for (await /x/g; false;) {} console.log("after"); }; f();\n',
      ["--compat-function"]],
    ["for (await /x/g; false;) at bare top level",
      'for (await /x/g; false;) {}\nconsole.log("after");\n', []],
    ["for (await /x/g; false;) in a module with export",
      'export {};\nfor (await /x/g; false;) {}\nconsole.log("after");\n', []],
    ["for (await /x/g; false;) with explicit --source-type=module",
      'for (await /x/g; false;) {}\nconsole.log("after");\n', ["--source-type=module"]],
    ["for (await /x/g; false;) after top-level await in a detected module",
      'await 0;\nfor (await /x/g; false;) {}\nconsole.log("after");\n', []],
    ["for (await /[)]/; false;) in an async arrow inside a module",
      'export {};\nconst f = async () => { for (await /[)]/; false;) {} console.log("after"); }; f();\n', []],
    ["for (await /x/g; false;) in an explicit Script",
      'let await = 10, x = 2, g = 1;\nfor (await /x/g; false;) {}\nconsole.log("after");\n',
      ["--source-type=script"]],
    ["for (await / 2; false;) in an explicit Script",
      'let await = 10;\nfor (await / 2; false;) {}\nconsole.log("after");\n',
      ["--source-type=script"]],
    ["for (await / 2 / 5; false;) in an explicit Script",
      'let await = 20;\nfor (await / 2 / 5; false;) {}\nconsole.log("after");\n',
      ["--source-type=script"]],
    ["for (await /x/g; false;) in a synchronous function",
      'function f(await) { let x = 2, g = 1; for (await /x/g; false;) {} console.log("after"); }\nf(10);\n',
      ["--compat-function"]],
    ["for (await / 2; false;) in a detected Script with declared await",
      'let await = 10;\nfor (await / 2; false;) {}\nconsole.log("after");\n', []],
    ["for (; yield / 2;) in a non-strict Script outside a generator",
      'var yield = 10;\nfor (; yield / 2;) {}\nconsole.log("after");\n',
      ["--source-type=script", "--compat-var", "--compat-non-strict-mode"]],
  ] as const) {
    const warningArgs = [...args, "--warning-unsupported-features"];
    const { exitCode, json } = runLoaderJson(source, warningArgs);
    if (exitCode !== 0 || json.ok !== true || normalizeLineEndings(json.output) !== "after\n")
      throw new Error(
        `${desc} (--warning-unsupported-features) should skip loop and print "after", got exit=${exitCode} json=${JSON.stringify({ ok: json.ok, output: json.output, error: json.error })}`,
      );
    const plain = spawnSync([RUNNER, ...warningArgs], {
      stdin: new TextEncoder().encode(source),
      stdout: "pipe",
      stderr: "pipe",
    });
    const plainOut = `${plain.stdout.toString()}${plain.stderr.toString()}`;
    if (plain.exitCode !== 0 || !plainOut.includes(traditionalForWarning) ||
        !containsLine(plain.stdout.toString(), "after"))
      throw new Error(
        `${desc} (--warning-unsupported-features) should print warning and "after", got exit=${plain.exitCode} out=${plainOut}`,
      );
  }

  // In [+Await] contexts, `for (await / 2; false;) {}` still has an
  // unterminated regular expression literal even under warning recovery.
  for (const [desc, source, args, line, column] of [
    ["for (await / 2; false;) in an async arrow with --warning-unsupported-features",
      'const f = async () => { for (await / 2; false;) {} console.log("after"); }; f();\n',
      ["--warning-unsupported-features"], 1, 81],
    ["for (await / 2; false;) in a module with export and --warning-unsupported-features",
      'export {};\nfor (await / 2; false;) {}\nconsole.log("after");\n',
      ["--warning-unsupported-features"], 2, 27],
    ["for (await / 2; false;) with --source-type=module and --warning-unsupported-features",
      'for (await / 2; false;) {}\nconsole.log("after");\n',
      ["--source-type=module", "--warning-unsupported-features"], 1, 27],
  ] as const) {
    const { exitCode, json } = runLoaderJson(source, [...args]);
    if (exitCode !== 1 || json.error?.type !== "SyntaxError" ||
        json.error?.message !== "Unterminated regular expression literal" ||
        json.error?.line !== line || json.error?.column !== column)
      throw new Error(
        `${desc} should be "Unterminated regular expression literal" at ${line}:${column}, got ${JSON.stringify(json.error)}`,
      );
  }

  // The skip over an unsupported statement's parenthesised header reads a `/`
  // after an operand as division and a `/` where an operand is due as a
  // regular expression, so a header that divides is skipped with its warning
  // like any other.
  for (const [desc, source] of [
    ["while (a / 2 > 100)", 'let a = 10;\nwhile (a / 2 > 100) {}\nconsole.log("after");\n'],
    ["do {} while (a / 2 > 100)", 'let a = 10;\ndo {} while (a / 2 > 100);\nconsole.log("after");\n'],
    ["for (; a / 2 > 100;)", 'let a = 10;\nfor (; a / 2 > 100;) {}\nconsole.log("after");\n'],
    ["for (; (a) / 2 / a++ > 100;)", 'let a = 10;\nfor (; (a) / 2 / a++ > 100;) {}\nconsole.log("after");\n'],
    ["while (/[)]/.test(s) && a / 2 > 100)",
      'let a = 10, s = "q";\nwhile (/[)]/.test(s) && a / 2 > 100) {}\nconsole.log("after");\n'],
  ] as const) {
    const { exitCode, json } = runLoaderJson(source, ["--warning-unsupported-features"]);
    if (exitCode !== 0 || json.ok !== true || normalizeLineEndings(json.output) !== "after\n")
      throw new Error(
        `${desc} (--warning-unsupported-features) should be skipped and print "after", got exit=${exitCode} json=${JSON.stringify({ ok: json.ok, output: json.output, error: json.error })}`,
      );
  }
}

// -- An import or export declaration inside a statement ----------------------

// ES2026 §16.2: an import or export declaration is a ModuleItem, so one in a
// block or a function body is a SyntaxError at its keyword, in a Module and in
// a Script alike (a Script once reported the compiler's internal statement
// kind). A type-only one there is refused the same way, as tsc refuses it
// (TS1232, TS1233, TS1184); at the top level, and as a nested type alias or
// interface without export, it is erased.
console.log("An import or export declaration inside a statement...");
{
  for (const sourceType of ["module", "script"]) {
    for (const [desc, source, keyword, line, column] of [
      ["an import in a block", '{ import { x } from "./x.js"; }\n', "import", 1, 3],
      ["an import in an arrow body", 'const f = () => {\n  import "./x.js";\n};\n', "import", 2, 3],
      ["an export in an if body", "if (true) { export const a = 1; }\n", "export", 1, 13],
      ["a decorated export in a block", "const d = (c) => c;\n{ @d export class C {} }\n", "export", 2, 6],
      ["a re-export in a block", '{ export { a } from "./x.js"; }\n', "export", 1, 3],
      ["a star re-export in a block", '{ export * from "./x.js"; }\n', "export", 1, 3],
      ["a default export in a block", "{ export default 1; }\n", "export", 1, 3],
      ["an import in a try block", 'try {\n  import "./x.js";\n} catch {}\n', "import", 2, 3],
      ["an export in a catch block", "try {} catch {\n  export const a = 1;\n}\n", "export", 2, 3],
      ["an export in a finally block", "try {} finally {\n  export default 1;\n}\n", "export", 2, 3],
      ["an export in a switch case", "switch (1) {\n  case 1:\n    export const a = 1;\n}\n", "export", 3, 5],
      ["an import in a for-of body", 'for (const x of [1]) {\n  import "./x.js";\n}\n', "import", 2, 3],
      ["an import in a class method", 'class C {\n  m() {\n    import "./x.js";\n  }\n}\n', "import", 3, 5],
      ["an export in a class method", "class C {\n  m() {\n    export const a = 1;\n  }\n}\n", "export", 3, 5],
      ["an export in a class getter", "class C {\n  get x() {\n    export { a };\n  }\n}\n", "export", 3, 5],
      ["an import in a class static block", 'class C {\n  static {\n    import "./x.js";\n  }\n}\n', "import", 3, 5],
      ["an export in a class static block", "class C {\n  static {\n    export const a = 1;\n  }\n}\n", "export", 3, 5],
      ["an export in an object method", "const o = {\n  m() {\n    export const a = 1;\n  }\n};\n", "export", 3, 5],
      ["an import type in a block", '{ import type { T } from "./x.js"; }\n', "import", 1, 3],
      ["a default import type in a block", '{ import type T from "./x.js"; }\n', "import", 1, 3],
      ["a namespace import type in a block", '{ import type * as ns from "./x.js"; }\n', "import", 1, 3],
      ["an import type in an arrow body", 'const f = () => {\n  import type { T } from "./x.js";\n};\n', "import", 2, 3],
      ["an export type list in a block", "{ type T = 1; export type { T }; }\n", "export", 1, 15],
      ["an export type re-export in a block", '{ export type { T } from "./x.js"; }\n', "export", 1, 3],
      ["an export type star in a block", '{ export type * from "./x.js"; }\n', "export", 1, 3],
      ["an exported type alias in a block", "{ export type T = number; }\n", "export", 1, 3],
      ["an exported interface in an if body", "if (true) {\n  export interface I {}\n}\n", "export", 2, 3],
      ["an exported ambient declaration in a block", "{ export declare const d: number; }\n", "export", 1, 3],
    ] as const) {
      const { exitCode, json } = runLoaderJson(source, [`--source-type=${sourceType}`]);
      const message = `An ${keyword} declaration may only appear at the top level of a module`;
      if (exitCode !== 1 || json.error?.type !== "SyntaxError" || json.error?.message !== message ||
          json.error?.line !== line || json.error?.column !== column)
        throw new Error(`${desc} (${sourceType}) should be "${message}" at ${line}:${column}, got ${JSON.stringify(json.error)}`);
    }
    for (const [desc, source, keyword, line, column, extraFlags] of [
      ["an import in a function body", 'function f() {\n  import "./x.js";\n}\n', "import", 2, 3, ["--compat-function"]],
      ["an export in a function body", "function f() {\n  export const a = 1;\n}\n", "export", 2, 3, ["--compat-function"]],
      ["an export in an async function body", "async function f() {\n  export default 1;\n}\n", "export", 2, 3, ["--compat-function"]],
      ["an import in a generator body", 'function* g() {\n  import { x } from "./x.js";\n}\n', "import", 2, 3, ["--compat-function"]],
      ["an export in a large lazy-parsed function body", `function f() {\n${"  const x = 1;\n".repeat(400)}  export const a = 1;\n}\n`, "export", 402, 3, ["--compat-function"]],
      ["an export in a while body", 'while (false) {\n  export * from "./x.js";\n}\n', "export", 2, 3, ["--compat-while-loops"]],
      ["an import in a do-while body", 'do {\n  import "./x.js";\n} while (false);\n', "import", 2, 3, ["--compat-while-loops"]],
      ["an export in a traditional for body", "for (let i = 0; i < 1; i += 1) {\n  export const a = 1;\n}\n", "export", 2, 3, ["--compat-traditional-for-loop"]],
      ["an import in a for-in body", 'for (const k in {}) {\n  import "./x.js";\n}\n', "import", 2, 3, ["--compat-for-in-loop"]],
    ] as const) {
      const { exitCode, json } = runLoaderJson(source, [`--source-type=${sourceType}`, ...extraFlags]);
      const message = `An ${keyword} declaration may only appear at the top level of a module`;
      if (exitCode !== 1 || json.error?.type !== "SyntaxError" || json.error?.message !== message ||
          json.error?.line !== line || json.error?.column !== column)
        throw new Error(`${desc} (${sourceType}) should be "${message}" at ${line}:${column}, got ${JSON.stringify(json.error)}`);
    }
    // An export the parse skips under --warning-unsupported-features is refused nested, as every nested export is
    const skipped = runLoaderJson("{ export function f() {} }\n", [`--source-type=${sourceType}`, "--warning-unsupported-features"]);
    if (skipped.exitCode !== 1 || skipped.json.error?.type !== "SyntaxError" ||
        skipped.json.error?.message !== "An export declaration may only appear at the top level of a module" ||
        skipped.json.error?.line !== 1 || skipped.json.error?.column !== 3)
      throw new Error(`a skipped nested export (${sourceType}) should be refused at 1:3, got ${JSON.stringify(skipped.json.error)}`);
    const erased = runLoaderJson(
      'import type { T } from "./x.js";\nexport type { T };\n{ type U = 1; interface I {} }\nconsole.log("ran");\n',
      [`--source-type=${sourceType}`]);
    if (erased.exitCode !== 0 || normalizeLineEndings(erased.json.output) !== "ran\n")
      throw new Error(`top-level type-only declarations and a nested type alias (${sourceType}) should stay erased, got ${JSON.stringify(erased.json)}`);
  }
}

// -- A reserved word as an import binding -----------------------------------

// ES2026 §16.2.2: an ImportSpecifier without `as` is an ImportedBinding, a
// BindingIdentifier, so `import { default }` is a SyntaxError at the name, as
// a type-only one is (tsc: "Identifier expected"). With `as`, any module
// export name may come first. Module code is strict, so every import binding
// also refuses the strict-mode reserved words, `yield` included (§13.1.1).
console.log("A reserved word as an import binding...");
{
  const reserved = (name: string) => `'${name}' is a reserved word and cannot be an import binding`;
  const strict = (name: string) => `Strict mode code must not bind reserved word '${name}'`;
  for (const [source, message, column] of [
    ['import { default } from "./x.js";\n', reserved("default"), 10],
    ['import { if } from "./x.js";\n', reserved("if"), 10],
    ['import { let } from "./x.js";\n', reserved("let"), 10],
    ['import d, { default } from "./x.js";\n', reserved("default"), 13],
    ['import { x, default } from "./x.js";\n', reserved("default"), 13],
    ['import { type default } from "./x.js";\n', reserved("default"), 15],
    ['import { d\\u0065fault } from "./x.js";\n', "Keyword must not contain escaped characters", 10],
    ['import { static } from "./x.js";\n', strict("static"), 10],
    ['import { await } from "./x.js";\n', "Module code must not use await as an identifier", 10],
    ['import { yield } from "./x.js";\n', strict("yield"), 10],
    ['import { type yield } from "./x.js";\n', strict("yield"), 15],
    ['import { x as yield } from "./x.js";\n', strict("yield"), 15],
    ['import yield from "./x.js";\n', strict("yield"), 8],
    ['import * as yield from "./x.js";\n', strict("yield"), 13],
    ['import defer * as yield from "./x.js";\n', strict("yield"), 19],
    ['import source yield from "./x.js";\n', strict("yield"), 15],
    ['import d, * as yield from "./x.js";\n', strict("yield"), 16],
    ['import { type as if } from "./x.js";\n', 'Expected local name after "as"', 18],
    ['import { type as "x" } from "./x.js";\n', 'Expected local name after "as"', 18],
  ] as const) {
    const { exitCode, json } = runLoaderJson(source, ["--source-type=module"]);
    if (exitCode !== 1 || json.error?.type !== "SyntaxError" || json.error?.message !== message ||
        json.error?.line !== 1 || json.error?.column !== column)
      throw new Error(`${JSON.stringify(source)} should be "${message}" at 1:${column}, got ${JSON.stringify(json.error)}`);
  }
  const shorthand = await $`printf '%s\n' ${'import { default } from "./x.js";'} | ${RUNNER} --source-type=module - 2>&1`
    .nothrow().quiet();
  if (!shorthand.text().includes('Suggestion: Rename it with "as": import { name as localName } from "module"'))
    throw new Error(`import { default } should suggest renaming it with "as", got ${shorthand.text()}`);
}

// -- A for-in head's var initializer (Annex B.3.5) leaves for(;;) loops gated ---

// With --compat-for-in-loop, --compat-var and --compat-non-strict-mode, a
// `for (var x = init in obj)` head runs without --compat-traditional-for-loop
// (#2374), and a traditional loop with a var initializer is still refused, or
// skipped with a warning under --warning-unsupported-features.
console.log("A for-in head's var initializer leaves for(;;) loops gated...");
{
  const flags = ["--source-type=script", "--compat-for-in-loop", "--compat-var", "--compat-non-strict-mode"];
  const ran = runLoaderJson('for (var a = 7 in { x: 0 });\nconsole.log(a);\n', flags);
  if (ran.exitCode !== 0 || normalizeLineEndings(ran.json.output) !== "x\n")
    throw new Error(`B.3.5 head should run without --compat-traditional-for-loop, got ${JSON.stringify(ran.json)}`);
  for (const [desc, head] of [
    ["a var initializer", "var i = 0; i < 1; i++"],
    ["an in member name in the initializer", "var j = ({ in: 0 }).in; j < 1; j++"],
    ["an in in a conditional's consequent", 'var k = true ? "x" in {} : false; k !== 2; k = 2'],
    // the warning-recovery scan reads this regular expression as `/ } in /`, so the parse refuses the head and skips it
    ["a regular expression holding }in after an if condition", "var x = () => { if (true) /}in/; return 1; }; false; "],
  ]) {
    const source = `for (${head}) console.log("skip");\nconsole.log("after");\n`;
    const refused = runLoaderJson(source, flags);
    if (refused.exitCode === 0 || refused.json.error?.type !== "SyntaxError" ||
        !String(refused.json.error?.message ?? "").includes("Traditional 'for(;;)' loops are not supported"))
      throw new Error(`for(;;) with ${desc} should stay refused, got ${JSON.stringify(refused.json)}`);
    const skipped = runLoaderJson(source, [...flags, "--warning-unsupported-features"]);
    if (skipped.exitCode !== 0 || normalizeLineEndings(skipped.json.output) !== "after\n")
      throw new Error(`for(;;) with ${desc} should be skipped with a warning, got ${JSON.stringify(skipped.json)}`);
  }
}

// -- Unsupported syntax in imported modules follows the entry policy ------------

console.log("Unsupported syntax in imported modules follows the entry policy...");
{
  const tmp = mkdtemp("goccia-parser-mod-");
  try {
    const dep = join(tmp, "dep.js");
    const entry = join(tmp, "entry.js");
    writeFileSync(dep, 'var dep = 1;\nconsole.log("dep");\n');
    writeFileSync(entry, 'import "./dep.js";\nconsole.log("entry");\n');

    const label = "module dependency";
    const defaultProc = spawnSync([RUNNER, "--source-type=module", entry], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const defaultOut = `${defaultProc.stdout.toString()}${defaultProc.stderr.toString()}`;
    if (defaultProc.exitCode === 0)
      throw new Error(`${label}: imported unsupported syntax should fail by default`);
    if (!defaultOut.includes("SyntaxError") || !defaultOut.includes("'var' declarations are not supported"))
      throw new Error(`${label}: expected imported SyntaxError, got: ${defaultOut}`);

    const warningProc = spawnSync(
      [RUNNER, "--source-type=module", "--warning-unsupported-features", entry],
      { stdout: "pipe", stderr: "pipe" },
    );
    const warningOut = `${warningProc.stdout.toString()}${warningProc.stderr.toString()}`;
    if (warningProc.exitCode !== 0)
      throw new Error(`${label}: warning mode should recover imported unsupported syntax, got: ${warningOut}`);
    if (!warningOut.includes("dep") || !warningOut.includes("entry"))
      throw new Error(`${label}: warning mode should execute dependency and entry, got: ${warningOut}`);
  } finally {
    clean(tmp);
  }
}

// -- Disabled-feature diagnostics with interpolated template literals -----------
// Regression: recovery/error handling for a disabled construct must skip a
// `${ ... }` substitution as part of its template literal. Previously the
// substitution's closing brace was miscounted as the structural brace that ends
// the skipped region, and the trailing backtick was then re-scanned as a fresh,
// unterminated template literal. Default mode now fails with the unsupported
// syntax error; warning mode keeps the historical recovery path.

console.log("Disabled-feature diagnostics with interpolated template literals...");
{
  const recoveryCases = [
    {
      desc: "for-loop, interpolated template in block body",
      compatFlag: "--compat-traditional-for-loop",
      source: [
        "const obj = {};",
        "for (let level = 0; level < 2; level++) {",
        "  obj[`u${level}`] = level;",
        "}",
        "console.log(JSON.stringify(obj));",
        "",
      ].join("\n"),
      expected: "{}\n",
    },
    {
      desc: "for-loop, interpolated template in non-block body",
      compatFlag: "--compat-traditional-for-loop",
      source: [
        "const obj = {};",
        "for (let i = 0; i < 2; i++) obj[`u${i}`] = i;",
        'console.log("after");',
        "",
      ].join("\n"),
      expected: "after\n",
    },
    {
      desc: "for-loop, interpolated template in loop header",
      compatFlag: "--compat-traditional-for-loop",
      source: [
        "let x = 1;",
        "for (let i = `s${0}`.length; i < 2; i++) { x = 99; }",
        "console.log(x);",
        "",
      ].join("\n"),
      expected: "1\n",
    },
    {
      desc: "while-loop, interpolated template in condition",
      compatFlag: "--compat-while-loops",
      source: [
        "let n = 0;",
        "while (`v${n}`.length > 99) { n = 99; }",
        'console.log("while-after");',
        "",
      ].join("\n"),
      expected: "while-after\n",
    },
    {
      desc: "do...while loop, interpolated template in body",
      compatFlag: "--compat-while-loops",
      source: [
        "let n = 0;",
        "do { const s = `d${n}`; } while (n > 99);",
        'console.log("do-after");',
        "",
      ].join("\n"),
      expected: "do-after\n",
    },
  ];

  for (const { desc, compatFlag, source, expected } of recoveryCases) {
    const defaultRes = runLoaderJson(source);
    if (defaultRes.exitCode === 0)
      throw new Error(`${desc}: disabled syntax should fail by default`);
    if (defaultRes.json.error?.type !== "SyntaxError")
      throw new Error(`${desc}: expected SyntaxError, got ${JSON.stringify(defaultRes.json.error)}`);
    if (defaultRes.json.error?.message === "Unterminated template literal")
      throw new Error(`${desc}: regressed to unterminated-template syntax error`);

    const warningRes = runLoaderJson(source, ["--warning-unsupported-features"]);
    if (warningRes.json.ok !== true) {
      if (warningRes.json.error?.message === "Unterminated template literal")
        throw new Error(
          `${desc}: regressed -- warning recovery surfaced "Unterminated template literal"`,
        );
      throw new Error(`${desc}: warning mode should recover, got ok=${warningRes.json.ok} error=${JSON.stringify(warningRes.json.error)}`);
    }
    if (warningRes.exitCode !== 0) throw new Error(`${desc}: warning mode should exit 0, got ${warningRes.exitCode}`);
    if (normalizeLineEndings(warningRes.json.output) !== expected)
      throw new Error(`${desc}: expected output ${JSON.stringify(expected)}, got ${JSON.stringify(warningRes.json.output)}`);

    const diag = spawnSync([RUNNER], {
      stdin: new TextEncoder().encode(source),
      stdout: "pipe",
      stderr: "pipe",
    });
    const diagOut = `${diag.stdout.toString()}${diag.stderr.toString()}`;
    if (diag.exitCode === 0)
      throw new Error(`${desc}: default human diagnostic should fail`);
    if (!diagOut.includes(compatFlag))
      throw new Error(`${desc}: expected the diagnostic to reference ${compatFlag}, got: ${diagOut}`);
    if (diagOut.includes("Unterminated template literal"))
      throw new Error(`${desc}: diagnostic should not mention an unterminated template literal, got: ${diagOut}`);
  }
}

// -- JSX preprocessor termination and error positions --------------------------

console.log("JSX preprocessor termination...");
{
  // Every case here must be proven to *terminate*: the JSX preprocessor scans
  // source character by character, and a branch that consumes nothing used to
  // spin forever at 100% CPU. A regression therefore hangs the loader instead
  // of failing an assertion, so each run is bounded by an explicit timeout.
  // Cases carrying `line` additionally pin where the error is reported, since
  // an attribute expression is transformed by an inner transformer, which has
  // to report positions in the enclosing source.
  const JSX_SCAN_TIMEOUT_MS = 30_000;

  const cases: readonly {
    desc: string;
    source: string;
    messageIncludes: string;
    line?: number;
  }[] = [
    {
      desc: "unterminated JSX opening tag",
      source: 'const element = <div className="a"\n',
      messageIncludes: "Unterminated opening tag",
    },
    {
      desc: "mismatched JSX closing tag",
      source: "const element = <div></span>;\n",
      messageIncludes: "Expected closing tag",
    },
    {
      desc: "JSX attribute container holding only a comment",
      source: "const element = <div {/* c */} />;\n",
      messageIncludes: 'Unsupported attribute syntax at "{"',
      line: 1,
    },
    {
      desc: "JSX element whose children reach the end of the input",
      source: "const a = 1;\nconst element = <div>hello;\nconsole.log(element);\n",
      messageIncludes: "Element <div> has no closing tag </div>",
      line: 2,
    },
    {
      desc: "JSX closing tag the input ends inside",
      source: "const a = 1;\nconst element = <div>hi</div",
      messageIncludes: 'Expected ">" to end the closing tag </div>',
      line: 2,
    },
    {
      desc: "JSX fragment whose children reach the end of the input",
      source: "const a = 1;\nconst element = <>text\n",
      messageIncludes: "Fragment <> has no closing tag </>",
      line: 2,
    },
    {
      desc: "JSX nesting beyond the depth bound",
      source: `const element = ${"<a>".repeat(300)};\n`,
      messageIncludes: "Nesting depth exceeded",
    },
    {
      desc: "error inside a nested attribute expression",
      source: [
        "const first = 1;",
        "const element = <div a={<b></c>} />;",
        "",
      ].join("\n"),
      messageIncludes: "Expected closing tag",
      line: 2,
    },
    {
      desc: "error inside a nested attribute expression starting on a later line",
      source: [
        "const first = 1;",
        "const element = <div a={",
        "  <b></c>",
        "} />;",
        "",
      ].join("\n"),
      messageIncludes: "Expected closing tag",
      line: 3,
    },
    {
      desc: "error on a later line of a nested attribute expression",
      source: [
        "const first = 1;",
        "const element = <div a={<b>",
        "</c>} />;",
        "",
      ].join("\n"),
      messageIncludes: "Expected closing tag",
      line: 3,
    },
    {
      desc: "namespaced attribute name is reported as unsupported, not as non-JSX",
      source: 'const element = <svg xlink:href="a" />;\n',
      messageIncludes: "Unsupported attribute syntax",
      line: 1,
    },
  ];

  for (const { desc, source, messageIncludes, line } of cases)
    assertSyntaxError(source, desc, [], {
      timeout: JSX_SCAN_TIMEOUT_MS,
      messageIncludes,
      line,
    });

  // An expression container holds one expression, so its text cannot end the
  // argument or property of the factory's call it is copied into. The error
  // stands at the first token that does not belong, also after an element in
  // the container that spans lines.
  for (const { desc, source, message, line, column } of [
    {
      desc: "JSX child container whose text ends its argument",
      source: "const e = <p>{1), (f()), (2}</p>;\n",
      message: 'JSX: Expected "}" to end the expression container, found ")"',
      line: 1,
      column: 16,
    },
    {
      desc: "JSX attribute value whose text adds a property",
      source: "const e = <p a={1, b: 2} />;\n",
      message: 'JSX: Expected "}" to end the value of attribute a, found ":"',
      line: 1,
      column: 21,
    },
    {
      desc: "JSX spread child whose text ends its argument",
      source: "const e = <p>{...[1]), (f()), ([2]}</p>;\n",
      message: 'JSX: Expected "}" to end the spread child, found ")"',
      line: 1,
      column: 21,
    },
    {
      desc: "JSX attribute value with no expression",
      source: "const e = <p a={} />;\n",
      message: "JSX: Expected an expression in the value of attribute a",
      line: 1,
      column: 17,
    },
    {
      desc: "JSX container whose text ends its argument after an element that spans lines",
      source: "const e = <p>{<b>\n</b>), (f}</p>;\n",
      message: 'JSX: Expected "}" to end the expression container, found ")"',
      line: 2,
      column: 5,
    },
    {
      desc: "JSX container with a / after await, which divides or starts a regular expression",
      source: "const e = <p>{await /a/.test(s)}</p>;\n",
      message:
        'JSX: The text in the expression container reads as other tokens where "await" or "yield" is a name than where it is an operator; put parentheses around what each applies to',
      line: 1,
      column: 21,
    },
    {
      desc: "JSX container with an HTML-like comment",
      source: "const e = <p>{a\n-->b}</p>;\n",
      message:
        'JSX: Expected no "<!--" and no "-->" at the start of a line in the expression container, which --compat-annex-b reads as a comment to the end of its line',
      line: 2,
      column: 1,
    },
  ])
    assertSyntaxError(source, desc, [], {
      timeout: JSX_SCAN_TIMEOUT_MS,
      message,
      line,
      column,
    });

  // A tag name is read as the JSX grammar spells it, with no `-` in a member
  // name and no member of a namespaced name, and holds no escape sequence.
  for (const { desc, source, message, line = 1, column } of [
    {
      desc: "JSX tag name with an escape sequence",
      source: "const e = <\\u0061 />;\n",
      message: "JSX: A tag name cannot hold an escape sequence",
      column: 12,
    },
    {
      desc: "JSX member tag name with an escape sequence after its dot",
      source: "const e = <ui.\\u0062 />;\n",
      message: "JSX: A tag name cannot hold an escape sequence",
      column: 15,
    },
    {
      desc: "JSX member tag name with a dash in its last part",
      source: "const e = <a.b-c />;\n",
      message: 'JSX: A member tag name cannot hold "-": <a.b->',
      column: 15,
    },
    {
      desc: "JSX member tag name with a dash in its first part",
      source: "const e = <a-b.c />;\n",
      message: 'JSX: A member tag name cannot hold "-": <a-b.>',
      column: 15,
    },
    {
      desc: "JSX namespaced tag name with a member",
      source: "const e = <a:b.c />;\n",
      message: "JSX: The namespaced tag name <a:b> cannot have a member",
      column: 15,
    },
    {
      desc: "JSX member tag name with nothing after its dot",
      source: "const e = <p><a. /></p>;\n",
      message: 'JSX: Expected a name after "." in the tag <a.>',
      column: 18,
    },
    {
      desc: "JSX member tag name with a dash after a line break in it",
      source: "const e = <a.\n  b-c />;\n",
      message: 'JSX: A member tag name cannot hold "-": <a.b->',
      line: 2,
      column: 4,
    },
  ])
    assertSyntaxError(source, desc, [], {
      timeout: JSX_SCAN_TIMEOUT_MS,
      message,
      line,
      column,
    });

  // Line breaks the transformer skips inside a tag, after `<`, around `=`,
  // in a spread or inside a closing tag, are kept, so an error on a later line reports that line.
  // U+2028 and U+2029 end a line as a line feed does.
  for (const [label, source] of [
    ["comment and line break after <", "const createElement = (t, p) => p;\nconst el = </* c */\n  div />;\nnotDefined;\n"],
    ["line break inside a closing tag", "const createElement = (t, p) => p;\nconst el = <div>x</div\n>;\nnotDefined;\n"],
    ["line break after an attribute's =", "const createElement = (t, p) => p;\nconst el = <div id= // c\n  \"a\" />;\nnotDefined;\n"],
    ["line break inside a spread's {", "const createElement = (t, p) => p;\nconst el = <div {\n...{ q: 1 }} />;\nnotDefined;\n"],
    ["comment and line break before />", "const createElement = (t, p) => p;\nconst el = <div /* c */\n/>;\nnotDefined;\n"],
    ["line break before a tag's only spread", "const createElement = (t, p) => p;\nconst el = <div\n{...{ q: 1 }} />;\nnotDefined;\n"],
    ["line break after a tag's last spread", "const createElement = (t, p) => p;\nconst el = <div {...{ q: 1 }}\n/>;\nnotDefined;\n"],
    ["line break after a shorthand's name", "const createElement = (t, p) => p;\nconst q = 1, el = <div {q\n} />;\nnotDefined;\n"],
  ] as const) {
    for (const lineEnd of ["\n", "\u2028", "\u2029"]) {
      const res = runLoaderJson(source.replaceAll("\n", lineEnd), [], { timeout: JSX_SCAN_TIMEOUT_MS });
      if (res.json.error?.type !== "ReferenceError" || res.json.error?.line !== 4)
        throw new Error(`JSX ${label}, lines ended by ${JSON.stringify(lineEnd)}: expected a ReferenceError on line 4, got ${JSON.stringify(res.json.error)}`);
    }
  }

  // The same for a syntax error, whose line the source map gives, after a
  // container that holds only a comment and is left out of the output.
  for (const lineEnd of ["\n", "\u2028", "\u2029"])
    assertSyntaxError(`const a = <p>{// c${lineEnd}}</p>;${lineEnd}const = 3;`,
      `JSX container with only a comment, lines ended by ${JSON.stringify(lineEnd)}`, [], {
        timeout: JSX_SCAN_TIMEOUT_MS,
        line: 3,
      });

  // With automatic semicolons, U+2028 and U+2029 end a statement, so an
  // element can start the next one.
  for (const lineEnd of ["\n", "\u2028", "\u2029"]) {
    const res = runLoaderJson(`const createElement = (t) => t; let n = 1; n++${lineEnd}<b />; n;`, ["--compat-asi"], { timeout: JSX_SCAN_TIMEOUT_MS });
    if (!res.json.ok)
      throw new Error(`JSX element after a statement ended by ${JSON.stringify(lineEnd)}: ${JSON.stringify(res.json.error)}`);
  }

  // The transformer names a non-ASCII character as '\x' and its code point in
  // hex, so the diagnostic stays ASCII on its way into the JSON error envelope.
  // The stall needs a preceding well-formed attribute: a non-ASCII character in
  // the first attribute position makes IsJSXStart reject the construct as
  // non-JSX before the attribute scan ever begins.
  {
    const nonAsciiSource = 'const element = <svg fill="a" \u00fcnter="b" />;\n';
    const label = "non-ASCII attribute character";
    const res = runLoaderJson(nonAsciiSource, [], {
      timeout: JSX_SCAN_TIMEOUT_MS,
    });
    const message = String(res.json.error?.message ?? "");
    if (res.json.error?.type !== "SyntaxError")
      throw new Error(`${label}: expected a SyntaxError, got ${JSON.stringify(res.json.error)}`);
    if (message !== 'JSX: Unsupported attribute syntax at "\\xfc"')
      throw new Error(`${label}: U+00FC should be reported as its code point in lowercase hex, got ${JSON.stringify(message)}`);
    // The whole point of the escape: nothing outside printable ASCII may
    // reach the envelope.
    if (/[^\x09\x0a\x0d\x20-\x7e]/.test(message))
      throw new Error(`${label}: the diagnostic should stay ASCII-only, got ${JSON.stringify(message)}`);
  }

  // A character outside the Basic Multilingual Plane is named by its whole
  // code point, not by the first of the two UTF-16 code units it takes.
  {
    const astralSource = 'const element = <svg fill="a" \u{1F600}nter="b" />;\n';
    const label = "attribute character outside the Basic Multilingual Plane";
    const res = runLoaderJson(astralSource, [], {
      timeout: JSX_SCAN_TIMEOUT_MS,
    });
    const message = String(res.json.error?.message ?? "");
    if (res.json.error?.type !== "SyntaxError")
      throw new Error(`${label}: expected a SyntaxError, got ${JSON.stringify(res.json.error)}`);
    if (message !== 'JSX: Unsupported attribute syntax at "\\x1f600"')
      throw new Error(`${label}: the character should be named by its code point, got ${JSON.stringify(message)}`);
  }

  // The attribute-list stall is extension-sensitive, so it is pinned to real
  // files instead of extensionless stdin. Among an element's children `<T,`
  // opens a child, and no attribute branch consumes the ','.
  const stallSource = [
    "const e = <a>",
    "<T,>(v: T): T => v;",
    "</a>;",
    "console.log(e);",
    "",
  ].join("\n");

  // A type annotation holds no element, so `: <T>` is type syntax in every
  // extension and the generic arrow after it runs.
  const angleBracketSource = [
    "const g: <T>(x: T) => T = (x) => x;",
    "const w = <T,>(v: T): T => v;",
    "console.log(g('a') + w('b'));",
    "",
  ].join("\n");

  const tmp = mkdtemp("goccia-parser-jsx-");
  try {
    // A JSX-processed extension still runs the transformer, so the
    // zero-progress guard must still turn the stall into a clean error rather
    // than spinning.
    const jsxFile = join(tmp, "stall.jsx");
    writeFileSync(jsxFile, stallSource);

    {
      const label = "attribute list stall in .jsx";
      const res = runLoaderJson("", [jsxFile], {
        timeout: JSX_SCAN_TIMEOUT_MS,
      });
      if (res.exitCode !== 1)
        throw new Error(`${label}: should exit 1, got ${res.exitCode}`);
      if (res.json.ok !== false || res.json.error?.type !== "SyntaxError")
        throw new Error(`${label}: expected SyntaxError, got ${JSON.stringify(res.json.error)}`);
      if (!String(res.json.error?.message ?? "").includes("attribute list"))
        throw new Error(`${label}: expected an attribute-list stall, got ${res.json.error?.message}`);
    }

    // In a '.jsx' file the transformer reads `: <T>` as an annotation's type,
    // and `<T,>` where an expression starts as no element.
    const annotationsJsxFile = join(tmp, "annotations.jsx");
    writeFileSync(annotationsJsxFile, angleBracketSource);

    {
      const label = "angle-bracket type syntax in .jsx";
      const res = runLoaderJson("", [annotationsJsxFile], {
        timeout: JSX_SCAN_TIMEOUT_MS,
      });
      if (res.exitCode !== 0)
        throw new Error(`${label}: should parse, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
      if (normalizeLineEndings(res.json.output) !== "ab\n")
        throw new Error(`${label}: expected "ab", got ${JSON.stringify(res.json.output)}`);
    }

    // The same source in a '.ts' file is never handed to the transformer, so
    // '<' stays type syntax and the annotations parse and run.
    const tsFile = join(tmp, "annotations.ts");
    writeFileSync(tsFile, angleBracketSource);

    {
      const label = "angle-bracket type syntax in .ts";
      const res = runLoaderJson("", [tsFile], {
        timeout: JSX_SCAN_TIMEOUT_MS,
      });
      if (res.exitCode !== 0)
        throw new Error(`${label}: should parse, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
      if (normalizeLineEndings(res.json.output) !== "ab\n")
        throw new Error(`${label}: expected "ab", got ${JSON.stringify(res.json.output)}`);
    }

    // In a TypeScript file a `<` after `new` opens the type parameters of a
    // constructor type, so an element there is refused, as in TypeScript. A
    // JavaScript file takes one (tests/language/jsx/new-element.jsx).
    const newElementFile = join(tmp, "new-element.tsx");
    writeFileSync(newElementFile, "class K {}\nconst createElement = (tag) => tag;\nnew <K />();\n");
    assertSyntaxError("", "an element after new in a .tsx file", [newElementFile], {
      timeout: JSX_SCAN_TIMEOUT_MS,
      message: "Expected expression",
      line: 3,
      column: 5,
    });

    // The JSX transformer asks a parser of its own whether a `<` after `new`
    // and a name opens type arguments. What that parser's lexer refuses, such
    // as the lone quote of an element's text, must not cost a copy of the
    // source's lines each time, which grows with the square of the size. On
    // x86_64 Linux one read of 8,000 comparisons took at most 1.2 times as
    // long as eight of 1,000, and with that copy at least 5.7 times; neither
    // was measured on the macOS Intel runner.
    expectGrowsLinearly("comparisons after new with a quote in an element's text", tmp, {
      ...parseWork({ before: "", open: "new a < (<i>it's</i>);\n", inner: "", close: "", after: "" }, { jsx: true, fileName: "t.tsx" }),
      unit: "comparisons",
    }, 1000, { bound: 2.5, timeout: 180_000 });

    // A `<` or `:` before where a scan of the transformer stopped is not
    // scanned again, so the pass stays linear on these: comparisons in
    // square brackets in an object literal, which a member's computed name
    // could start, and, left open, a type alias's type parameter list and a
    // `case` whose `:` follows a `)`. On x86_64 Linux one read of the larger
    // size took 1.0 to 1.1 times as long as eight of the smaller; with the
    // scans repeated, the alias and `case` inputs took 8.2 and 7.9 times.
    // Neither was measured on the macOS Intel runner.
    expectGrowsLinearly("comparisons in square brackets in an object literal", tmp, {
      ...parseWork({ before: "const o = { k: [", open: "a < b, ", inner: "0", close: "", after: "] };\n" }, { jsx: true, fileName: "t.tsx" }),
      unit: "comparisons",
    }, 1000, { bound: 2.5, timeout: 180_000 });
    for (const { label, before, open, size } of [
      { label: "type aliases with an open type parameter list", before: "", open: "type A<", size: 1000 },
      { label: "case clauses whose blocks stay open", before: "switch (x) {", open: "case (a):{", size: 1000 },
    ])
      // Each source is refused, so the work catches the error.
      expectGrowsLinearly(label, tmp, {
        source: `import { parse } from "goccia:ast";
const prepare = (size) => ${JSON.stringify(before)} + ${JSON.stringify(open)}.repeat(size);
const work = (text) => {
  try {
    parse(text, { jsx: true, fileName: "t.tsx" });
  } catch {}
};`,
        unit: "repeats",
        run: "read",
        runs: "reads",
        args: ["--experimental-ast"],
      }, size, { bound: 2.5, timeout: 180_000 });
  } finally {
    clean(tmp);
  }
}

// -- Code inside or beside a type --------------------------------------------------

console.log("Code inside or beside a type...");
{
  // A collected type is read by the type grammar (ADR 0344), so an expression
  // inside its brackets, an operator between two types and the code after a
  // type stop being erased with it (#2694, #2677, #2688, #3470). Each row is a
  // type with the token the SyntaxError stands at marked as <|...|>, and it is
  // refused in every place a type is written: on one line without ASI, and
  // across lines with --compat-asi, where a line break could end the type
  // (without ASI a line break inside a type changes nothing, so the one-line
  // run covers it). The row whose type a line break continues runs in both
  // modes, and a .tsx file, whose lexer reads a '<' as an element, is
  // checked once for each row and place whose source holds a '<'.
  // `infix` marks a row whose marked token joins two operands: in an `as`
  // or `satisfies` assertion it ends the type and is the operator it is
  // (`x as Foo + (n = 5)` adds), so those rows stand in the other places.
  const rows: { type: string; message: string; partial?: boolean; infix?: boolean; asserted?: string }[] = [
    { type: "Foo <|+|> (n = 5)", message: 'Unexpected "+" after the type "Foo"', infix: true },
    { type: "Foo <|*|> Bar", message: 'Unexpected "*" after the type "Foo"', infix: true },
    { type: "Foo <|==|> Bar", message: 'Unexpected "==" after the type "Foo"', infix: true },
    // With --compat-asi a '.' that starts a line continues the type (#2669).
    // Where the type ends the annotation, a type of more than one word is not
    // named; inside brackets the token-level check names its last word, so
    // only the start of the message is the same in every place.
    { type: "Foo\n  .u <|+|> (n = 5)", message: 'Unexpected "+" after ', partial: true, infix: true },
    { type: "[ n <|=|> 5 ]", message: 'Unexpected "=" after the type "n"' },
    { type: "Foo< n <|=|> 5 >", message: 'Unexpected "=" after the type "n"' },
    { type: "( n<|++|> )", message: 'Unexpected "++" after the type "n"' },
    { type: "{ a: ( n = 5 ) <|}|>", message: 'Expected "=>" after a function type\'s parameters, found "}"' },
    { type: "[ Foo | ( n = 5 ) <|]|>", message: 'Expected "=>" after a function type\'s parameters, found "]"' },
    { type: "Array< typeof n<|++|> >", message: 'Unexpected "++" after the type "n"' },
    { type: "Array< typeof <|++|>n >", message: 'Expected a name after "typeof", found "++"' },
    { type: "`a${ n<|++|> }`", message: 'Unexpected "++" after the type "n"' },
    { type: "() => { n<|++|> }", message: 'Unexpected "++" after the member "n"' },
    { type: "{ m(): void <|{|> return 1 } }", message: 'Unexpected "{" after the type "void"' },
    { type: "<|++|> n", message: '"++" is not valid type syntax' },
    // An assertion's type that starts with '+' is not collected at all.
    { type: "<|+|> n", message: '"+" is not valid type syntax', asserted: "Expected type annotation after" },
    { type: "Foo< <|if|> >", message: '"if" is not valid type syntax' },
    // A default and a computed key hold an expression, which ends at a ';'
    // outside its brackets: the statement after it is not erased.
    { type: "( x = 1<|;|> n++ ) => void", message: 'Expected "," after a default, found ";"' },
    { type: "{ [x<|;|> n++]: string }", message: 'Expected "]" after a computed property name, found ";"' },
  ];
  const places: { name: string; asserted?: boolean; source: (type: string) => string }[] = [
    { name: "a variable", source: (t) => `let v: ${t} = null as any;` },
    { name: "a parameter", source: (t) => `const g = (p: ${t}) => p;` },
    { name: "a return type", source: (t) => `const g = (): ${t} => null as any;` },
    { name: "a class field", source: (t) => `class K { p: ${t}; }` },
    { name: "a catch binding", source: (t) => `try { throw 1; } catch (e: ${t}) {}` },
    { name: "a type argument", source: (t) => `let v: Array< ${t} > = [];` },
    { name: "an as assertion", asserted: true, source: (t) => `const v = x as ${t};` },
    { name: "a satisfies assertion", asserted: true, source: (t) => `const v = x satisfies ${t};` },
  ];
  // Across lines: the type starts on the next line, and a line break follows
  // every opening bracket before the marked token and the marked token itself
  // when a bracket is open there: places where a line break ends nothing.
  const acrossLines = (type: string) => {
    const at = type.indexOf("<|");
    const end = type.indexOf("|>", at) + 2;
    const head = type.slice(0, at);
    const open = (head.match(/[([{<]|\$\{/g) ?? []).length > (head.match(/[)\]}>]/g) ?? []).length;
    return "\n  " + head.replace(/([([{<]|\$\{) /g, "$1\n  ") + type.slice(at, end) + (open ? "\n" : "") + type.slice(end);
  };
  const prelude = "let n = 0; let x: any = 0; class Foo {} class Bar {}\n";
  const tmp = mkdtemp("goccia-type-grammar-");
  try {
    for (const { type, message, partial, infix, asserted } of rows)
      for (const place of places.filter((p) => !(infix && p.asserted)))
        for (const layout of ["one line", "across lines"]) {
          const marked = prelude + place.source(layout === "one line" ? type : acrossLines(type)) + "\nconsole.log(n);\n";
          const offset = marked.indexOf("<|");
          const source = marked.slice(0, offset) + marked.slice(offset + 2).replace("|>", "");
          const before = source.slice(0, offset);
          const line = before.split("\n").length;
          const column = offset - before.lastIndexOf("\n");
          const modes = type.includes("\n") ? [[], ["--compat-asi"]]
            : layout === "across lines" ? [["--compat-asi"]] : [[]];
          for (const extension of layout === "one line" && source.includes("<") ? ["ts", "tsx"] : ["ts"]) {
            const path = join(tmp, `case.${extension}`);
            writeFileSync(path, source);
            for (const flags of extension === "tsx" ? [[]] : modes)
              assertSyntaxError("", `${JSON.stringify(type)} in ${place.name}, ${layout} (case.${extension}, ${mode(flags)})`,
                [...flags, path], place.asserted && asserted != null
                  ? { messageIncludes: asserted, line, column }
                  : partial ? { messageIncludes: message, line, column } : { message, line, column });
          }
        }

    // What the type grammar refuses beyond the rows above, each at the token
    // TypeScript reports (ADR 0344): code its parser takes into an object
    // type, the type arguments of an `implements` clause, an import type's
    // attributes, and the forms its checker reports.
    const refused: { desc: string; source: string; message: string; column: number }[] = [
      // #2694's first source: the run ends at the ';', where the type grammar
      // still wants the '=>' of the function type it reads.
      { desc: "an assignment in parentheses as a whole annotation", source: "let r: (n = 5);", message: 'Expected "=>" after a function type\'s parameters, found ";"', column: 15 },
      { desc: "a property's initializer in an object type", source: "let v: { p: number = n++ } = null as any;", message: '"=" is not valid type syntax', column: 20 },
      { desc: "an accessor's body in an object type", source: "let v: { get p(): number { n++ } } = null as any;", message: '"{" is not valid type syntax', column: 26 },
      { desc: "an expression in an implements clause's type arguments", source: "class A implements Foo<n = 5> {}", message: 'Unexpected "=" after the type "n"', column: 26 },
      { desc: "a decorator on a function type's second parameter", source: "let v: (a: number, @dec x: number) => void = null as any;", message: '"@" is not valid type syntax', column: 20 },
      { desc: "a JSDoc nullable type", source: "let v: ?Foo = null;", message: '"?" is not valid type syntax', column: 8 },
      { desc: "a JSDoc all type", source: "let v: * = null;", message: '"*" is not valid type syntax', column: 8 },
      { desc: "a JSDoc postfix nullable type", source: "let v: Foo? = null;", message: 'Unexpected "?" after the type "Foo"', column: 11 },
      { desc: "a JSDoc function type", source: "let v: function(number) = null;", message: '"function" is not valid type syntax', column: 8 },
      { desc: "an empty type argument list", source: "let v: Foo<> = null;", message: 'Expected a type before ">"', column: 12 },
      { desc: "a ';' between an import type's attributes", source: 'let v: import("m", { with: { a: "x"; b: "y" } }).T = null;', message: 'Expected "," after an import attribute, found ";"', column: 36 },
      { desc: "an import type's attribute value that is not a string", source: 'let v: import("m", { with: { a: n++ } }).T = null;', message: 'Expected a string as an import attribute\'s value, found "n"', column: 33 },
      { desc: "a JSDoc type argument list after '.'", source: "let v: Foo.<T> = null;", message: 'Expected a name after ".", found "<"', column: 12 },
      { desc: "an empty type parameter list", source: "let v: <>() => void = null as any;", message: "A type parameter list cannot be empty", column: 9 },
      { desc: "a keyword as a tuple element", source: "let v: [if: Foo] = null as any;", message: '"if" is not valid type syntax', column: 9 },
      { desc: "a mapped type's key that is not a name", source: "let v: { +readonly [5 in Foo]: string } = null as any;", message: 'Expected a name as a mapped type\'s key, found "5"', column: 21 },
      // A ';' in a default or a computed key ends a statement wherever it
      // stands outside a function's or a class's body and an object type.
      { desc: "a ';' in parentheses in a default", source: "let a: (x = (1; n++)) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 15 },
      { desc: "a ';' in an array literal in a default", source: "let a: (x = [1; n++]) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 15 },
      { desc: "a ';' in a call's arguments in a default", source: "let a: (x = Math.max(1; n++)) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 23 },
      { desc: "a ';' in an object literal in a default", source: "let a: (x = { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 19 },
      { desc: "a ';' in parentheses in a computed key", source: "let a: { [(1; n++)]: string } = null as any;", message: 'Unexpected ";" in an expression inside a type', column: 13 },
      { desc: "a ';' in an object literal compared in a computed key", source: "let a: { [n < { x: 1; n++ }]: string } = null as any;", message: 'Unexpected ";" in an expression inside a type', column: 21 },
      { desc: "a ';' in an object literal compared in a default", source: "let a: (x = n < { x: 1; n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 23 },
      { desc: "a ';' in parentheses in an asserted object type in a computed key", source: "let a: { [n as { x: (1; n++) }]: string } = null as any;", message: 'Unexpected ";" in an expression inside a type', column: 23 },
      { desc: "a ';' in parentheses in an object type after satisfies in a computed key", source: "let a: { [n satisfies { x: (1; n++) }]: string } = null as any;", message: 'Unexpected ";" in an expression inside a type', column: 30 },
      { desc: "a ';' in a tuple in an asserted object type in a computed key", source: "let a: { [n as { x: [A; B] }]: string } = null as any;", message: 'Unexpected ";" in an expression inside a type', column: 23 },
      { desc: "a ';' in parentheses in an object type among a computed key's type arguments", source: "let a: { [n<{ x: (1; n++) }>(1)]: string } = null as any;", message: 'Unexpected ";" in an expression inside a type', column: 20 },
      { desc: "a ';' in an object literal after an asserted type", source: "let a: (x = [n as Foo, { a: 1; b: n++ }]) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 30 },
      { desc: "a ';' in an object literal in a conditional's branch", source: "let a: (x = n ? { a: 1; b: n++ } : n) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 23 },
      { desc: "a ';' in an object literal joined to an asserted type", source: "let a: (x = n as Foo && { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 31 },
      { desc: "a ';' in an object literal that a parameter's default holds", source: "let a: (x = (y: Foo = { a: 1; b: n++ }) => y) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 29 },
      { desc: "a ';' in an object literal that a property holds", source: "let a: (x = { y: { a: 1; b: n++ } }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 24 },
      { desc: "a ';' in parentheses in an asserted type", source: "let a: (x = n as (Foo; n++)) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 22 },
      { desc: "a ';' in an object literal in an arrow with a return type", source: "let a: (x = (y): Foo => ({ a: 1; b: n++ })) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 32 },
      { desc: "a ';' in an object literal between two comparisons", source: "let a: (x = n < 1 && [{ a: 1; b: n++ }] && n > 2) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 29 },
      { desc: "a ';' in an object literal subtracted from an asserted type", source: "let a: (x = n as Foo - { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 30 },
      { desc: "a ';' in an object literal added to an asserted type", source: "let a: (x = n as Foo + { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 30 },
      { desc: "a ';' in an object literal compared with an asserted type by '>='", source: "let a: (x = n as Foo >= { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 31 },
      { desc: "a ';' in an object literal compared with an asserted type by '<='", source: "let a: (x = n as Foo <= { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 31 },
      { desc: "a ';' in an object literal compared with an asserted type by '>'", source: "let a: (x = n as Foo > { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 30 },
      { desc: "a ';' in an object literal joined to an asserted type by '^'", source: "let a: (x = n as Foo ^ { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 30 },
      { desc: "a ';' in an object literal searched for an asserted type", source: "let a: (x = n as Foo in { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 31 },
      { desc: "a ';' in an object literal after an asserted type and instanceof", source: "let a: (x = n as Foo instanceof { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 39 },
      { desc: "a ';' in an object literal subtracted inside an asserted type's parentheses", source: "let a: (x = n as (Foo - { a: 1; b: n++ })) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 31 },
      { desc: "a ';' in an object literal added inside an asserted tuple", source: "let a: (x = n as [Foo + { a: 1; b: n++ }]) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 31 },
      { desc: "a ';' in an object literal at the end of a chain of comparisons", source: "let a: (x = n < 1 > { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 27 },
      { desc: "a ';' in braces after an asserted type's type arguments", source: "let a: (x = n as Foo<Bar> { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 33 },
      { desc: "a ';' in braces after an asserted type's name", source: "let a: (x = n as Foo { a: 1; b: n++ }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 28 },
      { desc: "a ';' in an object literal between two shifts", source: "let a: (x = n << { a: 1; b: n++ } >> 2) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 24 },
      { desc: "a ';' in an object literal compared in a class's property", source: "let a: (x = [{ class: n < 1 > { a: 1; b: n++ } }]) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 37 },
      { desc: "a ';' in an object literal in a default inside an asserted function type", source: "let a: (x = n as (y = { a: 1; b: n++ }) => void) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 29 },
      { desc: "a ';' in an object literal in a computed key of an asserted object type", source: "let a: (x = n as { [{ a: 1; b: n++ }]: Foo }) => void = null;", message: 'Unexpected ";" in an expression inside a type', column: 27 },
      // A type query's name after '.' is an identifier name, as in
      // TypeScript's parseEntityName (TS1003): no private name (#3720).
      { desc: "a private name in a type query", source: "class K { #p = 0; m() { const v: typeof this.#p = this.#p; return v; } }", message: 'Unexpected private name "#p" after "."', column: 46 },
    ];
    for (const { desc, source, message, column } of refused) {
      const path = join(tmp, "refused.ts");
      writeFileSync(path, `let n = 0; class Foo {}\n${source}\nconsole.log(n);\n`);
      assertSyntaxError("", desc, [path], { message, line: 2, column });
    }
    // The forms the grammar reads as the parser did before, more leniently
    // than TypeScript, and a valid template literal in a default before a ';'.
    const lenient: { desc: string; source: string }[] = [
      { desc: "a function type in a union without parentheses", source: "let v: string | () => void = 'ok';" },
      { desc: "a type predicate in a variable's annotation", source: "const g = (x: unknown) => { const v: x is string = 'ok' as any; return v; }; let v = g(1);" },
      { desc: "a template literal with a substitution in a default before a ';'", source: "let x = 1; let f: (cb = () => { String(`${x}`); }) => void; let v = 'ok';" },
      { desc: "a class body in a default", source: "let f: (x = class { a = 1; b = 2; }) => void; let v = 'ok';" },
      { desc: "a for statement in a function body in a default", source: "let f: (cb = () => { for (;;) { break; } }) => void; let v = 'ok';" },
      { desc: "a ';' in a method's body in an object literal in a default", source: "let f: (x = { m() { return 1; } }) => void; let v = 'ok';" },
      { desc: "a ';' between the members of an object type asserted or passed as a type argument in a computed key", source: "const f: any = () => 'k', a: any = {}; let g: { [(a as { k: { l: string; m: number }; n: number }).k]: string; [f<{ k: string; n: number }[]>(a)]: string }; let v = 'ok';" },
      { desc: "a ';' in the body of a function with an object return type in a default", source: "let f: (x = function (): { k: number } { return { k: 1 }; }) => void; let v = 'ok';" },
      { desc: "a ';' in the body of a function with a literal return type in a default", source: "let f: (x = function (): 'a' { return 'a'; }) => void; let v = 'ok';" },
    ];
    for (const { desc, source } of lenient) {
      const path = join(tmp, "lenient.ts");
      writeFileSync(path, `${source}\nconsole.log(v);\n`);
      const res = runLoaderJson("", [path]);
      if (res.exitCode !== 0 || res.json.ok !== true || !JSON.stringify(res.json.output).includes("ok"))
        throw new Error(`${desc} should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error ?? res.json.output)}`);
    }

    // The reader steps over each token of a type once: an object type of
    // 50,000 members and a function type of 50,000 parameters with defaults
    // read in time linear in their size (docs/testing.md). On x86_64 Linux
    // one read of 50,000 took at most 1.28 times as long as eight of 6,250 for
    // members and 1.10 for defaults, in eight runs of each. A reader that
    // found each default by a linear search of the recorded ones took 5.6
    // times as long at these sizes, and one that scanned the type from its
    // start before each member 6.45 times at 2,000 and 16,000 members. The
    // bound is 2.8; neither was measured on the macOS Intel runner.
    expectGrowsLinearly("an object type's members, read by the type grammar", tmp, {
      ...parseWork({ before: "let v: { ", open: "a: Array<{ b: number }>; ", inner: "", close: "", after: "} = null as any;\n" },
        { fileName: "t.ts" }),
      unit: "members",
    }, 6250, { bound: 2.8, timeout: 180_000 });
    expectGrowsLinearly("a function type's parameter defaults, read by the type grammar", tmp, {
      ...parseWork({ before: "let v: (", open: "a = 1, ", inner: "z = 2", close: "", after: ") => void = null as any;\n" },
        { fileName: "t.ts" }),
      unit: "parameters",
    }, 6250, { bound: 2.8, timeout: 180_000 });
    // A return type that is a function type is walked again, over tokens
    // already lexed, to find its end. That walk steps over each group already
    // read, so parameters whose defaults nest further function types are not
    // walked once for each level around them. On x86_64 Linux one read of 200
    // levels took 1.02 times as long as eight of 25; walking each group again
    // took 3.44 times.
    expectGrowsLinearly("function types in return types, nested through their parameter defaults", tmp,
      parseWork({ before: "const f = ", open: `(p = (x): (y = [${"1, ".repeat(300)}`, inner: "0",
        close: "]) => number => 1) => p", after: ";\n" }, { fileName: "t.ts" }),
      25, { bound: 2, timeout: 180_000 });
    // Where no level closes its `[`, each arrow is read ahead once for every
    // level around it, so one read of 200 levels takes about 7 times as long
    // as eight of 25, as the square of the depth gives. A group before a `=>`
    // that may be a function type's parameters is read once however many of
    // those scans pass it: read by each, it made that 16 times on x86_64 Linux.
    expectGrowsLinearly("an unclosed nest of arrow functions in conditionals and parameter defaults", tmp, {
      source: `const prepare = (depth) =>
  "const f = " + "[c ? (x) : (y = ".repeat(depth) + "0 0" + ") => 1".repeat(depth) + ";\\n";
const work = (text) => { try { Function(text); } catch (error) { if (!(error instanceof SyntaxError)) throw error; } };`,
      unit: "levels",
      run: "parse",
      runs: "parses",
      args: ["--unsafe-function-constructor"],
    }, 25, { bound: 12, timeout: 180_000 });
  } finally {
    clean(tmp);
  }
}

// -- Code inside or after a skipped declaration ------------------------------------

console.log("Code inside or after a skipped declaration...");
{
  // A declaration that is erased whole, a type alias, an interface, a
  // `declare` declaration, a type parameter list, a class's `extends` type
  // arguments or a type-only import, is read by the type grammar (ADR 0356),
  // so code inside it or after it on its line stops being erased with it
  // (#2693, #2828, #3070, #3519). Each row is a declaration with the token
  // the SyntaxError stands at marked as <|...|>. It is refused on one line
  // without ASI, in a .tsx file too when its source holds a '<', and with
  // --compat-asi when a line break follows every opening bracket before the
  // marked token and the marked token itself when a bracket is open there:
  // places where a line break ends nothing.
  const rows: { decl: string; message: string; flags?: string[] }[] = [
    // A type alias, its type parameters and its type (#2693, #2828, #3519).
    { decl: "type T = number <|f|>()", message: 'Unexpected "f" after the type "number"' },
    { decl: "type T = { a: number } <|f|>()", message: 'Unexpected "f" after a type' },
    { decl: "type T = Foo< n <|=|> 5 >", message: 'Unexpected "=" after the type "n"' },
    { decl: "type T = Foo <|+|> (n = 5)", message: 'Unexpected "+" after the type "Foo"' },
    { decl: "type T<U = n<|++|>> = U", message: 'Unexpected "++" after the type "n"' },
    { decl: "type T<U <|(|>)> = U", message: 'Unexpected "(" after the type "U"' },
    { decl: "type T<U = {a: 1} <|;|> f()> = U", message: 'Unexpected ";" in type syntax' },
    { decl: "type T = { [f() <|k|>]: number }", message: 'Unexpected "k" in expression' },
    { decl: "type T = Array<number<|>=|>", message: 'Unexpected ">=" after a type' },
    { decl: "type T = { x: number }<|>=|>", message: 'Unexpected ">=" after a type' },
    { decl: "type T = type <|Y|>", message: 'Unexpected "Y" after the type "type"' },
    { decl: "type T = Array<<T<|>>|>", message: 'Unexpected ">>" after the type "T"' },
    // An interface: its type parameters, its extends list and its body.
    { decl: "interface I { a: number <|f|>() }", message: 'Unexpected "f" after the type "number"' },
    { decl: "interface I { m(): void <|{|> n++ } }", message: 'Unexpected "{" after the type "void"' },
    { decl: "interface I<U = n<|++|>> { }", message: 'Unexpected "++" after the type "n"' },
    { decl: "interface I extends Foo< n <|=|> 5 > { }", message: 'Unexpected "=" after the type "n"' },
    { decl: "interface I { [f() <|k|>]: number }", message: 'Unexpected "k" in expression' },
    { decl: "interface I { m(a = 1 <|2|>): void }", message: 'Unexpected "2" in expression' },
    { decl: "interface I extends Foo<<|>|> { }", message: 'Expected a type before ">"' },
    { decl: "class K<X = A <|<<|> B> { }", message: '"<<" is not valid type syntax' },
    { decl: "class K { m<X = A <|<<|> B>() { } }", message: '"<<" is not valid type syntax' },
    { decl: "function h<X extends A <|<<|> B>() { }", message: '"<<" is not valid type syntax', flags: ["--compat-function"] },
    { decl: "type T = Array<Array<number<|>>=|>", message: 'Unexpected ">>=" after a type' },
    { decl: "type T = Array<Array<Array<number<|>>>=|>", message: 'Unexpected ">>>=" after a type' },
    // An empty type parameter list on a class, a function, a method or a
    // signature, and an empty type argument list, which TypeScript's checker
    // reports (TS1098, TS1099); an interface's and an alias's are taken.
    { decl: "class C<<|>|> { }", message: "A type parameter list cannot be empty" },
    { decl: "function h<<|>|>() { }", message: "A type parameter list cannot be empty", flags: ["--compat-function"] },
    { decl: "class K { m<<|>|>() { } }", message: "A type parameter list cannot be empty" },
    { decl: "interface I { m<<|>|>(): void }", message: "A type parameter list cannot be empty" },
    { decl: "declare function g<<|>|>(): void", message: "A type parameter list cannot be empty" },
    { decl: "class C extends Foo<<|>|> { }", message: 'Expected a type before ">"' },
    // A declare declaration: variables, a function, a class, an enum.
    { decl: "declare const c: number <|f|>()", message: 'Unexpected "f" after the type "number"' },
    { decl: "declare const c = <|n|>++", message: 'Unexpected "n" in an ambient initializer' },
    { decl: "declare const c = 1 <|f|>()", message: 'Unexpected "f" in an ambient initializer' },
    { decl: "declare let c = <|;|>", message: 'Expected a value after "=", found ";"' },
    { decl: "declare const c = <|x|> as number", message: 'Unexpected "x" in an ambient initializer' },
    { decl: "declare let c: number, d = <|n|>++", message: 'Unexpected "n" in an ambient initializer' },
    { decl: "declare let c: Foo< n <|=|> 5 >", message: 'Unexpected "=" after the type "n"' },
    { decl: "declare function h(): void <|{|> n++ }", message: 'An ambient declaration has no body, found "{"' },
    { decl: "declare function h<U = n<|++|>>(): void", message: 'Unexpected "++" after the type "n"' },
    { decl: "declare function h(): Foo<n <|=|> 5>", message: 'Unexpected "=" after the type "n"' },
    { decl: "declare function h(a <|=|> n++): void", message: "A parameter of an ambient declaration takes no default" },
    { decl: "declare class D { m(): void <|{|> n++ } }", message: 'An ambient declaration has no body, found "{"' },
    { decl: "declare class D { get p(): number <|{|> return n } }", message: 'An ambient declaration has no body, found "{"' },
    { decl: "declare class D { a = <|n|>++ }", message: 'Unexpected "n" in an ambient initializer' },
    { decl: "declare class D { static a: number = <|f|>() }", message: 'Unexpected "f" in an ambient initializer' },
    { decl: "declare class D { <|@|>dec a: number }", message: 'Unexpected "@" in an ambient class' },
    { decl: "declare class D { static { <|n|>++ } }", message: 'Unexpected "n" in an ambient class' },
    { decl: "declare class D { <|{|> } }", message: 'Unexpected "{" in an ambient class' },
    { decl: "declare const { a = <|f|>() }: any", message: 'Unexpected "f" in an ambient initializer' },
    { decl: "declare class D { a: number <|f|>() }", message: 'Unexpected "f" after the type "number"' },
    { decl: "declare class D { [ f<|(|>) ]: number }", message: 'Unexpected "(" in a computed property name' },
    // The '/' after the type arguments divides, so the error is at the key (#3664).
    { decl: "declare class D { [<|new|> Box<number> / 2]: number }", message: 'Unexpected "new" in a computed property name' },
    { decl: "declare function h(p: { [n <|as|> Array<number> / 2]: number }): void", message: 'Unexpected "as" in a computed property name' },
    // A reserved word names no variable, as in TypeScript's parser.
    { decl: "declare class D { [<|enum|>]: number }", message: 'Unexpected "enum" in a computed property name' },
    { decl: "declare const c = <|enum|>.A", message: 'Unexpected "enum" in an ambient initializer' },
    // After a '*' only a method follows, as TypeScript's parser reads it.
    { decl: "declare class D { *m<|:|> number }", message: `Expected "(" after a generator method's name, found ":"` },
    { decl: "declare class D { *m<|;|> }", message: `Expected "(" after a generator method's name, found ";"` },
    { decl: "declare class D { *m<|!|>(): any }", message: `Expected "(" after a generator method's name, found "!"` },
    { decl: "declare class D<U = n<|++|>> { }", message: 'Unexpected "++" after the type "n"' },
    { decl: "declare class D extends Foo< n <|=|> 5 > { }", message: 'Unexpected "=" after the type "n"' },
    { decl: "declare class D extends class { m() <|{|> return n } } { }", message: 'An ambient declaration has no body, found "{"' },
    { decl: "declare enum E { A = <|f|>() }", message: "An ambient enum member's value must be a constant" },
    { decl: "declare enum E { A = 1 + n<|++|> }", message: "An ambient enum member's value must be a constant" },
    { decl: "declare enum E { <|[|>x] = 1 }", message: "Expected enum member name" },
    // The type parameters of a function, an arrow, a class and a method,
    // and a class's extends type arguments (#2828, #3519).
    { decl: "function h<U = n<|++|>>() { }", message: 'Unexpected "++" after the type "n"', flags: ["--compat-function"] },
    { decl: "const h = function <U = n<|++|>>() { }", message: 'Unexpected "++" after the type "n"', flags: ["--compat-function"] },
    { decl: "const h = <U = n<|++|>,>() => 1", message: 'Unexpected "++" after the type "n"' },
    { decl: "class D<U = n<|++|>> { }", message: 'Unexpected "++" after the type "n"' },
    { decl: "class D { m<U = n<|++|>>() { } }", message: 'Unexpected "++" after the type "n"' },
    { decl: "class D extends Foo< n <|=|> 5 > { }", message: 'Unexpected "=" after the type "n"' },
    { decl: "class D extends Foo<f<|(|>)> { }", message: 'Unexpected "(" after the type "f"' },
    { decl: "const D = class extends Foo< n <|=|> 5 > { }", message: 'Unexpected "=" after the type "n"' },
    // A type-only import (#3070), read as a value import is.
    { decl: 'import type { A } from "./m.js" <|f|>()', message: 'Expected ";" after import declaration' },
    { decl: 'import type A from "./m.js" <|f|>()', message: 'Expected ";" after import declaration' },
    { decl: 'import type * as N from "./m.js" <|f|>()', message: 'Expected ";" after import declaration' },
    { decl: 'import type A = require("m") <|f|>()', message: 'Expected ";" after import declaration' },
    { decl: "import type A = N.B <|f|>()", message: 'Expected ";" after import declaration' },
    { decl: "import type A<|<|>T> = N.B", message: 'Expected "from" after import binding' },
    { decl: 'import type { A } from "./m.js" with { type: "json" } <|f|>()', message: 'Expected ";" after import declaration' },
    { decl: 'import type <|"./m.js"|>', message: 'Expected a binding, "{" or "*" after "import type"' },
  ];
  const acrossLines = (decl: string) => {
    const at = decl.indexOf("<|");
    const end = decl.indexOf("|>", at + 2) + 2;
    const head = decl.slice(0, at);
    const open = (head.match(/[([{<]/g) ?? []).length > (head.match(/[)\]}>]/g) ?? []).length;
    // A break after every opening bracket but the first '<' of a '<<'.
    return head.replace(/([([{<])(?![<=]) ?/g, "$1\n  ") + decl.slice(at, end) + (open ? "\n" : "") + decl.slice(end);
  };
  const prelude = "let n = 0; let x: any = 0; class Foo {} class Bar {}\n";
  const tmp = mkdtemp("goccia-skipped-declarations-");
  try {
    // An across-lines layout that breaks no line is the one-line source
    // again, so that source is run with --compat-asi instead.
    for (const { decl, message, flags: extra = [] } of rows)
      for (const layout of acrossLines(decl) === decl ? ["one line", "one line, ASI"] : ["one line", "across lines"]) {
        const marked = prelude + (layout === "across lines" ? acrossLines(decl) : decl) + "\nconsole.log(n);\n";
        const offset = marked.indexOf("<|");
        const source = marked.slice(0, offset) + marked.slice(offset + 2).replace("|>", "");
        const before = source.slice(0, offset);
        const line = before.split("\n").length;
        const column = offset - before.lastIndexOf("\n");
        const flags = layout === "one line" ? [] : ["--compat-asi"];
        for (const extension of layout === "one line" && source.includes("<") ? ["ts", "tsx"] : ["ts"]) {
          const path = join(tmp, `case.${extension}`);
          writeFileSync(path, source);
          assertSyntaxError("", `${JSON.stringify(decl)}, ${layout} (case.${extension}, ${mode(flags)})`,
            [...extra, ...flags, path], { message, line, column });
        }
      }

    // Code on the line after a declaration that ends without a ';': without
    // ASI it is refused where it starts, as after an annotation, and with
    // --compat-asi the declaration ends at the line break and the code runs,
    // as TypeScript reads it (#2693, #3070).
    const nextLine: { decl: string; message: string }[] = [
      { decl: "type T = number", message: 'Unexpected "n" after the type "number"' },
      { decl: "type T<U> = U[]", message: 'Unexpected "n" after a type' },
      { decl: "declare const c: number", message: 'Unexpected "n" after the type "number"' },
      { decl: "declare let c = 1", message: 'Expected ";" after variable declaration' },
      { decl: "declare function h(): void", message: 'Unexpected "n" after the type "void"' },
      { decl: 'import type { A } from "./m.js"', message: 'Expected ";" after import declaration' },
      { decl: 'import type A = require("m")', message: 'Expected ";" after import declaration' },
      { decl: "import type A = N.B", message: 'Expected ";" after import declaration' },
    ];
    for (const { decl, message } of nextLine) {
      const path = join(tmp, "next-line.ts");
      writeFileSync(path, `let n = 0;\n${decl}\nn++\nconsole.log(n)\n`);
      assertSyntaxError("", `the line after ${JSON.stringify(decl)} without ASI`, [path], { message, line: 3, column: 1 });
      const res = runLoaderJson("", ["--compat-asi", path]);
      if (res.exitCode !== 0 || JSON.stringify(res.json.output) !== JSON.stringify(["1"]))
        throw new Error(`the line after ${JSON.stringify(decl)} should run under ASI, got exit ${res.exitCode} ${JSON.stringify(res.json.error ?? res.json.output)}`);
    }

    // A '{' on the line after an ambient function's signature is its body,
    // as TypeScript reads it, so it is refused with and without ASI, and a
    // block after the signature's ';' is a block that runs.
    for (const decl of ["declare function h(): void", "declare function h<U>(a: U): U", "export declare function h()"]) {
      const path = join(tmp, "body-next-line.ts");
      writeFileSync(path, `let n = 0;\n${decl}\n{ n++ }\nconsole.log(n)\n`);
      for (const flags of [[], ["--compat-asi"]])
        assertSyntaxError("", `a body on the line after ${JSON.stringify(decl)} (${mode(flags)})`, [...flags, path],
          { message: 'An ambient declaration has no body, found "{"', line: 3, column: 1 });
    }

    // A '<' on the line after a class field's type starts no member and is
    // refused, as TypeScript refuses it (TS1068); after a field's name or its
    // '?' it opens a method's type parameters (the rows in kept).
    for (const field of ["p: number", "p?: number"]) {
      const path = join(tmp, "field-next-line.ts");
      writeFileSync(path, `class D { ${field}\n<U>(x: U) { return x } }\nconsole.log(1)\n`);
      assertSyntaxError("", `a '<' on the line after ${JSON.stringify(field)} without ASI`, [path],
        { message: 'Unexpected "<" after the type "number"', line: 2, column: 1 });
      assertSyntaxError("", `a '<' on the line after ${JSON.stringify(field)} under ASI`, ["--compat-asi", path],
        { message: "Expected method or property name", line: 2, column: 1 });
    }

    // A '[' that starts a line inside a type parameter list continues no
    // type, as TypeScript reads it, so it is refused where it stands and the
    // line is not taken into the list (#3519).
    for (const { head, tail, flags: extra = [] } of [
      { head: "class C<A = {}", tail: "[f(), 2] > {}" },
      { head: "interface I<A = {}", tail: "[f(), 2] > {}" },
      { head: "function h<A = {}", tail: "[f(), 2] >() {}", flags: ["--compat-function"] },
    ]) {
      const path = join(tmp, "bracket-next-line.ts");
      writeFileSync(path, `${head}\n${tail}\nconsole.log(1)\n`);
      for (const flags of [[], ["--compat-asi"]])
        assertSyntaxError("", `a '[' on the line after ${JSON.stringify(head)} (${mode(flags)})`, [...extra, ...flags, path],
          { message: 'Unexpected "[" after a type', line: 2, column: 1 });
    }

    // What a skipped declaration still holds and erases (ADR 0356): in a
    // type, a computed name's and a default's expression, read as in an
    // annotation (ADR 0344); in an ambient declaration a computed name that
    // is a literal or a name and its members, an initializer and an enum
    // member's value that are constants; an import's `assert` attributes; a
    // '>=' whose '=' starts a type parameter's default; and the forms
    // TypeScript continues across a line break under ASI.
    const kept: { desc: string; source: string; flags?: string[] }[] = [
      { desc: "expressions in a type's computed names and defaults", source: "type T = { [K.a + 1]: 1 }; interface I { [K.a < 2]: number; m(p = K.a > 2): void } class D<U = { [K.a << 2]: 1 }> { }" },
      { desc: "a '>=' whose '=' starts a type parameter's default", source: "type M = <T extends Array<number>= number[]>() => T; interface J { f<T extends Array<Array<number>>= number[][]>(): T }" },
      { desc: "computed names that are a literal or a name and its members", source: 'interface I { [Symbol.iterator](): 1; [K.a["b"]]: 2; ["s"]: 3; [1]: 4; [k: string]: any }' },
      { desc: "a computed name in an ambient class", source: "declare class D { [Symbol.iterator](): Iterator<number> }" },
      { desc: "ambient initializers that are constants", source: 'declare const a = 1, b = -2n, c = "s", d = `t`, e = true, f = K.a, g = K["a"];' },
      { desc: "ambient enum values that are constants", source: 'declare enum E { A = 1, B = A << 2, C = "x", D = `t${1}`, F = -A, G = E.A, H = E["A"], I = (1 + 2) * 3 }' },
      { desc: "an import type's assert attributes", source: 'import type { A } from "./m.js" assert { type: "json" };' },
      { desc: "a ',' that starts the line after an ambient binding", source: "declare let a: number\n  , b: string", flags: ["--compat-asi"] },
      { desc: "an ambient initializer whose number is on the next line", source: "declare const a = -\n  1", flags: ["--compat-asi"] },
      { desc: "an ambient function's parameters on the line after its name", source: "declare function h\n  (a: number): void", flags: ["--compat-asi"] },
      { desc: "a block after an ambient function's ';'", source: "declare function h(): void;\n{ K.a++ }" },
      { desc: "a block after an ambient function's ';', under ASI", source: "declare function h(): void;\n{ K.a++ }", flags: ["--compat-asi"] },
      { desc: "a method's type parameters on the line after its name", source: "class M { m\n  <U>() { return 1 } }", flags: ["--compat-asi"] },
      { desc: "a generic function type's head on the line after a '<<'", source: "type F = Array<<\n  T>(x: T) => T>\ndeclare let g: Array<<\n  T>(x: T) => T>", flags: ["--compat-asi"] },
      { desc: "a method's type parameters on the line after its '?'", source: "class M { m?\n  <U>() { return 1 } }", flags: ["--compat-asi"] },
      { desc: "an interface's and a type alias's empty type parameter list", source: "interface I<> { } type T<> = 1;" },
      { desc: "an empty static block in an ambient class", source: "declare class D { static {} }" },
      { desc: "a negative number as an ambient computed name", source: "declare class D { [-1]: number }" },
      { desc: "a string in brackets naming an ambient enum member", source: 'declare enum E { ["x"] = 1 }' },
      { desc: "a member with no value after a string in an ambient enum", source: 'declare enum E { A = "x", B, C = `t`, D }' },
      { desc: "private names after modifiers in an ambient class", source: "declare class D { #p; static #q; readonly #r: number; static #m(): void; static accessor #a: number }" },
      { desc: "constant defaults in an ambient binding pattern", source: "declare const { a = 1, b: [c = -2] = K.a }: any;" },
      { desc: "generator method signatures in an ambient class", source: "declare class D { *m(): any; *n<T>(): any; *o?(): any; *[Symbol.iterator](): Iterator<number>; static *p(): any }" },
      // The contextual words that lex as tokens of their own name a variable
      // as any identifier does.
      ...["from", "as", "let", "static"].flatMap((word) => [
        { desc: `"${word}" as an ambient computed name`, source: `declare class D { [${word}]: string; [${word}.a](): void; static readonly [${word}]: string; [${word}["b"]]: 1 }` },
        { desc: `"${word}" naming an enum in an ambient initializer`, source: `declare const a = ${word}.A, b = ${word}["A"]; declare class E { static c = ${word}.B }` },
        { desc: `a class body after "${word}" in a type's computed name`, source: `interface I { [(class extends ${word} { a = 1; b = 2 }, "k")]: string }` },
      ]),
      { desc: "an object type after \"as\" in a type's computed name", source: "interface I { [K as { b: 1; c: 2 }]: string }" },
    ];
    for (const { desc, source, flags = [] } of kept) {
      const path = join(tmp, "kept.ts");
      writeFileSync(path, `const K: any = { a: 1 };\n${source}\nconsole.log("ok");\n`);
      const res = runLoaderJson("", [...flags, path]);
      if (res.exitCode !== 0 || JSON.stringify(res.json.output) !== JSON.stringify(["ok"]))
        throw new Error(`${desc} should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error ?? res.json.output)}`);
    }

    // Each run is read once, so an interface's and an ambient class's
    // members read in time linear in their number (docs/testing.md). On
    // x86_64 Linux one read of 50,000 took 1.09 times as long as eight of
    // 6,250 for an interface and 0.96 for an ambient class; a reader that
    // went back over the run for each member would take about eight times
    // as long. The bound is ADR 0344's, 2.8.
    expectGrowsLinearly("an interface's members, read by the type grammar", tmp, {
      ...parseWork({ before: "interface I { ", open: "a: Array<{ b: number }>; ", inner: "", close: "", after: "}\n" },
        { fileName: "t.ts" }),
      unit: "members",
    }, 6250, { bound: 2.8, timeout: 180_000 });
    expectGrowsLinearly("an ambient class's members, read by the type grammar", tmp, {
      ...parseWork({ before: "declare class D { ", open: "a: Array<{ b: number }>; m(x: number): void; ", inner: "", close: "", after: "}\n" },
        { fileName: "t.ts" }),
      unit: "members",
    }, 6250, { bound: 2.8, timeout: 180_000 });

    // A type nested 20,000 levels deep still parses in each place: past the
    // reader's depth limit the run is left to the token-level check, as
    // ADR 0344 has it for an annotation, so code after a type that deep is
    // still erased (ADR 0356's consequences).
    const deep = 20_000;
    const nestedArray = "Array<".repeat(deep) + "number" + ">".repeat(deep);
    const nestedObject = "{ a: ".repeat(deep) + "number" + " }".repeat(deep);
    const deepSources = [
      `type T = ${nestedArray};`,
      `interface I { a: ${nestedObject} }`,
      `class C<U = ${nestedArray}> {}`,
      `class C extends Foo<${nestedObject}> {}`,
      `declare const c: ${nestedObject};`,
      `declare class D { a: ${nestedObject} }`,
      `declare function h(): ${nestedArray};`,
    ];
    for (const source of deepSources) {
      const path = join(tmp, "deep.ts");
      writeFileSync(path, `class Foo {}\n${source}\nconsole.log("ok");\n`);
      const res = runLoaderJson("", [path], { timeout: 60_000 });
      if (res.exitCode !== 0 || JSON.stringify(res.json.output) !== JSON.stringify(["ok"]))
        throw new Error(`${source.slice(0, 30)}... nested ${deep} levels deep should parse, got exit ${res.exitCode} ${JSON.stringify(res.json.error ?? res.json.output)}`);
    }
  } finally {
    clean(tmp);
  }
}

// -- Malformed type annotations --------------------------------------------------

console.log("Malformed type annotations...");
{
  // Types are erased, so a malformed annotation used to run to completion with
  // nothing to show for it: `const x: string number = "a"` exited 0. Silence is
  // the whole problem — a typo in an annotation had no way of being noticed,
  // and --strict-types can only enforce what was parsed. These are parse
  // errors, so they cannot be asserted from a JS test file; the accepted forms
  // live in tests/language/types-as-comments/.
  const malformed = [
    {
      desc: "annotation with no type",
      source: "const a: = 1;\n",
      messageIncludes: "Expected a type annotation",
    },
    {
      desc: "empty type parameter slot",
      source: "const y = <T,,>(v) => v;\n",
      messageIncludes: 'Expected a type before ","',
    },
    {
      desc: "'<<' in a type argument list",
      source: "const b: NotAType<<> = 1;\n",
      messageIncludes: "not valid type syntax",
    },
    {
      desc: "'>>=' with one type argument list open",
      source: "const b: Array<number>>= [];\n",
      messageIncludes: "not valid type syntax",
    },
    {
      desc: "object type member with no type",
      source: "const f = (): { a: ; } => 1;\n",
      messageIncludes: 'Expected a type after ":"',
    },
    {
      desc: "two type names side by side",
      source: 'const x: string number = "a";\n',
      messageIncludes: 'Unexpected "number" after the type "string"',
    },
    {
      desc: "two type names side by side in a parameter",
      source: "const f = (a: string number) => a;\n",
      messageIncludes: "Unexpected",
    },
    {
      desc: "empty slot in a type argument list",
      source: "const c: Array<,string> = [];\n",
      messageIncludes: 'Expected a type before ","',
    },
    // After `x as T` the expression goes on with its operators
    // (tests/language/types-as-comments/operators-after-assertions.ts), but a
    // '<' or '<<' after a type name opens type arguments, as in TypeScript,
    // and here nothing closes them.
    {
      desc: "'<' after an asserted type name",
      source: "class Foo {}\nconst v = 3;\nconst w = v as Foo < 5;\nconsole.log(w);\n",
      messageIncludes: "is never closed",
    },
    {
      desc: "'<<' after an asserted type name",
      source: "class Foo {}\nconst v = 3;\nconst w = v as Foo << 1;\nconsole.log(w);\n",
      messageIncludes: "is never closed",
    },
    // #2681: a type takes no call. Erased with the type, the '(' took a call
    // with it, or the whole next statement when the semicolon was missing.
    {
      desc: "a call after an annotation's type",
      source: "class Foo {}\nlet v: Foo(1) = 2;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
    },
    {
      desc: "a call after a parameter's type",
      source: "class Foo {}\nconst f = (a: Foo(1)) => a;\nconsole.log(f(3));\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
    },
    {
      desc: "a call after an arrow function's return type",
      source: "class Foo {}\nconst f = (): Foo(1) => 1;\nconsole.log(f());\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
    },
    {
      desc: "a call after a class field's type",
      source: "class Foo {}\nclass A { x: Foo(1) = 2; }\nconsole.log(new A().x);\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
    },
    {
      desc: "a call after a method's return type",
      source: "class Foo {}\nclass A { m(): Foo(1) { return 1; } }\nconsole.log(new A().m());\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
    },
    {
      desc: "a call after a type argument list",
      source: "class Foo {}\nlet v: Foo<string>(1) = 2;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after a type',
    },
    {
      desc: "a call after an array type",
      source: "let v: number[](1) = 2;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after a type',
    },
    {
      desc: "a call after a parenthesized type",
      source: "class Foo {}\nlet v: (Foo)(1) = 2;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after a type',
    },
    {
      desc: "a call after a literal type",
      source: 'let v: "a"(1) = 2;\nconsole.log(v);\n',
      messageIncludes: 'Unexpected "(" after the type "a"',
    },
    {
      desc: "a call after a type inside a tuple type",
      source: "class Foo {}\nlet v: [Foo(1)] = [];\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
    },
    {
      desc: "a call after a type inside a type argument list",
      source: "class Foo {}\nlet v: Array<Foo(1)> = [];\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
    },
    {
      desc: "a statement in parentheses after an annotation with no semicolon",
      source: "class Foo {}\nlet ran = false;\nlet v: Foo\n(() => { ran = true; })();\nconsole.log(ran);\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
      line: 4,
    },
    // An asserted type is held to the same checks, so what follows it is not
    // erased with it either.
    {
      desc: "a call after an asserted type",
      source: "class Foo {}\nconst calls = [];\nconst note = (n) => { calls.push(n); return n; };\nconst v = note as Foo(note(1));\nconsole.log(calls);\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
    },
    {
      desc: "a method call after an asserted type",
      source: "const list = [1, 2];\nconst v = list as any.map((n) => n * 2);\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "map"',
    },
    {
      desc: "a call after a satisfies type",
      source: "class Foo {}\nconst list = [1, 2];\nconst v = list satisfies Foo(1);\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
    },
    {
      desc: "a statement in parentheses after an asserted type with no semicolon",
      source: "class Foo {}\nlet ran = false;\nconst x = 1 as Foo\n(() => { ran = true; })();\nconsole.log(ran);\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
      line: 4,
    },
    {
      desc: "a statement after an asserted type with no semicolon",
      source: 'class Foo {}\nconst v = 1 as Foo\nconsole.log("ran");\nconsole.log(v);\n',
      messageIncludes: 'Unexpected "console" after the type "Foo"',
      line: 3,
    },
    {
      desc: "a name and a call after an asserted type",
      source: "class Foo {}\nconst calls = [];\nconst note = (n) => { calls.push(n); return n; };\nconst v = 1 as Foo note(1);\nconsole.log(calls);\n",
      messageIncludes: 'Unexpected "note" after the type "Foo"',
    },
    {
      desc: "two type names side by side in an asserted type",
      source: "const v = 1 as string number;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "number" after the type "string"',
    },
    // Members of an object type are separated by a line break, a ';' or a ',':
    // two names on one line are still a typo.
    {
      desc: "two object type members on one line with no separator",
      source: "let v: { a: string b: number };\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "b" after the type "string"',
    },
    // `void` is a complete type too, and so is a member named by a keyword.
    {
      desc: "a call after void",
      source: "let v: void(9);\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "void"',
    },
    {
      desc: "a statement in parentheses after a void annotation with no semicolon",
      source: "let x = 1;\nlet v: void\n(x = 5);\nconsole.log(x);\n",
      messageIncludes: 'Unexpected "(" after the type "void"',
      line: 3,
    },
    {
      desc: "a statement in parentheses after an asserted void with no semicolon",
      source: "let x = 1;\nconst w = 0 as void\n(x = 5);\nconsole.log(x);\n",
      messageIncludes: 'Unexpected "(" after the type "void"',
      line: 3,
    },
    {
      desc: "a call after a member named by a keyword",
      source: "const x = 1;\nconst w = x as Shapes.default(9);\nconsole.log(w);\n",
      messageIncludes: 'Unexpected "(" after the type "default"',
    },
    // In an object type a member's type starts at its ':'. From there on it
    // is a type like any other, up to the ';', ',' or line break that ends
    // the member.
    {
      desc: "a call after a property's type in an object type",
      source: "class Foo {}\nlet v: { a: Foo(9) } = 1;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
    },
    {
      desc: "a call after a method's return type in an object type",
      source: "class Foo {}\nlet v: { m(): Foo (9) } = 1;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
    },
    {
      desc: "a call signature on the line of the property before it",
      source: "let v: { a: string (x: number): string } = 1;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "string"',
    },
    {
      desc: "a name after get in a property's type",
      source: "let v: { a: get size } = 1;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "size" after the type "get"',
    },
    // A type that ends in a bracket is complete too, so a name or a literal
    // after it is not erased with it.
    {
      desc: "a statement after an asserted array type with no semicolon",
      source: "let n = 0;\nconst v = 1 as Foo[]\nn++;\nconsole.log(n);\n",
      messageIncludes: 'Unexpected "n" after a type',
      line: 3,
    },
    {
      desc: "a statement after an asserted type argument list with no semicolon",
      source: "let n = 0;\nconst v = 1 as Foo<Bar>\nn++;\nconsole.log(n);\n",
      messageIncludes: 'Unexpected "n" after a type',
      line: 3,
    },
    {
      desc: "an assignment after an array annotation with no semicolon",
      source: "let ran = false;\nlet v: Foo[]\nran = true;\nconsole.log(ran, v);\n",
      messageIncludes: 'Unexpected "ran" after a type',
      line: 3,
    },
    {
      desc: "a name after an asserted array type on its line",
      source: "let n = 0;\nconst v = 1 as Foo[] n++;\nconsole.log(n);\n",
      messageIncludes: 'Unexpected "n" after a type',
      line: 2,
    },
    {
      desc: "a name after an asserted object type on its line",
      source: "let n = 0;\nconst v = 1 as { a: 1 } n++;\nconsole.log(n);\n",
      messageIncludes: 'Unexpected "n" after a type',
      line: 2,
    },
    // A keyword that starts a statement is the next statement as well.
    {
      desc: "an if statement after an asserted type with no semicolon",
      source: "let n = 0;\nconst v = 1 as Foo\nif (true) { n = 2; }\nconsole.log(n);\n",
      messageIncludes: 'Unexpected "if" after the type "Foo"',
      line: 3,
    },
    {
      desc: "a declaration after an asserted type with no semicolon",
      source: "const v = 1 as Foo\nconst w = 2;\nconsole.log(w);\n",
      messageIncludes: 'Unexpected "const" after the type "Foo"',
      line: 2,
    },
    {
      desc: "a return after an asserted type with no semicolon",
      source: "const g = () => {\n  const v = 1 as Foo\n  return 7;\n};\nconsole.log(g());\n",
      messageIncludes: 'Unexpected "return" after the type "Foo"',
      line: 3,
    },
    {
      desc: "a new expression after an annotation with no semicolon",
      source: "class Foo {}\nlet v: Foo\nnew Foo();\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "new" after the type "Foo"',
      line: 3,
    },
    {
      desc: "an overload signature with no semicolon",
      source: "function f(x: number): number\nfunction f(x: any): any { return x; }\nconsole.log(f(1));\n",
      messageIncludes: 'Unexpected "function" after the type "number"',
      line: 2,
      args: ["--compat-function"],
    },
    // The other complete types: an object type, a template literal type, and
    // a list that '>>' closes.
    {
      desc: "a call after an object type",
      source: "let v: { a: number }(1) = 2;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after a type',
    },
    {
      desc: "a call after a template literal type",
      source: "let v: `a`(1) = 2;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after a type',
    },
    {
      desc: "a call after two type argument lists closed at once",
      source: "const v = 1 as Map<string, Array<number>>(1);\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after a type',
    },
    {
      desc: "a call after a member's type that goes on with a '.' on the next line",
      source: "let v: {\n  a: Foo\n    .Bar(1)\n} = 1;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "Bar"',
      line: 3,
    },
    // A word spelled like a type operator names a type at the end of its
    // line, and after `typeof`.
    {
      desc: "a statement in parentheses after a type named asserts with no semicolon",
      source: "let x = 1;\nlet v: asserts\n(x = 5);\nconsole.log(x);\n",
      messageIncludes: 'Unexpected "(" after the type "asserts"',
      line: 3,
    },
    {
      desc: "a call after a type query of a name spelled like an operator",
      source: "const is = 1;\nlet v: typeof is(1) = 2;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "is"',
    },
    {
      desc: "a call after a standalone type named is",
      source: "type is = number;\nlet v: is(1);\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "is"',
      line: 2,
      column: 10,
    },
    {
      desc: "a call after a standalone type named asserts",
      source: "type asserts = number;\nlet v: asserts(1);\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "asserts"',
      line: 2,
      column: 15,
    },
    {
      desc: "a call after a standalone type named abstract",
      source: "type abstract = number;\nlet v: abstract(1);\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "abstract"',
      line: 2,
      column: 16,
    },
    {
      desc: "a call after a standalone type named out",
      source: "type out = number;\nlet v: out(1);\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "out"',
      line: 2,
      column: 11,
    },
    {
      desc: "a call after a standalone type named declare",
      source: "type declare = number;\nlet v: declare(1);\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "(" after the type "declare"',
      line: 2,
      column: 15,
    },
    {
      desc: "a name after a standalone type named out",
      source: "type out = number;\nlet v: out number = 1;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "number" after the type "out"',
      line: 2,
      column: 12,
    },
    {
      desc: "a name after a standalone type named declare",
      source: "type declare = number;\nlet v: declare number = 1;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "number" after the type "declare"',
      line: 2,
      column: 16,
    },
    {
      desc: "out followed by a name in a type argument list",
      source: "type out = number;\nlet v: Array<out number> = [];\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "number" after the type "out"',
      line: 2,
      column: 18,
    },
    {
      desc: "out after a complete type",
      source: "let v: string out = 1;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "out" after the type "string"',
      line: 1,
      column: 15,
    },
    {
      desc: "declare after a complete type",
      source: "let v: string declare = 1;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "declare" after the type "string"',
      line: 1,
      column: 15,
    },
    {
      desc: "satisfies after a complete type",
      source: "let v: string satisfies = 1;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "satisfies" after the type "string"',
      line: 1,
      column: 15,
    },
    {
      desc: "a new expression on the line after typeof abstract with no semicolon",
      source: "class Box {}\nconst abstract = 1;\nlet v: typeof abstract\nnew Box();\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "new" after the type "abstract"',
      line: 4,
      column: 1,
    },
    {
      desc: "keyof with no operand before a chained as assertion",
      source: "const v = 5 as keyof as number;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "number" after the type "as"',
      line: 1,
      column: 25,
    },
    {
      desc: "unique with no operand before a chained satisfies assertion",
      source: "const v = 5 as unique satisfies number;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "number" after the type "satisfies"',
      line: 1,
      column: 33,
    },
    {
      desc: "asserts with no predicate target before a chained as assertion",
      source: "const v = 5 as asserts as number;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "number" after the type "as"',
      line: 1,
      column: 27,
    },
    {
      desc: "asserts with no predicate target before a chained satisfies assertion",
      source: "const v = 5 as asserts satisfies number;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "number" after the type "satisfies"',
      line: 1,
      column: 34,
    },
    {
      desc: "asserts with no predicate target before is",
      source: "const v = 5 as asserts is 5;\nconsole.log(v);\n",
      messageIncludes: 'Unexpected "5" after the type "is"',
      line: 1,
      column: 27,
    },
    {
      desc: "in followed by a name in a type argument list",
      source: "let v: Array<in T> = [];\nconsole.log(v);\n",
      // No type starts with the reserved word, as TypeScript's isStartOfType
      // says, so the type argument list stops being one at it.
      messageIncludes: '"in" is not valid type syntax',
      line: 1,
      column: 14,
    },
    {
      desc: "const followed by a name in a type argument list",
      source: "let v: Array<const T> = [];\nconsole.log(v);\n",
      // No type starts with the reserved word, as TypeScript's isStartOfType
      // says, so the type argument list stops being one at it.
      messageIncludes: '"const" is not valid type syntax',
      line: 1,
      column: 14,
    },
    {
      desc: "a call after a standalone in type",
      source: "let x = 0;\nlet v: in (x = 5);\nconsole.log(x);\n",
      messageIncludes: 'Unexpected "(" after the type "in"',
      line: 2,
      column: 11,
    },
    {
      desc: "a call after a standalone const type",
      source: "let x = 0;\nlet v: const (x = 5);\nconsole.log(x);\n",
      messageIncludes: 'Unexpected "(" after the type "const"',
      line: 2,
      column: 14,
    },
    // On the type's own line nothing ends the statement, with ASI or without.
    {
      desc: "a call after an asserted type under ASI",
      source: "class Foo {}\nconst calls = []\nconst note = (n) => { calls.push(n); return n }\nconst v = note as Foo(note(1))\nconsole.log(calls)\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
      line: 4,
      args: ["--compat-asi"],
    },
    {
      desc: "a name after an asserted array type on its line under ASI",
      source: "let n = 0\nconst v = 1 as Foo[] n++\nconsole.log(n)\n",
      messageIncludes: 'Unexpected "n" after a type',
      line: 2,
      args: ["--compat-asi"],
    },
    // A template literal after a complete type: the code in its substitutions
    // was erased with the type.
    {
      desc: "a template literal after an annotation's type",
      source: "let x = 1;\nlet a: Foo `${x++}`;\nconsole.log(x);\n",
      messageIncludes: 'Unexpected template literal after the type "Foo"',
      line: 2,
    },
    {
      desc: "a template literal after an asserted type",
      source: "let x = 1;\nconst w = 0 as Foo[] `${x++}`;\nconsole.log(x);\n",
      messageIncludes: "Unexpected template literal after a type",
      line: 2,
    },
    {
      desc: "a template literal on the line after an annotation with no semicolon",
      source: "let x = 1;\nlet a: Foo\n`${x++}`;\nconsole.log(x);\n",
      messageIncludes: 'Unexpected template literal after the type "Foo"',
      line: 3,
    },
    // After an asserted type, `++`, `--`, `~`, `?.` and a `=>` with no
    // parameter list before it continue nothing (#2677).
    ...[
      ["v as any ++;", 10, '"++" after the type "any"'],
      ["v as any --;", 10, '"--" after the type "any"'],
      ["v satisfies number ++;", 20, '"++" after the type "number"'],
      ["const r = 1 as any ~ (n = 5);", 20, '"~" after the type "any"'],
      ["const r = v as any ?. x;", 20, '"?." after the type "any"'],
      ["const r = v as any => 2;", 20, '"=>" after the type "any"'],
    ].flatMap(([line2, column, message]) => [[], ["--compat-asi"]].map((args) => ({
      desc: `${line2} (#2677, ${args.join(" ") || "no flags"})`,
      source: `let v = { x: 2 }; const f = () => 0;\n${line2}\nconsole.log(v);\n`,
      messageIncludes: `Unexpected ${message}`,
      line: 2,
      column: column as number,
      args,
    }))),
    // A block after a complete type: without ASI the statement before it has
    // no end, and on one line it has none with ASI either (#2688).
    ...[
      ["let a: Foo\n{ x++; log(); }", 3, 1, '"{" after the type "Foo"', [[]]],
      ["const w = 0 as Foo\n{ x++; log(); }", 3, 1, '"{" after the type "Foo"', [[]]],
      ["let a: Foo { x++; log(); }", 2, 12, '"{" after the type "Foo"', [[], ["--compat-asi"]]],
      ["const w = 0 as Foo { x++; log(); }", 2, 20, '"{" after the type "Foo"', [[], ["--compat-asi"]]],
      ["class A {\n  x: Foo\n  static { x++; }\n}", 4, 3, '"static" after the type "Foo"', [[]]],
    ].flatMap(([lines, line, column, message, flagSets]) => (flagSets as string[][]).map((args) => ({
      desc: `${JSON.stringify(lines)} (#2688, ${args.join(" ") || "no flags"})`,
      source: `let x = 1; const log = () => console.log(x);\n${lines}\n`,
      messageIncludes: `Unexpected ${message}`,
      line: line as number,
      column: column as number,
      args,
    }))),
    // Under ASI a class field's type ends at the line break, and a '(' on the
    // next line opened a bodiless method signature that erased its defaults.
    {
      desc: "a parenthesized assignment on the line after a class field's type under ASI",
      source: "let n = 0\nclass C { p: Foo\n(n = 5); }\nconsole.log(n)\n",
      messageIncludes: 'Unexpected "(" after the type "Foo"',
      line: 3,
      column: 1,
      args: ["--compat-asi"],
    },
  ] as const;

  for (const { desc, source, messageIncludes, line, column, args } of malformed)
    assertSyntaxError(source, desc, [...(args ?? [])], { messageIncludes, line, column });

  // A line break is found in the characters between two tokens (ADR 0344), so
  // every line terminator, and a comment that holds one, ends a type under ASI
  // as a line feed does: the block after the annotation runs, and a '(' after
  // a class field's type is refused. On one line both are refused.
  for (const [name, terminator, column] of [["CRLF", "\r\n", 1], ["CR", "\r", 1], ["U+2028", "\u2028", 1],
    ["U+2029", "\u2029", 1], ["a block comment holding a line feed", " /*\n*/ ", 4]] as const) {
    const res = runLoaderJson(`let x = 1\nclass Foo {}\nlet a: Foo${terminator}{ x++ }\nconsole.log(x)\n`, ["--compat-asi"]);
    if (res.exitCode !== 0 || res.json.ok !== true || !JSON.stringify(res.json.output).includes("2"))
      throw new Error(`a block after an annotation and a ${name} under ASI should run, got exit ${res.exitCode} ` +
        `${JSON.stringify(res.json.error ?? res.json.output)}`);
    assertSyntaxError(`let n = 0\nclass Foo {}\nclass C { p: Foo${terminator}(n = 5); }\nconsole.log(n)\n`,
      `a parenthesized assignment after a class field's type and a ${name} under ASI`, ["--compat-asi"],
      { messageIncludes: 'Unexpected "(" after the type "Foo"', line: 4, column });
  }

  // Under ASI the '.' of a qualified type name continues it across a line
  // break (tests/language/asi/type-annotations.js), but only after a name or
  // an import type: after any other type a '.' on the next line starts nothing.
  // `null`, `true`, `false`, `void` and `this` are such types unless they name
  // a member or the entity of a type query.
  const dotAfterCompleteType = [
    {
      desc: "'.' on the line after an asserted array type",
      source: "class Foo {}\nconst v = 3 as Foo[]\n  .length\nconsole.log(v)\n",
    },
    {
      desc: "'.' on the line after an asserted parenthesized type",
      source: "class Foo {}\nconst v = 3 as (Foo)\n  .x\nconsole.log(v)\n",
    },
    {
      desc: "'.' on the line after an annotation's array type",
      source: "let v: string[]\n  .x\nconsole.log(v)\n",
    },
    {
      desc: "'.' on the line after a type declaration's parenthesized type",
      source: "class Foo {}\ntype U = (Foo)\n  .x\nconsole.log(1)\n",
    },
    {
      desc: "'.' on the line after a parenthesized type that follows an import type",
      source: "class Foo {}\ntype U = import(\"m\") | (Foo)\n  .x\nconsole.log(1)\n",
    },
    {
      desc: "'.' on the line after an asserted null type",
      source: "const v = 3 as null\n  .toString()\nconsole.log(v)\n",
    },
    {
      desc: "'.' on the line after an annotation's true type",
      source: "let v: true\n  .x = 1\nconsole.log(v)\n",
    },
    {
      desc: "'.' on the line after an annotation's void type",
      source: "let v: void\n  .x = 1\nconsole.log(v)\n",
    },
    {
      desc: "'.' on the line after an annotation's this type",
      source: "class C {\n  m() {\n    let v: this\n      .x = 1\n    return v\n  }\n}\nconsole.log(new C().m())\n",
    },
    {
      desc: "'.' on the line after a type declaration's null type",
      source: "type U = null\n  .x\nconsole.log(1)\n",
    },
  ] as const;

  for (const { desc, source } of dotAfterCompleteType)
    assertSyntaxError(source, desc, ["--compat-asi"], { messageIncludes: "Expected expression" });

  // After a name the '.' does continue the type, so a call on that line is
  // code after a complete type and is reported as one ("Code After a Complete
  // Type" in docs/type-annotations.md): it is not erased with the type.
  assertSyntaxError(
    "const list = [1, 2];\nconst v = list as any\n  .map((n) => n * 2);\nconsole.log(v);\n",
    "a call on the line after an asserted type's name", ["--compat-asi"],
    { messageIncludes: 'Unexpected "(" after the type "map"', line: 3 });

  assertSyntaxError(
    "const is = { keyof: () => 1 };\nconst v = 5 as typeof is\n  .keyof();\nconsole.log(v);\n",
    "a call on the line after an asserted type query of is with an operator-named member",
    ["--compat-asi"],
    { messageIncludes: 'Unexpected "(" after the type "keyof"', line: 3, column: 9 });

  // assertSyntaxError feeds the source over stdin, which the
  // pipeline names `<stdin>`; the accepted forms below are written to a `.ts`
  // file. Those are different parser paths — JSX preprocessing is skipped only
  // for TypeScript extensions — so the rejections are repeated as real `.ts`
  // files rather than being asserted on one path and trusted on the other.
  {
    const malformedTypeScriptOnly: ReadonlyArray<{
      desc: string;
      source: string;
      messageIncludes: string;
      line: number;
      column: number;
      args?: readonly string[];
    }> = [
      {
        desc: "out followed by a name on the next line in a type parameter list",
        source: "let f: <out\n  T>(x: T) => T = (x) => x;\nconsole.log(f(1));\n",
        messageIncludes: 'Unexpected "T" after the type "out"',
        line: 2,
        column: 3,
      },
      {
        desc: "out followed by a name inside a type parameter constraint",
        source: "let f: <T extends out U>(x: T) => T = (x) => x;\nconsole.log(f(1));\n",
        messageIncludes: 'Unexpected "U" after the type "out"',
        line: 1,
        column: 23,
      },
      {
        desc: "in followed by a name on the next line in a type parameter list",
        source: "let f: <in\n  T>(x: T) => T = (x) => x;\nconsole.log(f(1));\n",
        // A modifier only on the same line, so the reserved word is the
        // parameter's name, which it cannot be: TypeScript reports it there.
        messageIncludes: 'Expected a type parameter\'s name here, found "in"',
        line: 1,
        column: 9,
      },
      {
        desc: "const followed by a name on the next line in a type parameter list",
        source: "let f: <const\n  T>(x: T) => T = (x) => x;\nconsole.log(f(1));\n",
        // A modifier only on the same line, so the reserved word is the
        // parameter's name, which it cannot be: TypeScript reports it there.
        messageIncludes: 'Expected a type parameter\'s name here, found "const"',
        line: 1,
        column: 9,
      },
      {
        // TypeScript reads a constraint that starts with `in` as an
        // expression and reports it at the `in` (TS1109).
        desc: "in followed by a name inside a type parameter constraint",
        source: "let f: <T extends in U>(x: T) => T = (x) => x;\nconsole.log(f(1));\n",
        messageIncludes: 'Expected a type after "extends", found "in"',
        line: 1,
        column: 19,
      },
      {
        desc: "const followed by a name inside a type parameter constraint",
        source: "let f: <T extends const U>(x: T) => T = (x) => x;\nconsole.log(f(1));\n",
        messageIncludes: 'Unexpected "U" after the type "const"',
        line: 1,
        column: 25,
      },
    ];
    const tmp = mkdtemp("goccia-type-annotations-rejected-");
    try {
      for (const { desc, source, messageIncludes, line, column, args } of [...malformed, ...malformedTypeScriptOnly]) {
        const path = join(tmp, "malformed.ts");
        writeFileSync(path, source);
        assertSyntaxError("", `${desc} (.ts file)`, [...(args ?? []), path], {
          messageIncludes,
          line,
          column,
        });
      }
    } finally {
      clean(tmp);
    }
  }

  // The other half of the contract: the shapes that look adjacent but are real
  // type syntax must keep parsing. A false rejection here fails a program that
  // runs correctly, which is worse than the silence being fixed.
  const accepted = [
    'const a: string = "x";',
    "const b: string | number = 1;",
    "const c: Array<Map<string, number>> = [];",
    "const d = <T,>(v: T): T => v;",
    'const e: keyof { a: 1 } = "a";',
    "const g: readonly string[] = [];",
    'const h = (x: unknown): x is string => typeof x === "string";',
    'const i: { a: string; b: number } = { a: "1", b: 2 };',
    "const j: (a: string, b: number) => void = () => {};",
    "const k: -1 | 1 = 1;",
    "type M = A extends B ? C : D;",
    "const n: unique symbol | null = null;",
    "const o: [first: string, second: number] = [\"a\", 1];",
    "const p: typeof globalThis | undefined = undefined;",
    // The speculative probes run the annotation collector over source whose
    // shape is not decided yet and back out of it. The arrow-return-type probe
    // reaches this ternary, collects `d << 2` as a would-be return type, and
    // rewinds; validating there rejected valid JavaScript, which is how a
    // minified bundle in the Web Tooling suite stopped parsing.
    "const f = (c, a, b, d) => (c ? (a, b) : d << 2);",
    "const q = (x) => (x ? (1, 2) : 3 >> 4);",
    "const r = (x) => (x ? (1, 2) : 3 >>> 4);",
    // A '>' closes a type argument list whatever follows it. The lexer reads
    // '>=', '>>=' and '>=' '>' here, and the collectors split the '>' off.
    "const s: Array<number>=[];",
    "const t: Map<string, Array<number>>=new Map();",
    "const u = (a: number): Array<number>=>[a];",
    // The same probe as above reaches '>=' with a '<' before it, splits it,
    // and has to put it back when it rewinds.
    "const v = (c, a, b, d) => (c ? (a) : b < d >= a);",
  ] as const;

  {
    const tmp = mkdtemp("goccia-type-annotations-");
    try {
      for (const source of accepted) {
        const path = join(tmp, "accepted.ts");
        writeFileSync(path, `${source}\n`);
        const res = await $`${RUNNER} ${path} 2>&1`.quiet().nothrow();
        if (res.exitCode !== 0)
          throw new Error(
            `Valid type syntax must still parse: ${source}\n  got: ${res.text()}`,
          );
      }
      // Deeply nested method return-type predicates (including abstract
      // constructor types and `as`-named predicate types) must validate in
      // linear time. With `IsReturnTypeStart` scanning back to the matching '('
      // again, the quadratic parse fixed in #2774, each shape at 16,000 levels
      // took 23 s or more to compile on x86_64 Linux. goccia:ast's `parse`
      // reads the same types with the same parser (the type syntax check that
      // calls IsReturnTypeStart), so the check times one read of 4,000 levels
      // of each shape against eight of 500 in one process
      // (scripts/test-cli/growth.ts). On the macOS Intel runner a linear read
      // took at most 2.65 times as long in 700 checks of these shapes, 628 of
      // them beside the CLI checks and 72 alone, and that regression at least
      // 6.7 times as long (6.85 on an arm64 Mac), so the bound is 4. It fails
      // on growth near the square of the size, not on a parse that is slower in
      // proportion to its size or grows as n^1.6, and it times the parse, not
      // the compile after it. The compile profiler has no counter for the
      // return-type scan, so no count can stand in for the time here, as
      // verifyArrowProbeBound's does in test-cli-profiling.ts. A fixed bound on
      // one run's `compile_ns` was not seen failing; #3168 asks for the same
      // treatment as the goccia:ast check below, whose fixed bound did. Each
      // shape then runs as a file at full depth, with its compile time printed;
      // the wall-clock timeout only guards against a hang.
      const NESTED_PREDICATE_HANG_TIMEOUT_MS = 60_000;
      const nestedPredicateShapes = [
        { name: "optional method predicate ending in abstract new", open: "{ m?(a: ", close: "): a is abstract new () => 0 }", depth: 16_000 },
        { name: "method predicate ending in abstract new", open: "{ m(a: ", close: "): a is abstract new () => 0 }", depth: 16_000 },
        { name: "keyof predicate ending in abstract new", open: "{ m(keyof: ", close: "): keyof is abstract new () => 0 }", depth: 16_000 },
        { name: "method predicate ending in as", open: "{ m(a: ", close: "): a is as }", depth: 20_000 },
      ];
      for (const { name, open, close, depth } of nestedPredicateShapes) {
        const shape = { before: "let x: ", open, inner: "number", close, after: " = null as any;\nconsole.log(x);\n" };
        expectGrowsLinearly(`deeply nested return-type predicates (${name})`, tmp,
          parseWork(shape, { fileName: "t.ts" }), 500, { bound: 4, timeout: 180_000 });
        const nestedPredicatesPath = join(tmp, "nested-predicates.ts");
        writeFileSync(nestedPredicatesPath,
          shape.before + open.repeat(depth) + shape.inner + close.repeat(depth) + shape.after);
        const nestedRes = runLoaderJson("", [nestedPredicatesPath], { timeout: NESTED_PREDICATE_HANG_TIMEOUT_MS });
        if (nestedRes.exitCode !== 0 || nestedRes.json.ok !== true)
          throw new Error(`deeply nested return-type predicates (${name}) must parse, got ${JSON.stringify(nestedRes.json.error)}`);
        if (normalizeLineEndings(nestedRes.json.output) !== "null\n")
          throw new Error(`deeply nested return-type predicates (${name}) output mismatch: ${JSON.stringify(nestedRes.json.output)}`);
        const compileMs = Number(nestedRes.json.timing?.compile_ns) / 1e6;
        if (!Number.isFinite(compileMs))
          throw new Error(`deeply nested return-type predicates (${name}): the report has no timing.compile_ns, got ${JSON.stringify(nestedRes.json.timing)}`);
        console.log(`  deeply nested return-type predicates (${name}), ${depth} levels as a file: ` +
          `compile took ${compileMs.toFixed(0)} ms`);
      }
    } finally {
      clean(tmp);
    }
  }
}

// -- Definite assignment assertion rules ----------------------------------------

console.log("Definite assignment assertion rules...");
{
  // TypeScript's three rules for `!` on a variable declaration. These are parse
  // errors, so they cannot be asserted from a JS test file — see
  // tests/language/types-as-comments/definite-assignment.js for the accepted
  // forms.
  const cases = [
    {
      desc: "definite assignment without a type annotation",
      source: "let x!;\n",
      messageIncludes: "must also have type annotations",
    },
    {
      desc: "definite assignment with an initializer",
      source: "let x!: number = 1;\n",
      messageIncludes: "cannot also have definite assignment assertions",
    },
    {
      desc: "definite assignment on a const declaration",
      source: "const x!: number;\n",
      messageIncludes: "not permitted on a const declaration",
    },
    {
      desc: "definite assignment without an annotation on var",
      source: "var x!;\n",
      messageIncludes: "must also have type annotations",
      args: ["--compat-var"],
    },
    {
      desc: "definite assignment with an initializer on var",
      source: "var x!: number = 1;\n",
      messageIncludes: "cannot also have definite assignment assertions",
      args: ["--compat-var"],
    },
    {
      // The colon is consumed but there is no type after it, so the empty
      // annotation is reported before the definite-assignment rule is reached.
      // tsc reports the same source as "Type expected." for the same reason.
      desc: "definite assignment with an empty annotation",
      source: "let x!:;\n",
      messageIncludes: "Expected a type annotation",
    },
    {
      desc: "definite assignment with an empty annotation on var",
      source: "var x!:;\n",
      messageIncludes: "Expected a type annotation",
      args: ["--compat-var"],
    },
  ] as const;

  for (const { desc, source, messageIncludes, args } of cases)
    assertSyntaxError(source, desc, [...(args ?? [])], { messageIncludes });

  // The '!' is a restricted production: on the next line it starts a new
  // expression statement rather than being absorbed as an assertion.
  const asiSource = [
    "let x",
    "!(() => { console.log('ran'); })()",
    "console.log(typeof x)",
    "",
  ].join("\n");
  const label = "leading-! after ASI";
  const res = runLoaderJson(asiSource, ["--compat-asi"]);
  if (res.exitCode !== 0)
    throw new Error(`${label}: should parse, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
  if (normalizeLineEndings(res.json.output) !== "ran\nundefined\n")
    throw new Error(`${label}: expected "ran\\nundefined", got ${JSON.stringify(res.json.output)}`);
}

// -- Class member modifiers, declare fields and a field's `!` -------------------

console.log("Class member modifiers, declare fields and a field's definite assignment...");
{
  // What stays a SyntaxError among the class members TypeScript reads
  // (docs/type-annotations.md, Class Members): TypeScript's checker refuses
  // each, and accepting it would drop code or misread the source. The forms
  // that run are in tests/language/types-as-comments/ and tests/language/asi/.
  const ASI = ["--compat-asi"];
  const MEMBER = 'Expected "(" for method, "=" for property assignment, or ";" for property declaration';
  const DECLARE_KIND = '"declare" can only be used on a field without a private name';
  const cases: [string, string, string[], string, number, number][] = [
    // A field's `!` (#2768): TypeScript's TS1263, TS1264 and TS1255.
    ["definite assignment on a field with an initializer", "class C { x! = 1; }\n", [],
      "Declarations with initializers cannot also have definite assignment assertions", 1, 14],
    ["definite assignment on a typed field with an initializer", "class C { x!: number = 1; }\n", [],
      "Declarations with initializers cannot also have definite assignment assertions", 1, 22],
    ["definite assignment on a field without a type", "class C { x!; }\n", [],
      "Declarations with definite assignment assertions must also have type annotations", 1, 12],
    ["definite assignment on a field without a type before the closing brace", "class C { x! }\n", [],
      "Declarations with definite assignment assertions must also have type annotations", 1, 12],
    ["definite assignment on a static field", "class C { static x!: number; }\n", [],
      "A definite assignment assertion is not permitted on a static, abstract or \"declare\" field", 1, 19],
    ["definite assignment on an abstract field", "abstract class C { abstract x!: number; }\n", [],
      "A definite assignment assertion is not permitted on a static, abstract or \"declare\" field", 1, 30],
    ["definite assignment on a declare field", "class C { declare x!: number; }\n", [],
      "A definite assignment assertion is not permitted on a static, abstract or \"declare\" field", 1, 20],
    ["a `!` after a method's name", "class C { m!() {} }\n", [], MEMBER, 1, 12],
    ["a `!` after a generic method's name", "class C { m!<T>() {} }\n", [], MEMBER, 1, 12],
    ["a `!` after an optional field's `?`", "class C { x?!: number; }\n", [], MEMBER, 1, 13],
    ["a `!` after a getter's name", "class C { get x!() { return 1; } }\n", [], 'Expected "(" after getter name', 1, 16],
    // No accessor takes a `?` (#3567): TypeScript refuses each at the `?`
    // (TS1005); a field or method named get or set keeps its `?`.
    ["a `?` after a getter's name", "class C { get x?() { return 1; } }\n", [], 'Expected "(" after getter name', 1, 16],
    ["a `?` after a setter's name", "class C { set x?(v) {} }\n", [], 'Expected "(" after setter name', 1, 16],
    ["a `?` after a static private getter's name", "class C { static get #x?() { return 3; } }\n", [], 'Expected "(" after getter name', 1, 24],
    ["a `?` after a computed getter's name", "class C { get [1]?() { return 1; } }\n", [], 'Expected "(" after getter name', 1, 18],
    ["a `?` after a static computed setter's name", "class C { static set [1]?(v) {} }\n", [], 'Expected "(" after setter name', 1, 25],
    ["a `?` after a getter's name under ASI", "class C { get x?() { return 1; } }\n", ASI, 'Expected "(" after getter name', 1, 16],
    ["a `!` on the line after a field's name", "class C {\nx\n!: number;\n}\n", [], MEMBER, 3, 1],
    ["a `!` on the line after a field's name under ASI", "class C {\nx\n!: number;\n}\n", ASI,
      "Expected method or property name", 3, 1],

    // A typed field's end (#2732): the message points at the field.
    ["two typed fields with no semicolon between them", "class C { x: number y: string }\n", [],
      'Unexpected "y" after the type "number"', 1, 21],
    ["two typed fields on two lines without ASI", "class C { x: number\ny: string }\n", [],
      'Unexpected "y" after the type "number"', 2, 1],
    // Under ASI a line break after a field's type ends the field, before a
    // `(` too: the next line is no method of the field's name, and a field's
    // type takes no call (ADR 0344). The `<` forms are with the `.ts` cases
    // below, as a `<` that starts a line is JSX here.
    ["parameters on the line after a typed field under ASI", "class C { x: number\n(a) { return a; } }\n", ASI,
      'Unexpected "(" after the type "number"', 2, 1],
    // TypeScript reads a conditional type's `extends` only on the line of the
    // type before it, and refuses a conditional type without `?` or `:`.
    ["a method named extends on the line after a typed field without ASI", "class C {\nx: string\nextends(a) { return a; }\n}\n", [],
      'Unexpected "extends" after the type "string"', 3, 1],
    // Nor does it continue a type with `as`, `in`, `instanceof`, `satisfies`
    // or `is` on the next line: each starts the next member, which a missing
    // ';' would erase with the type.
    ["a method named as on the line after a typed field without ASI", "class C { x: number\nas() { return 1; } }\n", [],
      'Unexpected "as" after the type "number"', 2, 1],
    ["a field named in on the line after a typed field without ASI", "class C { x: number\nin = 5 }\n", [],
      'Unexpected "in" after the type "number"', 2, 1],
    ["a method named instanceof as the last member after a typed field without ASI", "class C { x: number\ninstanceof(a) { return a; } }\n", [],
      'Unexpected "instanceof" after the type "number"', 2, 1],
    ["a method named satisfies on the line after a typed field without ASI", "class C { x: number\nsatisfies() { return 1; } }\n", [],
      'Unexpected "satisfies" after the type "number"', 2, 1],
    ["a field named is as the last member after a typed field without ASI", "class C { x: number\nis }\n", [],
      'Unexpected "is" after the type "number"', 2, 1],
    // In a JavaScript file the class body's `}` does not end a field's type,
    // as test262 requires of a script (staging/sm/syntax/class-error.js);
    // a TypeScript file's cases are below.
    ["a typed field before the closing brace in a JavaScript file", "class X { x: 1 }\n", [],
      'Unexpected "}" in type syntax', 1, 16],
    ["a field typed with a name before the closing brace in a JavaScript file", "class C { x: number }\n", [],
      'Unexpected "}" in type syntax', 1, 21],
    ["a conditional type without its ? at a class field's end in a JavaScript file", "class C { x: number extends {} }\n", [],
      'Unexpected "}" in type syntax', 1, 32],
    ["a conditional type without its ? at a variable's end", "let v: number extends string;\n", [],
      'Expected "?" after a conditional type\'s extends clause, found ";"', 1, 29],
    // `static` or a decorator after a typed field starts the next member,
    // which a missing ';' would erase with the type.
    ["a static block on the line after a typed field without ASI", "const log = [];\nclass C { x: number\nstatic { log.push(1); }\n}\n", [],
      'Unexpected "static" after the type "number"', 3, 1],
    ["a static field on the line after a typed field without ASI", "class C { x: number\nstatic y = 1\n}\n", [],
      'Unexpected "static" after the type "number"', 2, 1],
    ["static after a typed field on its line", "class C { x: number static y = 1 }\n", [],
      'Unexpected "static" after the type "number"', 1, 21],
    ["static after a variable's type", "let x: number static = 1;\n", [],
      'Unexpected "static" after the type "number"', 1, 15],
    ["a decorator after a typed field under ASI", "const dec = (v) => v;\nclass C { x: number @dec\nm() {} }\n", ASI,
      'Unexpected "@" after the type "number"', 2, 21],
    ["a decorator after a variable's type under ASI", "const dec = (v) => v;\nlet y: number @dec\nclass D {}\n", ASI,
      'Unexpected "@" after the type "number"', 2, 15],
    // A line break ends a type before a '[', as in TypeScript, which reads
    // `T[]` and `T[K]` only on one line; the missing ';' would erase the next
    // member as an indexed access type.
    ["a computed field on the line after a typed field without ASI", "class C { x: string\n[Symbol.iterator] = 1;\n}\n", [],
      'Unexpected "[" after the type "string"', 2, 1],
    ["a computed field on the line after an object type without ASI", "const k = \"q\";\nclass C { x: { q: number }\n[k]: number = 3; }\n", [],
      'Unexpected "[" after a type', 3, 1],
    ["an array type's [] on the line after its element type under ASI", "let x: Array<string\n[]> = [];\n", ASI,
      'Unexpected "[" after the type "string"', 2, 1],

    // `declare` (#2727): what TypeScript's output for it would drop, and the
    // members TypeScript's checker refuses it on (TS1031, TS1243, TS18019).
    ["a declare field with an initializer", "class C { declare x = 1; }\n", [],
      'A "declare" field cannot have an initializer', 1, 21],
    ["a declare typed field with an initializer", "class C { declare x: number = 1; }\n", [],
      'A "declare" field cannot have an initializer', 1, 29],
    ["a decorated declare field", "const dec = (v) => v;\nclass C { @dec declare x: number; }\n", [],
      'Decorators cannot be applied to a "declare" field', 2, 11],
    ["a declare field with a called computed name", 'const f = () => "k";\nclass C { declare [f()]: number; }\n', [],
      'The computed name of a "declare" field must be a literal or a dotted name', 2, 19],
    ["a declare field with a computed element access name", 'const o = { k: "k" };\nclass C { declare [o["k"]]: number; }\n', [],
      'The computed name of a "declare" field must be a literal or a dotted name', 2, 19],
    ["a declare private field", "class C { declare #x: number; }\n", [], DECLARE_KIND, 1, 11],
    ["a declare method signature", "class C { declare m(): void; }\n", [], DECLARE_KIND, 1, 11],
    ["a declare method", "class C { declare m() {} }\n", [], DECLARE_KIND, 1, 11],
    ["a declare generic method", "class C { declare m<T>() {} }\n", [], DECLARE_KIND, 1, 11],
    ["a declare getter", "class C { declare get g() { return 1; } }\n", [], DECLARE_KIND, 1, 11],
    ["a declare setter", "class C { declare set s(v) {} }\n", [], DECLARE_KIND, 1, 11],
    ["a declare accessor field", "class C { declare accessor a: number; }\n", [], DECLARE_KIND, 1, 11],
    ["a declare async method", "class C { declare async m() {} }\n", [], DECLARE_KIND, 1, 11],
    ["a declare generator method", "class C { declare *g() {} }\n", [], DECLARE_KIND, 1, 11],
    ["a static declare method", "class C { static declare m() {} }\n", [], DECLARE_KIND, 1, 18],
    ["two declare fields with no semicolon between them", "class C { declare x: number y: string }\n", [],
      'Unexpected "y" after the type "number"', 1, 29],
    ["two untyped declare fields with no semicolon between them", "class C { declare x y = 1 }\n", [],
      'Expected ";" after a "declare" field', 1, 21],
    // A declare field defines nothing, but its name keeps a field's early errors.
    ["a declare field named constructor", "class C { declare constructor: Function; }\n", [],
      "Classes may not have a field named 'constructor'", 1, 19],
    ["a static declare field named prototype", "class C { static declare prototype: any; }\n", [],
      "Classes may not have a static property named 'prototype'", 1, 26],

    // Modifier orders (#2770): `async` and `accessor` stay next to the name,
    // and a second `static` is a name.
    ["async before static", "class C { async static m() {} }\n", [], 'Expected "(" after a method name', 1, 24],
    ["async before a TypeScript modifier", "class C { async public m() {} }\n", [], 'Expected "(" after a method name', 1, 24],
    ["static twice before a name", "class C { static static x = 1; }\n", [], MEMBER, 1, 25],
    ["static twice around a TypeScript modifier", "class C { static public static x = 1; }\n", [], MEMBER, 1, 32],
    ["declare on a line of its own without ASI", "class C {\ndeclare\nx: number;\n}\n", [], MEMBER, 3, 1],
    ["a TypeScript modifier on a line of its own without ASI", "class C {\npublic\nx = 1;\n}\n", [], MEMBER, 3, 1],
    ["readonly on a line of its own before static without ASI", "class C {\nreadonly\nstatic x = 1;\n}\n", [], MEMBER, 3, 1],

    // A line break before a decorator after `get` (#2728) ends nothing without ASI.
    ["get on a line of its own before a decorated member without ASI",
      "const dec = (v) => v;\nclass C {\nget\n@dec\nx = 1;\n}\n", [], 'Expected property name after "get"', 4, 1],

    // `#get` and `#set` are names (#2744): no second name follows them.
    // `#get x() {}` and `#set #x(v) {}` are in the private names section.
    ["a static private name #get followed by a second name", "class C { static #get x() { return 7; } }\n", [], MEMBER, 1, 23],
    ["a private name #set followed by a second name", "class C { #set x(v) {} }\n", [], MEMBER, 1, 16],
    ["a static private name #set followed by a second name", "class C { static #set x(v) {} }\n", [], MEMBER, 1, 23],
  ];
  for (const [desc, source, flags, messageIncludes, line, column] of cases)
    assertSyntaxError(source, desc, flags, { messageIncludes, line, column });

  // In a TypeScript file `static` after `accessor`, across a line break too,
  // and `get` or `set` after it are read as TypeScript reads them, and
  // refused as its checker refuses them (TS1029, TS1275). A JavaScript file
  // reads each as the field's name.
  const STATIC_FIRST = '"static" must come before "accessor"';
  const FIELD_ONLY = '"accessor" can only be used on a field';
  const tsCases: ReadonlyArray<readonly [string, string, readonly string[], string, number, number]> = [
    ["accessor before static", "class C { accessor static x = 1; }\n", [], STATIC_FIRST, 1, 20],
    ["accessor before static on its own line under ASI", "class C { accessor static\nx = 1 }\n", ASI, STATIC_FIRST, 1, 20],
    ["accessor before get", "class C { accessor get x() { return 1; } }\n", [], FIELD_ONLY, 1, 20],
    ["accessor before set on its own line under ASI", "class C { accessor set\nx(v) {} }\n", ASI, FIELD_ONLY, 1, 20],
    // An accessor's `?` (#3567), in a TypeScript file too, and on an
    // abstract accessor's signature.
    ["a `?` after a getter's name (.ts)", "class C { get x?() { return 1; } }\n", [], 'Expected "(" after getter name', 1, 16],
    ["a `?` after a setter's name under ASI (.ts)", "class C { set x?(v) {} }\n", ASI, 'Expected "(" after setter name', 1, 16],
    ["a `?` after a static private getter's name (.ts)", "class C { static get #x?() { return 3; } }\n", [], 'Expected "(" after getter name', 1, 24],
    ["a `?` after an abstract getter's name (.ts)", "abstract class C { abstract get x?(): number }\n", [], 'Expected "(" after getter name', 1, 34],
    // The class body's `}` ends a field's type in a TypeScript file, so a
    // conditional type without its `?` or `:` is refused there (#2732).
    ["a conditional type without its ? at a class field's end", "class C { x: number extends {} }\n", [],
      'Expected "?" after a conditional type\'s extends clause, found "}"', 1, 32],
    ["a conditional type without its : at a class field's end", "class C { x: number extends {} ? 1 }\n", [],
      'Expected ":" after a conditional type\'s true branch, found "}"', 1, 36],
    // Guards: `main` refuses these too. Under ASI a line break after a
    // field's type ends the field before a `<`: the next line is no generic
    // method of the field's name.
    ["type parameters on the line after a typed field under ASI", "class C { x: number\n<T>(a: T) { return a; } }\n", ASI,
      "Expected method or property name", 2, 1],
    ["type parameters on the line after an abstract typed field under ASI", "abstract class C { abstract x: number\n<T>() {} }\n", ASI,
      "Expected method or property name", 2, 1],
  ];
  const tmp = mkdtemp("goccia-accessor-order-");
  try {
    for (const [desc, source, flags, messageIncludes, line, column] of tsCases) {
      const path = join(tmp, "case.ts");
      writeFileSync(path, source);
      assertSyntaxError("", desc, [...flags, path], { messageIncludes, line, column });
    }

    // Each suggestion these refusals give, once, from the runner's text output.
    const suggestions: ReadonlyArray<readonly [string, string, readonly string[], string]> = [
      ["two typed fields on two lines", "class C { x: number\ny: string }\n", [],
        "The type ends here: add a ';' before the member, declaration or statement that follows it"],
      ["definite assignment on a static field", "class C { static x!: number; }\n", [],
        "Remove the '!' \u2014 only an instance field that is neither abstract nor declare can carry it (e.g., x!: number)"],
      ["a declare method", "class C { declare m() {} }\n", [],
        "Use 'declare' only on a field (e.g., declare x: number;); remove it from methods, accessors and private names"],
      ["a declare field with an initializer", "class C { declare x = 1; }\n", [],
        "Remove the initializer, or the 'declare': a declare field defines nothing, so its value would never be set"],
      ["a decorated declare field", "const dec = (v) => v;\nclass C { @dec declare x: number; }\n", [],
        "Remove the decorators, or the 'declare': a declare field defines nothing for them to decorate"],
      ["a declare field with a called computed name", 'const f = () => "k";\nclass C { declare [f()]: number; }\n', [],
        "Name a declare field with a literal or a dotted name (e.g., declare [Symbol.iterator]: () => Iterator<T>): its name is never evaluated"],
      ["accessor before static", "class C { accessor static x = 1; }\n", [],
        "Write 'static' before 'accessor': static accessor x = 1"],
      ["accessor before get", "class C { accessor get x() { return 1; } }\n", [],
        "Remove 'accessor': a getter or setter is an accessor already"],
    ];
    for (const [desc, source, flags, hint] of suggestions) {
      const path = join(tmp, "case.ts");
      writeFileSync(path, source);
      const run = spawnSync([RUNNER, ...flags, path], { stdout: "pipe", stderr: "pipe" });
      const out = normalizeLineEndings(run.stdout.toString() + run.stderr.toString());
      if (run.exitCode === 0 || !out.includes(`Suggestion: ${hint}`))
        throw new Error(`${desc} should suggest "${hint}", got: ${out}`);
    }
  } finally {
    clean(tmp);
  }
}

// -- Type alias skipping across line breaks under ASI ---------------------------

console.log("Type alias skipping under ASI...");
{
  // A skipped `type` alias may wrap its type argument list across lines. The
  // skipper does not depth-count '<' / '>', so it relies on the line break
  // never being a legal ASI point: it follows a '<' or ',', or precedes a '>'.
  const source = [
    "type Handler = Map<",
    "  string,",
    "  number",
    ">;",
    "const after = 2",
    "console.log(after)",
    "",
  ].join("\n");

  {
    const label = "multi-line type alias";
    const res = runLoaderJson(source, ["--compat-asi"]);
    if (res.exitCode !== 0)
      throw new Error(`${label}: should parse, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
    if (normalizeLineEndings(res.json.output) !== "2\n")
      throw new Error(`${label}: expected "2", got ${JSON.stringify(res.json.output)}`);
  }

  // The complementary guarantee: a relational expression in a skipped statement
  // still ends at its own line break instead of swallowing what follows.
  const relationalSource = [
    "var skipped = 1 < 2",
    "const after = 3",
    "console.log(after)",
    "",
  ].join("\n");

  {
    const label = "relational in skipped var";
    const res = runLoaderJson(relationalSource, [
      "--warning-unsupported-features",
      "--compat-asi",
    ]);
    if (res.exitCode !== 0)
      throw new Error(`${label}: should recover, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
    if (normalizeLineEndings(res.json.output) !== "3\n")
      throw new Error(`${label}: expected "3", got ${JSON.stringify(res.json.output)}`);
  }
}

// -- A type alias whose '=' starts the next line under ASI (#3051) ---------------

console.log("A type alias whose '=' starts the next line under ASI...");
{
  // Under ASI a type alias continues at an '=' that starts the line after its
  // head: its name, or its name and its type parameter list. TypeScript's
  // alias takes the '=' there, so it is not a token the grammar refuses and no
  // semicolon is inserted before it (ES2026 §12.10.1). An '=' that starts a
  // line after a complete type is the SyntaxError it was. After a head that
  // is anything else the alias has no '=' of its own, and it is reported where
  // its head goes wrong (#3071). More forms that run are in
  // tests/language/asi/type-alias-leading-equals.ts.
  const accepted = [
    {
      desc: "an alias whose = starts the next line",
      source: 'type T\n= number\nconsole.log("after alias");\n',
    },
    {
      desc: "an alias with type parameters whose = starts the next line",
      source: 'type Box<T>\n= T[]\nconsole.log("after alias");\n',
    },
  ];
  const rejected = [
    {
      desc: "a second = on the line after a continued alias",
      source: "type T\n= number\n= 5\n",
      line: 3,
    },
    {
      desc: "a second = after a continued alias with type parameters",
      source: "type Box<T>\n= T[]\n= 5\n",
      line: 3,
    },
    {
      desc: "an = on the line after a complete alias",
      source: "type T = number\n= 5\n",
      line: 2,
    },
    {
      desc: "an = on the line after an exported specifier list",
      source: "type A = number;\nexport type { A }\n= 5\n",
      line: 3,
    },
  ];
  // A head the '=' does not continue: what the head lacks is reported on its
  // own line, as it is with the '=' on the head's line (the next section).
  // An '=' that starts a line inside the type parameter list is a default's,
  // and the list goes on (the section after the next).
  const noAssign = 'Expected "=" after type alias name';
  const brokenHead = [
    {
      desc: "an = on the line after type parameters that close before they open",
      source: "type T><<U>\n= number\n",
      message: noAssign,
      column: 7,
    },
  ];
  // Before a line break `declare type` and `export type` have named no alias,
  // so an '=' on the next line continues nothing. Which token the error names
  // is the subject of #3050, so only its kind is checked here.
  const unnamed = [
    { desc: "declare type before a line break and an =", source: "declare type\n= number\n" },
    { desc: "export type before a line break and an =", source: "export type\n= number\n" },
  ];

  const tmp = mkdtemp("goccia-alias-leading-equals-");
  try {
    for (const { desc, source } of accepted)
      for (const { where, stdin, args } of sourceInputs(tmp, source)) {
        const label = `${desc} (${where})`;
        const res = runLoaderJson(stdin, ["--compat-asi", ...args]);
        if (res.exitCode !== 0 || res.json.ok !== true)
          throw new Error(`${label}: should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
        if (normalizeLineEndings(res.json.output) !== "after alias\n")
          throw new Error(`${label}: expected "after alias", got ${JSON.stringify(res.json.output)}`);
      }

    for (const { desc, source, line } of rejected)
      for (const { where, stdin, args } of sourceInputs(tmp, source))
        assertSyntaxError(stdin, `${desc} (${where})`, ["--compat-asi", ...args],
          { messageIncludes: "Expected expression", line, column: 1 });

    for (const { desc, source, message, column } of brokenHead)
      for (const { where, stdin, args } of sourceInputs(tmp, source))
        assertSyntaxError(stdin, `${desc} (${where})`, ["--compat-asi", ...args],
          { message, line: 1, column });

    for (const { desc, source } of unnamed)
      for (const { where, stdin, args } of sourceInputs(tmp, source))
        assertSyntaxError(stdin, `${desc} (${where})`, ["--compat-asi", ...args]);
  } finally {
    clean(tmp);
  }
}

// -- A type alias with no '=' or no type (#3071) --------------------------------

console.log("A type alias with no '=' or no type...");
{
  // A type alias is skipped to its end, and the skip follows brackets and
  // line breaks only, so the alias is then asked for its shape: an '=' after
  // its name or its type parameter list, and a type after the '='. Without
  // either it is a SyntaxError at the token that stands where the '=' or the
  // type belongs, which is where TypeScript reports "'=' expected" and "Type
  // expected". It was erased in silence, with every statement up to the next
  // ';'. The aliases that are still erased are in
  // tests/language/types-as-comments/type-alias-shape.ts and
  // tests/language/asi/type-alias-shape.ts.
  const noAssign = 'Expected "=" after type alias name';
  const noListAssign = 'Expected "=" after type alias name or its type parameters';
  const noType = 'Expected a type after "="';
  const unclosedList = 'Unclosed "<" in type syntax';
  const rejected = [
    // A name and nothing.
    { desc: "a name, then ;", source: "type T;\n", message: noAssign, line: 1, column: 7 },
    { desc: "an exported name, then ;", source: "export type T;\n", message: noAssign, line: 1, column: 14 },
    { desc: "a name at the end of the source", source: "type T", message: noAssign, line: 1, column: 7 },
    { desc: "a name before the last line break", source: "type T\n", message: noAssign, line: 2, column: 1 },
    { desc: "an exported name before the last line break", source: "export type T\n", message: noAssign, line: 2, column: 1 },
    {
      desc: "a name, then a statement on the next line",
      source: 'type T\nconsole.log("ran");\n',
      message: noAssign,
      line: 2,
      column: 1,
    },
    {
      desc: "an exported name, then a statement on the next line",
      source: 'export type T\nconsole.log("ran");\n',
      message: noAssign,
      line: 2,
      column: 1,
    },
    { desc: "a name, then a call on the next line", source: "type T\nfoo();\n", message: noAssign, line: 2, column: 1 },
    // Type parameters and nothing.
    { desc: "type parameters, then ;", source: "type T<U>;\n", message: noListAssign, line: 1, column: 10 },
    { desc: "exported type parameters, then ;", source: "export type T<U>;\n", message: noListAssign, line: 1, column: 17 },
    {
      desc: "type parameters, then a statement on the next line",
      source: 'type T<U>\nconsole.log("ran");\n',
      message: noListAssign,
      line: 2,
      column: 1,
    },
    {
      desc: "type parameters that end with the closing of two lists, then ;",
      source: "type T<U extends Array<number>>;\n",
      message: noListAssign,
      line: 1,
      column: 32,
    },
    // An = and nothing.
    { desc: "an =, then ;", source: "type T = ;\n", message: noType, line: 1, column: 10 },
    { desc: "an exported =, then ;", source: "export type T = ;\n", message: noType, line: 1, column: 17 },
    { desc: "an = at the end of the source", source: "type T =", message: noType, line: 1, column: 9 },
    { desc: "an = before the last line break", source: "type T =\n", message: noType, line: 2, column: 1 },
    { desc: "an exported = before the last line break", source: "export type T =\n", message: noType, line: 2, column: 1 },
    { desc: "an =, then ; on the next line", source: "type T =\n;\n", message: noType, line: 2, column: 1 },
    { desc: "an = after type parameters, then ;", source: "type T<U> = ;\n", message: noType, line: 1, column: 13 },
    { desc: "a >= that closes the type parameters, then ;", source: "type T<U>=;\n", message: noType, line: 1, column: 11 },
    {
      desc: "a >>= that closes the type parameters, then ;",
      source: "type T<U extends Array<number>>=;\n",
      message: noType,
      line: 1,
      column: 33,
    },
    {
      desc: "a >>>= that closes the type parameters, then ;",
      source: "type T<U extends Array<Array<number>>>=;\n",
      message: noType,
      line: 1,
      column: 40,
    },
    { desc: "a >= that closes the type parameters before the last line break", source: "type T<U>=\n", message: noType, line: 2, column: 1 },
    { desc: "a >= that closes the type parameters, then ; on the next line", source: "type T<U>=\n;\n", message: noType, line: 2, column: 1 },
    { desc: "an = before the } of a block", source: "{ type T = }\n", message: noType, line: 1, column: 12 },
    // Something other than = after the name or the type parameters.
    { desc: "an object type after the name", source: "type T { a: 1 };\n", message: noAssign, line: 1, column: 8 },
    { desc: "an object type after an exported name", source: "export type T { a: 1 };\n", message: noAssign, line: 1, column: 15 },
    { desc: "a type after the name", source: "type T number;\n", message: noAssign, line: 1, column: 8 },
    { desc: "a type after an exported name", source: "export type T number;\n", message: noAssign, line: 1, column: 15 },
    { desc: "a : after the name", source: "type T: number;\n", message: noAssign, line: 1, column: 7 },
    { desc: "an == after the name", source: "type T == number;\n", message: noAssign, line: 1, column: 8 },
    { desc: "an => after the name", source: "type T => number;\n", message: noAssign, line: 1, column: 8 },
    { desc: "a . after the name", source: "type T.U = number;\n", message: noAssign, line: 1, column: 7 },
    { desc: "an extends clause after the name", source: "type T extends U = number;\n", message: noAssign, line: 1, column: 8 },
    { desc: "a second word after the name", source: "type A B = number;\n", message: noAssign, line: 1, column: 8 },
    { desc: "a << after the name", source: "type T<<U> = U;\n", message: noAssign, line: 1, column: 7 },
    { desc: "an object type after the type parameters", source: "type T<U> { a: U };\n", message: noListAssign, line: 1, column: 11 },
    { desc: "a type after the type parameters", source: "type T<U> number;\n", message: noListAssign, line: 1, column: 11 },
    // `satisfies` after `type` on its line is the alias's name, as TypeScript
    // reads it, so this line asserts nothing about a variable named `type`.
    {
      desc: "a variable named type before satisfies and a type",
      source: "let type = 1;\ntype satisfies number;\n",
      message: noAssign,
      line: 2,
      column: 16,
    },
    // After `declare`, alone and after `export`.
    { desc: "a declared name, then ;", source: "declare type T;\n", message: noAssign, line: 1, column: 15 },
    { desc: "an exported declared name, then ;", source: "export declare type T;\n", message: noAssign, line: 1, column: 22 },
    {
      desc: "a declared name, then a statement on the next line",
      source: 'declare type T\nconsole.log("ran");\n',
      message: noAssign,
      line: 2,
      column: 1,
    },
    { desc: "a declared =, then ;", source: "declare type T = ;\n", message: noType, line: 1, column: 18 },
    { desc: "an object type after a declared name", source: "declare type T { a: 1 };\n", message: noAssign, line: 1, column: 16 },
    {
      desc: "declared type parameters that never close before a default",
      source: "declare type T<U = number;\n",
      message: unclosedList,
      line: 1,
      column: 15,
    },
    // The doubled keyword: an alias named `type`.
    { desc: "type type and a block", source: "type type { A };\n", message: noAssign, line: 1, column: 11 },
    { desc: "export type type and a block", source: "export type type { A };\n", message: noAssign, line: 1, column: 18 },
    { desc: "type type, then ;", source: "type type;\n", message: noAssign, line: 1, column: 10 },
    { desc: "export type type, then ;", source: "export type type;\n", message: noAssign, line: 1, column: 17 },
    // Inside a function's body, and where the } of a block ends the alias.
    { desc: "in an arrow function's body", source: "const f = () => { type T; };\n", message: noAssign, line: 1, column: 25 },
    { desc: "before the } of a block", source: "if (true) { type T }\n", message: noAssign, line: 1, column: 20 },
    // A type parameter list that does not pair up, reported as other type
    // syntax reports it.
    { desc: "type parameters that never close, then ;", source: "type T<U;\n", message: unclosedList, line: 1, column: 7 },
    { desc: "type parameters that never close before a default", source: "type T<U = number;\n", message: unclosedList, line: 1, column: 7 },
    { desc: "type parameters that never close at the end of the source", source: "type T<U\n", message: unclosedList, line: 1, column: 7 },
    // The list is read as a class's is (#3109): a '}' that closes the object
    // type while its '<' is open is reported, and a '>' after the list's own
    // is the token where the alias's '=' belongs, as TypeScript reports it.
    {
      desc: "type parameters with a < left open inside an object type",
      source: "type T<U extends { a: Array<number }> = U;\n",
      message: 'Unexpected "}" in type syntax',
      line: 1,
      column: 36,
    },
    // The list closes at its own `>` and the alias reports what is left of
    // the token, as a declaration head does (ADR 0332, #3438).
    { desc: "type parameters closed twice", source: "type T<U>> = U;\n", message: noListAssign, line: 1, column: 10 },
    { desc: "type parameters closed twice by a >>=", source: "type T<U>>= U;\n", message: noListAssign, line: 1, column: 10 },
    { desc: "type parameters closed four times", source: "type T<U>>>> = U;\n", message: noListAssign, line: 1, column: 10 },
    { desc: "type parameters closed three times by a >>>=", source: "type T<U>>>= U;\n", message: noListAssign, line: 1, column: 10 },
    { desc: "a ) that closes nothing in the type parameters", source: "type T<U)> = U;\n", message: 'Unexpected ")" in type syntax', line: 1, column: 9 },
    { desc: "a ] that closes nothing in the type parameters", source: "type T<U]> = U;\n", message: 'Unexpected "]" in type syntax', line: 1, column: 9 },
  ];
  // Without ASI a line break ends nothing, so the alias's name may be on the
  // line after `type`, and a variable named `type` alone on its line names an
  // alias with the word after it. Under ASI the line break ends the
  // statement and the variable is read
  // (tests/language/asi/type-before-line-break.ts).
  const rejectedWithoutAsi = [
    {
      desc: "type on a line of its own before a statement",
      source: "let type = 1;\ntype\nconsole.log(type);\n",
      message: noAssign,
      line: 3,
      column: 8,
    },
    { desc: "type and a name on the next line, then ;", source: "type\nT;\n", message: noAssign, line: 2, column: 2 },
  ];
  // ASI changes only where a line break ends an alias, so a source is run
  // under it as well only when a line break stands before its last token.
  const asiModes = [[], ["--compat-asi"]];
  const modesFor = (source: string) => (source.replace(/[;}]\n$/, "").includes("\n") ? asiModes : asiModes.slice(0, 1));

  const tmp = mkdtemp("goccia-alias-shape-");
  try {
    for (const { desc, source, message, line, column } of rejected)
      for (const asi of modesFor(source))
        for (const { where, stdin, args } of sourceInputs(tmp, source))
          assertSyntaxError(stdin, `${desc} (${where}${asi.length > 0 ? ", ASI" : ""})`, [...asi, ...args],
            { message, line, column });

    for (const { desc, source, message, line, column } of rejectedWithoutAsi)
      for (const { where, stdin, args } of sourceInputs(tmp, source))
        assertSyntaxError(stdin, `${desc} (${where})`, args, { message, line, column });

  } finally {
    clean(tmp);
  }

  // Each message carries the form an alias takes as its suggestion.
  for (const [source, message] of [
    ["type T;\n", noAssign],
    ["type T<U>;\n", noListAssign],
    ["type T = ;\n", noType],
  ] as const) {
    const res = runLoaderText(source);
    if (res.exitCode !== 1)
      throw new Error(`${JSON.stringify(source)}: should exit 1, got ${res.exitCode}`);
    if (!containsLine(res.text, `SyntaxError: ${message}`))
      throw new Error(`${JSON.stringify(source)}: expected the message ${JSON.stringify(message)}, got ${res.text}`);
    if (!containsLine(res.text, "  Suggestion: A type alias gives a name to a type: type Name = Type"))
      throw new Error(`${JSON.stringify(source)}: expected the type alias suggestion, got ${res.text}`);
  }
}

// -- A type alias's type parameter list across line breaks (#3109) -----------

console.log("A type alias's type parameter list across line breaks...");
{
  // A type alias reads its type parameter list as a class reads its own: from
  // a '<' after the name, on the name's line or a later one, to the '>' that
  // closes it, so no line break in the list ends the alias, whatever token
  // starts the next line, and a '>=' that closes it holds the alias's '='.
  // TypeScript 5.9.3 reads each source here, and its emit prints "after".
  // Under ASI the first three were `Unclosed "<" in type syntax` at the '<' and
  // the fourth `Expected "=" after type alias name` at the '<'. More forms are
  // in tests/language/asi/type-alias-parameter-list-line-breaks.ts.
  const heads = [
    { desc: "a default's = on the next line", head: "type T<A\n= number> = A;" },
    { desc: "a default's = on the next line after a constraint", head: 'type T<A extends string\n= "x"> = A;' },
    { desc: "a >= that closes the list on the next line", head: "type T<A = Array<number>\n>= A;" },
    { desc: "the list's < on the line after the name", head: "type T\n<A> = A;" },
  ];
  const prefixes = ["", "export ", "declare ", "export declare "];
  // The forms run as modules, with and without ASI, in
  // tests/language/asi/type-alias-parameter-list-line-breaks.ts and
  // tests/language/types-as-comments/type-alias-parameter-list-line-breaks.ts,
  // so here they run as scripts, which a test file cannot be.
  const modes = [
    { name: "ASI, script", args: ["--compat-asi", "--source-type=script"] },
    { name: "no ASI, script", args: ["--source-type=script"] },
  ];
  const asiModule = ["--compat-asi", "--source-type=module"];
  // The line terminators a test file's own lines cannot show. The reader
  // looks at no line break, so these run once each, under ASI.
  // The line ends of the whole source are those of the break.
  const otherBreaks = [
    { name: "CRLF", text: "\r\n", end: "\r\n" },
    { name: "U+2028", text: "\u2028", end: "\n" },
  ];

  const tmp = mkdtemp("goccia-alias-parameter-list-");
  try {
    const path = join(tmp, "case.ts");
    const expectAfter = (label: string, source: string, args: string[], expected: string) => {
      writeFileSync(path, source);
      const res = runLoaderJson("", [...args, path]);
      if (res.exitCode !== 0 || res.json.ok !== true)
        throw new Error(`${label}: should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
      if (normalizeLineEndings(res.json.output) !== expected)
        throw new Error(`${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(res.json.output)}`);
    };

    for (const { desc, head } of heads)
      for (const prefix of prefixes)
        for (const mode of modes) {
          const source = `${prefix}${head}\nconsole.log("after");\n`;
          expectAfter(`${prefix}${desc} (${mode.name}): ${JSON.stringify(source)}`, source, mode.args, "after\n");
        }
    for (const { desc, head } of heads)
      for (const brk of otherBreaks) {
        const source = `${head.replace("\n", brk.text)}${brk.end}console.log("after");${brk.end}`;
        expectAfter(`${desc}, broken by ${brk.name} (ASI): ${JSON.stringify(source)}`, source, asiModule,
          "after\n");
      }

    // At the end of the source, with nothing after the alias.
    for (const { desc, head } of heads)
      for (const mode of [{ name: "ASI", args: asiModule }, modes[1]]) {
        const source = `console.log("after");\n${head.replace(/;$/, "")}`;
        expectAfter(`${desc} at the end of the source (${mode.name}): ${JSON.stringify(source)}`,
          source, mode.args, "after\n");
      }


    // The list is held to type syntax, as a generic arrow function's is, so a
    // slip that leaves it open does not take the statements after it up to
    // the next '>' before an '=' and erase them with the alias. On main a ';',
    // or under ASI the line break, ended the alias and its '<' was unclosed;
    // without ASI and without ';' main erased the statements. What the list
    // holds is checked too: the last rows ran on main or were an unclosed
    // '<'. TypeScript 5.9.3 refuses each source, at the same token or as
    // `',' expected`.
    const slip = "const limit = 3;\nlet big = 5 >= limit;\nconsole.log(typeof limit);\n";
    const heldToTypeSyntax = [
      { desc: "a ';' in a list that never closes", source: `type T<A;\n${slip}`, message: 'Unexpected ";" in type syntax', line: 1, column: 9 },
      { desc: "a ';' in a declared alias's list", source: `declare type T<A;\n${slip}`, message: 'Unexpected ";" in type syntax', line: 1, column: 17 },
      { desc: "a ';' in a list in a block", source: `{ type T<A;\n${slip}}\n`, message: 'Unexpected ";" in type syntax', line: 1, column: 11 },
      {
        desc: "a '>' left out after a default's type arguments",
        source: `export type M<K = Map<string, number> = Record<string, K>;\nexport ${slip}`,
        message: 'Unexpected ";" in type syntax',
        line: 1,
        column: 58,
      },
      {
        desc: "statements without ';' after a list that never closes",
        source: `type T<A\n${slip.replaceAll(";", "")}`,
        message: 'Unexpected "const" after the type "A"',
        line: 2,
        column: 1,
      },
      { desc: "a call in a default", source: "type T<A = f()> = A;\n", message: 'Unexpected "(" after the type "f"', line: 1, column: 13 },
      { desc: "a '}' that closes nothing", source: "{ type T<U }\n", message: 'Unexpected "}" in type syntax', line: 1, column: 12 },
      // `const` is a modifier only before a name on its line, in TypeScript too.
      { desc: "a const modifier before a line break", source: "type T<const\nA> = A;\n", message: 'Unexpected "A" after the type "const"', line: 2, column: 1 },
      { desc: "a comparison in parentheses in a default", source: "type F<X = (a > b)> = X;\n", message: 'Unexpected ">" in type syntax', line: 1, column: 15 },
      { desc: "a comparison in brackets in a default", source: "type F<X = [a<b]> = X;\n", message: 'Unexpected "]" in type syntax', line: 1, column: 16 },
      { desc: "a '<<' that opens no head", source: "type F<X extends Array<<T>>> = X;\n", message: '"<<" is not valid type syntax', line: 1, column: 23 },
      { desc: "a '<<' between two names", source: "type F<X = A << B> = X;\n", message: '"<<" is not valid type syntax', line: 1, column: 14 },
      { desc: "a ';' for a default", source: "type T<A = ;> = A;\n", message: 'Unexpected ";" in type syntax', line: 1, column: 12 },
    ];
    const moduleModes = [{ name: "ASI", args: asiModule }, { name: "no ASI", args: ["--source-type=module"] }];
    for (const { desc, source, message, line, column } of heldToTypeSyntax)
      for (const mode of source.replace(/\n$/, "").includes("\n") ? moduleModes : moduleModes.slice(1)) {
        writeFileSync(path, source);
        assertSyntaxError("", `${desc} (${mode.name})`, [...mode.args, path], { message, line, column });
      }

    // Under ASI an '=' right after the name of an `import type` continues it
    // on the next line. An `import type` takes no type parameters: it is read
    // as a value import is (#3070), so a '<' after its name is where it goes
    // wrong, as in TypeScript, on one line or two.
    expectAfter("an import type before an = on the next line (ASI)",
      'import type X\n= require("x")\nconsole.log("after")\n', asiModule, "after\n");
    for (const [desc, source] of [
      ["an import type with type parameters before an = on the next line", 'import type X<T>\n= require("x")\nconsole.log("after")\n'],
      ["an import type with type parameters and its = on one line", 'import type X<T> = require("x");\nconsole.log("after");\n'],
    ]) {
      writeFileSync(path, source);
      assertSyntaxError("", `${desc} (ASI)`, [...asiModule, path],
        { message: 'Expected "from" after import binding', line: 1, column: 14 });
    }
  } finally {
    clean(tmp);
  }

  // One read of a list of 50,000 parameters, each with its default's '=' on
  // a line of its own, takes about as long as eight reads of 6,250: the list
  // is read and checked in one pass (scripts/test-cli/growth.ts). In a Linux
  // x86_64 sandbox the current read took 1.08 to 1.13 times as long in five
  // checks, and a read that walks the list's angle brackets again from its
  // '<' at each line break took 7.7 to 8.5 times as long, so the bound is 4.
  // main refused this list under ASI.
  const growthTmp = mkdtemp("goccia-alias-parameter-list-growth-");
  try {
    expectGrowsLinearly("a type alias's type parameter list across lines", growthTmp,
      parseWork({ before: "type T<", open: "A\n= Z,\n", inner: "Z", close: "", after: "\n> = Z\n" },
        { fileName: "t.ts", compat: ["asi"] }),
      6_250, { bound: 4, timeout: 180_000 });
  } finally {
    clean(growthTmp);
  }
}

// -- interface or type before a line break under ASI (#2971) --------------------

console.log("interface or type before a line break under ASI...");
{
  // Under ASI `interface` starts a declaration only when its name is on the
  // keyword's line, as in TypeScript. Before a line break it is an identifier
  // and the statement ends there (ES2026 §12.10.1); in strict code that
  // identifier is a reserved word (ES2026 §13.1.1), so the line is the
  // SyntaxError that `interface;` is and the code after it is no longer erased.
  // The forms that run are in tests/language/non-strict-mode/asi/
  // interface-before-line-break.{js,ts} and tests/language/asi/
  // type-before-line-break.{js,ts}.
  const reservedWord =
    "Strict mode code must not use reserved word 'interface' as an identifier";
  const rejected = [
    {
      desc: "an assignment on the line after interface",
      source: "let I = 0;\ninterface\nI = 7\nconsole.log(I);\n",
      line: 2,
      column: 1,
    },
    {
      desc: "a call on the line after interface",
      source: 'let I = () => console.log("called");\ninterface\nI()\nconsole.log("end");\n',
      line: 2,
      column: 1,
    },
    {
      desc: "an object literal assigned on the line after interface",
      source: "let I = 0;\ninterface\nI = { a: 1 }\nconsole.log(typeof I, I);\n",
      line: 2,
      column: 1,
    },
    {
      desc: "a member call on the line after interface",
      source: 'let I = 0;\ninterface\nconsole.log("after")\n',
      line: 2,
      column: 1,
    },
    {
      desc: "a line comment between interface and the line break",
      source: "let I = 0;\ninterface // not a declaration\nI = 7\n",
      line: 2,
      column: 1,
    },
    {
      desc: "a block comment between interface and the line break",
      source: "let I = 0;\ninterface /* not a declaration */\nI = 7\n",
      line: 2,
      column: 1,
    },
    {
      desc: "a comment that holds the line break after interface",
      source: "let I = 0;\ninterface /* a\n  b */ I = 7\n",
      line: 2,
      column: 1,
    },
    {
      desc: "several line breaks after interface",
      source: "let I = 0;\ninterface\n\n\nI = 7\n",
      line: 2,
      column: 1,
    },
    {
      desc: "interface before a line break in a block",
      source: "let I = 0;\n{\n  interface\n  I = 7\n}\n",
      line: 3,
      column: 3,
    },
    {
      desc: "interface before a line break in a function body",
      source: "const f = () => {\n  let I = 0\n  interface\n  I = 7\n  return I\n}\n",
      line: 3,
      column: 3,
    },
    // No name follows in these two, so they are refused with or without the
    // line-break rule.
    {
      desc: "interface before a semicolon",
      source: 'let I = 0;\ninterface;\nconsole.log("after");\n',
      line: 2,
      column: 1,
    },
    {
      desc: "interface as the last token of the file",
      source: 'console.log("before");\ninterface',
      line: 2,
      column: 1,
    },
  ] as const;

  // After `export` the word cannot be an identifier, so an interface whose
  // name is on the next line is refused in strict and non-strict code alike.
  const exportedSource = 'export interface\nI { a: number }\nconsole.log("after");\n';
  const exportMessage = 'Expected "{", "const", "let", or "var" after "export"';

  // Where the word is a variable it is read, the last token of the file
  // included: `interface` in non-strict code, `type` in any code. Without ASI
  // no statement ends at a line break, and the name may be on the next line.
  const accepted = [
    {
      desc: "interface as the last token of a non-strict file",
      source:
        'Object.defineProperty(globalThis, "interface", { get() { console.log("read"); return 1; } });\ninterface',
      flags: ["--compat-asi", "--compat-non-strict-mode"],
      output: "read\n",
    },
    {
      desc: "type as the last token of a file",
      source:
        'Object.defineProperty(globalThis, "type", { get() { console.log("read"); return 1; } });\ntype',
      flags: ["--compat-asi"],
      output: "read\n",
    },
    {
      desc: "export interface with its name on the next line without ASI",
      source: exportedSource,
      flags: [],
      output: "after\n",
    },
  ] as const;

  const tmp = mkdtemp("goccia-interface-line-break-");
  try {
    for (const { desc, source, line, column } of rejected)
      for (const { where, stdin, args } of sourceInputs(tmp, source))
        assertSyntaxError(stdin, `${desc} (${where})`, ["--compat-asi", ...args],
          { messageIncludes: reservedWord, line, column });

    for (const flags of [["--compat-asi"], ["--compat-asi", "--compat-non-strict-mode"]])
      for (const { where, stdin, args } of sourceInputs(tmp, exportedSource))
        assertSyntaxError(stdin,
          `export interface with its name on the next line (${where}, ${flags.join(" ")})`,
          [...flags, ...args], { messageIncludes: exportMessage, line: 1, column: 8 });

    for (const { desc, source, flags, output } of accepted)
      for (const { where, stdin, args } of sourceInputs(tmp, source)) {
        const label = `${desc} (${where})`;
        const res = runLoaderJson(stdin, [...flags, ...args]);
        if (res.exitCode !== 0 || res.json.ok !== true)
          throw new Error(`${label}: should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
        if (normalizeLineEndings(res.json.output) !== output)
          throw new Error(`${label}: expected ${JSON.stringify(output)}, got ${JSON.stringify(res.json.output)}`);
      }
  } finally {
    clean(tmp);
  }
}

// -- export default interface (#3072) -------------------------------------------

console.log("export default interface...");
{
  // After `export default`, `interface` begins a declaration when a name
  // follows it, on its line or a later one, with and without ASI, as in
  // TypeScript. It is read as `export interface` is, so a head that does not
  // reach its body is refused at the token where it stops (#3089), and it is
  // erased as `export interface` is and gives the module no default export.
  // With no name after `export default interface` the line is refused at
  // `interface`, a reserved word in a module (ES2026 §12.7.2), so nothing
  // after it is erased: not the statements up to the next brace, and not the
  // block they end at.
  // More declarations that run, and what an importing module sees, are in
  // export-default-interface.ts under tests/language/types-as-comments and
  // under tests/language/asi.
  const reservedWord =
    "Strict mode code must not use reserved word 'interface' as an identifier";
  const defaultExportEnd = 'Expected ";" after default export';
  const nested = "An export declaration may only appear at the top level of a module";
  const after = 'console.log("after");\n';
  const block = `{ console.log("in block"); }\n${after}`;

  // Each is refused at its `interface`, in column 16 of the line given.
  // `as`, `from`, `let` and `static` name the interface only where `<`,
  // `extends` or the body follows them, as after `export interface`.
  const noDeclaration: { desc: string; source: string; line: number; asi?: boolean }[] = [
    // No name where one belongs.
    { desc: "no name before a body", source: `export default interface {}\n${after}`, line: 1 },
    { desc: "no name before a semicolon", source: `export default interface;\n${after}`, line: 1 },
    { desc: "no name before an operator", source: `export default interface + 1;\n${after}`, line: 1 },
    { desc: "no name before type parameters", source: `export default interface <T> {}\n${after}`, line: 1 },
    {
      desc: "no name before extends",
      source: `interface A {}\nexport default interface extends A {}\n${after}`,
      line: 2,
    },
    { desc: "no name before a block on the next line", source: `export default interface\n${block}`, line: 1, asi: true },
    { desc: "no name as the last tokens of the file", source: "export default interface", line: 1 },
    // A reserved word and a string name nothing.
    { desc: "a reserved word where the name belongs", source: `export default interface class {}\n${after}`, line: 1 },
    { desc: "enum where the name belongs", source: `export default interface enum {}\n${after}`, line: 1 },
    { desc: "a string where the name belongs", source: `export default interface "D" {}\n${after}`, line: 1 },
    { desc: "the name as before a type", source: `export default interface as number;\n${after}`, line: 1 },
    // Written with an escape, `interface` is not the keyword.
    { desc: "interface written with an escape", source: `export default \\u0069nterface D {}\n${after}`, line: 1 },
  ];

  // A head that does not reach its body, refused where and as the same head
  // after `export interface` is, one row for each place the head can stop
  // (the #3089 section below has the rest). A name on the next line, which
  // `export interface` takes only without ASI, and a block after the head
  // are not taken into it. The head reads no line break, so a row runs under
  // ASI too only where a line break comes before the token it is refused at.
  const noBody = 'Expected "{" before interface body';
  const asAfterExportInterface = [
    { desc: "a semicolon after the name", source: `export default interface D;\n${block}`, message: noBody, line: 1, column: 27 },
    { desc: "a statement after the name", source: `export default interface D\n${after}`, message: noBody, line: 2, column: 1 },
    { desc: "the name as the last token of the source", source: "export default interface D", message: noBody, line: 1, column: 27 },
    {
      desc: "a statement on the line after interface",
      source: `export default interface\n${after}`,
      message: noBody,
      line: 2,
      column: 8,
    },
    { desc: "a semicolon after the type parameters", source: `export default interface D<T>;\n${block}`, message: noBody, line: 1, column: 30 },
    {
      desc: "a statement after an entry",
      source: `export default interface D extends A\n${after}${block}`,
      message: 'Expected "," or "{" after extended interface',
      line: 2,
      column: 1,
    },
    {
      desc: "the body after extends",
      source: `export default interface D extends {}\n${after}`,
      message: 'Expected interface name after "extends"',
      line: 1,
      column: 36,
    },
    {
      desc: "the body after a comma",
      source: `export default interface D extends A, {}\n${after}`,
      message: 'Expected interface name after ","',
      line: 1,
      column: 39,
    },
    {
      desc: "a private name after a dot",
      source: `export default interface D extends A.#b {}\n${after}`,
      message: 'Expected interface name after "."',
      line: 1,
      column: 38,
    },
    {
      desc: "debugger as an entry",
      source: `export default interface D extends debugger {}\n${after}`,
      message: 'Unexpected reserved word "debugger"',
      line: 1,
      column: 36,
    },
    {
      desc: "a reserved word written with an escape as an entry",
      source: `export default interface D extends \\u0063lass {}\n${after}`,
      message: "Keyword must not contain escaped characters",
      line: 1,
      column: 36,
    },
    {
      desc: "a less-than sign that opens no list",
      source: `export default interface D < 1;\n${block}`,
      message: 'Unclosed "<" in type syntax',
      line: 1,
      column: 28,
    },
  ];
  for (const { desc, source, message, line, column } of asAfterExportInterface) {
    refused(`export default interface: ${desc}`, source, [], { message, line, column });
    if (line > 1) refused(`export default interface: ${desc}`, source, ["--compat-asi"], { message, line, column });
  }

  // What is refused elsewhere: a modifier or a decorator before `interface`,
  // which only a class takes after `export default`; the declaration inside a
  // statement, refused at its `export` as `export interface` is; a body that
  // does not close; and the other declarations TypeScript has no default
  // export of, with `export default declare`.
  const refusedElsewhere = [
    {
      desc: "abstract before interface",
      source: `export default abstract interface D {}\n${after}`,
      message: defaultExportEnd,
      line: 1,
      column: 25,
    },
    {
      desc: "declare before interface",
      source: `export default declare interface D {}\n${after}`,
      message: defaultExportEnd,
      line: 1,
      column: 24,
    },
    {
      desc: "async before interface",
      source: `export default async interface D {}\n${after}`,
      message: defaultExportEnd,
      line: 1,
      column: 22,
    },
    {
      desc: "a decorator before export default interface",
      source: `const dec = (value) => value;\n@dec export default interface D {}\n${after}`,
      message: 'Decorators before "export default" can only be applied to a class declaration',
      line: 2,
      column: 21,
    },
    {
      desc: "a decorator after export default",
      source: `const dec = (value) => value;\nexport default @dec interface D {}\n${after}`,
      message: "Decorators can only be applied to class expressions",
      line: 2,
      column: 21,
    },
    {
      desc: "export default interface in a block",
      source: `{\n  export default interface D {}\n}\n${after}`,
      message: nested,
      line: 2,
      column: 3,
    },
    {
      desc: "export default interface in a function body",
      source: `const f = () => {\n  export default interface D {}\n};\n${after}`,
      message: nested,
      line: 2,
      column: 3,
    },
    {
      desc: "export default interface with a body that does not close",
      source: `export default interface D {\n${after}`,
      message: 'Unclosed "{" in type syntax',
      line: 1,
      column: 28,
    },
    {
      desc: "export default enum",
      source: `export default enum E { A = 1 }\n${after}`,
      message: "Expected expression",
      line: 1,
      column: 16,
    },
    {
      desc: "export default type alias",
      source: `export default type T = 1;\n${after}`,
      message: defaultExportEnd,
      line: 1,
      column: 21,
    },
    {
      desc: "export default declare class",
      source: `export default declare class C {}\n${after}`,
      message: defaultExportEnd,
      line: 1,
      column: 24,
    },
  ] as const;

  // The two forms of the report, the name on the line after `interface`, and
  // the declaration as the last tokens of the source.
  const erased = [
    { desc: "an interface with an empty body", source: 'export default interface D {}\nconsole.log("ran");\n', asi: true },
    { desc: "an interface with a member", source: 'export default interface D { a: number }\nconsole.log("ran");\n', asi: true },
    { desc: "the name on the line after interface", source: 'export default interface\nD {}\nconsole.log("ran");\n', asi: true },
    { desc: "an interface that ends the source", source: 'console.log("ran");\nexport default interface D {}', asi: false },
  ] as const;

  // How the source arrives does not change what is read, so each row runs
  // from stdin, and the first accepted form also from a `.js` and a `.ts`
  // file, which take it as they take `export interface`. A row runs under ASI
  // too only where a line break comes inside the form, where the reading
  // depends on it, and the two forms of the report run under both. The rows
  // of a head that stops before its body repeat #3089's for the default form
  // on purpose: ADR 0290 gives it every check `export interface` gets.
  const tmp = mkdtemp("goccia-export-default-interface-");
  try {
    for (const { desc, source, line, asi } of noDeclaration)
      for (const flags of asi ? [[], ["--compat-asi"]] : [[]])
        refused(`export default interface: ${desc}`, source, flags, { message: reservedWord, line, column: 16 });

    for (const { desc, source, message, line, column } of refusedElsewhere)
      refused(desc, source, [], { message, line, column });

    for (const [index, { desc, source, asi }] of erased.entries())
      for (const flags of asi ? [[], ["--compat-asi"]] : [[]]) {
        const inputs = index === 0 && flags.length === 0
          ? sourceInputs(tmp, source)
          : [{ where: "stdin", stdin: source, args: [] as string[] }];
        for (const { where, stdin, args } of inputs) {
          const label = `export default interface: ${desc} (${where}, ${mode(flags)})`;
          const res = runLoaderJson(stdin, [...flags, ...args]);
          if (res.exitCode !== 0 || res.json.ok !== true)
            throw new Error(`${label}: should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
          if (normalizeLineEndings(res.json.output) !== "ran\n")
            throw new Error(`${label}: expected "ran\\n", got ${JSON.stringify(res.json.output)}`);
        }
      }

    // `--compat-non-strict-mode` changes nothing here: a module is strict
    // code with it too, so `interface` is not read as a variable, and the
    // declaration is erased as without it.
    for (const source of [`export default interface;\n${after}`, `export default interface + 1;\n${after}`])
      refused("export default interface with no name in non-strict mode", source, ["--compat-non-strict-mode"],
        { message: reservedWord, line: 1, column: 16 });
    const nonStrict = runLoaderJson(erased[0].source, ["--compat-non-strict-mode"]);
    if (nonStrict.exitCode !== 0 || normalizeLineEndings(nonStrict.json.output) !== "ran\n")
      throw new Error(`export default interface in non-strict mode: should run, got ${JSON.stringify(nonStrict.json)}`);

    // Script code takes an export at the top level (ADR 0140), so the form is
    // erased there as `export interface` is, while a default export of a
    // value stays refused.
    const inScript = runLoaderJson(erased[0].source, ["--source-type=script"]);
    if (inScript.exitCode !== 0 || normalizeLineEndings(inScript.json.output) !== "ran\n")
      throw new Error(`export default interface in script code: should run, got ${JSON.stringify(inScript.json)}`);
    refused("export default of a value in script code", `export default 1;\n${after}`, ["--source-type=script"],
      { message: "Cannot use import or export outside a module", line: 1, column: 1 });
  } finally {
    clean(tmp);
  }
}

// -- declare global with no body (#3065) ----------------------------------------

console.log("declare global with no body...");
{
  // `declare global` has no name and no head: its body is the `{` after it, on
  // its line or a later one. With no body the declaration ends where a
  // statement ends: at a `;`, at the `}` that closes the enclosing block, at
  // the end of the source, or under ASI at a line break, so the lines after it
  // are statements of their own. Any other token after `global` is a
  // SyntaxError at that token, on its line with and without ASI and on a later
  // line without ASI, so nothing after the keyword is erased: not the
  // statements up to the next semicolon, and not the block that follows them.
  // TypeScript reads `declare global` as a declaration only before a `{`, a
  // name or `export`, and as two expressions before anything else, so the
  // forms the two read differently are here. The code that runs, with a body,
  // a `;`, a closing `}` or a line break after `global`, is in
  // ambient-global-declaration.ts under tests/language/types-as-comments and
  // under tests/language/asi; only the end of the source, which a test file
  // cannot end on, runs here.
  const noBody = 'Expected "{" or ";" after "declare global"';
  const after = 'console.log("after");\n';

  // A token on the keyword's line that is neither its body nor a statement
  // end: refused with and without ASI, at that token. The entries are a name
  // with a statement after it on the line, three tokens TypeScript reads as an
  // expression (`=`, `(`, `<`), a closing `)` that another error used to catch
  // first, and a name inside a block.
  const oneLine = [
    {
      desc: "a name after declare global on its line",
      source: 'let x = 0; declare global x = 1; console.log("x is", x);\n',
      line: 1,
      column: 27,
    },
    {
      desc: "an equals sign after declare global on its line",
      source: `declare global = 1;\n${after}`,
      line: 1,
      column: 16,
    },
    { desc: "a parenthesis after declare global", source: `declare global(y)\n${after}`, line: 1, column: 15 },
    { desc: "type parameters after declare global", source: `declare global<T> {}\n${after}`, line: 1, column: 15 },
    {
      desc: "a closing parenthesis after declare global on its line",
      source: `declare global );\n${after}`,
      line: 1,
      column: 16,
    },
    {
      desc: "a name after declare global on its line in a block",
      source: 'let x = 0;\n{ declare global x = 1; }\nconsole.log("x is", x);\n',
      line: 2,
      column: 18,
    },
  ];

  // The same on the next line: refused without ASI. Under ASI the line break
  // ends the declaration and the lines after it run, which the asi tests cover.
  // One entry for each place the declaration can start from: a statement
  // after a line break, a blank line, a comment that holds the line break,
  // `export`, and a function body.
  const laterLine = [
    {
      desc: "an assignment on the line after declare global",
      source: 'let x = 0;\ndeclare global\nx = 1;\nconsole.log("x is", x);\n',
      line: 3,
      column: 1,
    },
    {
      desc: "an assignment after a blank line after declare global",
      source: 'let x = 0;\ndeclare global\n\nx = 1;\nconsole.log("x is", x);\n',
      line: 4,
      column: 1,
    },
    {
      desc: "an assignment after a comment that holds a line break",
      source: 'let x = 0;\ndeclare global /* no\nbody */ x = 1;\nconsole.log("x is", x);\n',
      line: 3,
      column: 9,
    },
    {
      desc: "an assignment on the line after export declare global",
      source: 'let x = 0;\nexport declare global\nx = 1;\nconsole.log("x is", x);\n',
      line: 3,
      column: 1,
    },
    {
      desc: "an assignment on the line after declare global in a function body",
      source: 'const f = () => {\n  let x = 0;\n  declare global\n  x = 1;\n  return x;\n};\nconsole.log("f is", f());\n',
      line: 4,
      column: 3,
    },
  ];

  // A line that starts no statement is refused in both modes: without ASI as
  // above, and under ASI as that line alone is. The `)` was refused before
  // too, as another error at the same position, so the message pins it.
  const laterLineRefused = [
    {
      desc: "an equals sign on the line after declare global",
      source: `declare global\n= 1;\n${after}`,
      line: 2,
      column: 1,
    },
    { desc: "a dot on the line after declare global", source: `declare global\n.x;\n${after}`, line: 2, column: 1 },
    {
      desc: "a closing parenthesis on the line after declare global",
      source: `declare global\n);\n${after}`,
      line: 2,
      column: 1,
    },
  ];

  // `declare global` as the last tokens of the source, with and without the
  // final line break: a test file cannot end on it, so it runs here.
  const endOfSource = [
    {
      desc: "declare global as the last tokens of the file",
      source: 'console.log("before");\ndeclare global',
      output: "before\n",
    },
    {
      desc: "declare global before the final line break",
      source: 'console.log("before");\ndeclare global\n',
      output: "before\n",
    },
  ];

  const tmp = mkdtemp("goccia-declare-global-");
  try {
    const runs = (desc: string, source: string, flags: string[], output: string) => {
      for (const { where, stdin, args } of sourceInputs(tmp, source)) {
        const label = `${desc} (${where}, ${mode(flags)})`;
        const res = runLoaderJson(stdin, [...flags, ...args]);
        if (res.exitCode !== 0 || res.json.ok !== true)
          throw new Error(`${label}: should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
        if (normalizeLineEndings(res.json.output) !== output)
          throw new Error(`${label}: expected ${JSON.stringify(output)}, got ${JSON.stringify(res.json.output)}`);
      }
    };

    for (const flags of [[], ["--compat-asi"]]) {
      for (const { desc, source, line, column } of oneLine)
        refused(desc, source, flags, { message: noBody, line, column }, tmp);
      for (const { desc, source, output } of endOfSource) runs(desc, source, flags, output);

      // A `/` after `global` is read as an operator and refused where it
      // stands, as a `+` is (#3438). Under ASI a line break before it ends
      // the declaration, and the `/` begins a regular expression on the next
      // line, which the lexer refuses where it has no end.
      refused("a slash after declare global on its line", `declare global / 2;\n${after}`, flags, {
        message: noBody,
        line: 1,
        column: 16,
      }, tmp);
      refused("a slash on the line after declare global", `declare global\n/ 2;\n${after}`, flags,
        flags.length > 0
          ? { message: "Unterminated regular expression literal", line: 2, column: 5 }
          : { message: noBody, line: 2, column: 1 }, tmp);
    }
    for (const { desc, source, line, column } of laterLine)
      refused(desc, source, [], { message: noBody, line, column }, tmp);
    for (const { desc, source, line, column } of laterLineRefused) {
      refused(desc, source, [], { message: noBody, line, column }, tmp);
      refused(desc, source, ["--compat-asi"], { message: "Expected expression", line, column }, tmp);
    }

    // The error offers a way out, in the text a person reads: the suggestion
    // is not part of the JSON error that the checks above read.
    const hint = "Add a body in braces, or a ';' to end the declaration";
    const shown = runLoaderText("declare global x;\n");
    if (shown.exitCode !== 1 || !shown.text.includes(`Suggestion: ${hint}`))
      throw new Error(`declare global x; should exit 1 and suggest "${hint}", got ${shown.exitCode}: ${shown.text}`);
  } finally {
    clean(tmp);
  }
}

// -- An interface declaration needs its body (#3089) ----------------------------

console.log("An interface declaration needs its body...");
{
  // An interface is its name, type parameters if it has them, an `extends`
  // list if it has one, and its `{ ... }` body. After the name or the type
  // parameters comes `extends` or the `{`; an entry of the list is a name or a
  // qualified name, with or without type arguments; and after an entry comes
  // a `,` or the `{`. Any other token in one of those places is a SyntaxError
  // at that token, with and without ASI, and nothing runs. The skip used to
  // go on to the next `{` or to the end of the source instead, so the
  // statements it passed were erased and the next block was taken for the
  // body. TypeScript reports every source here as well: its parser, or its
  // checker where the parser takes an entry as an expression. The
  // declarations that are accepted are in interface-declaration-heads.ts under
  // tests/language/types-as-comments and tests/language/asi.
  const noBody = 'Expected "{" before interface body';
  const afterEntry = 'Expected "," or "{" after extended interface';
  const nameAfterExtends = 'Expected interface name after "extends"';
  const nameAfterComma = 'Expected interface name after ","';
  const nameAfterDot = 'Expected interface name after "."';
  const after = 'console.log("after");\n';

  // After the name or the type parameters, a token that is neither `extends`
  // nor `{`: the statement on the next line, the end of the source, a `;`, and
  // tokens that go on with something an interface does not have. The last
  // four were refused before, at a later token: the closing brace as a bracket
  // that does not match, the slashes as the start of a regular expression with
  // no end and the string as one with no end. A `<<` after the name is in the
  // section on a generic function type as the first type argument.
  const withoutBody = [
    { desc: "a statement on the line after the name", source: `interface D\n${after}`, line: 2, column: 1 },
    { desc: "a statement after blank lines after the name", source: `interface D\n\n\n${after}`, line: 4, column: 1 },
    { desc: "the name before the final line break", source: "interface D\n", line: 2, column: 1 },
    { desc: "the name as the last token of the source", source: "interface D", line: 1, column: 12 },
    { desc: "a semicolon after the name", source: `interface D;\n${after}`, line: 1, column: 12 },
    { desc: "a statement on the line after the type parameters", source: `interface D<T>\n${after}`, line: 2, column: 1 },
    { desc: "a semicolon after the type parameters", source: `interface D<T>;\n${after}`, line: 1, column: 15 },
    { desc: "an equals sign after the name", source: `interface D = 1;\n${after}`, line: 1, column: 13 },
    { desc: "an equals sign after the type parameters", source: `interface D<T> = {}\n${after}`, line: 1, column: 16 },
    { desc: "an equals sign joined to the type parameters", source: `interface D<T>= {}\n${after}`, line: 1, column: 15 },
    { desc: "a parenthesis after the name", source: `interface D()\n${after}`, line: 1, column: 12 },
    { desc: "a second name", source: `interface D E {}\n${after}`, line: 1, column: 13 },
    { desc: "a dot after the name", source: `interface D.E {}\n${after}`, line: 1, column: 12 },
    { desc: "an implements clause", source: `interface D implements A {}\n${after}`, line: 1, column: 13 },
    { desc: "a template after the name", source: `interface D \`x\` {}\n${after}`, line: 1, column: 13 },
    { desc: "a regular expression after the name", source: `interface D /x/ {}\n${after}`, line: 1, column: 13 },
    { desc: "a statement after an exported name", source: `export interface D\n${after}`, line: 2, column: 1 },
    { desc: "a semicolon after an exported name", source: `export interface D;\n${after}`, line: 1, column: 19 },
    { desc: "a statement after an ambient name", source: `declare interface D\n${after}`, line: 2, column: 1 },
    { desc: "a statement after an exported ambient name", source: `export declare interface D\n${after}`, line: 2, column: 1 },
    { desc: "the closing brace of the enclosing block", source: `{ interface D }\n${after}`, line: 1, column: 15 },
    { desc: "a slash after the name", source: `interface D / 2;\n${after}`, line: 1, column: 13 },
    { desc: "a slash after the type parameters", source: `interface D<T> / 2 {}\n${after}`, line: 1, column: 16 },
    { desc: "an equals sign before a string with no end", source: `interface D = "abc\n${after}`, line: 1, column: 13 },
  ];

  // After an entry of the `extends` list, a token that is neither `,` nor
  // `{`. A statement on the next line that starts with a name is read as an
  // entry where one may follow, after `extends` or a `,`, and is refused at
  // the first token no entry has. A slash after an entry was refused before as
  // the start of a regular expression with no end. A `<<` after an entry's
  // name is in the section on a generic function type as the first type
  // argument.
  const afterAnEntry = [
    { desc: "a statement on the line after an entry", source: `interface D extends A\n${after}`, line: 2, column: 1 },
    { desc: "a semicolon after an entry", source: `interface D extends A;\n${after}`, line: 1, column: 22 },
    { desc: "a second name after an entry", source: `interface D extends A B {}\n${after}`, line: 1, column: 23 },
    { desc: "an entry as the last token of the source", source: "interface D extends A", line: 1, column: 22 },
    { desc: "a statement after two entries", source: `interface D extends A, B\n${after}`, line: 2, column: 1 },
    { desc: "a statement after type arguments", source: `interface D extends A<number>\n${after}`, line: 2, column: 1 },
    { desc: "a statement after a list on the name's next line", source: `interface D\nextends A\n${after}`, line: 3, column: 1 },
    { desc: "a statement on the line after a comma", source: `interface D extends A,\n${after}`, line: 2, column: 12 },
    { desc: "a statement on the line after extends", source: `interface D extends\n${after}`, line: 2, column: 12 },
    { desc: "a statement after an exported entry", source: `export interface D extends A\n${after}`, line: 2, column: 1 },
    { desc: "a statement after an ambient entry", source: `declare interface D extends A\n${after}`, line: 2, column: 1 },
    { desc: "an implements clause after the list", source: `interface D extends A implements B {}\n${after}`, line: 1, column: 23 },
    { desc: "a second extends", source: `interface D extends A extends B {}\n${after}`, line: 1, column: 23 },
    { desc: "an element access", source: `interface D extends A["b"] {}\n${after}`, line: 1, column: 22 },
    { desc: "a call", source: `interface D extends A(B) {}\n${after}`, line: 1, column: 22 },
    { desc: "a union", source: `interface D extends A | B {}\n${after}`, line: 1, column: 23 },
    { desc: "a name after type arguments", source: `interface D extends A<B>.C {}\n${after}`, line: 1, column: 25 },
    { desc: "a slash after an entry", source: `interface D extends A / 2 {}\n${after}`, line: 1, column: 23 },
    { desc: "a slash after type arguments", source: `interface D extends A<B> / 2 {}\n${after}`, line: 1, column: 26 },
    {
      desc: "the closing brace of the enclosing function body",
      source: `const f = () => { interface D extends A }; f();\n${after}`,
      line: 1,
      column: 41,
    },
  ];

  // Where the name of an entry belongs, after `extends`, a `,` or the `.` of
  // a qualified name, a token that is no name: the body, a second comma, the
  // end of the source, a slash, and the expressions TypeScript's parser takes
  // there and its checker refuses. `debugger` and a reserved word written with
  // an escape arrive as names and are refused as the first name of an entry,
  // as TypeScript's parser refuses them; after a `.` any word is a name.
  const withoutName = [
    { desc: "the body after extends", source: `interface D extends {}\n${after}`, message: nameAfterExtends, line: 1, column: 21 },
    { desc: "a semicolon after extends", source: `interface D extends;\n${after}`, message: nameAfterExtends, line: 1, column: 20 },
    { desc: "extends as the last token of the source", source: "interface D extends", message: nameAfterExtends, line: 1, column: 20 },
    { desc: "a second extends at once", source: `interface D extends extends A {}\n${after}`, message: nameAfterExtends, line: 1, column: 21 },
    { desc: "a parenthesized entry", source: `interface D extends (A) {}\n${after}`, message: nameAfterExtends, line: 1, column: 21 },
    { desc: "null as an entry", source: `interface D extends null {}\n${after}`, message: nameAfterExtends, line: 1, column: 21 },
    { desc: "this as an entry", source: `interface D extends this {}\n${after}`, message: nameAfterExtends, line: 1, column: 21 },
    { desc: "a type query as an entry", source: `interface D extends typeof x {}\n${after}`, message: nameAfterExtends, line: 1, column: 21 },
    { desc: "a string as an entry", source: `interface D extends "a" {}\n${after}`, message: nameAfterExtends, line: 1, column: 21 },
    { desc: "the body after a comma", source: `interface D extends A, {}\n${after}`, message: nameAfterComma, line: 1, column: 24 },
    { desc: "a second comma", source: `interface D extends A,, B {}\n${after}`, message: nameAfterComma, line: 1, column: 23 },
    { desc: "a comma as the last token of the source", source: "interface D extends A,", message: nameAfterComma, line: 1, column: 23 },
    { desc: "the body after a dot", source: `interface D extends A. {}\n${after}`, message: nameAfterDot, line: 1, column: 24 },
    { desc: "a second dot", source: `interface D extends A..B {}\n${after}`, message: nameAfterDot, line: 1, column: 23 },
    { desc: "a private name after a dot", source: `interface D extends A.#b {}\n${after}`, message: nameAfterDot, line: 1, column: 23 },
    { desc: "a dot as the last token of the source", source: "interface D extends A.", message: nameAfterDot, line: 1, column: 23 },
    { desc: "a slash after extends", source: `interface D extends / 2 {}\n${after}`, message: nameAfterExtends, line: 1, column: 21 },
    { desc: "a slash after a comma", source: `interface D extends A, / 2 {}\n${after}`, message: nameAfterComma, line: 1, column: 24 },
    { desc: "a slash after a dot", source: `interface D extends A./ 2 {}\n${after}`, message: nameAfterDot, line: 1, column: 23 },
    {
      desc: "debugger as an entry",
      source: `interface D extends debugger {}\n${after}`,
      message: 'Unexpected reserved word "debugger"',
      line: 1,
      column: 21,
    },
    {
      desc: "a reserved word written with an escape as an entry",
      source: `interface D extends \\u0063lass {}\n${after}`,
      message: "Keyword must not contain escaped characters",
      line: 1,
      column: 21,
    },
  ];

  // Without ASI the name may be on a line after the keyword, and the
  // declaration it starts needs its body as any other. Under ASI the keyword
  // alone on its line starts no declaration, which the section on `interface`
  // before a line break covers.
  const nameOnLaterLine = [
    { desc: "a statement after a name on the keyword's next line", source: `interface\nD\n${after}`, line: 3, column: 1 },
    { desc: "the same after export", source: `export interface\nD\n${after}`, line: 3, column: 1 },
    { desc: "the same after declare", source: `declare interface\nD\n${after}`, line: 3, column: 1 },
  ];

  // What a list holds between its `<` and its `>` is scanned as before: a list
  // that never closes reports what it did. The messages pin that the new errors
  // do not stand in for these. A `>` too many is in the section on #3137, and a
  // body with no end in the one on unclosed type brackets.
  const asBefore = [
    { desc: "type parameters that do not close", source: `interface D<T {}\n${after}`, message: 'Unclosed "<" in type syntax', line: 1, column: 12 },
    { desc: "type arguments that do not close", source: `interface D extends A<B\n${after}`, message: 'Unclosed "<" in type syntax', line: 1, column: 22 },
  ];

  // The head reads no line break, so a row runs under ASI too only where a
  // line break comes before the token it is refused at.
  const rows = [
    ...withoutBody.map((row) => ({ ...row, message: noBody })),
    ...afterAnEntry.map((row) => ({ ...row, message: afterEntry })),
    ...withoutName,
    ...asBefore,
  ];
  for (const { desc, source, message, line, column } of rows) {
    refused(desc, source, [], { message, line, column });
    if (line > 1) refused(desc, source, ["--compat-asi"], { message, line, column });
  }

  for (const flags of [[], ["--compat-asi"]]) {
    // With a block further down, the block was taken for the body: the lines
    // before it were erased and the one after it ran. Now nothing runs.
    const partial = 'interface D extends A\nconsole.log("one");\nif (true) { console.log("two"); }\nconsole.log("after");\n';
    const res = runLoaderJson(partial, flags);
    const error = res.json.error;
    if (res.exitCode !== 1 || error?.type !== "SyntaxError" || error.message !== afterEntry)
      throw new Error(`an interface before a block (${mode(flags)}): expected "${afterEntry}", got exit ${res.exitCode} ${JSON.stringify(error)}`);
    if (error.line !== 2 || error.column !== 1)
      throw new Error(`an interface before a block (${mode(flags)}): expected the error at 2:1, got ${error.line}:${error.column}`);
    if (normalizeLineEndings(res.json.output) !== "")
      throw new Error(`an interface before a block (${mode(flags)}): nothing should run, got ${JSON.stringify(res.json.output)}`);
  }
  for (const { desc, source, line, column } of nameOnLaterLine) refused(desc, source, [], { message: noBody, line, column });

  // Each caller reaches the skip from a file too: the rows above that start
  // with `export` or `declare` run as `case.js` and `case.ts` as well.
  const tmp = mkdtemp("goccia-interface-body-");
  try {
    for (const { desc, source, message, line, column } of rows.filter(({ source }) => /^(export|declare) /.test(source)))
      for (const { where, args } of sourceInputs(tmp, source).filter(({ where }) => where !== "stdin"))
        assertSyntaxError("", `${desc}: ${JSON.stringify(source)} (${where})`, args, { message, line, column });
  } finally {
    clean(tmp);
  }

  // The error shows where the declaration stopped and offers a way out, in
  // the text a person reads: the caret and the suggestion are not part of the
  // JSON error that the checks above read.
  const shown = (source: string, expected: string[]) => {
    const res = runLoaderText(source);
    const missing = expected.filter((text) => !res.text.includes(text));
    if (res.exitCode !== 1 || missing.length > 0)
      throw new Error(`${JSON.stringify(source)} should exit 1 and show ${JSON.stringify(missing)}, got ${res.exitCode}: ${res.text}`);
  };
  shown(`interface D\n${after}`, [
    `SyntaxError: ${noBody}\n`,
    "Suggestion: Add '{' to start the interface body (e.g., interface Point { x: number })\n",
    "--> <stdin>:2:1\n",
    '   2 | console.log("after");\n     | ^\n',
  ]);
  shown("interface D extends A B {}\n", [
    `SyntaxError: ${afterEntry}\n`,
    "Suggestion: Separate the interfaces to extend with ',' and start the body with '{' (e.g., interface Foo extends Bar, Baz { ... })\n",
    "--> <stdin>:1:23\n",
    `   1 | interface D extends A B {}\n     | ${" ".repeat(22)}^\n`,
  ]);
  shown("interface D extends {}\n", [
    `SyntaxError: ${nameAfterExtends}\n`,
    "Suggestion: Provide the name of an interface to extend (e.g., interface Foo extends Bar { ... })\n",
  ]);
  shown("interface D extends A. {}\n", [
    `SyntaxError: ${nameAfterDot}\n`,
    "Suggestion: Qualified type names must follow '.' with an identifier (e.g., ns.Interface)\n",
  ]);
}

// -- An ambient class, enum, namespace or module needs its body (#3108, #3075) --

console.log("An ambient class, enum, namespace or module needs its body...");
{
  // After the head of an ambient class (its name, type parameters, `extends`
  // expression and `implements` list), after the name of an ambient enum, and
  // after the name of a namespace or of a module named by an identifier comes
  // the `{ ... }` body, on that line or a later one. Any other token there is
  // a SyntaxError at that token, with and without ASI, and nothing runs. The
  // `implements` list is read as an interface's `extends` list is: an entry is
  // a name or a qualified name with or without type arguments, and after it
  // comes a `,` or the `{`. The `extends` expression ends where an
  // expression would: a `.` or a `?.` needs a name after it, and an operator,
  // a `;` or a `}` starts none. A module named by a string has a body or ends
  // where a statement ends: at a `;`, a `}`, the end of the source, or under
  // ASI a line break. The skip used to go on to the next `{` or `;` instead,
  // so the statements it passed were erased and the next block was taken for
  // the body. TypeScript reports every source here as well, at the same token,
  // except a `,` after the `extends` expression, which its parser reads and
  // its checker refuses (TS1174), and an `implements` entry that is no name,
  // which it reads as an expression. The declarations that are accepted are in
  // ambient-declaration-bodies.ts under tests/language/types-as-comments and
  // tests/language/asi.
  const classBody = 'Expected "{" before class body';
  const afterImplemented = 'Expected "," or "{" after implemented interface';
  const nameAfterImplements = 'Expected interface name after "implements"';
  const nameAfterComma = 'Expected interface name after ","';
  const nameAfterDot = 'Expected interface name after "."';
  const enumBody = 'Expected "{" after enum name';
  const namespaceBody = 'Expected "{" after namespace name';
  const moduleBody = 'Expected "{" after module name';
  const namespaceAfterDot = 'Expected namespace name after "."';
  const moduleAfterDot = 'Expected module name after "."';
  const stringModuleEnd = 'Expected "{" or ";" after module name';
  const propertyAfterDot = 'Expected property name after "."';
  const after = 'console.log("after");\n';
  const block = '{ console.log("block"); }\n';

  // After a class's head, a token that is not its `{`: a statement on the
  // next line, the end of the source, a `;`, the closing brace of the
  // enclosing block, and each kind of token on the head's line.
  const withoutClassBody = [
    { desc: "a statement on the line after the name", source: `declare class C\n${after}`, line: 2, column: 1 },
    { desc: "a statement after blank lines", source: `declare class C\n\n\n${after}`, line: 4, column: 1 },
    { desc: "a statement after a comment that holds a line break", source: "let x = 0;\ndeclare class C /* no\nbody */ x = 1;\n", line: 3, column: 9 },
    { desc: "a semicolon after the name", source: `declare class C;\n${after}`, line: 1, column: 16 },
    { desc: "a statement on the name's line", source: "let x = 0; declare class C x = 1;\n", line: 1, column: 28 },
    { desc: "the name as the last token of the source", source: "declare class C", line: 1, column: 16 },
    { desc: "the name before the final line break", source: "declare class C\n", line: 2, column: 1 },
    { desc: "the closing brace of the enclosing block", source: `{ declare class C }\n${after}`, line: 1, column: 19 },
    { desc: "a statement after an abstract class's name", source: `declare abstract class C\n${after}`, line: 2, column: 1 },
    { desc: "a statement after an exported class's type parameters", source: `export declare class C<T>\n${after}`, line: 2, column: 1 },
    { desc: "a semicolon after the type parameters", source: `declare class C<T>;\n${after}`, line: 1, column: 19 },
    { desc: "a statement after the extends expression", source: `declare class C extends B\n${after}`, line: 2, column: 1 },
    { desc: "a statement after the extends type arguments", source: `declare class C extends B<T>\n${after}`, line: 2, column: 1 },
    { desc: "a second name", source: `declare class C D {}\n${after}`, line: 1, column: 17 },
    { desc: "a keyword", source: `declare class C if {}\n${after}`, line: 1, column: 17 },
    { desc: "a string", source: `declare class C "s" {}\n${after}`, line: 1, column: 17 },
    { desc: "a number", source: `declare class C 1 {}\n${after}`, line: 1, column: 17 },
    { desc: "a parenthesis", source: `declare class C()\n${after}`, line: 1, column: 16 },
    { desc: "a bracket", source: `declare class C [1] {}\n${after}`, line: 1, column: 17 },
    { desc: "a template", source: `declare class C \`t\` {}\n${after}`, line: 1, column: 17 },
    { desc: "an equals sign", source: `declare class C = 1;\n${after}`, line: 1, column: 17 },
    // The head stops before the string, which used to be reported for not
    // ending.
    { desc: "an equals sign before a string that does not end", source: `declare class C = "abc\n${after}`, line: 1, column: 17 },
    { desc: "a dot", source: `declare class C.D {}\n${after}`, line: 1, column: 16 },
    { desc: "a slash after the name", source: `declare class C / 2;\n${after}`, line: 1, column: 17 },
    { desc: "a slash after the extends expression", source: `declare class C extends B / 2 {}\n${after}`, line: 1, column: 27 },
    // TypeScript's parser reads a list here and its checker refuses it, as a
    // class that is not ambient refuses it here.
    { desc: "a comma after the extends expression", source: `declare class C extends A, B {}\n${after}`, line: 1, column: 26 },
    { desc: "a statement after a class expression in the extends clause", source: "let x = 0;\ndeclare class C extends class {}\nx = 1;\n", line: 3, column: 1 },
    { desc: "a number where a class expression's name belongs", source: `declare class C extends class 5 {} {}\n${after}`, line: 1, column: 31 },
    {
      desc: "a statement after the name in a function body",
      source: "const f = () => {\n  let x = 0;\n  declare class C\n  x = 1;\n  return x;\n};\nconsole.log(f());\n",
      line: 4,
      column: 3,
    },
  ];

  // After an entry of the `implements` list, a token that is neither `,` nor
  // `{`. A statement on the next line that starts with a name is read as an
  // entry where one may follow, after `implements` or a `,`, and is refused at
  // the first token no entry has.
  const afterAnEntry = [
    { desc: "a statement on the line after an entry", source: `declare class C implements A\n${after}`, line: 2, column: 1 },
    { desc: "a second name after an entry", source: `declare class C implements A B { }\n${after}`, line: 1, column: 30 },
    { desc: "a semicolon after an entry", source: `declare class C implements A;\n${after}`, line: 1, column: 29 },
    { desc: "an entry as the last token of the source", source: "declare class C implements A", line: 1, column: 29 },
    { desc: "a statement after type arguments", source: `declare class C implements A<T>\n${after}`, line: 2, column: 1 },
    { desc: "a statement after two entries", source: `declare class C implements A, B\n${after}`, line: 2, column: 1 },
    { desc: "a statement on the line after implements", source: "let x = 0;\ndeclare class C implements\nx = 1;\n", line: 3, column: 3 },
    { desc: "a statement on the line after a comma", source: `declare class C implements A,\n${after}`, line: 2, column: 12 },
    { desc: "an extends clause after the list", source: `declare class C implements A extends B {}\n${after}`, line: 1, column: 30 },
    { desc: "a second implements", source: `declare class C implements A implements B {}\n${after}`, line: 1, column: 30 },
    { desc: "an element access", source: `declare class C implements A["b"] {}\n${after}`, line: 1, column: 29 },
    { desc: "a call", source: `declare class C implements A(B) {}\n${after}`, line: 1, column: 29 },
    { desc: "a slash after an entry", source: `declare class C implements A / 2 {}\n${after}`, line: 1, column: 30 },
    { desc: "a statement after an exported entry", source: `export declare class C implements A\n${after}`, line: 2, column: 1 },
  ];

  // Where an entry's name belongs, a token that is no name.
  const withoutEntryName = [
    { desc: "the body after implements", source: `declare class C implements {}\n${after}`, message: nameAfterImplements, line: 1, column: 28 },
    { desc: "a semicolon after implements", source: `declare class C implements;\n${after}`, message: nameAfterImplements, line: 1, column: 27 },
    { desc: "a parenthesized entry", source: `declare class C implements (A) {}\n${after}`, message: nameAfterImplements, line: 1, column: 28 },
    { desc: "a string as an entry", source: `declare class C implements "a" {}\n${after}`, message: nameAfterImplements, line: 1, column: 28 },
    { desc: "the body after a comma", source: `declare class C implements A, {}\n${after}`, message: nameAfterComma, line: 1, column: 31 },
    { desc: "the body after a dot", source: `declare class C implements A. {}\n${after}`, message: nameAfterDot, line: 1, column: 31 },
    {
      desc: "debugger as an entry",
      source: `declare class C implements debugger {}\n${after}`,
      message: 'Unexpected reserved word "debugger"',
      line: 1,
      column: 28,
    },
    {
      desc: "a reserved word written with an escape as an entry",
      source: `declare class C implements \\u0063lass {}\n${after}`,
      message: "Keyword must not contain escaped characters",
      line: 1,
      column: 28,
    },
  ];

  // After an enum's name, a token that is not its `{`.
  const withoutEnumBody = [
    { desc: "a statement on the line after an enum's name", source: `declare enum E\n${after}`, line: 2, column: 1 },
    { desc: "a semicolon after an enum's name", source: `declare enum E;\n${after}`, line: 1, column: 15 },
    { desc: "a statement on an enum name's line", source: "let x = 0; declare enum E x = 1;\n", line: 1, column: 27 },
    { desc: "a statement after a const enum's name", source: `declare const enum E\n${after}`, line: 2, column: 1 },
    { desc: "a statement after an exported enum's name", source: `export declare enum E\n${after}`, line: 2, column: 1 },
    { desc: "a semicolon after an exported const enum's name", source: `export declare const enum E;\n${after}`, line: 1, column: 28 },
    { desc: "an enum's name as the last token of the source", source: "declare enum E", line: 1, column: 15 },
    { desc: "the closing brace after an enum's name", source: `{ declare enum E }\n${after}`, line: 1, column: 18 },
    { desc: "type parameters after an enum's name", source: `declare enum E<T> {}\n${after}`, line: 1, column: 15 },
    { desc: "a dot after an enum's name", source: `declare enum E.F {}\n${after}`, line: 1, column: 15 },
    { desc: "an equals sign after an enum's name", source: `declare enum E = 1;\n${after}`, line: 1, column: 16 },
    { desc: "a slash after an enum's name", source: `declare enum E / 2 {}\n${after}`, line: 1, column: 16 },
    {
      desc: "a statement after an enum's name in a function body",
      source: "const f = () => {\n  let x = 0;\n  declare enum E\n  x = 1;\n  return x;\n};\nconsole.log(f());\n",
      line: 4,
      column: 3,
    },
  ];

  // After a namespace's name or a module's identifier, a token that is not
  // its `{`, and after a `.` of a dotted name, a token that is no word.
  const withoutNamespaceBody = [
    { desc: "a statement on the line after a namespace's name", source: `declare namespace N\n${after}`, message: namespaceBody, line: 2, column: 1 },
    { desc: "a semicolon after a namespace's name", source: `declare namespace N;\n${after}`, message: namespaceBody, line: 1, column: 20 },
    { desc: "a statement on a namespace name's line", source: "let x = 0; declare namespace N x = 1;\n", message: namespaceBody, line: 1, column: 32 },
    { desc: "a statement after a dotted name", source: `declare namespace A.B.C\n${after}`, message: namespaceBody, line: 2, column: 1 },
    { desc: "a statement after an exported namespace's name", source: `export declare namespace N\n${after}`, message: namespaceBody, line: 2, column: 1 },
    { desc: "a namespace's name as the last token of the source", source: "declare namespace N", message: namespaceBody, line: 1, column: 20 },
    { desc: "the closing brace after a namespace's name", source: `{ declare namespace N }\n${after}`, message: namespaceBody, line: 1, column: 23 },
    { desc: "type parameters after a namespace's name", source: `declare namespace N<T> {}\n${after}`, message: namespaceBody, line: 1, column: 20 },
    { desc: "a slash after a namespace's name", source: `declare namespace N / 2 {}\n${after}`, message: namespaceBody, line: 1, column: 21 },
    { desc: "the body after a dot", source: `declare namespace A. {}\n${after}`, message: namespaceAfterDot, line: 1, column: 22 },
    { desc: "a second dot", source: `declare namespace A..B {}\n${after}`, message: namespaceAfterDot, line: 1, column: 21 },
    { desc: "a string after a dot", source: `declare namespace A."b" {}\n${after}`, message: namespaceAfterDot, line: 1, column: 21 },
    { desc: "a dot as the last token of the source", source: "declare namespace A.", message: namespaceAfterDot, line: 1, column: 21 },
    { desc: "a statement on the line after a module's name", source: `declare module M\n${after}`, message: moduleBody, line: 2, column: 1 },
    { desc: "a semicolon after a module's dotted name", source: `declare module A.B;\n${after}`, message: moduleBody, line: 1, column: 19 },
    { desc: "a statement after an exported module's name", source: `export declare module M\n${after}`, message: moduleBody, line: 2, column: 1 },
    { desc: "the body after a dot in a module's name", source: `declare module A. {}\n${after}`, message: moduleAfterDot, line: 1, column: 19 },
    {
      desc: "a statement after a namespace's name in a function body",
      source: "const f = () => {\n  let x = 0;\n  declare namespace N\n  x = 1;\n  return x;\n};\nconsole.log(f());\n",
      message: namespaceBody,
      line: 4,
      column: 3,
    },
  ];

  // An `extends` expression that has no end: a `.` or a `?.` with no name
  // after it, or an operator, a `;` or a `}` where the expression starts. A block on the
  // next line was taken for the body and erased. The class that is not
  // ambient reports these with the same messages.
  const extendsWithoutEnd = [
    { desc: "a block after a dot with no name", source: `declare class C extends A.\n${block}${after}`, message: propertyAfterDot, line: 2, column: 1 },
    { desc: "a block after an optional chain with no name", source: `declare class C extends A?.\n${block}${after}`, message: propertyAfterDot, line: 2, column: 1 },
    { desc: "a block after new and a dot", source: `declare class C extends new.\n${block}${after}`, message: propertyAfterDot, line: 2, column: 1 },
    { desc: "a slash after a dot", source: `declare class C extends A. / 2 {}\n${after}`, message: propertyAfterDot, line: 1, column: 28 },
    { desc: "an operator where the expression starts", source: `declare class C extends +\n${block}${after}`, message: "Expected expression", line: 1, column: 25 },
    { desc: "a semicolon where the expression starts", source: `declare class C extends ;\n${after}`, message: "Expected expression", line: 1, column: 25 },
    { desc: "the closing brace of the enclosing block where the expression starts", source: `{ declare class C extends }\n${after}`, message: "Expected expression", line: 1, column: 27 },
  ];

  // After a module's string, a token that is neither its `{` nor the end of a
  // statement, on the string's line: refused with and without ASI.
  const stringModuleOneLine = [
    { desc: "a statement on the string's line", source: "let x = 0; declare module \"m\" x = 1;\n", line: 1, column: 31 },
    { desc: "an extends clause after the string", source: `declare module "m" extends\n${after}`, line: 1, column: 20 },
    { desc: "an equals sign after the string", source: `declare module "m" = 1;\n${after}`, line: 1, column: 20 },
    { desc: "a parenthesis after the string", source: `declare module "m" (1);\n${after}`, line: 1, column: 20 },
    { desc: "a dot after the string", source: `declare module "m".x;\n${after}`, line: 1, column: 19 },
    // Without ASI the '/' is a punctuator; under ASI it starts a regular
    // expression, as a statement's first token may, and that is refused too.
    { desc: "a regular expression after the string", source: `declare module "m" /x/;\n${after}`, line: 1, column: 20 },
    { desc: "a statement after an exported module's string", source: `export declare module "m" run();\n${after}`, line: 1, column: 27 },
  ];

  // A '}' after the string ends the declaration, as it ends a statement, and
  // at the top level that '}' closes nothing.
  const stringModuleBeforeBrace = { desc: "a closing brace after the string at the top level", source: `declare module "m" }\n${after}`, message: "Expected expression", line: 1, column: 20 };

  // The same on the next line: refused without ASI, where the line break ends
  // no statement. Under ASI it ends the declaration, so the line runs.
  const stringModuleLaterLine = [
    { desc: "an assignment on the line after the string", source: 'let x = 0;\ndeclare module "m"\nx = 1;\nconsole.log("x is", x);\n', line: 3, column: 1, output: "x is 1\n" },
    // Under ASI the next line's '/' starts a regular expression, as it would
    // at the start of any statement.
    {
      desc: "a regular expression on the line after the string",
      source: 'let x = 0;\ndeclare module "m"\n/x/.test("x") && (x = 1);\nconsole.log("x is", x);\n',
      line: 3,
      column: 1,
      output: "x is 1\n",
    },
    {
      desc: "an assignment in a function body on the line after the string",
      source: 'const f = () => {\n  let x = 0;\n  declare module "m"\n  x = 1;\n  return x;\n};\nconsole.log("f is", f());\n',
      line: 4,
      column: 3,
      output: "f is 1\n",
    },
  ];

  // A module named by a string as the last tokens of the source, with and
  // without the final line break: a test file cannot end on it, so it runs
  // here.
  const stringModuleEndOfSource = [
    { desc: "a module's string as the last token of the file", source: 'console.log("before");\ndeclare module "m"' },
    { desc: "a module's string before the final line break", source: 'console.log("before");\ndeclare module "m"\n' },
  ];

  const rows = [
    ...withoutClassBody.map((row) => ({ ...row, message: classBody })),
    ...afterAnEntry.map((row) => ({ ...row, message: afterImplemented })),
    ...withoutEntryName,
    ...withoutEnumBody.map((row) => ({ ...row, message: enumBody })),
    ...withoutNamespaceBody,
    ...extendsWithoutEnd,
    ...stringModuleOneLine.map((row) => ({ ...row, message: stringModuleEnd })),
    stringModuleBeforeBrace,
  ];
  for (const flags of [[], ["--compat-asi"]]) {
    for (const { desc, source, message, line, column } of rows) refused(desc, source, flags, { message, line, column });

    // With a block further down, the block was taken for the body: the lines
    // before it were erased and the one after it ran. Now nothing runs.
    const beforeBlock = [
      { head: "declare class C", message: classBody },
      { head: "declare class C implements A", message: afterImplemented },
      { head: "declare enum E", message: enumBody },
      { head: "declare namespace N", message: namespaceBody },
      { head: "declare module M", message: moduleBody },
    ];
    for (const { head, message } of beforeBlock) {
      const source = `${head}\nconsole.log("one");\nif (true) { console.log("two"); }\nconsole.log("after");\n`;
      const res = runLoaderJson(source, flags);
      const error = res.json.error;
      if (res.exitCode !== 1 || error?.type !== "SyntaxError" || error.message !== message)
        throw new Error(`${head} before a block (${mode(flags)}): expected "${message}", got exit ${res.exitCode} ${JSON.stringify(error)}`);
      if (error.line !== 2 || error.column !== 1)
        throw new Error(`${head} before a block (${mode(flags)}): expected the error at 2:1, got ${error.line}:${error.column}`);
      if (normalizeLineEndings(res.json.output) !== "")
        throw new Error(`${head} before a block (${mode(flags)}): nothing should run, got ${JSON.stringify(res.json.output)}`);
    }

    for (const { desc, source } of stringModuleEndOfSource) {
      const res = runLoaderJson(source, flags);
      if (res.exitCode !== 0 || res.json.ok !== true || normalizeLineEndings(res.json.output) !== "before\n")
        throw new Error(`${desc} (${mode(flags)}): should print "before", got exit ${res.exitCode} ${JSON.stringify(res.json.error ?? res.json.output)}`);
    }
  }
  for (const { desc, source, line, column, output } of stringModuleLaterLine) {
    refused(desc, source, [], { message: stringModuleEnd, line, column });
    const res = runLoaderJson(source, ["--compat-asi"]);
    if (res.exitCode !== 0 || normalizeLineEndings(res.json.output) !== output)
      throw new Error(`${desc} (--compat-asi): should print ${JSON.stringify(output)}, got exit ${res.exitCode} ${JSON.stringify(res.json.error ?? res.json.output)}`);
  }

  // Each caller reaches the skip from a file too: for each message, the first
  // row above that starts with `export` and the first that starts with
  // `declare` run as `case.js` and `case.ts` as well.
  const fileRows = new Map<string, (typeof rows)[number]>();
  for (const row of rows) {
    const caller = /^(export|declare) /.exec(row.source)?.[1];
    if (caller != null && !fileRows.has(`${caller} ${row.message}`)) fileRows.set(`${caller} ${row.message}`, row);
  }
  const tmp = mkdtemp("goccia-ambient-body-");
  try {
    for (const { desc, source, message, line, column } of fileRows.values())
      for (const { where, args } of sourceInputs(tmp, source).filter(({ where }) => where !== "stdin"))
        assertSyntaxError("", `${desc}: ${JSON.stringify(source)} (${where})`, args, { message, line, column });
  } finally {
    clean(tmp);
  }

  // The error shows where the declaration stopped and offers a way out, in
  // the text a person reads: the caret and the suggestion are not part of the
  // JSON error that the checks above read.
  const shown = (source: string, expected: string[]) => {
    const res = runLoaderText(source);
    const missing = expected.filter((text) => !res.text.includes(text));
    if (res.exitCode !== 1 || missing.length > 0)
      throw new Error(`${JSON.stringify(source)} should exit 1 and show ${JSON.stringify(missing)}, got ${res.exitCode}: ${res.text}`);
  };
  shown(`declare class C\n${after}`, [
    `SyntaxError: ${classBody}\n`,
    "Suggestion: Add '{' to start the class body\n",
    "--> <stdin>:2:1\n",
    '   2 | console.log("after");\n     | ^\n',
  ]);
  shown("declare class C implements A extends B {}\n", [
    `SyntaxError: ${afterImplemented}\n`,
    "Suggestion: Put the 'extends' clause before 'implements' (e.g., class Foo extends Bar implements Baz { ... })\n",
  ]);
  shown("declare class C implements {}\n", [
    `SyntaxError: ${nameAfterImplements}\n`,
    "Suggestion: Provide the name of an interface to implement (e.g., class Foo implements Bar { ... })\n",
  ]);
  shown("declare enum E;\n", [
    `SyntaxError: ${enumBody}\n`,
    "Suggestion: Add '{' to start the enum body (e.g., enum Color { Red = 0, Green = 1 })\n",
  ]);
  shown("declare namespace N;\n", [
    `SyntaxError: ${namespaceBody}\n`,
    "Suggestion: Add '{' to start the body (e.g., declare namespace Shapes { ... })\n",
  ]);
  shown("declare namespace A. {}\n", [
    `SyntaxError: ${namespaceAfterDot}\n`,
    "Suggestion: Follow '.' with the name of the inner namespace (e.g., declare namespace Outer.Inner { ... })\n",
  ]);
  // A module's suggestions name a module.
  shown("declare module M;\n", [
    `SyntaxError: ${moduleBody}\n`,
    "Suggestion: Add '{' to start the body (e.g., declare module Shapes { ... })\n",
  ]);
  shown("declare module A. {}\n", [
    `SyntaxError: ${moduleAfterDot}\n`,
    "Suggestion: Follow '.' with the name of the inner module (e.g., declare module Outer.Inner { ... })\n",
  ]);
  shown('declare module "m" x;\n', [
    `SyntaxError: ${stringModuleEnd}\n`,
    "Suggestion: Add a body in braces, or a ';' to end the declaration\n",
  ]);
}

// -- An ambient class's extends expression ends after its type arguments (#3115) -

console.log("An ambient class's extends expression ends after its type arguments...");
{
  // Type arguments end an ambient class's `extends` expression unless a call's
  // `(` or a template follows them, where a class that is not ambient ends it:
  // a member, an optional chain, an element access, a non-null `!` or a second
  // list after them is `Expected "{" before class body` at that token, with
  // and without ASI. The skip used to go on through them, so the head was
  // erased with the file running on. TypeScript's parser refuses each of them
  // too (TS1477, `',' expected`), except an optional chain other than a `?.`
  // before a name (`?.()`, `?.[0]`, `?.<C>()`) and a `[0]` or `?.()` on the
  // next line, which it reads: a class that is not ambient refuses those too.
  // The declarations that are accepted are in ambient-declaration-bodies.ts
  // under tests/language/types-as-comments.
  const classBody = 'Expected "{" before class body';
  const after = 'console.log("after");\n';
  const block = '{ console.log("block"); }\n';

  const rows = [
    { desc: "a member after the type arguments", source: `declare class C extends A<B>.C {}\n${after}`, line: 1, column: 29 },
    { desc: "an optional member after the type arguments", source: `declare class C extends A<B>?.C {}\n${after}`, line: 1, column: 29 },
    { desc: "an element access after the type arguments", source: `declare class C extends A<B>[0] {}\n${after}`, line: 1, column: 29 },
    { desc: "an optional call after the type arguments", source: `declare class C extends A<B>?.() {}\n${after}`, line: 1, column: 29 },
    { desc: "an optional element access after the type arguments", source: `declare class C extends A<B>?.[0] {}\n${after}`, line: 1, column: 29 },
    { desc: "an optional call with type arguments after the type arguments", source: `declare class C extends A<B>?.<[C]>() {}\n${after}`, line: 1, column: 29 },
    { desc: "a non-null assertion after the type arguments", source: `declare class C extends A<B>! {}\n${after}`, line: 1, column: 29 },
    // A list that is no JSX element: on standard input and in a `.js` file a
    // `<D>` here is read as one.
    { desc: "a second type argument list", source: `declare class C extends A<B><[D]> {}\n${after}`, line: 1, column: 29 },
    { desc: "a member after a qualified name's type arguments", source: `declare class C extends A.B<D>.E {}\n${after}`, line: 1, column: 31 },
    { desc: "a member after nested type arguments closed by >>", source: `declare class C extends A<B<D>>.E {}\n${after}`, line: 1, column: 32 },
    { desc: "a member after the type arguments of a call's result", source: `declare class C extends A(1)<B>.c {}\n${after}`, line: 1, column: 32 },
    { desc: "a member on the next line", source: `declare class C extends A<B>\n.C {}\n${after}`, line: 2, column: 1 },
    { desc: "an element access on the next line", source: `declare class C extends A<B>\n[0] {}\n${after}`, line: 2, column: 1 },
    { desc: "an optional call on the next line", source: `declare class C extends A<B>\n?.() {}\n${after}`, line: 2, column: 1 },
    { desc: "a member after an exported class's type arguments", source: `export declare class C extends A<B>.C {}\n${after}`, line: 1, column: 36 },
    { desc: "a member after the type arguments in a class expression's extends clause", source: `declare class C extends class extends A<B>.C {} {}\n${after}`, line: 1, column: 43 },
    // The class that is not ambient, for comparison.
    { desc: "a member after the type arguments of a class that is not ambient", source: `class C extends A<B>.C {}\n${after}`, line: 1, column: 21 },
    { desc: "an element access after the type arguments of a class that is not ambient", source: `class C extends A<B>[0] {}\n${after}`, line: 1, column: 21 },
  ];

  const tmp = mkdtemp("goccia-ambient-extends-type-arguments-");
  try {
    for (const flags of [[], ["--compat-asi"]])
      for (const { desc, source, line, column } of rows) refused(desc, source, flags, { message: classBody, line, column }, tmp);
  } finally {
    clean(tmp);
  }
}

// -- A slash after a class's or a method's type parameters (#3113) ---------------

console.log("A slash after a class's or a method's type parameters...");
{
  // No expression starts after the `>` that closes a class's type parameters
  // (a declaration, an expression and an ambient class), a method's type
  // parameters, or the type arguments of a class's `extends` or `implements`
  // clause. The token there is read as a punctuator, so a `/` or a `/=` is
  // refused at its position with the message any other token gets there, with
  // and without ASI and on the next line too. It used to start a regular
  // expression, reported where it had no end. TypeScript reports each of them
  // at the same token. The heads that run are in class-type-parameter-heads.ts
  // under tests/language/types-as-comments and tests/language/asi.
  const classBody = 'Expected "{" before class body';
  const afterImplemented = 'Expected "," or "{" after implemented interface';
  const methodParen = 'Expected "(" after a method name';
  const after = 'console.log("after");\n';

  const rows = [
    { desc: "a slash after a class's type parameters", source: `class C<T> / 2 {}\n${after}`, message: classBody, line: 1, column: 12 },
    // A regular expression that ends was refused at its start before, and is still.
    { desc: "a regular expression after a class's type parameters", source: `class C<T> /x/ {}\n${after}`, message: classBody, line: 1, column: 12 },
    { desc: "a slash on the line after a class's type parameters", source: `class C<T>\n/ 2 {}\n${after}`, message: classBody, line: 2, column: 1 },
    { desc: "a slash-assign after a class's type parameters", source: `class C<T> /= 2 {}\n${after}`, message: classBody, line: 1, column: 12 },
    { desc: "a slash after type parameters closed by >>", source: `class C<T extends A<B>> / 2 {}\n${after}`, message: classBody, line: 1, column: 25 },
    { desc: "a slash after a class expression's type parameters", source: `const D = class <T> / 2 {};\n${after}`, message: classBody, line: 1, column: 21 },
    { desc: "a slash after the type parameters of a class expression in an extends clause", source: `class E extends class <T> / 2 {} {}\n${after}`, message: classBody, line: 1, column: 27 },
    { desc: "a slash after an ambient class's type parameters", source: `declare class C<T> / 2 {}\n${after}`, message: classBody, line: 1, column: 20 },
    { desc: "a slash after the extends type arguments", source: `class C extends B<T> / 2 {}\n${after}`, message: classBody, line: 1, column: 22 },
    { desc: "a slash on the line after the extends type arguments", source: `class C extends B<T>\n/ 2 {}\n${after}`, message: classBody, line: 2, column: 1 },
    { desc: "a slash after extends type arguments closed by >>", source: `class C extends A<B<D>> / 2 {}\n${after}`, message: classBody, line: 1, column: 25 },
    { desc: "a slash after an ambient class's extends type arguments", source: `declare class C extends B<T> / 2 {}\n${after}`, message: classBody, line: 1, column: 30 },
    { desc: "a slash after the implements type arguments", source: `class C implements I<T> / 2 {}\n${after}`, message: afterImplemented, line: 1, column: 25 },
    { desc: "a slash after the second implements entry's type arguments", source: `class C implements I<T>, J<U> / 2 {}\n${after}`, message: afterImplemented, line: 1, column: 31 },
    { desc: "a slash after a method's type parameters", source: `class C { m<T> / 2 () {} }\n${after}`, message: methodParen, line: 1, column: 16 },
    { desc: "a slash on the line after a method's type parameters", source: `class C {\n  m<T>\n  / 2 () {}\n}\n${after}`, message: methodParen, line: 3, column: 3 },
    { desc: "a slash-assign after a method's type parameters", source: `class C { m<T> /= 2 () {} }\n${after}`, message: methodParen, line: 1, column: 16 },
    { desc: "a slash after a static method's type parameters", source: `class C { static m<T> / 2 () {} }\n${after}`, message: methodParen, line: 1, column: 23 },
    { desc: "a slash after a generator method's type parameters", source: `class C { *m<T> / 2 () {} }\n${after}`, message: methodParen, line: 1, column: 17 },
  ];

  const tmp = mkdtemp("goccia-class-type-parameter-slash-");
  try {
    for (const flags of [[], ["--compat-asi"]])
      for (const { desc, source, message, line, column } of rows) refused(desc, source, flags, { message, line, column }, tmp);
  } finally {
    clean(tmp);
  }
}

// -- A slash after a declaration head's name or a function's type parameters (#3136) --

console.log("A slash after a declaration head's name or a function's type parameters...");
{
  // No expression starts in the head of a class, a class member, a function,
  // an enum or a type alias (after its name, keyword, or type parameters), so a
  // `/` or `/=` there is lexed as a punctuator and refused at its own position
  // with the message any other operator gets there, in `.js`, `.ts`, `.tsx` and
  // stdin, with and without `--compat-asi`.
  const className = "Expected class name";
  const classBody = 'Expected "{" before class body';
  const memberName = "Expected method or property name";
  const memberTail = 'Expected "(" for method, "=" for property assignment, or ";" for property declaration';
  const methodParen = 'Expected "(" after a method name';
  const getterParen = 'Expected "(" after getter name';
  const getterName = 'Expected property name after "get"';
  const setterParen = 'Expected "(" after setter name';
  const setterName = 'Expected property name after "set"';
  const accessorSemi = 'Expected ";" after accessor declaration';
  const functionName = "Expected function name";
  const functionParen = 'Expected "(" before function parameters';
  const aliasAssign = 'Expected "=" after type alias name';
  const aliasListAssign = 'Expected "=" after type alias name or its type parameters';
  const after = 'console.log("after");\n';

  const rows: { desc: string; source: string; message: string; asiMessage?: string; line: number; column: number; extraFlags?: string[] }[] = [
    // Issue #3136 table rows 1 to 9, plus `/=` forms
    { desc: "row 1: slash after class name", source: `class C / 2 {}\n${after}`, message: classBody, line: 1, column: 9 },
    { desc: "slash-assign after class name", source: `class C /= 2 {}\n${after}`, message: classBody, line: 1, column: 9 },
    { desc: "row 2: slash after anonymous class expression", source: `const D = class / 2 {};\n${after}`, message: classBody, line: 1, column: 17 },
    { desc: "slash-assign after anonymous class expression", source: `const D = class /= 2 {};\n${after}`, message: classBody, line: 1, column: 17 },
    { desc: "row 3: slash after class member name", source: `class C { m / 2 () {} }\n${after}`, message: memberTail, line: 1, column: 13 },
    { desc: "slash after an enum's name", source: `enum E / 2 {}\n${after}`, message: 'Expected "{" after enum name', line: 1, column: 8 },
    { desc: "slash-assign after class member name", source: `class C { m /= 2 () {} }\n${after}`, message: memberTail, line: 1, column: 13 },
    { desc: "row 4: slash after function name", source: `function f / 2 () {}\n${after}`, message: functionParen, line: 1, column: 12, extraFlags: ["--compat-function"] },
    { desc: "slash-assign after function name", source: `function f /= 2 () {}\n${after}`, message: functionParen, line: 1, column: 12, extraFlags: ["--compat-function"] },
    { desc: "row 5: slash after function type parameters", source: `function f<T> / 2 () {}\n${after}`, message: functionParen, line: 1, column: 15, extraFlags: ["--compat-function"] },
    { desc: "slash-assign after function type parameters", source: `function f<T> /= 2 () {}\n${after}`, message: functionParen, line: 1, column: 15, extraFlags: ["--compat-function"] },
    { desc: "row 6: slash after named function expression name", source: `const g = function f / 2 () {};\n${after}`, message: functionParen, line: 1, column: 22, extraFlags: ["--compat-function"] },
    { desc: "slash-assign after named function expression name", source: `const g = function f /= 2 () {};\n${after}`, message: functionParen, line: 1, column: 22, extraFlags: ["--compat-function"] },
    { desc: "row 7: plus after class name", source: `class C + 2 {}\n${after}`, message: classBody, line: 1, column: 9 },
    { desc: "row 8: plus after class member name", source: `class C { m + 2 () {} }\n${after}`, message: memberTail, line: 1, column: 13 },
    { desc: "row 9: plus after function name", source: `function f + 2 () {}\n${after}`, message: functionParen, line: 1, column: 12, extraFlags: ["--compat-function"] },

    // Other class heads
    { desc: "slash where class declaration name belongs", source: `class / 2 {}\n${after}`, message: className, line: 1, column: 7 },
    { desc: "slash after named class expression name", source: `const D = class C / 2 {};\n${after}`, message: classBody, line: 1, column: 19 },
    { desc: "slash after abstract class name", source: `abstract class C / 2 {}\n${after}`, message: classBody, line: 1, column: 18 },
    { desc: "slash after export default anonymous class", source: `export default class / 2 {}\n${after}`, message: classBody, line: 1, column: 22 },
    { desc: "slash after export default named class", source: `export default class C / 2 {}\n${after}`, message: classBody, line: 1, column: 24 },
    { desc: "slash after decorated class name", source: `const d = (x: any) => x;\n@d class C / 2 {}\n${after}`, message: classBody, line: 2, column: 12 },
    { desc: "slash where decorated class name belongs", source: `const d = (x: any) => x;\n@d class / 2 {}\n${after}`, message: className, line: 2, column: 10 },
    { desc: "slash after export default decorated anonymous class", source: `const d = (x: any) => x;\nexport default @d class / 2 {}\n${after}`, message: classBody, line: 2, column: 25 },

    // Other class member heads
    { desc: "slash after getter name", source: `class C { get m / 2 () {} }\n${after}`, message: getterParen, line: 1, column: 17 },
    { desc: "slash where getter name belongs", source: `class C { get / 2 () {} }\n${after}`, message: getterName, line: 1, column: 15 },
    { desc: "slash after setter name", source: `class C { set m / 2 (v) {} }\n${after}`, message: setterParen, line: 1, column: 17 },
    { desc: "slash where setter name belongs", source: `class C { set / 2 (v) {} }\n${after}`, message: setterName, line: 1, column: 15 },
    { desc: "slash after async with no method name", source: `class C { async / 2 () {} }\n${after}`, message: memberName, line: 1, column: 17 },
    { desc: "slash after async method name", source: `class C { async m / 2 () {} }\n${after}`, message: methodParen, line: 1, column: 19 },
    { desc: "slash after generator method name", source: `class C { *m / 2 () {} }\n${after}`, message: methodParen, line: 1, column: 14 },
    { desc: "slash after async generator method name", source: `class C { async *m / 2 () {} }\n${after}`, message: methodParen, line: 1, column: 20 },
    { desc: "slash where generator method name belongs", source: `class C { * / 2 () {} }\n${after}`, message: memberName, line: 1, column: 13 },
    { desc: "slash after static member name", source: `class C { static m / 2 () {} }\n${after}`, message: memberTail, line: 1, column: 20 },
    { desc: "slash where static member name belongs", source: `class C { static / 2 () {} }\n${after}`, message: memberName, line: 1, column: 18 },
    { desc: "slash after private member name", source: `class C { #m / 2 () {} }\n${after}`, message: memberTail, line: 1, column: 14 },
    { desc: "slash after string member name", source: `class C { "m" / 2 () {} }\n${after}`, message: memberTail, line: 1, column: 15 },
    { desc: "slash after numeric member name", source: `class C { 1 / 2 () {} }\n${after}`, message: memberTail, line: 1, column: 13 },
    { desc: "slash after bigint member name", source: `class C { 1n / 2 () {} }\n${after}`, message: memberTail, line: 1, column: 14 },
    { desc: "slash after computed member name", source: `const k = "m";\nclass C { [k] / 2 () {} }\n${after}`, message: memberTail, line: 2, column: 15 },
    { desc: "slash after optional member marker", source: `class C { m? / 2 () {} }\n${after}`, message: memberTail, line: 1, column: 14 },
    // An accessor takes no `?` (#3567): the error stands at the `?`.
    { desc: "slash after a getter's refused optional marker", source: `class C { get m? / 2 () {} }\n${after}`, message: getterParen, line: 1, column: 16 },
    { desc: "slash after a setter's refused optional marker", source: `class C { set m? / 2 (v) {} }\n${after}`, message: setterParen, line: 1, column: 16 },
    { desc: "slash after object-literal async method name", source: `const o = { async m / 2 () {} };\n${after}`, message: methodParen, line: 1, column: 21 },
    { desc: "slash after object-literal generator method name", source: `const o = { *m / 2 () {} };\n${after}`, message: methodParen, line: 1, column: 16 },
    { desc: "slash after object-literal async generator method name", source: `const o = { async *m / 2 () {} };\n${after}`, message: methodParen, line: 1, column: 22 },
    { desc: "slash after object-literal getter name", source: `const o = { get m / 2 () {} };\n${after}`, message: getterParen, line: 1, column: 19 },
    { desc: "slash after object-literal setter name", source: `const o = { set m / 2 (v) {} };\n${after}`, message: setterParen, line: 1, column: 19 },
    { desc: "slash after accessor member name", source: `class C { accessor m / 2 }\n${after}`, message: accessorSemi, line: 1, column: 22 },
    { desc: "slash at start of class member", source: `class C { / 2 () {} }\n${after}`, message: memberName, line: 1, column: 11 },

    // Function declarations and expressions of all four kinds
    { desc: "slash where function name belongs", source: `function / 2 () {}\n${after}`, message: functionName, line: 1, column: 10, extraFlags: ["--compat-function"] },
    { desc: "slash where generator name belongs", source: `function* / 2 () {}\n${after}`, message: functionName, line: 1, column: 11, extraFlags: ["--compat-function"] },
    { desc: "slash where async function name belongs", source: `async function / 2 () {}\n${after}`, message: functionName, line: 1, column: 16, extraFlags: ["--compat-function"] },
    { desc: "slash where async generator name belongs", source: `async function* / 2 () {}\n${after}`, message: functionName, line: 1, column: 17, extraFlags: ["--compat-function"] },
    { desc: "slash where exported function name belongs", source: `export function / 2 () {}\n${after}`, message: functionName, line: 1, column: 17, extraFlags: ["--compat-function"] },
    { desc: "slash where exported async function name belongs", source: `export async function / 2 () {}\n${after}`, message: functionName, line: 1, column: 23, extraFlags: ["--compat-function"] },
    { desc: "slash after anonymous function expression", source: `const g = function / 2 () {};\n${after}`, message: functionParen, line: 1, column: 20, extraFlags: ["--compat-function"] },
    { desc: "slash after anonymous generator expression", source: `const g = function* / 2 () {};\n${after}`, message: functionParen, line: 1, column: 21, extraFlags: ["--compat-function"] },
    { desc: "slash after named generator expression", source: `const g = function* f / 2 () {};\n${after}`, message: functionParen, line: 1, column: 23, extraFlags: ["--compat-function"] },
    { desc: "slash after anonymous async function expression", source: `const g = async function / 2 () {};\n${after}`, message: functionParen, line: 1, column: 26, extraFlags: ["--compat-function"] },
    { desc: "slash after named async function expression", source: `const g = async function f / 2 () {};\n${after}`, message: functionParen, line: 1, column: 28, extraFlags: ["--compat-function"] },
    { desc: "slash after anonymous async generator expression", source: `const g = async function* / 2 () {};\n${after}`, message: functionParen, line: 1, column: 27, extraFlags: ["--compat-function"] },
    { desc: "slash after named async generator expression", source: `const g = async function* f / 2 () {};\n${after}`, message: functionParen, line: 1, column: 29, extraFlags: ["--compat-function"] },
    { desc: "slash after anonymous function expression type parameters", source: `const g = function<T> / 2 () {};\n${after}`, message: functionParen, line: 1, column: 23, extraFlags: ["--compat-function"] },
    { desc: "slash after anonymous generator expression type parameters", source: `const g = function* <T> / 2 () {};\n${after}`, message: functionParen, line: 1, column: 25, extraFlags: ["--compat-function"] },
    { desc: "slash after anonymous async function expression type parameters", source: `const g = async function<T> / 2 () {};\n${after}`, message: functionParen, line: 1, column: 29, extraFlags: ["--compat-function"] },
    { desc: "slash after anonymous async generator expression type parameters", source: `const g = async function* <T> / 2 () {};\n${after}`, message: functionParen, line: 1, column: 31, extraFlags: ["--compat-function"] },

    // Type alias heads
    { desc: "slash after type alias name", source: `type T / 2 = number;\n${after}`, message: aliasAssign, line: 1, column: 8 },
    { desc: "slash-assign after type alias name", source: `type T /= 2;\n${after}`, message: aliasAssign, line: 1, column: 8 },
    { desc: "slash after type alias type parameters", source: `type T<U> / 2 = number;\n${after}`, message: aliasListAssign, line: 1, column: 11 },
    { desc: "slash-assign after type alias type parameters", source: `type T<U> /= 2;\n${after}`, message: aliasListAssign, line: 1, column: 11 },
    { desc: "two slashes after type alias name", source: `type T / a / b = number;\n${after}`, message: aliasAssign, line: 1, column: 8 },
    { desc: "slash-assign and slash after type alias name", source: `type T /= a / b;\n${after}`, message: aliasAssign, line: 1, column: 8 },
    { desc: "two slashes after type alias type parameters", source: `type T<U> / a / b = U;\n${after}`, message: aliasListAssign, line: 1, column: 11 },

    // The slash on the line after the head
    { desc: "slash on the line after a class name", source: `class C\n/ 2 {}\n${after}`, message: classBody, line: 2, column: 1 },
    { desc: "slash on the line after a function name", source: `function f\n/ 2 () {}\n${after}`, message: functionParen, line: 2, column: 1, extraFlags: ["--compat-function"] },
    // Under ASI the line break ends the field `m`, and a member starts at the slash.
    { desc: "slash on the line after a class member name", source: `class C {\n m\n / 2 () {}\n}\n${after}`, message: memberTail, asiMessage: memberName, line: 3, column: 2 },
    { desc: "slash on the line after a type alias name", source: `type T\n/ a / b = number;\n${after}`, message: aliasAssign, line: 2, column: 1 },
  ];

  const tmp = mkdtemp("goccia-declaration-head-slash-");
  try {
    for (const asi of [[], ["--compat-asi"]]) {
      for (const { desc, source, message: plainMessage, asiMessage, line, column, extraFlags } of rows) {
        const flags = [...(extraFlags ?? []), ...asi];
        const message = asi.length > 0 ? asiMessage ?? plainMessage : plainMessage;
        refused(desc, source, flags, { message, line, column }, tmp);
        const tsxPath = join(tmp, "case.tsx");
        writeFileSync(tsxPath, source);
        assertSyntaxError("", `${desc}: ${JSON.stringify(source)} (case.tsx, ${mode(flags)})`, [...flags, tsxPath], { message, line, column });
      }
    }
  } finally {
    clean(tmp);
  }
}

// -- Excess ">" closing a declaration head's type list (#3137) --

console.log('Excess ">" closing a declaration head\'s type list...');
{
  // When the `>` that closes a declaration head's type parameter list or
  // heritage type argument list is the first character of `>>`, `>>>`, `>>=` or
  // `>>>=`, the list closes at that `>` and the head reports the leftover token
  // (`>`, `>>`, `>=` or `>>=`) with its own SyntaxError, in `.js`, `.ts`,
  // `.tsx` and stdin, with and without `--compat-asi`.
  const classBody = 'Expected "{" before class body';
  const interfaceBody = 'Expected "{" before interface body';
  const afterExtended = 'Expected "," or "{" after extended interface';
  const afterImplemented = 'Expected "," or "{" after implemented interface';
  const methodParen = 'Expected "(" after a method name';
  const functionParen = 'Expected "(" before function parameters';
  const after = 'console.log("after");\n';

  const rows: { desc: string; source: string; message: string; line: number; column: number; extraFlags?: string[] }[] = [
    // Issue #3137 table rows 1 to 6
    { desc: "row 1: >> after class type parameters", source: `class C<T>> {}\n${after}`, message: classBody, line: 1, column: 11 },
    { desc: "row 2: >>> after class type parameters with operand", source: `class C<T>>> 2 {}\n${after}`, message: classBody, line: 1, column: 11 },
    { desc: "row 3: >>= after class type parameters", source: `class C<T>>= 2 {}\n${after}`, message: classBody, line: 1, column: 11 },
    { desc: "row 4: >>= after interface type parameters", source: `interface I<T>>= 2 {}\n${after}`, message: interfaceBody, line: 1, column: 15 },
    { desc: "row 5: >>= after method type parameters", source: `class C { m<T>>= 2() {} }\n${after}`, message: methodParen, line: 1, column: 15 },
    { desc: "row 6: >= after class type parameters", source: `class C<T>= 2 {}\n${after}`, message: classBody, line: 1, column: 11 },
    { desc: ">>= after function type parameters", source: `function f<T>>= 2 () {}\n${after}`, message: functionParen, line: 1, column: 14, extraFlags: ["--compat-function"] },

    // `>>>=` and nested lists with one excess `>`
    { desc: ">>>= after class type parameters", source: `class C<T>>>= 2 {}\n${after}`, message: classBody, line: 1, column: 11 },
    { desc: ">>>= after interface type parameters", source: `interface I<T>>>= 2 {}\n${after}`, message: interfaceBody, line: 1, column: 15 },
    { desc: ">>>= after method type parameters", source: `class C { m<T>>>= 2() {} }\n${after}`, message: methodParen, line: 1, column: 15 },
    { desc: ">>>= after function type parameters", source: `function f<T>>>= 2 () {}\n${after}`, message: functionParen, line: 1, column: 14, extraFlags: ["--compat-function"] },
    { desc: "nested class type parameters with excess > in >>>", source: `class C<T extends A<B>>> {}\n${after}`, message: classBody, line: 1, column: 24 },
    { desc: "nested class type parameters with excess >= in >>>=", source: `class C<T extends A<B>>>= 2 {}\n${after}`, message: classBody, line: 1, column: 24 },
    { desc: "nested interface type parameters with excess > in >>>", source: `interface I<T extends A<B>>> {}\n${after}`, message: interfaceBody, line: 1, column: 28 },
    { desc: "nested method type parameters with excess > in >>>", source: `class C { m<T extends A<B>>> () {} }\n${after}`, message: methodParen, line: 1, column: 28 },
    { desc: "nested function type parameters with excess > in >>>", source: `function f<T extends A<B>>> () {}\n${after}`, message: functionParen, line: 1, column: 27, extraFlags: ["--compat-function"] },

    // Other class and heritage heads
    { desc: ">>= after ambient class type parameters", source: `declare class C<T>>= 2 {}\n${after}`, message: classBody, line: 1, column: 19 },
    { desc: ">>= after class extends type arguments", source: `class C extends B<T>>= 2 {}\n${after}`, message: classBody, line: 1, column: 21 },
    { desc: ">>= after ambient class extends type arguments", source: `declare class C extends B<T>>= 2 {}\n${after}`, message: classBody, line: 1, column: 29 },
    { desc: ">>= after class implements type arguments", source: `class C implements I<T>>= 2 {}\n${after}`, message: afterImplemented, line: 1, column: 24 },
    { desc: ">>= after ambient class implements type arguments", source: `declare class C implements I<T>>= 2 {}\n${after}`, message: afterImplemented, line: 1, column: 32 },

    // Other interface heads
    { desc: ">>= after export interface type parameters", source: `export interface I<T>>= 2 {}\n${after}`, message: interfaceBody, line: 1, column: 22 },
    { desc: ">>= after declare interface type parameters", source: `declare interface I<T>>= 2 {}\n${after}`, message: interfaceBody, line: 1, column: 23 },
    { desc: ">> after interface type parameters", source: `interface I<T>> {}\n${after}`, message: interfaceBody, line: 1, column: 15 },
    { desc: ">>> after interface type parameters", source: `interface I<T>>> {}\n${after}`, message: interfaceBody, line: 1, column: 15 },
    { desc: ">>= after interface extends type arguments", source: `interface I extends J<T>>= 2 {}\n${after}`, message: afterExtended, line: 1, column: 25 },
    { desc: ">> after interface extends type arguments", source: `interface I extends J<T>> {}\n${after}`, message: afterExtended, line: 1, column: 25 },

    // Other method heads
    { desc: ">> after method type parameters", source: `class C { m<T>> () {} }\n${after}`, message: methodParen, line: 1, column: 15 },
    { desc: ">>> after method type parameters", source: `class C { m<T>>> () {} }\n${after}`, message: methodParen, line: 1, column: 15 },
    { desc: ">>= after async method type parameters", source: `class C { async m<T>>= 2() {} }\n${after}`, message: methodParen, line: 1, column: 21 },
    { desc: ">>= after generator method type parameters", source: `class C { *m<T>>= 2() {} }\n${after}`, message: methodParen, line: 1, column: 16 },
    { desc: ">>= after async generator method type parameters", source: `class C { async *m<T>>= 2() {} }\n${after}`, message: methodParen, line: 1, column: 22 },

    // Function declarations and expressions of all four kinds
    { desc: ">> after function declaration type parameters", source: `function f<T>> () {}\n${after}`, message: functionParen, line: 1, column: 14, extraFlags: ["--compat-function"] },
    { desc: ">>> after function declaration type parameters", source: `function f<T>>> () {}\n${after}`, message: functionParen, line: 1, column: 14, extraFlags: ["--compat-function"] },
    { desc: ">>= after generator declaration type parameters", source: `function* f<T>>= 2 () {}\n${after}`, message: functionParen, line: 1, column: 15, extraFlags: ["--compat-function"] },
    { desc: ">>= after anonymous function expression type parameters", source: `const g = function<T>>= 2 () {};\n${after}`, message: functionParen, line: 1, column: 22, extraFlags: ["--compat-function"] },
    { desc: ">>= after anonymous generator expression type parameters", source: `const g = function* <T>>= 2 () {};\n${after}`, message: functionParen, line: 1, column: 24, extraFlags: ["--compat-function"] },
    { desc: ">>= after anonymous async generator expression type parameters", source: `const g = async function* <T>>= 2 () {};\n${after}`, message: functionParen, line: 1, column: 30, extraFlags: ["--compat-function"] },
  ];

  const tmp = mkdtemp("goccia-declaration-head-excess-gt-");
  try {
    for (const asi of [[], ["--compat-asi"]]) {
      for (const { desc, source, message, line, column, extraFlags } of rows) {
        const flags = [...(extraFlags ?? []), ...asi];
        refused(desc, source, flags, { message, line, column }, tmp);
        const tsxPath = join(tmp, "case.tsx");
        writeFileSync(tsxPath, source);
        assertSyntaxError("", `${desc}: ${JSON.stringify(source)} (case.tsx, ${mode(flags)})`, [...flags, tsxPath], { message, line, column });
      }
    }
  } finally {
    clean(tmp);
  }
}

// -- A slash where only a punctuator can follow (#3438) -------------------------

console.log("A slash where only a punctuator can follow...");
{
  // Where the parser asks for one particular token or for a name, and no
  // expression starts there, it reads the next token as an operator first, so
  // a `/` or `/=` there is refused at its own position with the message a `+`
  // gets, not as the start of an unterminated regular expression. Each row
  // holds for `/`, `/=` and `+`, through stdin, `.js` and `.ts`, and for `/`
  // in `.tsx`. A row on one line reads the same with `--compat-asi`, so only
  // the rows with a line break before the operator run in both modes.
  const objectEnd = 'Expected "}" after object properties';
  const propertyName = "Expected property name";
  const functionParen = 'Expected "(" before function parameters';
  const aliasListAssign = 'Expected "=" after type alias name or its type parameters';
  const after = 'console.log("after");\n';
  const module = ["--source-type=module"];

  // The last `@` stands for the operator: `/`, `/=` and `+` in turn.
  const rows: { desc: string; source: string; message: string | ((op: string) => string); line: number; column: number; extraFlags?: string[] }[] = [
    // Issue #3438 first table
    { desc: "row 1: after an object literal's shorthand property", source: `const o = { m @ 2 };\n${after}`, message: objectEnd, line: 1, column: 15 },
    { desc: "row 2: where an object literal's member name belongs", source: `const o = { @ 2 () {} };\n${after}`, message: propertyName, line: 1, column: 13 },
    { desc: "row 3: where an object literal getter's name belongs", source: `const o = { get @ 2 () {} };\n${after}`, message: propertyName, line: 1, column: 17 },
    { desc: "row 4: after a let binding", source: `let a @ 2;\n${after}`, message: 'Expected ";" after variable declaration', line: 1, column: 7 },
    { desc: "row 5: inside an object pattern", source: `const { a @ 2 } = {};\n${after}`, message: 'Expected "}" after object pattern', line: 1, column: 11 },
    { desc: "row 6: inside named imports", source: `import { a @ 2 } from "x";\n${after}`, message: 'Expected "}" after imports', line: 1, column: 12, extraFlags: module },
    { desc: "row 7: after a default import binding", source: `import a @ 2;\n${after}`, message: 'Expected "from" after import binding', line: 1, column: 10, extraFlags: module },
    { desc: "row 8: after catch", source: `try {} catch @ 2 {}\n${after}`, message: 'Expected "{" after catch clause', line: 1, column: 14 },
    { desc: "row 9: after a for loop's binding", source: `for (const a @ 2) {}\n${after}`, message: 'Expected "of" or "in" after the left-hand side of a for loop', line: 1, column: 14 },
    { desc: "row 10: after if", source: `if @ 2\n${after}`, message: 'Expected "(" after "if"', line: 1, column: 4 },
    { desc: "row 11: after a class field's type", source: `class C { x: number @ 2 }\n${after}`, message: (op) => `Unexpected "${op}" after the type "number"`, line: 1, column: 21 },
    { desc: "after an ambient function's name", source: `declare function f @ 2 (): void;\n${after}`, message: functionParen, line: 1, column: 20 },

    // Neighbours of the rows
    { desc: "after an array pattern's element", source: `const [a @ 2] = [];\n${after}`, message: 'Expected "]" after array pattern', line: 1, column: 10 },
    { desc: "after a let binding's type", source: `let a: number @ 2;\n${after}`, message: (op) => `Unexpected "${op}" after the type "number"`, line: 1, column: 15 },
    { desc: "after a function's return type", source: `function f(): number @ 2 {}\n${after}`, message: (op) => `Unexpected "${op}" after the type "number"`, line: 1, column: 22, extraFlags: ["--compat-function"] },
    { desc: "after a method's return type", source: `class C { m(): number @ 2 {} }\n${after}`, message: (op) => `Unexpected "${op}" after the type "number"`, line: 1, column: 23 },
    { desc: "after an ambient function's type parameters", source: `declare function f<T> @ 2 (): void;\n${after}`, message: functionParen, line: 1, column: 23 },
    { desc: "after a function's parameters", source: `function f() @ 2 {}\n${after}`, message: 'Expected "{" before function body', line: 1, column: 14, extraFlags: ["--compat-function"] },
    { desc: "after a parameter's type", source: `function f(a: number @ 2) {}\n${after}`, message: (op) => `Unexpected "${op}" after the type "number"`, line: 1, column: 22, extraFlags: ["--compat-function"] },
    { desc: "after a catch binding's type", source: `try {} catch (e: unknown @ 2) {}\n${after}`, message: (op) => `Unexpected "${op}" after the type "unknown"`, line: 1, column: 26 },
    { desc: "after an arrow function parameter's type", source: `const g = (a: number @ 2) => a;\n${after}`, message: (op) => `Unexpected "${op}" after the type "number"`, line: 1, column: 22 },
    { desc: "after an arrow function's return type", source: `const f = (a): number @ 2 => a;\n${after}`, message: (op) => `Unexpected "${op}" after the type "number"`, line: 1, column: 23 },
    { desc: "where a switch body's case goes", source: `switch (1) { @ }\n${after}`, message: 'Expected "case" or "default" in switch body', line: 1, column: 14 },
    { desc: "after async in an object literal", source: `const o = { async @ 2 };\n${after}`, message: propertyName, line: 1, column: 19 },
    { desc: "where a class member starts", source: `class C { x; @ 2 }\n${after}`, message: "Expected method or property name", line: 1, column: 14 },
    { desc: "after a class member's decorator", source: `const dec = (c) => c;\nclass C { @dec @ 2 m() {} }\n${after}`, message: "Expected method or property name", line: 2, column: 16 },
    { desc: "where a pattern's member name goes after a dot", source: `const x = 1;\nconsole.log(x is Math.@ 2);\n${after}`, message: 'Expected property name after "."', line: 2, column: 23 },
    { desc: "where an object pattern's key goes in a match", source: `const x = 1;\nconsole.log(x is { @ 2 });\n${after}`, message: "Expected property name in object pattern", line: 2, column: 20 },
    { desc: "after a list of exports", source: `const a = 1;\nexport { a } @ from "x";\n${after}`, message: 'Expected ";" after export declaration', line: 2, column: 14, extraFlags: module },

    // Issue #3438 second table: heads that warning mode skips
    { desc: "after a function's name in warning mode", source: `function f @ 2 () {}\n${after}`, message: functionParen, line: 1, column: 12, extraFlags: ["--warning-unsupported-features"] },
    { desc: "after a function's type parameters in warning mode", source: `function f<T> @ 2 () {}\n${after}`, message: functionParen, line: 1, column: 15, extraFlags: ["--warning-unsupported-features"] },

    // Where a name goes
    { desc: "where a let binding's name goes", source: `let @ 2;\n${after}`, message: "Expected variable name", line: 1, column: 5 },
    { desc: "where a second binding's name goes", source: `let a: number, @ 2;\n${after}`, message: "Expected variable name", line: 1, column: 16 },
    { desc: "where a for-of binding's name goes", source: `for (const @ 2 of []) {}\n${after}`, message: "Expected variable name", line: 1, column: 12 },
    { desc: "where a property's name goes after a dot", source: `const a = {};\na.@ 2;\n${after}`, message: 'Expected property name after "."', line: 2, column: 3 },
    { desc: "where a property's name goes after an optional chain", source: `const a = {};\na?.@ 2;\n${after}`, message: 'Expected property name after "."', line: 2, column: 4 },
    { desc: "where an enum member's name goes", source: `enum E { @ }\n${after}`, message: "Expected enum member name", line: 1, column: 10 },
    { desc: "where an array pattern's element goes", source: `const [@ 2] = [];\n${after}`, message: "Expected destructuring pattern", line: 1, column: 8 },
    { desc: "where an object pattern's key goes", source: `const { @ } = {};\n${after}`, message: "Expected property name in object pattern", line: 1, column: 9 },
    { desc: "where an object pattern's binding goes", source: `const { a: @ } = {};\n${after}`, message: "Expected destructuring pattern", line: 1, column: 12 },
    { desc: "where a parameter's name goes", source: `function f(@) {}\n${after}`, message: "Expected parameter name", line: 1, column: 12, extraFlags: ["--compat-function"] },
    { desc: "after a computed key", source: `const a = "k";\nconst o = { [a] @ 2 };\n${after}`, message: "Computed property names require a value", line: 2, column: 17 },
    { desc: "after continue", source: `for (const x of []) { continue @ 2; }\n${after}`, message: 'Expected ";" after continue statement', line: 1, column: 32, extraFlags: ["--compat-label"] },
    { desc: "after import", source: `import @ 2;\n${after}`, message: 'Expected "{" after "import"', line: 1, column: 8, extraFlags: module },
    { desc: "where an import's name goes", source: `import { @ } from "x";\n${after}`, message: "Expected import name", line: 1, column: 10, extraFlags: module },
    { desc: "where an import's local name goes", source: `import { a as @ } from "x";\n${after}`, message: 'Expected local name after "as"', line: 1, column: 15, extraFlags: module },
    { desc: "where an export's name goes", source: `export { @ };\n${after}`, message: "Expected export name", line: 1, column: 10, extraFlags: module },
    { desc: "where an export's exported name goes", source: `const a = 1;\nexport { a as @ };\n${after}`, message: 'Expected exported name after "as"', line: 2, column: 15, extraFlags: module },

    // The operator on the line after the token it follows
    { desc: "on the line after an object literal's shorthand property", source: `const o = { m\n@ 2 };\n${after}`, message: objectEnd, line: 2, column: 1 },
    { desc: "on the line after catch", source: `try {} catch\n@ 2 {}\n${after}`, message: 'Expected "{" after catch clause', line: 2, column: 1 },
    { desc: "on the line after a binding in an object pattern", source: `const { a\n@ 2 } = {};\n${after}`, message: 'Expected "}" after object pattern', line: 2, column: 1 },
  ];

  const tmp = mkdtemp("goccia-punctuator-slash-");
  try {
    const tsxPath = join(tmp, "case.tsx");
    for (const { desc, source: template, message: expected, line, column, extraFlags } of rows) {
      const asiModes = template.includes("\n@") ? [[], ["--compat-asi"]] : [[]];
      for (const asi of asiModes) {
        for (const op of ["/", "/=", "+"]) {
          // The last `@` (a decorator's comes before it).
          const at = template.lastIndexOf("@");
          const source = template.slice(0, at) + op + template.slice(at + 1);
          const flags = [...(extraFlags ?? []), ...asi];
          const message = typeof expected === "function" ? expected(op) : expected;
          refused(`${desc} (${op})`, source, flags, { message, line, column }, tmp);
          if (op !== "/") continue;
          writeFileSync(tsxPath, source);
          assertSyntaxError("", `${desc} (${op}): ${JSON.stringify(source)} (case.tsx, ${mode(flags)})`, [...flags, tsxPath], { message, line, column });
        }
      }
    }

    // The hint fits every annotation: a return type and a `catch` binding have
    // no `=` to compute a value after.
    const annotationHint = "Suggestion: An annotation holds only a type: move the computation out of it";
    for (const source of ["let a: number + 2;", "const f = (a): number + 2 => a;", "try {} catch (e: unknown + 2) {}"]) {
      const text = spawnSync([RUNNER, "-"], {
        stdin: new TextEncoder().encode(`${source}\n`),
        stdout: "pipe",
        stderr: "pipe",
      });
      const out = text.stdout.toString() + text.stderr.toString();
      if (!out.includes(annotationHint))
        throw new Error(`${JSON.stringify(source)} should show "${annotationHint}", got: ${out}`);
    }

    // Issue #3438 second table
    const heads: { desc: string; source: string; message: string; line: number; column: number; flags: string[] }[] = [
      { desc: "a type alias's list closed twice", source: `type T<U>> = number;\n${after}`, message: aliasListAssign, line: 1, column: 10, flags: [] },
      { desc: "a type alias's list closed by >>=", source: `type T<U>>= number;\n${after}`, message: aliasListAssign, line: 1, column: 10, flags: [] },
      { desc: "an ambient function's list closed by >>=", source: `declare function f<T>>= 2 (): void;\n${after}`, message: functionParen, line: 1, column: 22, flags: [] },
      // A type that is not complete goes on across a line break under ASI.
      { desc: "a slash on the line after a type that is not complete", source: `let x: number |\n/=a/.test("=a");\n${after}`, message: '"/=" is not valid type syntax', line: 2, column: 1, flags: ["--compat-asi"] },
      // A `>>` inside an object type closes no list there.
      { desc: "a >> inside an object type in a type alias's list", source: `type T<U extends { a: X>> }> = 1;\n${after}`, message: 'Unexpected ">>" in type syntax', line: 1, column: 24, flags: [] },
      // ADR 0332: a type that starts with a `/` is refused at it
      { desc: "a type that starts with a slash", source: `let v: / number = 1 / 2;\n${after}`, message: '"/" is not valid type syntax', line: 1, column: 8, flags: [] },
      { desc: "a type that starts with a slash-assign", source: `let v: /= number;\n${after}`, message: '"/=" is not valid type syntax', line: 1, column: 8, flags: [] },
      { desc: "an asserted type that starts with a slash", source: `const a = 8;\nconst b = a as / number / 2;\n${after}`, message: 'Expected type annotation after "as"', line: 2, column: 16, flags: [] },
    ];
    for (const { desc, source, message, line, column, flags } of heads) {
      refused(desc, source, flags, { message, line, column }, tmp);
      writeFileSync(tsxPath, source);
      assertSyntaxError("", `${desc}: ${JSON.stringify(source)} (case.tsx, ${mode(flags)})`, [...flags, tsxPath], { message, line, column });
    }

    // Every operator the rule refuses after a complete type, which `main`
    // erased with the type (ADR 0332). A type of more than one token is not
    // named.
    const casePath = join(tmp, "case.ts");
    const refusedAfterType = ["+", "-", "*", "/", "%", "**", "==", "!=", "===", "!==", "<=", "&&", "||", "??", "^", "++", "--", "+=", "-=", "*=", "/=", "%=", "**=", "??=", "&&=", "||=", "&=", "|=", "^="];
    for (const op of refusedAfterType) {
      const source = `let a: number ${op} 2;\n${after}`;
      writeFileSync(casePath, source);
      assertSyntaxError("", `operator after a type (${op}): ${JSON.stringify(source)} (case.ts)`, [casePath], { message: `Unexpected "${op}" after the type "number"`, line: 1, column: 15 });
    }
    for (const [type, column] of [["A | B", 14], ["keyof T", 16], ["typeof Math.PI", 23]] as const) {
      const source = `let a: ${type} + 1;\n${after}`;
      writeFileSync(casePath, source);
      assertSyntaxError("", `operator after the type ${type}: ${JSON.stringify(source)} (case.ts)`, [casePath], { message: 'Unexpected "+" after a type', line: 1, column });
    }
  } finally {
    clean(tmp);
  }
}

// -- declare and export type before what they declare (#3050) -------------------

console.log("declare and export type before what they declare...");
{
  // After `declare`, the words `type`, `interface`, `module`, `namespace` and
  // `abstract` are declaration keywords only before what they declare: a name,
  // or `class` after `abstract`. After `export`, `type` is one before a name,
  // a `{` or a `*`. Under ASI the name or the `class` has to be on the keyword's
  // line, as in TypeScript. Where one of these words starts no declaration,
  // `declare` is an identifier with a second word on its line, and `export`
  // has nothing to export: a SyntaxError in strict and non-strict code alike,
  // so nothing after it is erased. In strict code `interface` is a reserved
  // word (ES2026 §13.1.1), and the second word is reported as `interface;`
  // alone is.
  // A name is an identifier or one of `as`, `from`, `let` and `static`, at
  // the start of a statement, after `declare` and after `export` alike; `enum`
  // and `class` name nothing. Where `type` or `interface` starts a statement,
  // and after `export interface`, one of those four words is the name only
  // before what goes on the declaration.
  // The declarations that run are in tests/language/asi/
  // ambient-declaration-names.ts, exported-type-alias-names.ts and
  // type-declaration-names.ts, and, without ASI, in tests/language/
  // types-as-comments/ambient-declarations.js, import-export-type.js and
  // type-declaration-names.ts. The ones named `let` or `static` are in the
  // two type-declaration-names.ts files under tests/language/non-strict-mode.
  const reservedWord = (word: string) =>
    `Strict mode code must not use reserved word '${word}' as an identifier`;
  const twoWords = 'Expected ";" between expressions';
  const nothingToExport = 'Expected "{", "const", "let", or "var" after "export"';
  const block = '{ console.log("in block"); }\nconsole.log("after");\n';

  // Nothing the keyword could declare follows it, so these are refused with
  // and without ASI.
  const nothingDeclared = [
    {
      desc: "declare interface before a semicolon",
      source: `declare interface;\n${block}`,
      message: reservedWord("interface"),
      line: 1,
      column: 9,
    },
    {
      desc: "declare interface before a block on the next line",
      source: `declare interface\n${block}`,
      message: reservedWord("interface"),
      line: 1,
      column: 9,
    },
    {
      desc: "declare interface as the last tokens of the file",
      source: 'console.log("before");\ndeclare interface',
      message: reservedWord("interface"),
      line: 2,
      column: 9,
    },
    {
      desc: "declare type before a semicolon",
      source: 'declare type;\nconsole.log("after");\n',
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "declare type before an equals sign",
      source: 'declare type = 5;\nconsole.log("after");\n',
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "declare type before a reserved word",
      source: 'declare type class = number;\nconsole.log("after");\n',
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "declare type as the last tokens of the file",
      source: 'console.log("before");\ndeclare type',
      message: twoWords,
      line: 2,
      column: 9,
    },
    // `enum` and `class` name no declaration, so `type` and `interface` before
    // one are identifiers with a second word on their line, and `export` has
    // nothing to export.
    {
      desc: "a type alias named enum",
      source: 'type enum = string;\nconsole.log("after");\n',
      message: twoWords,
      line: 1,
      column: 6,
    },
    {
      desc: "a type alias named class",
      source: 'type class = string;\nconsole.log("after");\n',
      message: twoWords,
      line: 1,
      column: 6,
    },
    {
      desc: "an interface named enum",
      source: 'interface enum {}\nconsole.log("after");\n',
      message: reservedWord("interface"),
      line: 1,
      column: 1,
    },
    {
      desc: "an interface named class",
      source: 'interface class {}\nconsole.log("after");\n',
      message: reservedWord("interface"),
      line: 1,
      column: 1,
    },
    {
      desc: "an exported interface named enum",
      source: 'export interface enum {}\nconsole.log("after");\n',
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    {
      desc: "an exported interface named class",
      source: 'export interface class {}\nconsole.log("after");\n',
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    // `static` names a declaration only on the keyword's line. On the next
    // line it starts a statement of its own, where strict code reserves it.
    {
      desc: "static on the line after type",
      source: 'const type = 1;\ntype\nstatic = 4;\nconsole.log("after");\n',
      message: reservedWord("static"),
      line: 3,
      column: 1,
    },
    {
      desc: "export type before a semicolon",
      source: 'export type;\nconsole.log("after");\n',
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    {
      desc: "export type before an equals sign",
      source: 'export type = 5;\nconsole.log("after");\n',
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    {
      desc: "export type as the last tokens of the file",
      source: 'console.log("before");\nexport type',
      message: nothingToExport,
      line: 2,
      column: 8,
    },
    {
      desc: "declare namespace before a semicolon",
      source: `declare namespace;\n${block}`,
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "declare namespace before a block on the next line",
      source: `declare namespace\n${block}`,
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "declare module before a semicolon",
      source: `declare module;\n${block}`,
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "declare module before a block on the next line",
      source: `declare module\n${block}`,
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "declare abstract before a semicolon",
      source: `declare abstract;\n${block}`,
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "declare abstract before a block on the next line",
      source: `declare abstract\n${block}`,
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "an assignment on the line after declare abstract",
      source: 'let A = 0;\ndeclare abstract\nA = 7\nconsole.log("A is", A);\n',
      message: twoWords,
      line: 2,
      column: 9,
    },
    {
      desc: "export declare interface before a semicolon",
      source: `export declare interface;\n${block}`,
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    {
      desc: "export declare type before a semicolon",
      source: 'export declare type;\nconsole.log("after");\n',
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    {
      desc: "export declare namespace before a semicolon",
      source: `export declare namespace;\n${block}`,
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    {
      desc: "export declare abstract before a semicolon",
      source: `export declare abstract;\n${block}`,
      message: nothingToExport,
      line: 1,
      column: 8,
    },
  ] as const;

  // What the keyword declares is on the next line, so under ASI these are
  // refused and the next line is not erased.
  const onTheNextLine = [
    {
      desc: "an assignment on the line after declare interface",
      source: 'let I = 0;\ndeclare interface\nI = 7\nconsole.log("I is", I);\n',
      message: reservedWord("interface"),
      line: 2,
      column: 9,
    },
    {
      desc: "an assignment on the line after declare type",
      source: 'let T = 0;\ndeclare type\nT = 7\nconsole.log("T is", T);\n',
      message: twoWords,
      line: 2,
      column: 9,
    },
    {
      desc: "an assignment on the line after export type",
      source: 'let T = 0;\nexport type\nT = 7\nconsole.log("T is", T);\n',
      message: nothingToExport,
      line: 2,
      column: 8,
    },
    {
      desc: "a declared interface with its name on the next line",
      source: 'declare interface\nI { a: number }\nconsole.log("after");\n',
      message: reservedWord("interface"),
      line: 1,
      column: 9,
    },
    {
      desc: "a declared type alias with its name on the next line",
      source: 'declare type\nT = number\nconsole.log("after");\n',
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "an exported type alias with its name on the next line",
      source: 'export type\nT = number\nconsole.log("after");\n',
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    {
      desc: "an assignment on the line after declare namespace",
      source: 'let N = 0;\ndeclare namespace\nN = 7\nconsole.log("N is", N);\n',
      message: twoWords,
      line: 2,
      column: 9,
    },
    {
      desc: "a declared namespace with its name on the next line",
      source: 'declare namespace\nN { const a: number }\nconsole.log("after");\n',
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "an assignment on the line after declare module",
      source: 'let M = 0;\ndeclare module\nM = 7\nconsole.log("M is", M);\n',
      message: twoWords,
      line: 2,
      column: 9,
    },
    {
      desc: "a declared module with its string name on the next line",
      source: 'declare module\n"m" { const a: number }\nconsole.log("after");\n',
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "a class on the line after declare abstract",
      source: "declare abstract\nclass C { m(): void }\nconsole.log(typeof C);\n",
      message: twoWords,
      line: 1,
      column: 9,
    },
    {
      desc: "an assignment on the line after export declare interface",
      source: 'let I = 0;\nexport declare interface\nI = 7\nconsole.log("I is", I);\n',
      message: nothingToExport,
      line: 2,
      column: 8,
    },
    {
      desc: "an assignment on the line after export declare type",
      source: 'let T = 0;\nexport declare type\nT = 7\nconsole.log("T is", T);\n',
      message: nothingToExport,
      line: 2,
      column: 8,
    },
    {
      desc: "an assignment on the line after export declare namespace",
      source: 'let N = 0;\nexport declare namespace\nN = 7\nconsole.log("N is", N);\n',
      message: nothingToExport,
      line: 2,
      column: 8,
    },
    {
      desc: "a class on the line after export declare abstract",
      source: "export declare abstract\nclass C { m(): void }\nconsole.log(typeof C);\n",
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    {
      desc: "a line comment between declare interface and the line break",
      source: "let I = 0;\ndeclare interface // not a declaration\nI = 7\n",
      message: reservedWord("interface"),
      line: 2,
      column: 9,
    },
    {
      desc: "a comment that holds the line break after declare type",
      source: "let T = 0;\ndeclare type /* a\n  b */ T = 7\n",
      message: twoWords,
      line: 2,
      column: 9,
    },
    {
      desc: "declare type before a line break in a block",
      source: "let T = 0;\n{\n  declare type\n  T = 7\n}\n",
      message: twoWords,
      line: 3,
      column: 11,
    },
    {
      desc: "declare interface before a line break in a function body",
      source: "const f = () => {\n  let I = 0\n  declare interface\n  I = 7\n  return I\n}\n",
      message: reservedWord("interface"),
      line: 3,
      column: 11,
    },
  ] as const;

  // In non-strict code `interface` is not reserved, and `declare interface` is
  // two words on one line like the others.
  const nonStrict = [
    {
      desc: "declare interface before a semicolon in non-strict code",
      source: `declare interface;\n${block}`,
      flags: ["--compat-non-strict-mode"],
      line: 1,
    },
    {
      desc: "declare interface before a semicolon in non-strict code under ASI",
      source: `declare interface;\n${block}`,
      flags: ["--compat-asi", "--compat-non-strict-mode"],
      line: 1,
    },
    {
      desc: "an assignment on the line after declare interface in non-strict code",
      source: 'let I = 0;\ndeclare interface\nI = 7\nconsole.log("I is", I);\n',
      flags: ["--compat-asi", "--compat-non-strict-mode"],
      line: 2,
    },
  ] as const;

  // On the line of the expression before it, `implements`, `interface`,
  // `package`, `private`, `protected` or `public` is reported in strict code
  // as the reserved word, unless it is `interface` starting a declaration,
  // where the missing semicolon is the error. The other three words ES2026
  // §13.1.1 reserves there, `let`, `static` and `yield`, are reported as the
  // missing semicolon; `static` written with an escape is an identifier token
  // and is reported as the reserved word.
  const afterAnExpression = [
    {
      desc: "interface after an expression on its line",
      source: 'let x = 1;\nx interface;\nconsole.log("after");\n',
      flags: [],
      message: reservedWord("interface"),
    },
    {
      desc: "package after an expression on its line",
      source: 'let x = 1;\nx package;\nconsole.log("after");\n',
      flags: [],
      message: reservedWord("package"),
    },
    {
      desc: "implements after an expression on its line",
      source: 'let x = 1;\nx implements;\nconsole.log("after");\n',
      flags: [],
      message: reservedWord("implements"),
    },
    {
      desc: "private after an expression on its line",
      source: 'let x = 1;\nx private;\nconsole.log("after");\n',
      flags: [],
      message: reservedWord("private"),
    },
    {
      desc: "protected after an expression on its line",
      source: 'let x = 1;\nx protected;\nconsole.log("after");\n',
      flags: [],
      message: reservedWord("protected"),
    },
    {
      desc: "public after an expression on its line",
      source: 'let x = 1;\nx public;\nconsole.log("after");\n',
      flags: [],
      message: reservedWord("public"),
    },
    {
      desc: "let after an expression on its line",
      source: 'let x = 1;\nx let;\nconsole.log("after");\n',
      flags: [],
      message: twoWords,
    },
    {
      desc: "static after an expression on its line",
      source: 'let x = 1;\nx static;\nconsole.log("after");\n',
      flags: [],
      message: twoWords,
    },
    {
      desc: "yield after an expression on its line",
      source: 'let x = 1;\nx yield;\nconsole.log("after");\n',
      flags: [],
      message: twoWords,
    },
    {
      desc: "static written with an escape after an expression on its line",
      source: 'let x = 1;\nx st\\u0061tic;\nconsole.log("after");\n',
      flags: [],
      message: reservedWord("static"),
    },
    {
      desc: "an interface declaration named as after an expression on its line",
      source: 'let x = 1;\nx interface as { a: number }\nconsole.log("after");\n',
      flags: [],
      message: twoWords,
    },
    {
      desc: "an interface declaration after an expression on its line",
      source: 'let x = 1;\nx interface I { a: number }\nconsole.log("after");\n',
      flags: [],
      message: twoWords,
    },
    {
      desc: "interface after an expression on its line under ASI, its name on the next line",
      source: 'let x = 1;\nx interface\nI = 7\nconsole.log("after");\n',
      flags: ["--compat-asi"],
      message: reservedWord("interface"),
    },
    {
      desc: "interface after an expression on its line in non-strict code",
      source: 'let x = 1;\nx interface;\nconsole.log("after");\n',
      flags: ["--compat-non-strict-mode"],
      message: twoWords,
    },
    {
      desc: "a string that spells interface after an expression on its line",
      source: 'let x = 1;\nx "interface";\nconsole.log("after");\n',
      flags: [],
      message: twoWords,
    },
  ] as const;

  // Where `type` or `interface` starts a statement, and after `export
  // interface`, `as`, `from`, `let` or `static` is the declaration's name only
  // before what goes on the declaration: `=` after an alias's name and `{` or
  // `extends` after an interface's, after the name's type parameters when it
  // has them. Before anything else the line is read as it is without a
  // declaration, so no skip erases it or the block after it. A `<` there that
  // opens no type parameter list is such a case: it starts the generic
  // function type of an assertion, or closes nowhere.
  const neverClosed = '"<" in the type of this assertion is never closed';
  const wordNamesNothing = [
    {
      desc: "interface as before a type",
      source: `interface as number;\n${block}`,
      message: reservedWord("interface"),
      line: 1,
      column: 1,
    },
    {
      desc: "interface from before a semicolon",
      source: `interface from;\n${block}`,
      message: reservedWord("interface"),
      line: 1,
      column: 1,
    },
    {
      desc: "interface static before a semicolon",
      source: `interface static;\n${block}`,
      message: reservedWord("interface"),
      line: 1,
      column: 1,
    },
    {
      desc: "interface let before a semicolon",
      source: `interface let;\n${block}`,
      message: reservedWord("interface"),
      line: 1,
      column: 1,
    },
    {
      desc: "export interface as before a semicolon",
      source: `export interface as;\n${block}`,
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    {
      desc: "export interface from before a type",
      source: `export interface from number;\n${block}`,
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    {
      desc: "type let before a line break",
      source: 'type let\nx = 1\nconsole.log("after");\n',
      message: twoWords,
      line: 1,
      column: 6,
    },
    {
      desc: "type static before a semicolon",
      source: `type static;\n${block}`,
      message: twoWords,
      line: 1,
      column: 6,
    },
    {
      desc: "a variable named type before from",
      source: `let type = 0;\ntype from;\n${block}`,
      message: twoWords,
      line: 2,
      column: 6,
    },
    {
      desc: "export interface as before a generic function type",
      source: `export interface as <T>(a: T) => T;\n${block}`,
      message: nothingToExport,
      line: 1,
      column: 8,
    },
    {
      desc: "interface from before type parameters and a semicolon",
      source: `interface from <T>;\n${block}`,
      message: reservedWord("interface"),
      line: 1,
      column: 1,
    },
    {
      desc: "interface as before type parameters and an implements clause",
      source: `interface as<T> implements Object {}\n${block}`,
      message: reservedWord("interface"),
      line: 1,
      column: 1,
    },
    {
      desc: "type as before an angle bracket that never closes",
      source: `type as < 3;\n${block}`,
      message: neverClosed,
      line: 1,
      column: 9,
    },
    {
      desc: "a variable named type before from and a generic function type",
      source: `let type = 0;\ntype from <T>(a: T) => T;\n${block}`,
      message: twoWords,
      line: 2,
      column: 6,
    },
    {
      desc: "type from before type parameters and a body",
      source: `type from<T> {}\n${block}`,
      message: twoWords,
      line: 1,
      column: 6,
    },
  ] as const;

  // The same four words as names where the declaration goes on, in strict
  // code: a declared name is not checked against the words strict code
  // reserves. And `type as`, then a type, is an expression statement that is
  // evaluated.
  const kept = 'console.log("kept");\n';
  const wordNamesOrIsRead = [
    { desc: "a type alias named let", source: `type let = string;\n${kept}`, flags: [], output: "kept\n" },
    { desc: "a type alias named static", source: `type static = string;\n${kept}`, flags: [], output: "kept\n" },
    { desc: "an interface named let", source: `interface let { a: number }\n${kept}`, flags: [], output: "kept\n" },
    { desc: "an interface named static", source: `interface static {}\n${kept}`, flags: [], output: "kept\n" },
    { desc: "a generic type alias named from", source: `type from<T> = T[];\n${kept}`, flags: [], output: "kept\n" },
    { desc: "a generic interface named from", source: `interface from<T> { a: T }\n${kept}`, flags: [], output: "kept\n" },
    { desc: "an interface named as that extends", source: `interface as extends Object {}\n${kept}`, flags: [], output: "kept\n" },
    { desc: "an interface named as, its body on the next line", source: `interface as\n{ a: number }\n${kept}`, flags: [], output: "kept\n" },
    { desc: "an exported interface named from that extends", source: `export interface from extends Object {}\n${kept}`, flags: [], output: "kept\n" },
    { desc: "an exported generic interface named as", source: `export interface as<T> { a: T }\n${kept}`, flags: [], output: "kept\n" },
    { desc: "a generic type alias named as", source: `type as<T> = T[];\n${kept}`, flags: [], output: "kept\n" },
    { desc: "a generic type alias named static", source: `type static<T extends object> = T;\n${kept}`, flags: [], output: "kept\n" },
    {
      desc: "a type alias named as whose type parameters close in the token that holds its =",
      source: `type as<T extends Array<string>>= T;\n${kept}`,
      flags: [],
      output: "kept\n",
    },
    {
      desc: "a type alias named from with an object type and a function type in its type parameters",
      source: `type from<T extends { a: number; b: string }, U = (x: T) => void> = U;\n${kept}`,
      flags: [],
      output: "kept\n",
    },
    { desc: "a generic interface named as that extends", source: `interface as<T> extends Array<T> {}\n${kept}`, flags: [], output: "kept\n" },
    { desc: "a generic interface named let that extends", source: `interface let<T> extends Array<T> {}\n${kept}`, flags: [], output: "kept\n" },
    {
      desc: "a variable named type asserted as a generic function type, in a longer expression",
      source: 'let type = 0;\ntype as <T>(a: T) => T, console.log("side");\n',
      flags: [],
      output: "side\n",
    },
    {
      desc: "a variable named type asserted as a generic function type with a default, then read",
      source: 'let type = 0;\nconst f = type as <T extends Array<string>= string[]>(a: T) => T;\nconsole.log(typeof f);\n',
      flags: [],
      output: "number\n",
    },
    {
      desc: "a variable named type asserted as a type, in a longer expression",
      source: 'let type = 0;\ntype as number + console.log("side");\n',
      flags: [],
      output: "side\n",
    },
    {
      desc: "a variable named interface asserted as a type in non-strict code",
      source: `var interface = 1;\ninterface as number;\n${block}`,
      flags: ["--compat-non-strict-mode", "--compat-var"],
      output: "in block\nafter\n",
    },
    {
      desc: "a variable named interface asserted as a generic function type in non-strict code",
      source: `var interface = 1;\ninterface as <T>(a: T) => T;\n${block}`,
      flags: ["--compat-non-strict-mode", "--compat-var"],
      output: "in block\nafter\n",
    },
  ] as const;

  const tmp = mkdtemp("goccia-declare-name-");
  try {
    for (const flags of [[], ["--compat-asi"]])
      for (const { desc, source, message, line, column } of wordNamesNothing)
        for (const { where, stdin, args } of sourceInputs(tmp, source))
          assertSyntaxError(stdin, `${desc} (${where}, ${flags.join(" ") || "no flags"})`,
            [...flags, ...args], { messageIncludes: message, line, column });

    for (const asi of [[], ["--compat-asi"]])
      for (const { desc, source, flags, output } of wordNamesOrIsRead)
        for (const { where, stdin, args } of sourceInputs(tmp, source)) {
          const label = `${desc} (${where}, ${[...asi, ...flags].join(" ") || "no flags"})`;
          const res = runLoaderJson(stdin, [...asi, ...flags, ...args]);
          if (res.exitCode !== 0 || res.json.ok !== true)
            throw new Error(`${label}: should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
          if (normalizeLineEndings(res.json.output) !== output)
            throw new Error(`${label}: expected ${JSON.stringify(output)}, got ${JSON.stringify(res.json.output)}`);
        }

    // With no variable named `type`, `type as string;` is the ReferenceError
    // of reading one, not an alias named `as` that would be skipped.
    for (const flags of [[], ["--compat-asi"]])
      for (const { where, stdin, args } of sourceInputs(tmp, `type as string;\n${kept}`)) {
        const label = `type as a type with no variable named type (${where}, ${flags.join(" ") || "no flags"})`;
        const res = runLoaderJson(stdin, [...flags, ...args]);
        if (res.exitCode !== 1 || res.json.ok !== false || res.json.error?.type !== "ReferenceError")
          throw new Error(
            `${label}: should be a ReferenceError, got exit ${res.exitCode} ok=${res.json.ok} type=${res.json.error?.type}`);
        if (res.json.error.line !== 1 || res.json.error.column !== 1)
          throw new Error(`${label}: should be reported at 1:1, got ${res.json.error.line}:${res.json.error.column}`);
      }

    for (const flags of [[], ["--compat-asi"]])
      for (const { desc, source, message, line, column } of nothingDeclared)
        for (const { where, stdin, args } of sourceInputs(tmp, source))
          assertSyntaxError(stdin, `${desc} (${where}, ${flags.join(" ") || "no flags"})`,
            [...flags, ...args], { messageIncludes: message, line, column });

    for (const { desc, source, message, line, column } of onTheNextLine)
      for (const { where, stdin, args } of sourceInputs(tmp, source))
        assertSyntaxError(stdin, `${desc} (${where})`, ["--compat-asi", ...args],
          { messageIncludes: message, line, column });

    for (const { desc, source, flags, line } of nonStrict)
      for (const { where, stdin, args } of sourceInputs(tmp, source))
        assertSyntaxError(stdin, `${desc} (${where})`, [...flags, ...args],
          { messageIncludes: twoWords, line, column: 9 });

    for (const { desc, source, flags, message } of afterAnExpression)
      for (const { where, stdin, args } of sourceInputs(tmp, source))
        assertSyntaxError(stdin, `${desc} (${where})`, [...flags, ...args],
          { messageIncludes: message, line: 2, column: 3 });
  } finally {
    clean(tmp);
  }
}

// -- A type-only export is read as an export form (#3066) -----------------------

console.log("A type-only export is read as an export form...");
{
  // `export type { A }`, `export type { A } from "m"`, `export type * from "m"`
  // and `export type * as ns from "m"` are read as the value exports they look
  // like and then erased, so they bind and load nothing. A fault in the form
  // of one is refused as in the value export, with the same message at the
  // same token. Before, the statement was skipped to its `;`, and whatever
  // stood before that was erased with it. Each refused case is run a second
  // time as the value export it is without ` type`, unless `valueForm` says
  // it has none.
  // The forms that run are in tests/language/asi/
  // type-only-export-line-breaks.ts, type-only-export-ends.ts and
  // type-only-export-names.js and, without ASI, in tests/language/
  // types-as-comments/type-only-exports.ts and import-export-type.js. Every
  // refused case is run here with and without ASI: one refused for its
  // missing `;` shows what the same source does under ASI, where it runs or
  // is refused elsewhere.
  const afterExport = 'Expected ";" after export declaration';
  const afterReExport = 'Expected ";" after re-export declaration';
  const exportName = "Expected export name";
  const closingBrace = 'Expected "}" after exports';
  const fromAfterWildcard = 'Expected "from" after wildcard export';
  const modulePath = 'Expected module path after "from"';
  const counter = "let n = 0; const f = () => { n++; };\n";
  const count = 'console.log("n =", n);\n';
  const after = 'console.log("after");\n';

  type Refused = {
    desc: string;
    source: string;
    message: string;
    line: number;
    column: number;
    valueForm?: false;
  };

  // Refused with and without ASI: the fault is on the statement's own line,
  // or it is a token no line break excuses.
  const refused: Refused[] = [
    // Code after the statement, where a `;` is missing.
    {
      desc: "a call after a specifier list",
      source: `${counter}type A = 1;\nexport type { A } f();\n${count}`,
      message: afterExport,
      line: 3,
      column: 19,
    },
    {
      desc: "a call after a wildcard's module path",
      source: `${counter}export type * from "./x.js" f();\n${count}`,
      message: afterReExport,
      line: 2,
      column: 29,
    },
    {
      desc: "a call after a specifier list's module path",
      source: `${counter}export type { A } from "./x.js" f();\n${count}`,
      message: afterReExport,
      line: 2,
      column: 33,
    },
    {
      desc: "a call after a named wildcard's module path",
      source: `${counter}export type * as ns from "./x.js" f();\n${count}`,
      message: afterReExport,
      line: 2,
      column: 35,
    },
    {
      desc: "a call after import attributes",
      source: `${counter}export type * from "./x.json" with { type: "json" } f();\n${count}`,
      message: afterReExport,
      line: 2,
      column: 53,
    },
    {
      desc: "a call after an assert clause",
      source: `${counter}export type * from "./x.js" assert { "resolution-mode": "import" } f();\n${count}`,
      message: afterReExport,
      line: 2,
      column: 68,
      valueForm: false,
    },
    {
      desc: "a second type-only export on the line of the first",
      source: `type A = 1;\nexport type { A } export type { A as B };\n${after}`,
      message: afterExport,
      line: 2,
      column: 19,
    },
    {
      desc: "a call after a specifier list that starts on the line after export type",
      source: `${counter}type A = 1;\nexport type\n{ A } f();\n${count}`,
      message: afterExport,
      line: 4,
      column: 7,
    },
    {
      desc: "a call after a wildcard that starts on the line after export type",
      source: `${counter}export type\n* from "./x.js" f();\n${count}`,
      message: afterReExport,
      line: 3,
      column: 17,
    },
    {
      desc: "a module path after a specifier list without from",
      source: `type A = 1;\nexport type { A } "./x.js";\n${after}`,
      message: afterExport,
      line: 2,
      column: 19,
    },
    {
      desc: "import attributes after a specifier list without a module path",
      source: `type A = 1;\nexport type { A } with { type: "json" };\n${after}`,
      message: afterExport,
      line: 2,
      column: 19,
    },
    {
      desc: "an assert clause after a specifier list without a module path",
      source: `type A = 1;\nexport type { A } assert { type: "json" };\n${after}`,
      message: afterExport,
      line: 2,
      column: 19,
    },
    {
      desc: "a second with clause",
      source: `export type * from "./x.json" with { type: "json" } with { type: "json" };\n${after}`,
      message: afterReExport,
      line: 1,
      column: 53,
    },
    // `assert` begins an assert clause only before its braces, written out, on
    // the line of the module path. Anywhere else it is an identifier there,
    // as it is after a value export.
    {
      desc: "assert without braces after a module path",
      source: `export type * from "./x.js" assert;\n${after}`,
      message: afterReExport,
      line: 1,
      column: 29,
    },
    {
      desc: "assert before a division after a module path",
      source: `const assert = 4;\nexport type * from "./x.js" assert / 2;\n${after}`,
      message: afterReExport,
      line: 2,
      column: 29,
    },
    {
      desc: "assert written with an escape before its braces",
      source: `export type * from "./x.js" \\u0061ssert { "resolution-mode": "import" };\n${after}`,
      message: afterReExport,
      line: 1,
      column: 29,
    },
    {
      desc: "an assert clause after a value export's module path",
      source: `export * from "./x.json" assert { type: "json" };\n${after}`,
      message: afterReExport,
      line: 1,
      column: 26,
      valueForm: false,
    },
    // A specifier list that is not one.
    {
      desc: "a specifier list that holds only a comma",
      source: `export type { , };\n${after}`,
      message: exportName,
      line: 1,
      column: 15,
    },
    {
      desc: "a number in a specifier list",
      source: `export type { 1 };\n${after}`,
      message: exportName,
      line: 1,
      column: 15,
    },
    {
      desc: "a spread in a specifier list",
      source: `export type { ...A };\n${after}`,
      message: exportName,
      line: 1,
      column: 15,
    },
    {
      desc: "two names without a comma in a specifier list",
      source: `export type { A B };\n${after}`,
      message: closingBrace,
      line: 1,
      column: 17,
    },
    {
      desc: "a colon in a specifier list",
      source: `export type { A: 1 };\n${after}`,
      message: closingBrace,
      line: 1,
      column: 16,
    },
    {
      desc: "two type modifiers before a name",
      source: `export type { type type A };\n${after}`,
      message: closingBrace,
      line: 1,
      column: 25,
    },
    {
      desc: "as without a name in a specifier list",
      source: `export type { A as };\n${after}`,
      message: 'Expected exported name after "as"',
      line: 1,
      column: 20,
    },
    {
      desc: "a specifier list the file ends in",
      source: "export type { A\n",
      message: closingBrace,
      line: 2,
      column: 1,
    },
    {
      desc: "an opening brace as the last token of the file",
      source: "export type {",
      message: closingBrace,
      line: 1,
      column: 14,
    },
    // A from clause that is not one.
    {
      desc: "from without a module path after a specifier list",
      source: `export type { A } from;\n${after}`,
      message: modulePath,
      line: 1,
      column: 23,
    },
    {
      desc: "from before a name after a specifier list",
      source: `export type { A } from x;\n${after}`,
      message: modulePath,
      line: 1,
      column: 24,
    },
    {
      desc: "from on the line after a specifier list and before a statement",
      source: `type A = 1;\nexport type { A }\nfrom\n${after}`,
      message: modulePath,
      line: 4,
      column: 1,
    },
    // A wildcard that is not one.
    {
      desc: "a wildcard alone",
      source: `export type *;\n${after}`,
      message: fromAfterWildcard,
      line: 1,
      column: 14,
    },
    {
      desc: "a wildcard and from without a module path",
      source: `export type * from;\n${after}`,
      message: modulePath,
      line: 1,
      column: 19,
    },
    {
      desc: "a wildcard and a module path without from",
      source: `export type * "./x.js";\n${after}`,
      message: fromAfterWildcard,
      line: 1,
      column: 15,
    },
    {
      desc: "a wildcard before a number",
      source: `export type * 2;\n${after}`,
      message: fromAfterWildcard,
      line: 1,
      column: 15,
    },
    {
      desc: "a wildcard and as without a name",
      source: `export type * as;\n${after}`,
      message: 'Expected namespace export name after "as"',
      line: 1,
      column: 17,
    },
    {
      desc: "a wildcard named from without its from clause",
      source: `export type * as from "./x.js";\n${after}`,
      message: fromAfterWildcard,
      line: 1,
      column: 23,
    },
    {
      desc: "an = on the line after a wildcard",
      source: "export type *\n= 5\n",
      message: fromAfterWildcard,
      line: 2,
      column: 1,
    },
    {
      desc: "a wildcard as the last token of the file",
      source: "export type *",
      message: fromAfterWildcard,
      line: 1,
      column: 14,
    },
    {
      desc: "a wildcard and from as the last tokens of the file",
      source: "export type * from",
      message: modulePath,
      line: 1,
      column: 19,
    },
    {
      desc: "a wildcard and as as the last tokens of the file",
      source: "export type * as",
      message: 'Expected namespace export name after "as"',
      line: 1,
      column: 17,
    },
    // Import attributes that are not ones. A type-only export loads nothing,
    // so its attributes are read for their shape alone: a key the loader does
    // not read is not refused, and neither is a key written twice
    // (tests/language/types-as-comments/type-only-exports.ts), but a key that
    // is no IdentifierName or string is, as a value export's is. The last two
    // cases are where that ends: a value export's key is held to what the
    // loader reads and is written once.
    {
      desc: "with before a semicolon",
      source: `export type * from "./x.js" with;\n${after}`,
      message: 'Expected "{" after import attributes "with"',
      line: 1,
      column: 33,
    },
    {
      desc: "with as the last token of the file",
      source: 'export type * from "./x.js" with',
      message: 'Expected "{" after import attributes "with"',
      line: 1,
      column: 33,
    },
    {
      desc: "an import attribute whose value is a number",
      source: `export type * from "./x.js" with { type: 1 };\n${after}`,
      message: "Expected string import attribute value",
      line: 1,
      column: 42,
    },
    {
      desc: "an assert clause whose value is a number",
      source: `export type * from "./x.js" assert { type: 1 };\n${after}`,
      message: "Expected string import attribute value",
      line: 1,
      column: 44,
      valueForm: false,
    },
    {
      desc: "import attributes that are not closed",
      source: `export type * from "./x.js" with { type: "json";\n${after}`,
      message: 'Expected "}" after import attributes',
      line: 1,
      column: 48,
    },
    {
      desc: "an import attribute without its colon",
      source: `export type * from "./x.js" with { type "json" };\n${after}`,
      message: 'Expected ":" after import attribute key',
      line: 1,
      column: 41,
    },
    {
      desc: "a computed import attribute key",
      source: `export type * from "./x.js" with { ["a"]: "a" };\n${after}`,
      message: "Expected import attribute key",
      line: 1,
      column: 36,
    },
    {
      desc: "a number as an import attribute key",
      source: `export type * from "./x.js" with { 1: "a" };\n${after}`,
      message: 'Unsupported import attribute "1"',
      line: 1,
      column: 36,
    },
    {
      desc: "a key the loader does not read after a value export's module path",
      source: `export * from "./x.js" with { "resolution-mode": "import" };\n${after}`,
      message: 'Unsupported import attribute "resolution-mode"',
      line: 1,
      column: 31,
      valueForm: false,
    },
    {
      desc: "an import attribute written twice after a value export's module path",
      source: `export { A } from "./x.json" with { type: "json", type: "json" };\n${after}`,
      message: 'Duplicate import attribute "type"',
      line: 1,
      column: 51,
      valueForm: false,
    },
    // `type` written with an escape is not the keyword, before a list or a
    // wildcard as before an alias's name: `export` then has nothing to export.
    {
      desc: "type written with an escape before a specifier list",
      source: `type A = 1;\nexport t\\u0079pe { A };\n${after}`,
      message: 'Expected "{", "const", "let", or "var" after "export"',
      line: 2,
      column: 8,
      valueForm: false,
    },
    {
      desc: "type written with an escape before a wildcard",
      source: `export t\\u0079pe * from "./x.js";\n${after}`,
      message: 'Expected "{", "const", "let", or "var" after "export"',
      line: 1,
      column: 8,
      valueForm: false,
    },
  ];

  // Refused without ASI only: the statement has no `;` and the next token is
  // on a later line. Under ASI the export ends at that line break and what
  // follows it is a statement of its own, so each case says in `underAsi`
  // what it does there. All but the last run and print `output`. The last is
  // refused for another reason: its `assert` is then an identifier with `{`
  // on its line and no `;` between the two.
  type NeedsSemicolon = Refused & {
    underAsi: { output: string } | { message: string; line: number; column: number };
  };

  const needsSemicolon: NeedsSemicolon[] = [
    {
      desc: "a statement on the line after a specifier list",
      source: `type A = 1;\nexport type { A }\n${after}`,
      message: afterExport,
      line: 3,
      column: 1,
      underAsi: { output: "after\n" },
    },
    {
      desc: "a statement on the line after a specifier list's module path",
      source: `export type { A } from "./x.js"\n${after}`,
      message: afterReExport,
      line: 2,
      column: 1,
      underAsi: { output: "after\n" },
    },
    {
      desc: "a statement on the line after a wildcard's module path",
      source: `export type * from "./x.js"\n${after}`,
      message: afterReExport,
      line: 2,
      column: 1,
      underAsi: { output: "after\n" },
    },
    {
      desc: "a statement on the line after a named wildcard's module path",
      source: `export type * as ns from "./x.js"\n${after}`,
      message: afterReExport,
      line: 2,
      column: 1,
      underAsi: { output: "after\n" },
    },
    {
      desc: "a statement after a specifier list that starts on the line after export type",
      source: `type A = 1;\nexport type\n{ A }\n${after}`,
      message: afterExport,
      line: 4,
      column: 1,
      underAsi: { output: "after\n" },
    },
    {
      desc: "a statement after a wildcard that starts on the line after export type",
      source: `export type\n* from "./x.js"\n${after}`,
      message: afterReExport,
      line: 3,
      column: 1,
      underAsi: { output: "after\n" },
    },
    {
      desc: "a statement after a named wildcard that starts on the line after export type",
      source: `export type\n* as ns from "./x.js"\n${after}`,
      message: afterReExport,
      line: 3,
      column: 1,
      underAsi: { output: "after\n" },
    },
    {
      desc: "a call after a comment that holds a line break",
      source: `${counter}type A = 1;\nexport type { A } /* a\nb */ f();\n${count}`,
      message: afterExport,
      line: 4,
      column: 6,
      underAsi: { output: "n = 1\n" },
    },
    {
      desc: "assert and its braces on the line after a module path",
      source: `export type * from "./x.js"\nassert { "resolution-mode": "import" };\n${after}`,
      message: afterReExport,
      line: 2,
      column: 1,
      underAsi: { message: 'Expected ";" between expressions', line: 2, column: 8 },
    },
  ];

  // The value export a type-only case is without its ` type`, and the column
  // its fault is at there: five to the left on the line of `export type`.
  const asValueExport = ({ source, line, column }: Refused) => {
    const exportLine = source.slice(0, source.indexOf("export type")).split("\n").length;
    return {
      source: source.replace("export type", "export"),
      column: line === exportLine ? column - " type".length : column,
    };
  };

  const tmp = mkdtemp("goccia-type-only-export-");
  try {
    const assertRefused = (label: string, flags: string[], source: string, message: string, line: number, column: number) => {
      for (const { where, stdin, args } of sourceInputs(tmp, source))
        assertSyntaxError(stdin, `${label} (${where}, ${flags.join(" ") || "no flags"})`,
          [...flags, ...args], { messageIncludes: message, line, column });
    };
    // A refused case, and the value export it is without ` type`, which is
    // refused with the same message at the same token.
    const assertRefusedAsBoth = (flags: string[], refusedCase: Refused) => {
      const { desc, source, message, line, column, valueForm } = refusedCase;
      assertRefused(desc, flags, source, message, line, column);
      if (valueForm !== false) {
        const value = asValueExport(refusedCase);
        assertRefused(`${desc}, as a value export`, flags, value.source, message, line, value.column);
      }
    };
    const assertRuns = (label: string, flags: string[], source: string, output: string) => {
      for (const { where, stdin, args } of sourceInputs(tmp, source)) {
        const res = runLoaderJson(stdin, [...flags, ...args]);
        const full = `${label} (${where}, ${flags.join(" ") || "no flags"})`;
        if (res.exitCode !== 0 || res.json.ok !== true)
          throw new Error(`${full}: should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
        if (normalizeLineEndings(res.json.output) !== output)
          throw new Error(`${full}: expected ${JSON.stringify(output)}, got ${JSON.stringify(res.json.output)}`);
      }
    };

    for (const flags of [[], ["--compat-asi"]])
      for (const refusedCase of refused) assertRefusedAsBoth(flags, refusedCase);

    for (const { underAsi, ...refusedCase } of needsSemicolon) {
      assertRefusedAsBoth([], refusedCase);
      if ("output" in underAsi) assertRuns(refusedCase.desc, ["--compat-asi"], refusedCase.source, underAsi.output);
      else assertRefusedAsBoth(["--compat-asi"], { ...refusedCase, ...underAsi });
    }
  } finally {
    clean(tmp);
  }
}

// -- declare enum, class and function before their name (#3064) -----------------

console.log("declare enum, class and function before their name...");
{
  // After `declare`, an `enum`, a `class` and a `function` declare a name: an
  // identifier or one of `as`, `from`, `let` and `static`, on the keyword's
  // line or a later one, with and without ASI, as in TypeScript. Any other
  // token where the name belongs is a SyntaxError reported at that token
  // (`Expected enum name`, `Expected class name`, `Expected function name`),
  // so nothing after the keyword is erased: not the block that follows it, and
  // not the statements up to the next semicolon. A class's `implements` is its name only where no word
  // follows it: before an identifier or a keyword it begins the clause of a
  // class with no name, as TypeScript reads it.
  // `declare const;`, `declare let;` and `declare var;` name nothing and hide
  // nothing, so they are skipped.
  // More declarations that run are in ambient-enum-class-function-names.ts
  // under tests/language/types-as-comments and under tests/language/asi.
  const enumName = "Expected enum name";
  const className = "Expected class name";
  const functionName = "Expected function name";
  const reservedDebugger = 'Unexpected reserved word "debugger"';
  const escapedKeyword = "Keyword must not contain escaped characters";
  const after = 'console.log("after");\n';
  const block = `{ console.log("in block"); }\n${after}`;

  // One case per shape and keyword form: a SyntaxError is checked only here.
  const noName = [
    // The keyword before a semicolon, a parameter list or a block, on its line
    // and on the next one, where the block is what the old skip erased.
    { desc: "declare enum before a semicolon", source: `declare enum;\n${after}`, message: enumName, line: 1, column: 13 },
    { desc: "declare class before a semicolon", source: `declare class;\n${after}`, message: className, line: 1, column: 14 },
    {
      desc: "declare function before a semicolon",
      source: `declare function;\n${after}`,
      message: functionName,
      line: 1,
      column: 17,
    },
    {
      desc: "declare function before a parameter list",
      source: `declare function (a: number): void;\n${after}`,
      message: functionName,
      line: 1,
      column: 18,
    },
    { desc: "declare class before a block", source: `declare class ${block}`, message: className, line: 1, column: 15 },
    {
      desc: "declare enum before a block on the next line",
      source: `declare enum\n${block}`,
      message: enumName,
      line: 2,
      column: 1,
    },
    {
      desc: "declare class before a block on the next line",
      source: `declare class\n${block}`,
      message: className,
      line: 2,
      column: 1,
    },
    {
      desc: "declare function before a block on the next line",
      source: `declare function\n${block}`,
      message: functionName,
      line: 2,
      column: 1,
    },
    // `const` before `enum`, `abstract` before `class`, and a generator's `*`.
    {
      desc: "declare const enum before a semicolon",
      source: `declare const enum;\n${after}`,
      message: enumName,
      line: 1,
      column: 19,
    },
    {
      desc: "declare abstract class before a semicolon",
      source: `declare abstract class;\n${after}`,
      message: className,
      line: 1,
      column: 23,
    },
    {
      desc: "declare function* before a semicolon",
      source: `declare function*;\n${after}`,
      message: functionName,
      line: 1,
      column: 18,
    },
    {
      desc: "declare function * before a block on the next line",
      source: `declare function *\n${block}`,
      message: functionName,
      line: 2,
      column: 1,
    },
    // After `export`.
    { desc: "export declare enum before a semicolon", source: `export declare enum;\n${after}`, message: enumName, line: 1, column: 20 },
    {
      desc: "export declare class before a block on the next line",
      source: `export declare class\n${block}`,
      message: className,
      line: 2,
      column: 1,
    },
    {
      desc: "export declare function before a parameter list",
      source: `export declare function (a: number): void;\n${after}`,
      message: functionName,
      line: 1,
      column: 25,
    },
    // Type parameters or a heritage clause where the name belongs.
    {
      desc: "declare class before type parameters",
      source: `declare class <T> {}\n${after}`,
      message: className,
      line: 1,
      column: 15,
    },
    // A `/` where the name belongs is a punctuator: it starts no regular
    // expression, so one that never ends is not what is reported.
    { desc: "declare enum before a slash", source: `declare enum / 2;\n${after}`, message: enumName, line: 1, column: 14 },
    {
      desc: "declare function* before a slash",
      source: `declare function* / 2;\n${after}`,
      message: functionName,
      line: 1,
      column: 19,
    },
    // A reserved word names nothing.
    { desc: "a declared enum named class", source: `declare enum class { A }\n${after}`, message: enumName, line: 1, column: 14 },
    {
      desc: "a declared class named extends",
      source: `declare class extends Object {}\n${after}`,
      message: className,
      line: 1,
      column: 15,
    },
    {
      desc: "a declared function named null",
      source: `declare function null(): void;\n${after}`,
      message: functionName,
      line: 1,
      column: 18,
    },
    // `debugger`, and a reserved word written with an escape, reach the parser
    // as identifiers and name nothing either (ES2026 §12.7.2).
    {
      desc: "a declared enum named debugger",
      source: `declare enum debugger { A }\n${after}`,
      message: reservedDebugger,
      line: 1,
      column: 14,
    },
    {
      desc: "a declared class named debugger",
      source: `declare class debugger {}\n${after}`,
      message: reservedDebugger,
      line: 1,
      column: 15,
    },
    {
      desc: "a declared function named debugger",
      source: `declare function debugger(): void;\n${after}`,
      message: reservedDebugger,
      line: 1,
      column: 18,
    },
    {
      desc: "a declared enum named class with an escape",
      source: `declare enum \\u0063lass { A }\n${after}`,
      message: escapedKeyword,
      line: 1,
      column: 14,
    },
    {
      desc: "a declared class named enum with an escape",
      source: `declare class \\u0065num {}\n${after}`,
      message: escapedKeyword,
      line: 1,
      column: 15,
    },
    {
      desc: "a declared function named void with an escape",
      source: `declare function v\\u006fid(): void;\n${after}`,
      message: escapedKeyword,
      line: 1,
      column: 18,
    },
    // `implements` before a word begins the clause of a class with no name,
    // whatever follows the word, and is reported at `implements`.
    {
      desc: "a declared class with an implements clause where its name belongs",
      source: `declare class implements I {}\n${after}`,
      message: className,
      line: 1,
      column: 15,
    },
    {
      desc: "a declared class with implements before a keyword",
      source: `declare class implements extends B {}\n${after}`,
      message: className,
      line: 1,
      column: 15,
    },
    {
      desc: "a declared class with implements before a word on the next line",
      source: `declare class implements\nI {}\n${after}`,
      message: className,
      line: 1,
      column: 15,
    },
    {
      desc: "a declared class with an implements clause on the next line",
      source: `declare class\nimplements I\n${block}`,
      message: className,
      line: 2,
      column: 1,
    },
    // The end of the source where the name belongs.
    {
      desc: "declare enum as the last tokens of the file",
      source: 'console.log("before");\ndeclare enum',
      message: enumName,
      line: 2,
      column: 13,
    },
    {
      desc: "declare function* as the last tokens of the file",
      source: 'console.log("before");\ndeclare function*',
      message: functionName,
      line: 2,
      column: 18,
    },
    {
      desc: "declare enum before the file's last line break",
      source: 'console.log("before");\ndeclare enum\n',
      message: enumName,
      line: 3,
      column: 1,
    },
    // A comment is no name.
    {
      desc: "declare enum before a comment and a semicolon",
      source: `declare enum /* no name */ ;\n${after}`,
      message: enumName,
      line: 1,
      column: 28,
    },
    {
      desc: "declare class before a comment and a block on the next line",
      source: `declare class // no name\n${block}`,
      message: className,
      line: 2,
      column: 1,
    },
    // Inside a function body and a block, and before a closing brace.
    {
      desc: "declare class in a function body",
      source: `const f = () => {\n  declare class;\n};\n${after}`,
      message: className,
      line: 2,
      column: 16,
    },
    {
      desc: "declare function before a closing brace",
      source: `{ declare function }\n${after}`,
      message: functionName,
      line: 1,
      column: 20,
    },
  ];

  const tmp = mkdtemp("goccia-declare-enum-class-function-");
  try {
    for (const flags of [[], ["--compat-asi"]]) {
      for (const { desc, source, message, line, column } of noName)
        for (const { where, stdin, args } of sourceInputs(tmp, source))
          assertSyntaxError(stdin, `${desc} (${where}, ${flags.join(" ") || "no flags"})`,
            [...flags, ...args], { messageIncludes: message, line, column });

      // A `/` is no word, so `implements` before it is the class's name, and the
      // `/` after the name is refused where the class's body belongs (#3108), so
      // the statement after it is not erased.
      for (const { where, stdin, args } of sourceInputs(tmp, `declare class implements / 2;\n${after}`))
        assertSyntaxError(stdin, `a declared class named implements before a slash (${where}, ${flags.join(" ") || "no flags"})`,
          [...flags, ...args], { messageIncludes: 'Expected "{" before class body', line: 1, column: 26 });
    }
  } finally {
    clean(tmp);
  }
}

// -- The name of an interface, a type alias, a namespace or a module (#3121, #3114)

console.log("The name of an interface, a type alias, a namespace or a module...");
{
  // The name of an interface, a type alias, a namespace and a module binds
  // nothing at run time, so it is checked as an ambient declaration's name is
  // (#3064): `debugger` and a reserved word written with a Unicode escape are a
  // SyntaxError at the name, worded as they are after `declare enum`, with and
  // without ASI, so nothing after the declaration is erased. TypeScript reports
  // each of them too (TS2427, TS2457, TS2819, TS1359). A namespace's parts
  // after a `.` may be reserved words, and only a module is named by a string:
  // a string after `namespace` is `Expected namespace name`, TypeScript's
  // `Identifier expected`. An escape that spells no reserved word is a name, and
  // so are the words only strict code reserves; those that run are in
  // declaration-name-words.ts under tests/language/types-as-comments.
  const reservedDebugger = 'Unexpected reserved word "debugger"';
  const escapedKeyword = "Keyword must not contain escaped characters";
  const namespaceName = "Expected namespace name";
  const after = 'console.log("after");\n';

  const rows = [
    { desc: "an interface named if with an escape", source: `interface \\u0069f {}\n${after}`, message: escapedKeyword, line: 1, column: 11 },
    { desc: "an interface named class with an escape", source: `interface \\u0063lass {}\n${after}`, message: escapedKeyword, line: 1, column: 11 },
    { desc: "an interface named debugger", source: `interface debugger {}\n${after}`, message: reservedDebugger, line: 1, column: 11 },
    { desc: "an interface named debugger with an escape", source: `interface \\u0064ebugger {}\n${after}`, message: reservedDebugger, line: 1, column: 11 },
    { desc: "an exported interface named if with an escape", source: `export interface \\u0069f {}\n${after}`, message: escapedKeyword, line: 1, column: 18 },
    { desc: "an ambient interface named if with an escape", source: `declare interface \\u0069f {}\n${after}`, message: escapedKeyword, line: 1, column: 19 },
    { desc: "an exported ambient interface named debugger", source: `export declare interface debugger {}\n${after}`, message: reservedDebugger, line: 1, column: 26 },
    { desc: "a default-exported interface named if with an escape", source: `export default interface \\u0069f {}\n${after}`, message: escapedKeyword, line: 1, column: 26 },
    { desc: "a default-exported interface named debugger", source: `export default interface debugger {}\n${after}`, message: reservedDebugger, line: 1, column: 26 },
    { desc: "an interface with type parameters named new with an escape", source: `interface \\u006eew<T> {}\n${after}`, message: escapedKeyword, line: 1, column: 11 },
    { desc: "an interface with an extends list named void with an escape", source: `interface v\\u006fid extends A {}\n${after}`, message: escapedKeyword, line: 1, column: 11 },
    { desc: "a type alias named if with an escape", source: `type \\u0069f = number;\n${after}`, message: escapedKeyword, line: 1, column: 6 },
    { desc: "a type alias named debugger", source: `type debugger = number;\n${after}`, message: reservedDebugger, line: 1, column: 6 },
    { desc: "an exported type alias named if with an escape", source: `export type \\u0069f = number;\n${after}`, message: escapedKeyword, line: 1, column: 13 },
    { desc: "an ambient type alias named if with an escape", source: `declare type \\u0069f = number;\n${after}`, message: escapedKeyword, line: 1, column: 14 },
    { desc: "an exported ambient type alias named typeof with an escape", source: `export declare type \\u0074ypeof = number;\n${after}`, message: escapedKeyword, line: 1, column: 21 },
    { desc: "a type alias with type parameters named this with an escape", source: `type \\u0074his<T> = T;\n${after}`, message: escapedKeyword, line: 1, column: 6 },
    // The name is checked before the rest of the declaration is read.
    { desc: "a type alias named debugger with no =", source: `type debugger;\n${after}`, message: reservedDebugger, line: 1, column: 6 },
    { desc: "an interface named debugger with no body", source: `interface debugger\n${after}`, message: reservedDebugger, line: 1, column: 11 },
    // In a block and in a function body.
    { desc: "an interface named debugger in a block", source: `{ interface debugger {} }\n${after}`, message: reservedDebugger, line: 1, column: 13 },
    { desc: "a type alias named if with an escape in a function body", source: `const f = () => {\n  type \\u0069f = number;\n};\n${after}`, message: escapedKeyword, line: 2, column: 8 },
    // The first name of a namespace and of a module named by an identifier.
    { desc: "a namespace named debugger", source: `declare namespace debugger {}\n${after}`, message: reservedDebugger, line: 1, column: 19 },
    { desc: "a module named debugger", source: `declare module debugger {}\n${after}`, message: reservedDebugger, line: 1, column: 16 },
    { desc: "an exported namespace named debugger", source: `export declare namespace debugger {}\n${after}`, message: reservedDebugger, line: 1, column: 26 },
    { desc: "a namespace named class with an escape", source: `declare namespace \\u0063lass {}\n${after}`, message: escapedKeyword, line: 1, column: 19 },
    { desc: "a module named if with an escape", source: `declare module \\u0069f {}\n${after}`, message: escapedKeyword, line: 1, column: 16 },
    { desc: "a namespace named debugger with an escape", source: `declare namespace \\u0064ebugger {}\n${after}`, message: reservedDebugger, line: 1, column: 19 },
    { desc: "a dotted namespace whose first part is debugger", source: `declare namespace debugger.Inner {}\n${after}`, message: reservedDebugger, line: 1, column: 19 },
    { desc: "a dotted module whose first part is enum with an escape", source: `declare module \\u0065num.Inner.Last {}\n${after}`, message: escapedKeyword, line: 1, column: 16 },
    { desc: "a namespace named debugger with no body", source: `declare namespace debugger\n${after}`, message: reservedDebugger, line: 1, column: 19 },
    { desc: "a namespace named debugger in a block", source: `{ declare namespace debugger {} }\n${after}`, message: reservedDebugger, line: 1, column: 21 },
    // A keyword after `namespace` begins no declaration: the line is `declare`
    // and a second word, as `declare interface class {}` is.
    { desc: "a namespace named class", source: `declare namespace class {}\n${after}`, message: 'Expected ";" between expressions', line: 1, column: 9 },
    // A string after `namespace`, which only a module may have.
    { desc: "a namespace named by a string", source: `declare namespace "m" {}\n${after}`, message: namespaceName, line: 1, column: 19 },
    { desc: "a namespace named by a string with no body", source: `declare namespace "m";\n${after}`, message: namespaceName, line: 1, column: 19 },
    { desc: "an exported namespace named by a string", source: `export declare namespace 'm' {}\n${after}`, message: namespaceName, line: 1, column: 26 },
    { desc: "a namespace named by a string in a function body", source: `const f = () => {\n  declare namespace "m" {}\n};\n${after}`, message: namespaceName, line: 2, column: 21 },
  ];

  // The name on the line after the keyword. Without ASI it names the
  // declaration. Under ASI it does so only after `export default interface`:
  // elsewhere the keyword before the line break begins no declaration and the
  // line is a SyntaxError of its own, except that an escaped `if` that starts a
  // line after `type` is refused as the identifier it is there.
  const laterLine = [
    { desc: "an interface named if with an escape on the next line", source: `interface\n\\u0069f {}\n${after}`, message: escapedKeyword, line: 2, column: 1 },
    { desc: "a type alias named debugger on the next line", source: `type\ndebugger = number;\n${after}`, message: reservedDebugger, line: 2, column: 1 },
    { desc: "an ambient interface named debugger on the next line", source: `declare interface\ndebugger {}\n${after}`, message: reservedDebugger, line: 2, column: 1 },
    { desc: "a namespace named debugger on the next line", source: `declare namespace\ndebugger {}\n${after}`, message: reservedDebugger, line: 2, column: 1 },
    { desc: "a module named class with an escape on the next line", source: `declare module\n\\u0063lass {}\n${after}`, message: escapedKeyword, line: 2, column: 1 },
    { desc: "a namespace named by a string on the next line", source: `declare namespace\n"m" {}\n${after}`, message: namespaceName, line: 2, column: 1 },
  ];
  const laterLineEveryMode = [
    { desc: "a default-exported interface named if with an escape on the next line", source: `export default interface\n\\u0069f {}\n${after}`, message: escapedKeyword, line: 2, column: 1 },
    { desc: "a type alias named if with an escape on the next line", source: `type\n\\u0069f = number;\n${after}`, message: escapedKeyword, line: 2, column: 1 },
  ];

  const tmp = mkdtemp("goccia-type-declaration-name-");
  try {
    for (const flags of [[], ["--compat-asi"]]) {
      for (const { desc, source, message, line, column } of [...rows, ...laterLineEveryMode])
        refused(desc, source, flags, { message, line, column }, tmp);
    }
    for (const { desc, source, message, line, column } of laterLine) refused(desc, source, [], { message, line, column }, tmp);
  } finally {
    clean(tmp);
  }
}

// -- Parenthesized ternary consequent in minified bundles -----------------------

console.log("Parenthesized ternary consequent...");
{
  // Regression from the v8 web-tooling prettier bundle: `cond?(a):b` enters the
  // speculative arrow-function probe as "parenthesized group followed by ':'".
  // The probe scanned for a '=>' with no bound and latched onto an unrelated
  // arrow later in the file, so the ternary was parsed as an arrow function and
  // the conditional reported a missing ':'. These shapes need the web-tooling
  // compatibility flags, so they cannot live in the JS suite.
  const COMPAT = ["--compat-asi", "--compat-var", "--compat-function"];

  const cases = [
    {
      desc: "ternary and a later arrow in the same statement list",
      source: "var c=1,a=2,b=3;var x=c?(a):b;var f=v=>v;console.log(x,f(9));\n",
      output: "2 9\n",
    },
    {
      desc: "ternary inside a function body with a later arrow",
      source:
        "var c=1,a=2,b=3;function g(){var x=c?(a):b;return x}var f=v=>v;console.log(g(),f(9));\n",
      output: "2 9\n",
    },
    {
      desc: "both branches parenthesized with a later arrow",
      source: "var c=0,a=2,b=3;var x=c?(a):(b);var f=v=>v;console.log(x,f(1));\n",
      output: "3 1\n",
    },
    {
      desc: "arrow return type annotations still parse",
      source: "var f=(v: number): number => v*2;console.log(f(4));\n",
      output: "8\n",
    },
  ] as const;

  for (const { desc, source, output } of cases) {
    const res = runLoaderJson(source, COMPAT);
    if (res.exitCode !== 0)
      throw new Error(`${desc}: should parse, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
    if (normalizeLineEndings(res.json.output) !== output)
      throw new Error(`${desc}: expected ${JSON.stringify(output)}, got ${JSON.stringify(res.json.output)}`);
  }
}

// -- Arrow in a ternary consequent under automatic semicolon insertion ----------

console.log("Arrow in a ternary consequent under ASI...");
{
  // #1533: inside a conditional's consequent, `(x) : y => z` is a return-typed
  // arrow only when its body is followed by the conditional's ':'. The probe
  // that looks for that ':' must stop at the end of the statement when ASI
  // ends it, or a later `name:` (a type annotation or a label) would be read
  // as the conditional's ':'. ASI needs the compatibility flag, so these
  // shapes cannot live in the JS suite.
  const cases = [
    {
      desc: "parenthesized consequent, arrow alternate, then an annotated declaration",
      source: "const a = 1, x = 7\nconst r = a ? (x) : c => 9\nlet z: number = 1\nconsole.log(r, z)\n",
      output: "7 1\n",
    },
    {
      desc: "object-literal arrow body with the ':' on the next line",
      source: "const a = 0\nconst r = a\n  ? (l) => ({ a: 1 })\n  : (l) => ({ y: l })\nconsole.log(JSON.stringify(r(3)))\n",
      output: '{"y":3}\n',
    },
  ] as const;

  for (const { desc, source, output } of cases) {
    const res = runLoaderJson(source, ["--compat-asi"]);
    if (res.exitCode !== 0)
      throw new Error(`${desc}: should parse, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
    if (normalizeLineEndings(res.json.output) !== output)
      throw new Error(`${desc}: expected ${JSON.stringify(output)}, got ${JSON.stringify(res.json.output)}`);
  }

  // Neither reading closes every conditional, so these stay SyntaxErrors.
  assertSyntaxError(
    "const r = 1 ? (l) => ({ a: 1 });\n",
    "arrow consequent with no ':' is rejected",
    [],
    { messageIncludes: 'Expected ":" in conditional expression' },
  );
  assertSyntaxError(
    "const r = 1 ? (x): number => x : 2 : 3;\n",
    "return-typed arrow consequent with a surplus ':' is rejected",
  );
}

// -- The arrow probe's read of a return type is read once -------------------------

console.log("The arrow probe's read of a return type in a conditional...");
{
  // In a conditional's consequent the probe at `(a)` reads what follows its ':'
  // as a return type: to the end of the statement in a chain of conditionals,
  // and to the end of the block or file inside a '<' that a comparison opened
  // and nothing closes. A later read goes on from where an earlier one ended
  // (ADR 0390); tests/language/types-as-comments/conditional-arrow-return-types.ts
  // holds the results. goccia:ast's parse of each shape is the work here. A
  // chain's levels sit around an array of 20 numbers per level, so that each
  // read on main, which went on to the end of the statement, is long. On
  // x86_64 Linux one read of the larger size took 0.9 to 1.4 times as long as
  // eight of the smaller; on main it took 6.3 to 8.7 times. Neither was
  // measured on the macOS Intel runner.
  const tmp = mkdtemp("goccia-return-type-read-");
  try {
    const comparisons = `"let r, c = 1, a = 2, d = 3, e = 4;\\n" + "r = c ? (a) : d < e;\\n".repeat(size)`;
    const shapes: Array<{ label: string; text: string; unit: string; size: number; fileName: string }> = [
      { label: "a chain of conditionals with parenthesized consequents (#2884)", unit: "levels", size: 60,
        fileName: "t.js",
        text: `"const c = false, a = 1;\\nconst v = " + "c ? (a) : ".repeat(size) + array + ";\\n"` },
      { label: "the same with each alternate in parentheses (#2884)", unit: "levels", size: 40, fileName: "t.js",
        text: `"const c = false, a = 1;\\nconst v = " + "c ? (a) : (".repeat(size) + array + ")".repeat(size) + ";\\n"` },
      { label: "a chain ending in an arrow with a default (#2884)", unit: "levels", size: 60, fileName: "t.js",
        text: `"const c = false, a = 1;\\nconst v = " + "c ? (a) : ".repeat(size) + "((x = 1) => " + array + ");\\n"` },
      { label: "both mixed with return-typed arrows in consequents", unit: "levels", size: 20, fileName: "t.ts",
        text: `"const c = false, a = 1;\\nconst v = " + "c ? (a) : c ? (a) : (c ? (a): T => (".repeat(size) + array +
          ") : a)".repeat(size) + ";\\n"` },
      { label: "statements with a comparison after a conditional's ':' (#3074)", unit: "statements", size: 150,
        fileName: "t.js", text: comparisons },
      { label: "the same in a .ts file (#3074)", unit: "statements", size: 150, fileName: "t.ts", text: comparisons },
      { label: "the same before a block with an assignment and a shift (#3074)", unit: "statements", size: 150,
        fileName: "t.js", text: `${comparisons} + "if (c) { r = d << e; }\\n"` },
      { label: "case clauses with a comparison after a parenthesized label", unit: "clauses", size: 150,
        fileName: "t.js",
        text: `"let r, v = 1, a = 2, x = 3, y = 4;\\nswitch (v) {\\n" + "case (a): r = x < y; break;\\n".repeat(size) + "}\\n"` },
    ];
    for (const { label, text, unit, size, fileName } of shapes)
      expectGrowsLinearly(label, tmp, {
        source: `import { parse } from "goccia:ast";
const prepare = (size) => {
  const array = "[" + "1, ".repeat(size * 20) + "1]";
  return ${text};
};
const work = (text) => parse(text, { fileName: ${JSON.stringify(fileName)} });`,
        unit,
        run: "read",
        runs: "reads",
        args: ["--experimental-ast"],
      }, size, { bound: 2.5, timeout: 180_000 });
  } finally {
    clean(tmp);
  }
}

// -- Arrow return types that are function or constructor types ------------------

console.log("Arrow return types that are function or constructor types...");
{
  // In TypeScript, a parenthesized parameter list, `<T>(...)`, `new (...)`,
  // `abstract new (...)`, or a type predicate whose target type is one of
  // those takes the following `=>` as part of the return type, leaving no `=>`
  // for the enclosing arrow function when no second `=>` follows.
  // Each entry's message, line and column record where the parser stops today
  // (TypeScript reports "'=>' expected" at the end of the statement), not a
  // diagnostic target, so a better diagnostic later may change them.
  const deep64 = `${"[".repeat(64)}a${"]".repeat(64)}`;
  const deep65 = `${"[".repeat(65)}a${"]".repeat(65)}`;
  const deep200 = `${"[".repeat(200)}a${"]".repeat(200)}`;
  const rejected = [
    {
      desc: "parenthesized identifier followed by '=>' with no arrow body",
      source: "const f = (): (x) => y;\n",
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "parenthesized 'this' followed by '=>' with no arrow body",
      source: "const f = (): (this) => 1;\n",
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "parenthesized type name followed by '=>' with no arrow body",
      source: "const f = (): (number) => 42;\n",
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "empty function return type with no arrow '=>'",
      source: "const f = (): () => 42;\n",
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "generic function return type with no arrow '=>'",
      source: "const f = (): <T>() => 42;\n",
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "constructor return type with no arrow '=>'",
      source: "const f = (): new () => 42;\n",
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "abstract constructor return type with no arrow '=>'",
      source: "const f = (): abstract new () => 42;\n",
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "type predicate with parenthesized parameter list and no arrow '=>'",
      source: "const f = (a: unknown): a is (number) => true;\n",
      message: 'Expected ")" after expression',
      line: 1,
      column: 13,
    },
    {
      desc: "nested function return type with no arrow '=>'",
      source: "const f = (): (x: number) => (y) => 1;\n",
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "destructuring-shaped object in parens followed by '=>' with no arrow body",
      source: "const f = (): ({ a: number }) => ({ a: 1 });\n",
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "destructuring-shaped array in parens followed by '=>' with no arrow body",
      source: 'const f = (): ([number, string]) => [1, "a"];\n',
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "deeply nested binding pattern (64 levels) followed by '=>' with no arrow body",
      source: `const f = (): (${deep64}) => 1;\n`,
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "deeply nested binding pattern (65 levels) followed by '=>' with no arrow body",
      source: `const f = (): (${deep65}) => 1;\n`,
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      desc: "deeply nested binding pattern (200 levels) followed by '=>' with no arrow body",
      source: `const f = (): (${deep200}) => 1;\n`,
      message: "Expected expression",
      line: 1,
      column: 12,
    },
    {
      // A predicate's `is` stands on the line of its target, so the type
      // ends at the line break and `is` cannot follow it, where TypeScript
      // reports '=>' expected.
      desc: "type predicate with a line break before 'is' is rejected at 'is'",
      source: "const f = (x: any): x\nis (y: number) => void => true;\n",
      message: 'Unexpected "is" after the type "x"',
      line: 2,
      column: 1,
    },
    {
      // A predicate's `is` stands on the line of its target, so the type
      // ends at the line break and `is` cannot follow it, where TypeScript
      // reports '=>' expected.
      desc: "this type predicate with a line break before 'is' is rejected at 'is'",
      source: "const f = (): this\nis (y: number) => void => true;\n",
      message: 'Unexpected "is" after the type "this"',
      line: 2,
      column: 1,
    },
    {
      desc: "call inside a mapped type in an ordinary annotation",
      source: "let v: { [K in f()]: number } = {};\n",
      message: 'Unexpected "(" after the type "f"',
      line: 1,
      column: 17,
    },
    {
      desc: "call inside a mapped type in a function-type parameter annotation",
      source: "const f = (): (x: { [K in g()]: number }) => number => 5;\n",
      message: 'Unexpected "(" after the type "g"',
      line: 1,
      column: 28,
    },
    {
      desc: "call inside a mapped type in a parenthesized return type",
      source: "const f = (): ({ [K in g()]: number[] }) => ({} as any);\n",
      message: 'Unexpected "(" after the type "g"',
      line: 1,
      column: 25,
    },
    {
      desc: "call inside an index signature in a function-type parameter annotation",
      source: "const f = (): (x: { [k: g()]: number }) => number => 5;\n",
      message: 'Unexpected "(" after the type "g"',
      line: 1,
      column: 26,
    },
    {
      desc: "missing type after ':' inside a function-type parameter list",
      source: "const f = (): (x: ) => number => 5;\n",
      message: 'Expected a type after ":"',
      line: 1,
      column: 19,
    },
    // TypeScript reads these as function types and rejects each at the token
    // given here; main read them as parenthesized types and ran them.
    {
      desc: "rest 'this' parameter",
      source: "const f = (): (...this) => number => (x) => x;\n",
      message: 'Expected a parameter name here, found "this"',
      line: 1,
      column: 19,
    },
    {
      desc: "modified 'this' parameter",
      source: "const f = (): (readonly this: unknown) => number => (x) => x;\n",
      message: 'A modifier cannot be applied to a "this" parameter, found "readonly"',
      line: 1,
      column: 16,
    },
    {
      desc: "optional 'this' parameter",
      source: "const f = (): (this?: unknown) => number => (x) => x;\n",
      message: 'Expected "," after a parameter, found "?"',
      line: 1,
      column: 20,
    },
    {
      desc: "initialized 'this' parameter",
      source: "const f = (): (this = 1) => number => (x) => x;\n",
      message: 'Expected "," after a parameter, found "="',
      line: 1,
      column: 21,
    },
  ] as const;

  // Valid TypeScript that needs `--compat-asi` to verify that `asserts x`
  // followed by `is` on the next line continues under ASI.
  const runningForms = [
    {
      desc: "assertion predicate with 'is' on the next line under ASI (valid TypeScript)",
      source: "const f = (x: unknown): asserts x\nis (y: number) => void => {};\nf(1);\nconsole.log('ok');\n",
      output: "ok\n",
      args: ["--compat-asi"],
    },
  ] as const;

  const tmp = mkdtemp("goccia-arrow-return-function-type-");
  try {
    for (const { desc, source, message, line, column } of rejected) {
      const path = join(tmp, "rejected.ts");
      writeFileSync(path, source);
      assertSyntaxError("", desc, [path], {
        messageIncludes: message,
        line,
        column,
      });
    }
    for (const { desc, source, output, args } of runningForms) {
      const path = join(tmp, "boundary.ts");
      writeFileSync(path, source);
      const res = runLoaderJson("", [...args, path]);
      if (res.exitCode !== 0 || res.json.ok !== true)
        throw new Error(`${desc}: expected exit 0, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
      if (normalizeLineEndings(res.json.output) !== output)
        throw new Error(`${desc}: expected ${JSON.stringify(output)}, got ${JSON.stringify(res.json.output)}`);
    }
  } finally {
    clean(tmp);
  }
}

// -- Expressions inside type syntax (computed keys and defaults) -----------------

console.log("Expressions inside type syntax (computed keys and defaults)...");
{
  // #2729: computed property keys and parameter/destructuring defaults inside
  // type syntax are stepped over as expressions, while type syntax outside or
  // after them — and index signatures / mapped types — remains validated.
  const rejected = [
    {
      desc: "call in member type after a computed key holding '<'",
      source: "let x: { [a < b]: number(1) };\n",
      message: 'Unexpected "(" after the type "number"',
      line: 1,
      column: 25,
    },
    {
      desc: "two type names after a computed key holding '<'",
      source: "let x: { [a < b]: string number };\n",
      message: 'Unexpected "number" after the type "string"',
      line: 1,
      column: 26,
    },
    {
      desc: "two type names in a parameter after a default holding '<'",
      source: "const f = (): (x = a < b, y: string number) => number => 5;\n",
      message: 'Unexpected "number" after the type "string"',
      line: 1,
      column: 37,
    },
    {
      desc: "two type names in the type annotation after a computed-key binding parameter",
      source: "const f = (): ({ [a < b]: z }: string number) => number => 5;\n",
      message: 'Unexpected "number" after the type "string"',
      line: 1,
      column: 39,
    },
    {
      desc: "'<<' inside a mapped type constraint stays rejected",
      source: "let x: { [K in a << b]: number };\n",
      message: '"<<" is not valid type syntax',
      line: 1,
      column: 18,
    },
    {
      desc: "line break after 'out' type parameter modifier on a computed-key method signature stays rejected",
      source: "let x: { [a < b]<out\n  T>(): T };\n",
      message: 'Unexpected "T" after the type "out"',
      line: 2,
      column: 3,
    },
    {
      desc: "mismatched closer '[)' in variable annotation is rejected instead of swallowing the rest of the file",
      source: 'let v: [) = 1;\nconsole.log("second");\n',
      message: 'Unexpected ")" in type syntax',
      line: 1,
      column: 9,
    },
    {
      desc: "mismatched closer '>' inside '(' in variable annotation is rejected instead of swallowing the rest of the file",
      source: 'let v: Array<(number> = 1;\nconsole.log("second");\n',
      message: 'Unexpected ">" in type syntax',
      line: 1,
      column: 21,
    },
    {
      desc: "mismatched closer '[)' in interface heritage is rejected instead of swallowing the rest of the file",
      source: 'interface I extends A<[)> { } console.log("ok");\n',
      message: 'Unexpected ")" in type syntax',
      line: 1,
      column: 24,
    },
    {
      desc: "stray closer ')' in variable annotation is rejected",
      source: 'let v: number) = 1;\nconsole.log("after");\n',
      message: 'Unexpected ")" in type syntax',
      line: 1,
      column: 14,
    },
    {
      desc: "unclosed '[' in variable annotation is rejected instead of swallowing the rest of the file",
      source: 'let v: [number = 1;\nconsole.log("after");\n',
      message: 'Unclosed "[" in type syntax',
      line: 1,
      column: 8,
    },
    {
      desc: "mismatched closer '[)' in declare class type parameter is rejected",
      source: 'declare class D<T = [)> { }\nconsole.log("after");\n',
      message: 'Unexpected ")" in type syntax',
      line: 1,
      column: 22,
    },
    {
      desc: "unclosed interface body is rejected instead of swallowing the rest of the file",
      source: 'interface I { a: number\nconsole.log("after");\n',
      message: 'Unclosed "{" in type syntax',
      line: 1,
      column: 13,
    },
    {
      desc: "mismatched closer '[)' in class type parameter is rejected",
      source: 'class C<T = [)> { }\nconsole.log("after");\n',
      message: 'Unexpected ")" in type syntax',
      line: 1,
      column: 14,
    },
    {
      desc: "adjacent names in parameter default are rejected",
      source: 'let v: (x = a b) => number = () => 1;\n',
      message: 'Unexpected "b" in expression',
      line: 1,
      column: 15,
    },
    {
      desc: "adjacent names in object type computed key are rejected",
      source: 'let v: { [a b]: number } = {};\n',
      message: 'Unexpected "b" in expression',
      line: 1,
      column: 13,
    },
    {
      desc: "unparenthesized arrow after binary operator in parameter default is rejected",
      source: 'let v: (x = a + (y) => y) => number = () => 1;\n',
      message: 'Unexpected "=>" in expression',
      line: 1,
      column: 21,
    },
    {
      desc: "assignment operator after unparenthesized assertion in parameter default is rejected",
      source: 'let v: (x = a as number /= b) => number = () => 1;\n',
      message: 'Unexpected "/=" after asserted type',
      line: 1,
      column: 25,
    },
    {
      desc: "top-level colon without '?' in computed key is rejected",
      source: 'let v: { [a + 1 : b]: number } = {};\n',
      message: 'Unexpected ":" in expression',
      line: 1,
      column: 17,
    },
    {
      // The '(' after '<' starts a parenthesized expression, whose `y` the
      // ':' cannot follow: TypeScript reports ')' expected there (TS1005).
      desc: "unparenthesized return-typed arrow after '<' in computed key is rejected",
      source: 'let v: { [a < (y: number): number => y]: number } = {};\n',
      message: 'Unexpected ":" in expression',
      line: 1,
      column: 17,
    },
    {
      desc: "unparenthesized void return-typed arrow after '+' in parameter default is rejected",
      source: 'let v: (x = a + (): void => 1) => number = () => 1;\n',
      message: 'Unexpected "=>" in expression',
      line: 1,
      column: 26,
    },
    {
      desc: "top-level colon after asserted type without '?' in computed key is rejected",
      source: 'let v: { [a as number : b]: number } = {};\n',
      message: 'Unexpected ":" in expression',
      line: 1,
      column: 23,
    },
    {
      desc: "fat arrow directly after non-parenthesized asserted type in computed key is rejected",
      source: 'let v: { [a as number => b]: number } = {};\n',
      message: 'Unexpected "=>" in expression',
      line: 1,
      column: 23,
    },
    {
      desc: "statement keyword after operand in computed key is rejected",
      source: 'let v: { [a if]: number } = {};\n',
      message: 'Unexpected "if" in expression',
      line: 1,
      column: 13,
    },
    {
      desc: "unparenthesized arrow after unary '!' in parameter default is rejected",
      source: 'let v: (x = !(y) => y) => number = () => 1;\n',
      message: 'Unexpected "=>" in expression',
      line: 1,
      column: 18,
    },
    {
      desc: "assignment operator after unparenthesized satisfies assertion in parameter default is rejected",
      source: 'let v: (x = a satisfies number = b) => number = () => 1;\n',
      message: 'Unexpected "=" after asserted type',
      line: 1,
      column: 32,
    },
    {
      desc: "adjacent names in computed key inside as assertion are rejected",
      source: 'const x = 1 as { [a b]: number };\n',
      message: 'Unexpected "b" in expression',
      line: 1,
      column: 21,
    },
    {
      desc: "unparenthesized return-typed arrow after binary operator inside as assertion is rejected",
      source: 'const x = 1 as (y = a + (z: number): number => z) => number;\n',
      message: 'Unexpected "=>" in expression',
      line: 1,
      column: 45,
    },
    {
      desc: "assignment after unparenthesized assertion inside as assertion default is rejected",
      source: 'const x = 1 as (y = a as number /= b) => number;\n',
      message: 'Unexpected "/=" after asserted type',
      line: 1,
      column: 33,
    },
    {
      desc: "stray top-level colon in computed key inside as assertion is rejected",
      source: 'const x = 1 as { [a + 1 : b]: number };\n',
      message: 'Unexpected ":" in expression',
      line: 1,
      column: 25,
    },
    {
      desc: "adjacent names in computed key inside satisfies assertion are rejected",
      source: 'const x = 1 satisfies { [a b]: number };\n',
      message: 'Unexpected "b" in expression',
      line: 1,
      column: 28,
    },
    {
      desc: "unparenthesized return-typed arrow after '<' inside satisfies assertion is rejected",
      source: 'const x = 1 satisfies (y = a < (z: number): number => z) => number;\n',
      message: 'Unexpected "=>" in expression',
      line: 1,
      column: 52,
    },
    {
      desc: "assignment after unparenthesized satisfies assertion inside satisfies default is rejected",
      source: 'const x = 1 satisfies (y = a satisfies number = b) => number;\n',
      message: 'Unexpected "=" after asserted type',
      line: 1,
      column: 47,
    },
    {
      desc: "stray top-level colon in computed key inside satisfies assertion is rejected",
      source: 'const x = 1 satisfies { [a + 1 : b]: number };\n',
      message: 'Unexpected ":" in expression',
      line: 1,
      column: 32,
    },
    {
      desc: "adjacent names in computed key inside generic arrow type parameter are rejected",
      source: 'const f = <T = { [a b]: number }>(x: T) => x;\n',
      message: 'Unexpected "b" in expression',
      line: 1,
      column: 21,
    },
    {
      desc: "unparenthesized return-typed arrow after '+' inside generic arrow type parameter is rejected",
      source: 'const f = <T = (y = a + (z: number): number => z) => number>(x: T) => x;\n',
      message: 'Unexpected "=>" in expression',
      line: 1,
      column: 45,
    },
    {
      desc: "assignment after unparenthesized assertion inside generic arrow type parameter is rejected",
      source: 'const f = <T = (y = a as number /= b) => number>(x: T) => x;\n',
      message: 'Unexpected "/=" after asserted type',
      line: 1,
      column: 33,
    },
    {
      desc: "stray top-level colon in computed key inside generic arrow type parameter is rejected",
      source: 'const f = <T = { [a + 1 : b]: number }>(x: T) => x;\n',
      message: 'Unexpected ":" in expression',
      line: 1,
      column: 25,
    },
    {
      desc: "mismatched closer '[)' in declare class extends type arguments is rejected",
      source: 'declare class D extends B<A<[)> {}\nconsole.log("after");\n',
      message: 'Unexpected ")" in type syntax',
      line: 1,
      column: 30,
    },
    {
      desc: "mismatched closer '[)' in declare class implements clause after extends expression is rejected",
      source: 'declare class D extends f(a > b) implements I<[)> {}\nconsole.log("after");\n',
      message: 'Unexpected ")" in type syntax',
      line: 1,
      column: 48,
    },
    {
      desc: "unparenthesized arrow with function return type after '+' in parameter default is rejected",
      source: 'let v: (x = a + (): () => void => 1) => number = () => 1;\n',
      message: 'Unexpected "=>" in expression',
      line: 1,
      column: 32,
    },
  ] as const;

  const tmp = mkdtemp("goccia-expr-in-type-syntax-");
  try {
    for (const { desc, source, message, line, column } of rejected) {
      const path = join(tmp, "rejected.ts");
      writeFileSync(path, source);
      assertSyntaxError("", desc, [path], {
        messageIncludes: message,
        line,
        column,
      });
    }

    // Type-bracket errors outside assertions print a bracket suggestion rather
    // than the assertion-specific parenthesization suggestion.
    const bracketSuggPath = join(tmp, "bracket-suggestion.ts");
    writeFileSync(bracketSuggPath, "let v: [) = 1;\n");
    const bracketSuggRes = spawnSync([RUNNER, bracketSuggPath], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const bracketSuggText = normalizeLineEndings(
      bracketSuggRes.stdout.toString() + bracketSuggRes.stderr.toString(),
    );
    if (bracketSuggRes.exitCode !== 1)
      throw new Error(`bracket suggestion: expected exit 1, got ${bracketSuggRes.exitCode}`);
    if (!bracketSuggText.includes("Suggestion: Match each opening and closing bracket in the type syntax"))
      throw new Error(`bracket suggestion: unexpected output ${JSON.stringify(bracketSuggText)}`);
    if (bracketSuggText.includes("parenthesize the assertion"))
      throw new Error(`bracket suggestion: should not mention assertions: ${JSON.stringify(bracketSuggText)}`);

    // Under --warning-unsupported-features, an unbalanced bracket in a skipped
    // function signature is a SyntaxError, and an unclosed body is the
    // parser's `Expected "}"` after the function body.
    const warnSigPath = join(tmp, "warn-sig-unbalanced.ts");
    writeFileSync(warnSigPath, 'function foo(h: [) { return 1; }\nconsole.log("after");\n');
    assertSyntaxError(
      "",
      "unbalanced bracket in warning-skipped function signature is rejected",
      ["--warning-unsupported-features", warnSigPath],
      { messageIncludes: 'Unexpected ")" in type syntax', line: 1, column: 18 },
    );
    const warnBodyPath = join(tmp, "warn-body-unclosed.js");
    writeFileSync(warnBodyPath, 'function foo(s) { if (s) /}/.test(s); return 1;\n');
    assertSyntaxError(
      "",
      "unclosed body of warning-skipped function keeps Expected '}' message",
      ["--warning-unsupported-features", warnBodyPath],
      { messageIncludes: 'Expected "}"', line: 2, column: 1 },
    );

    // Under ASI, skipping a type alias must not lex a leading '/' on the next
    // line as a division operator.
    const asiPath = join(tmp, "asi-regex.ts");
    writeFileSync(asiPath, 'type F = number\n/abc/.test("abc")\nconsole.log("ok");\n');
    const asiRes = runLoaderJson("", ["--compat-asi", asiPath]);
    if (asiRes.exitCode !== 0 || asiRes.json.ok !== true)
      throw new Error(`ASI regex after type alias: expected exit 0, got exit ${asiRes.exitCode} ${JSON.stringify(asiRes.json.error)}`);
    if (normalizeLineEndings(asiRes.json.output) !== "ok\n")
      throw new Error(`ASI regex after type alias: expected "ok\\n", got ${JSON.stringify(asiRes.json.output)}`);

    // A function expression's return type ends where a complete type does:
    // `void` there is the type, not the operator waiting for its operand, and
    // `keyof` waits for its own (#3542), but after `typeof` it is a name;
    // written with an escape it stays the keyword, which is refused in the
    // section on unfinished expressions below. The forms run with --compat-function
    // (tests/language/types-as-comments/function-keyword/).
    const completeReturnTypes = [
      "let f: (x = function (): void {}) => void;",
      "let f: (x = function (): void { String(1); }) => void;",
      "let f: { [function (): void {}.name]: number } = {} as any;",
      "let f: new (x = function (): void {}) => void;",
      "let f: (x = function (): void {} ? 1 : 2) => void;",
      "let f: (x = function (): keyof { k: 1 } {}) => void;",
      "let f: (x = function (): typeof readonly {}) => void;",
      "let f: (x = function (): typeof unique {}) => void;",
      "let f: (x = function (): typeof keyof {}) => void;",
      "let f: { [function (): typeof keyof {}.name]: number } = {} as any;",
      "let f: (x = void 0) => void;",
    ];
    for (const line of completeReturnTypes) {
      const path = join(tmp, "complete-return-type.ts");
      writeFileSync(path, `${line}\nconsole.log("ok");\n`);
      const res = runLoaderJson("", ["--compat-function", path]);
      if (res.exitCode !== 0 || res.json.ok !== true || normalizeLineEndings(res.json.output) !== "ok\n")
        throw new Error(`${line} should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error ?? res.json.output)}`);
    }
    // As in TypeScript, `keyof {}` is an object type with no body after it.
    const keyofPath = join(tmp, "keyof-without-body.ts");
    writeFileSync(keyofPath, "let f: (x = function (): keyof {}) => void;\n");
    assertSyntaxError("", "a return type keyof {} with no function body after it", ["--compat-function", keyofPath], {
      message: 'Expected "{" before function body',
      line: 1,
      column: 34,
    });
  } finally {
    clean(tmp);
  }
}

// -- A generic function type as the first type argument (#2683) ------------------

console.log("A generic function type as the first type argument...");
{
  // The lexer reads `<<` as one token. Where a generic function type is the
  // first type argument of a type name, `Array<<T>(x: T) => T>`, that token
  // opens two lists, the type arguments and the function type's type
  // parameters (tests/language/types-as-comments/
  // generic-function-type-first-type-argument.ts has the forms that run). It is
  // read that way only on the line of a type name that takes type arguments,
  // and only where the head of a generic function type follows: the type
  // parameters, their '>', a parenthesized parameter list and '=>'. Where a type
  // is checked (an annotation of a variable, a parameter, a return type or a
  // field, and the type parameters of a generic arrow function), every other
  // '<<' is reported at the '<<', as before. An arrow function's own types are
  // checked only once the source is read as an arrow function, and a '<<'
  // that is not read can leave the '>' after it without a partner: the source
  // is then an expression with that expression's error, as before too (the
  // rows in arrowNotRead). One case is new: an arrow function whose type
  // parameters hold a '<<' after a type name, where the
  // '>' after it is followed by the arrow's own parameter list and '=>'
  // (`<F = A << B>(x: F) => x`), is not read as an arrow function, because the
  // look reads those as the head of that '<<' and the arrow's list stays open.
  // It reports `Expected expression` at its '<' (the rows below). A type that
  // is erased whole, a type alias's, a `declare` declaration's and the type
  // parameters of a class and an interface, is read by the type grammar
  // (ADR 0356), so `type F = Array<<T>>;` and `class K<X = A << B> {}` are
  // SyntaxErrors too (the rows in the section on skipped declarations and
  // tests/built-ins/Goccia/ast/parse-types.js).
  const notTypeSyntax = '"<<" is not valid type syntax';
  const fn = "<T>(x: T) => T>";
  // '<<' nested through the defaults of type parameters, none of them with a
  // parameter list or '=>' after the type parameters.
  const defaults = (depth: number): string => `${"A<<T = ".repeat(depth)}number${">".repeat(depth)}`;
  const nested = (depth: number): string => {
    let type = "T";
    for (let i = 0; i < depth; i++) type = `Array<<T${i}>(x: ${type}) => T${i}>`;
    return type;
  };
  const nestedInConstraints = (depth: number): string => {
    let type = "string";
    for (let i = 0; i < depth; i++) type = `Array<<T${i} extends ${type}>(x: T${i}) => T${i}>`;
    return type;
  };

  // What stands before the '<<' is not a type name that takes type arguments.
  const afterNoTypeName = [
    { desc: "after a type query's name", source: `const x = 1; let a: typeof x<${fn} = 1;\n`, line: 1, column: 29 },
    { desc: "after a member in a type query", source: `const x = { y: 1 }; let a: typeof x.y<${fn} = 1;\n`, line: 1, column: 38 },
    { desc: "after keyof", source: `let a: keyof<${fn} = 1;\n`, line: 1, column: 13 },
    { desc: "after readonly", source: `let a: readonly<${fn} = 1;\n`, line: 1, column: 16 },
    { desc: "after a predefined type", source: `let a: string<${fn} = 1;\n`, line: 1, column: 14 },
    { desc: "after in", source: `let a: in<${fn} = 1;\n`, line: 1, column: 10 },
    { desc: "after this", source: `class C { m(): this<${fn} { return this; } }\n`, line: 1, column: 20 },
    { desc: "after a literal type", source: `let a: 1<${fn} = 1;\n`, line: 1, column: 9 },
    { desc: "after a member's name in an object type", source: `let a: { m<${fn}(): void } = { m() {} };\n`, line: 1, column: 11 },
    { desc: "after a parenthesized type", source: `let a: (Array)<${fn} = [];\n`, line: 1, column: 15 },
    { desc: "after a parenthesized type in a union", source: `let a: null | (Array)<${fn} = [];\n`, line: 1, column: 22 },
    { desc: "after an array type", source: `let a: Array[]<${fn} = [];\n`, line: 1, column: 15 },
    { desc: "after a closed type argument list", source: `let a: Array<string><${fn} = [];\n`, line: 1, column: 21 },
    { desc: "at the start of a type", source: `let a: <${fn} = 1;\n`, line: 1, column: 8 },
    { desc: "after a union's bar", source: `let a: string | <${fn} = 1;\n`, line: 1, column: 17 },
    { desc: "on the line after the type name", source: `let a: Array\n<${fn} = [];\n`, line: 2, column: 1 },
    {
      desc: "on the line after a type name in a list",
      source: `let a: Map<string, Array\n<${fn}> = new Map();\n`,
      line: 2,
      column: 1,
    },
  ];

  // A type name stands before the '<<', and no generic function type's head
  // follows it.
  const withoutAHead = [
    { desc: "a shift of two type names", source: "let a: A << B = 1;\n", column: 10 },
    { desc: "a number for a type parameter's name", source: "let a: Array<<1>(x: number) => void> = [];\n", column: 13 },
    { desc: "a union for a type parameter's name", source: "let a: Array<<T | U>(x: T) => T> = [];\n", column: 13 },
    { desc: "a comma before the first type parameter", source: "let a: Array<<,>(x: number) => void> = [];\n", column: 13 },
    { desc: "two commas after a type parameter", source: "let a: Array<<T,,>(x: T) => T> = [];\n", column: 13 },
    { desc: "a third '<'", source: "let a: Array<<<T>(x: T) => T>> = [];\n", column: 13 },
    { desc: "no parameter list", source: "let a: Array<<T>> = [];\n", column: 13 },
    { desc: "a name where the parameter list starts", source: "let a: Array<<T>string> = [];\n", column: 13 },
    { desc: "no '=>' after the parameter list", source: "let a: Array<<T>(x: T)> = [];\n", column: 13 },
    { desc: "a ':' for the '=>'", source: "let a: Array<<T>(x: T): T> = [];\n", column: 13 },
    { desc: "type parameters closed by '>>'", source: "let a: Array<<T>>(x: T) => T = [];\n", column: 13 },
    { desc: "a '>>' after a constraint", source: "let a: Array<<T extends U>>(=> T) = [];\n", column: 13 },
    { desc: "a name for the parameter list before '=>'", source: "let a: Array<<T>x => T> = [];\n", column: 13 },
    { desc: "a parameter list that never closes", source: "let a: Array<<T>(x: T => T> = [];\n", column: 13 },
    { desc: "32 '<<' in defaults, none of them opening a head", source: `let a: ${defaults(32)} = null;\n`, column: 9 },
    { desc: "a '<<' without a head inside the head", source: "let a: Array<<T>(x: Array<<U>>) => T> = [];\n", column: 13 },
    { desc: "the end of the file in the type parameters", source: "let a: Array<<T", column: 13 },
    { desc: "a string that never ends in the parameter list", source: 'let a: Array<<T>(x: "abc) => T> = [];\n', column: 13 },
    { desc: "a class field", source: "class Box { fns: A << B = 1; }\n", column: 20 },
    { desc: "an arrow function's parameter", source: "const f = (a: A << B) => a;\n", column: 17 },
  ];

  // A head inside another's parameters or constraint is read to 32 deep. The
  // 33rd is not, and the error at the outermost '<<' names the limit instead
  // of the shift operator. (An arrow function's parameter that holds 33 does
  // not get this message: the parenthesis is not known to be an arrow
  // function's parameter list, so it reports `Expected ")" after expression`.)
  // The look stops at the limit before it can know whether any of the heads
  // is complete, so the message holds for 33 '<<' that open none as well.
  const nestingLimit = '"<<" nests at most 32 deep at the start of a type argument list';
  const beyondTheLimit = [
    { desc: "33 '<<' in defaults, none of them opening a head", source: `let a: ${defaults(33)} = null;\n`, column: 9 },
    { desc: "33 heads nested in parameters", source: `let a: ${nested(33)} | null = null;\n`, column: 13 },
    { desc: "33 heads nested in constraints", source: `let a: ${nestedInConstraints(33)} | null = null;\n`, column: 13 },
    { desc: "33 heads nested in a class field's type", source: `class Box { f: ${nested(33)} | null = null; }\n`, column: 21 },
    { desc: "33 heads nested in a generic arrow function's constraint", source: `const f = <F extends ${nested(33)}>(x: F) => x;\n`, column: 27 },
    { desc: "33 heads nested in a generic arrow function's default", source: `const f = <F = ${nested(33)}>(x: F) => x;\n`, column: 21 },
    // An alias's type parameters are held to type syntax as an arrow's are (#3109).
    { desc: "33 heads nested in a type alias's constraint", source: `type Q<F extends ${nested(33)}> = F;\n`, column: 23 },
    { desc: "33 heads nested in a type alias's default", source: `type Q<F = ${nested(33)}> = F;\n`, column: 17 },
    {
      desc: "33 heads nested in an implemented interface's type arguments",
      source: `interface I<F> { f?: F; } class A implements I<${nested(33)}> { f = undefined; }\n`,
      column: 53,
    },
  ];

  // The other places do not check the type: the look gives up at the 33rd
  // head, the '<<' stays the shift it is, and each place reports what it
  // reports for a '<<' it does not read (docs/type-annotations.md).
  const leftAsAShiftAtTheLimit = [
    {
      desc: "an arrow function's parameter",
      source: `const f = (a: ${nested(33)} | null) => null;\n`,
      message: 'Expected ")" after expression',
      column: 13,
    },
    {
      desc: "an arrow function's return type",
      source: `const f = (): ${nested(33)} | null => null;\n`,
      message: "Expected expression",
      column: 12,
    },
    {
      desc: "a class's type parameters",
      source: `class C<F extends ${nested(33)}> {}\n`,
      message: 'Expected "{" before class body',
      column: 30,
    },
    {
      desc: "an extended class's type arguments",
      source: `class Base<F> { f?: F; } class A extends Base<${nested(33)}> { }\n`,
      message: 'Expected "{" before class body',
      column: 58,
    },
    {
      desc: "a method's type parameters",
      source: `class C { m<F extends ${nested(33)}>() {} }\n`,
      message: 'Expected "{" before method body',
      column: 789,
    },
    {
      desc: "an interface's type parameters",
      source: `interface I<F extends ${nested(33)}> {}\n`,
      message: 'Expected "{" before interface body',
      column: 34,
    },
    {
      desc: "an extended interface's type arguments",
      source: `interface J<F> { f?: F; } interface I extends J<${nested(33)}> { }\n`,
      message: 'Expected "," or "{" after extended interface',
      column: 60,
    },
    {
      desc: "a declared class's type parameters",
      source: `declare class A<F extends ${nested(33)}> { }\n`,
      message: 'Expected "{" before class body',
      column: 38,
    },
    {
      desc: "a declared class's extended class's type arguments",
      source: `declare class A extends B<${nested(33)}> { }\n`,
      message: 'Expected "{" before class body',
      column: 793,
    },
    {
      desc: "a declared class's implemented interface's type arguments",
      source: `declare class A implements I<${nested(33)}> { }\n`,
      message: 'Expected "," or "{" after implemented interface',
      column: 41,
    },
  ];
  // A type that is erased whole and the type of an `as` or `satisfies`
  // assertion report nothing for a '<<' they do not read, so 33 heads run
  // there, as they do on a build without the limit: these are guards.
  const runsBeyondTheLimit = [
    `type Q = ${nested(33)};`,
    `declare let z: ${nested(33)};`,
    `interface I { m: ${nested(33)} }`,
    `const v = [] as ${nested(33)};`,
    `const w = null satisfies ${nested(33)} | null;`,
  ];

  // A template's substitution is stepped over by the look for the head
  // around it, so heads that each stand in a template in the head around
  // them are counted from one again at each template (ADR 0289).
  const nestedThroughTemplates = (depth: number): string => {
    let type = "T";
    for (let i = 0; i < depth; i++) type = `Array<<T${i}>(x: \`\${${type}}\`) => T${i}>`;
    return type;
  };

  // A '<<' that is not read can leave the '>' after it without a partner.
  // In an arrow function's own types the source is then not read as an arrow
  // function, and the error is the one the same text has as an expression,
  // not the '<<'. These are the same on a build without the change: guards.
  const arrowNotRead = [
    {
      desc: "an arrow function's parameter type",
      source: "const f = (a: Array<<T>>) => a;\n",
      message: 'Expected ")" after expression',
      column: 13,
    },
    {
      desc: "an arrow function's return type",
      source: "const f = (): Array<<T>> => [];\n",
      message: "Expected expression",
      column: 12,
    },
    {
      desc: "a generic arrow function's constraint with no parameter list after the '<<'",
      source: "const f = <F extends Array<<T>>>(x: F) => x;\n",
      message: "Expected expression",
      column: 11,
    },
  ];

  // The look reads the '<<' of a generic arrow function's type parameters as
  // the head of a function type when the arrow's own parameter list and '=>'
  // follow the '>' after it, so the arrow's list stays open and the source is
  // not read as an arrow function (ReadsGenericFunctionTypeHead and
  // CollectGenericParameters): the error is at the arrow's '<'.
  const arrowTypeParameters = [
    {
      desc: "a generic arrow function's default that holds a '<<' after a type name",
      source: "const f = <F = A << B>(x: F) => x;\n",
      message: "Expected expression",
      column: 11,
    },
    {
      desc: "a generic arrow function's constraint that holds a '<<' after a type name",
      source: "const f = <X extends B << C>(x: X) => x;\n",
      message: "Expected expression",
      column: 11,
    },
  ];

  // Before the '{' of the body on the list's line TypeScript rejects a '<<'
  // after the names of a declaration's `extends` and `implements` lists, and
  // the name of a declaration takes its type parameters from a '<' alone; the
  // text after the head is what the list holds, so its errors are the ones
  // any list has. An interface and an `implements` clause ask for what follows
  // a name, so they report the '<<' itself.
  const otherErrors = [
    {
      desc: "an extended class's type arguments",
      source: `class Base<F> { f?: F; } class A extends Base<${fn} { }\n`,
      message: 'Expected "{" before class body',
      column: 46,
    },
    {
      desc: "an implemented interface's type arguments",
      source: `interface I<F> { f?: F; } class A implements I<${fn} { f = undefined; }\n`,
      message: 'Expected "," or "{" after implemented interface',
      column: 47,
    },
    {
      desc: "an extended interface's type arguments",
      source: `interface J<F> { f?: F; } interface I extends J<${fn} { }\n`,
      message: 'Expected "," or "{" after extended interface',
      column: 48,
    },
    {
      desc: "an interface's type parameters",
      source: `interface I<${fn} { }\n`,
      message: 'Expected "{" before interface body',
      column: 12,
    },
    // An ambient class's `implements` list is read as an interface's
    // `extends` list is, and a namespace's name asks for its body, so each
    // reports the '<<', where TypeScript reports it (#3108, #3075).
    {
      desc: "a declared class's implemented interface",
      source: `declare class A implements I<${fn} { }\n`,
      message: 'Expected "," or "{" after implemented interface',
      column: 29,
    },
    {
      desc: "a declared class's extended class's type arguments",
      source: `declare class C extends J<${fn} {}\n`,
      message: 'Expected "{" before class body',
      column: 26,
    },
    {
      desc: "a declared namespace's name",
      source: `declare namespace N<${fn} { }\n`,
      message: 'Expected "{" after namespace name',
      column: 20,
    },
    {
      desc: "a type argument list that never closes after the head",
      source: "let a: Array<<T>(x: T) => T = [];\n",
      message: 'Unclosed "<<" in type syntax',
      column: 13,
    },
    {
      desc: "a statement inside the list after the head",
      source: "let a: Array<<T>(x: T) => T; n++;> = [];\n",
      message: 'Unexpected ";" in type syntax',
      column: 28,
    },
  ];

  // A ',' or a line break after a heritage type's list lets the '<<' open it
  // there, as in TypeScript 5.9.3 (#3073).
  const heritageLists = [
    `interface I<F> { f?: F; } interface J { } class A implements I<${fn}, J { }\n`,
    `interface I<F> { f?: F; } class A implements I<${fn}\n{ }\n`,
    `interface J<F> { f?: F; } interface K { } interface I extends J<${fn}, K { }\n`,
    `interface J<F> { f?: F; } interface I extends J<${fn}\n{ }\n`,
  ];

  // The type arguments of a call, of `new`, of a tagged template and of an
  // instantiation expression are read this way too, in a .ts file, as
  // TypeScript reads them (#3073): the '<<' opens the list and the head.
  const callSites = [
    {
      desc: "a call's type arguments",
      source: `const id = <F,>(f: F): F => f; console.log(id<${fn}((x) => x)(3));\n`,
      output: "3\n",
    },
    {
      desc: "a constructor's type arguments",
      source: `class Box<F> { f?: F; } console.log(typeof new Box<${fn}());\n`,
      output: "object\n",
    },
    {
      desc: "a tagged template's type arguments",
      source: "const tag = <F,>(s: TemplateStringsArray): number => s.length; console.log(tag<" + fn + "`a`);\n",
      output: "1\n",
    },
    {
      desc: "an instantiation expression",
      source: `const id = <F,>(f: F): F => f; const g = id<${fn}; console.log(typeof g);\n`,
      output: "function\n",
    },
  ];

  // Source in which '<<' shifts, beside the forms a type scanner looks at
  // before it knows whether it reads a type: a conditional's parenthesized
  // consequent, which may be an arrow function's parameters, with a ':' that
  // may start its return type.
  const shifts = [
    { desc: "a shift", source: "const a = 1, b = 3; console.log(a << b);\n", output: "8\n" },
    { desc: "a shift assignment", source: "let a = 1; const b = 3; a <<= b; console.log(a);\n", output: "8\n" },
    {
      desc: "a shift compared in a call's argument",
      source: "const f = (v) => v; const a = 1, b = 3, c = 2; console.log(f(a << b > c));\n",
      output: "true\n",
    },
    { desc: "a shift after '<'", source: "const x = 1, y = 2, z = 3; console.log(x < y << z);\n", output: "true\n" },
    {
      desc: "a shift after a conditional's parenthesized consequent",
      source: "const c = true, a = 1, d = 2, e = 3; console.log(c ? (a) : d << e);\n",
      output: "1\n",
    },
    {
      desc: "a shift compared with a parenthesized operand",
      source: "const c = false, a = 1, d = 2, e = 3, f = 4; console.log(c ? (a) : d << e > (f));\n",
      output: "true\n",
    },
    {
      desc: "a shift compared by '>=' with a parenthesized operand",
      source: "const c = false, a = 1, d = 2, e = 3, f = 4; console.log(c ? (a) : d << e >= (f));\n",
      output: "true\n",
    },
    {
      desc: "a shift compared with a parenthesized operand that starts with a regular expression",
      source: 'const c = false, a = 1, d = 2, e = 3; console.log(c ? (a) : d << e > (/x/.test("y") ? 5 : 6));\n',
      output: "true\n",
    },
    {
      desc: "a shift compared with a call",
      source: "const c = false, a = 1, d = 2, e = 3; const f = (x) => x; console.log(c ? (a) : d << e > f(2));\n",
      output: "true\n",
    },
    {
      desc: "a shift before a comma and a comparison with a parenthesized operand",
      source: "const c = false, a = 1, d = 2, e = 3, g = 5; console.log([c ? (a) : d << e, g > (e)].length);\n",
      output: "2\n",
    },
    {
      desc: "a shift in a nested conditional",
      source: "const c = false, a = 1, d = 2, e = 3; console.log(c ? (a) : c ? (d) : d << e);\n",
      output: "16\n",
    },
    {
      desc: "a shift in an arrow function's body after a conditional",
      source: "const c = false, a = 1, d = 2; const f = c ? (a) : (x) => x << d; console.log(f(1));\n",
      output: "4\n",
    },
    {
      desc: "a member shifted",
      source: "const c = false, a = 1, o = { p: 2 }, e = 3; console.log(c ? (a) : o.p << e > (a));\n",
      output: "true\n",
    },
    {
      desc: "a call's result shifted",
      source: "const c = false, a = 1, e = 3; const g = () => 2; console.log(c ? (a) : g() << e > (a));\n",
      output: "true\n",
    },
    {
      desc: "a shift in an object literal's value",
      source: "const a = 1, b = 3; const o = { k: a << b > (a) }; console.log(o.k);\n",
      output: "true\n",
    },
    {
      desc: "a shift after a case's parenthesized test",
      source: "const a = 1, b = 3; let r = 0; switch (8) { case (a) << b: r = 1; } console.log(r);\n",
      output: "1\n",
    },
  ];
  const tmp = mkdtemp("goccia-first-type-argument-");
  try {
    const typeScript = (source: string): string[] => {
      const path = join(tmp, "case.ts");
      writeFileSync(path, source);
      return [path];
    };

    for (const { desc, source, line, column } of afterNoTypeName)
      assertSyntaxError("", `'<<' ${desc}`, typeScript(source), { messageIncludes: notTypeSyntax, line, column });
    for (const { desc, source, column } of withoutAHead)
      assertSyntaxError("", `'<<' without a head: ${desc}`, typeScript(source),
        { messageIncludes: notTypeSyntax, line: 1, column });
    for (const { desc, source, column } of beyondTheLimit)
      assertSyntaxError("", `'<<' ${desc}`, typeScript(source), { messageIncludes: nestingLimit, line: 1, column });
    for (const { desc, source, message, column } of leftAsAShiftAtTheLimit)
      assertSyntaxError("", `33 nested heads in ${desc}`, typeScript(source), { messageIncludes: message, line: 1, column });
    // A function that warning recovery skips is read as --compat-function
    // reads it (#3585), so its signature meets the same limit.
    assertSyntaxError("", "33 nested heads in a function signature skipped under warnings",
      ["--warning-unsupported-features", ...typeScript(`function g(a: ${nested(33)}): void;\n`)],
      { messageIncludes: nestingLimit, line: 1, column: 20 });
    assertSyntaxError("", "33 nested heads in a function declaration's type parameters",
      ["--compat-function", ...typeScript(`function g<F extends ${nested(33)}>(x: F) { return x; }\n`)],
      { messageIncludes: 'Expected "{" before function body', line: 1, column: 788 });
    assertSyntaxError("", "33 nested heads in the type parameters of a function signature skipped under warnings",
      ["--warning-unsupported-features", ...typeScript(`function g<F extends ${nested(33)}>(x: F): void;\n`)],
      { messageIncludes: 'Expected "{" before function body', line: 1, column: 788 });
    // Every bracket of this parameter's type has its partner, so the source is
    // read as an arrow function and the '<<' is reported (a guard).
    assertSyntaxError("", "'<<' between two names in an arrow function's parameter type",
      typeScript("const f = (a: A << B) => a;\n"), { messageIncludes: notTypeSyntax, line: 1, column: 17 });
    for (const { desc, source, message, column } of [
      ...arrowNotRead, ...arrowTypeParameters, ...otherErrors,
    ])
      assertSyntaxError("", `'<<' in ${desc}`, typeScript(source), { messageIncludes: message, line: 1, column });

    // Under ASI the line break ends the type at the name, and the '<<' starts
    // the next statement.
    assertSyntaxError("", "'<<' on the line after the type name under ASI",
      ["--compat-asi", ...typeScript(`let a: Array\n<${fn} = [];\n`)],
      { messageIncludes: "Expected expression", line: 2, column: 1 });

    const expectOutput = (label: string, stdin: string, args: string[], output: string, timeout?: number): ReturnType<typeof runLoaderJson> => {
      const res = runLoaderJson(stdin, args, { timeout });
      if (res.exitCode !== 0 || res.json.ok !== true)
        throw new Error(`${label}: should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
      if (normalizeLineEndings(res.json.output) !== output)
        throw new Error(`${label}: expected ${JSON.stringify(output)}, got ${JSON.stringify(res.json.output)}`);
      return res;
    };
    for (const { desc, source, output } of shifts)
      for (const { where, stdin, args } of sourceInputs(tmp, source))
        expectOutput(`${desc} (${where})`, stdin, args, output);
    for (const { desc, source, output } of callSites)
      expectOutput(`'<<' in ${desc}`, "", typeScript(source), output);
    for (const source of heritageLists)
      expectOutput(`'<<' before a ',' or a line break (${source.slice(26, 60)})`, "",
        typeScript(`${source}console.log("ran");\n`), "ran\n");

    // An arrow function is no operand of '>', so the one source that would
    // read both ways is invalid as an expression too.
    for (const { where, stdin, args } of sourceInputs(tmp,
      "const c = false, a = 1, d = 2, e = 3; console.log(c ? (a) : d << e > (x) => x);\n"))
      assertSyntaxError(stdin, `an arrow function after a shift and '>' (${where})`, args, {
        messageIncludes: "An arrow function or yield expression must be parenthesized to be an operand",
        line: 1,
        column: 70,
      });

    // 32 heads, one inside the other, are read, each of them once: reading a
    // head again from every head around it would not end in this time.
    for (const type of [nested(32), nestedInConstraints(32)])
      expectOutput("32 nested heads", "", typeScript(`let a: ${type} | null = null; console.log(a);\n`), "null\n",
        20000);
    expectOutput("32 nested heads in a type alias's constraint", "",
      typeScript(`type Q<F extends ${nested(32)}> = F; console.log("ran");\n`), "ran\n", 20000);
    expectOutput("33 heads, each in a template in the head around it", "",
      typeScript(`let v: ${nestedThroughTemplates(33)} | null = null; console.log(v);\n`), "null\n");
    for (const source of runsBeyondTheLimit)
      expectOutput(`33 nested heads where no type is checked (${source.slice(0, 22)})`, "",
        typeScript(`${source} console.log("ran");\n`), "ran\n");

    // A template in a head's default is stepped by the scanner that asked for
    // the head, not by the look for it. A look that read the template too
    // would read the templates inside a head without '=>' twice, once in the
    // look and once after it, and the work would double at each level: on an
    // arm64 Mac 20 levels took 2.5 s, 22 took 10 s and 24 took 44 s, so 28
    // would take more than ten minutes, where the current read takes a few
    // milliseconds, and the timeout only guards against a hang. A head with
    // '=>' in each template is not read twice by such a look.
    const templateNest = (depth: number, afterTypeParameters: string): string => {
      let type = "string";
      for (let i = 0; i < depth; i++) type = `\`\${A<<T = ${type}${afterTypeParameters}}\``;
      return type;
    };
    assertSyntaxError("", "'<<' without a head in each of 28 nested templates",
      typeScript(`let a: ${templateNest(28, ">(x: T) oops>")} = null;\n`),
      { messageIncludes: notTypeSyntax, line: 1, column: 12, timeout: 20000 });
    expectOutput("a head in each of 24 nested templates", "",
      typeScript(`let a: ${templateNest(24, ">(x: T) => T>")} | null = null; console.log(a);\n`), "null\n", 20000);

    // goccia:ast reads the ranges of an erased alias again, from its tokens,
    // and decides each '<<' there once. Heads nested through their parameter
    // lists, each inside the parameters of the one before, put one '<<' in
    // every parameter group of the others: a read that scanned the group again
    // for each of them grows with the square of the size. The check times one
    // read of 12,000 levels against eight of 1,500 in one process
    // (scripts/test-cli/growth.ts). The type reader stops reading a type's
    // structure past MAX_TYPE_DEPTH (Goccia.Parser.TypeRanges.pas), two type
    // depths per level here, so the tree goccia:ast reports stops growing past
    // 128 levels and every read walks the same tree for a time that does not
    // grow with the size: by the two sizes' times, about 25 of the 33 ms a read
    // of 1,500 levels takes on the macOS Intel runner. A linear read there took
    // at most 0.44 times as long in 176 checks, 158 of them beside the CLI
    // checks and 18 alone, and with ParametersEnd in
    // Goccia.Parser.TypeRanges.pas scanning every group again at least 4.0
    // times as long (5.75 on an arm64 Mac under load), so the bound is 1.5. It
    // fails on growth near the square of the size, not on a read that is slower
    // in proportion to its size. It replaces one run of 32,000 levels against a
    // fixed 1,000 ms, which failed on that runner (#3168).
    {
      const label = "heads nested through their parameter lists, read by goccia:ast";
      expectGrowsLinearly(label, tmp,
        parseWork({ before: "type F = ", open: "A<<T>(x: ", inner: "T", close: ") => T>", after: ";\n" },
          { fileName: "t.ts", expressions: true }),
        1500, { bound: 1.5, timeout: 180_000 });
    }
    // 32,000 of them still read, with the time the run took printed beside
    // the check; the timeout only guards against a hang.
    {
      const AST_PARSE_HANG_TIMEOUT_MS = 60_000;
      const astPath = join(tmp, "nested-parameter-lists.js");
      const parameterNest = `type F = ${"A<<T>(x: ".repeat(32000)}T${") => T>".repeat(32000)};\n`;
      writeFileSync(astPath,
        `import { parse } from "goccia:ast";\n` +
        `const tree = parse(${JSON.stringify(parameterNest)}, { fileName: "t.ts", expressions: true });\n` +
        `console.log("parsed", tree.root.children.length);\n`);
      const label = "32,000 heads nested through their parameter lists, read by goccia:ast";
      const res = expectOutput(label, "", ["--experimental-ast", astPath], "parsed 1\n", AST_PARSE_HANG_TIMEOUT_MS);
      const execMs = Number(res.json.timing?.exec_ns) / 1e6;
      if (!Number.isFinite(execMs))
        throw new Error(`${label}: the report has no timing.exec_ns, got ${JSON.stringify(res.json.timing)}`);
      console.log(`  ${label}: the run took ${execMs.toFixed(0)} ms`);
    }

    // A function's signature skipped under --warning-unsupported-features
    // reads the same lists; the signatures that hold a head are in
    // tests/language/types-as-comments/unsupported-function-annotations/
    // generic-function-type-first-type-argument.ts. Such a signature is read
    // as --compat-function reads it (#3585), so a '<<' without a head in it is
    // the error that option gives.
    for (const parameters of ["a: A<<U>= 1", 'a: A<<T = /x>/.test("x>") ? 1 : 2', "a: A<<T = b / (c / 2)"])
      for (const option of ["--warning-unsupported-features", "--compat-function"])
        assertSyntaxError("", `a function signature with a '<<' that opens no head (${parameters}, ${option})`,
          [option, ...typeScript(`function f(${parameters}) { return 1; }\nconsole.log("after");\n`)],
          { messageIncludes: notTypeSyntax, line: 1, column: 16 });
    assertSyntaxError("", "a string that never ends in a skipped function signature, after a '<<'",
      ["--warning-unsupported-features",
        ...typeScript('function f<X = A<<T>(x: "abc) { return 1; }\nconsole.log("after");\n')],
      { messageIncludes: "String literals cannot contain unescaped line terminators", line: 1, column: 44 });

    // An exported declaration that is erased whole reads the same lists (the
    // ones that are not exported are in tests/language/types-as-comments/
    // generic-function-type-first-type-argument-erased-declarations.ts).
    for (const declaration of [
      `type F = Array<${fn};`,
      `interface H { fns: Array<${fn}; same(fns: Array<${fn}): Array<${fn}; }`,
      `declare const d: Map<string, Array<${fn}>;`,
      `declare function g(fns: Array<${fn}): Array<${fn};`,
      `declare class C { fns: Array<${fn}; }`,
    ])
      expectOutput(`an exported declaration (${declaration})`, "",
        typeScript(`export ${declaration}\nconsole.log("after");\n`), "after\n");
  } finally {
    clean(tmp);
  }
}

// -- Line break before is, as and satisfies --------------------------------------

console.log("Line break before is, as and satisfies...");
{
  // #2675: none of the three words is an operator at the start of a line (the
  // pattern-matching draft's `[no LineTerminator here] is`; TypeScript for `as`
  // and `satisfies`). With ASI the line is a statement of its own
  // (tests/language/asi/contextual-operators.js); without it the statement
  // before has no semicolon.
  const continued = [
    {
      desc: "a match continued on a line that starts with is",
      source: "const v = { a: 1 };\nconst ok = v\n  is { a: 1 };\nconsole.log(ok);\n",
    },
    {
      desc: "an assertion continued on a line that starts with as",
      source: "const v = 1;\nconst n = v\n  as number;\nconsole.log(n);\n",
    },
    {
      desc: "an assertion continued on a line that starts with satisfies",
      source: "const v = 1;\nconst n = v\n  satisfies number;\nconsole.log(n);\n",
    },
    {
      desc: "a second assertion on the line after an asserted type",
      source: "const v = 1;\nconst n = v as unknown\n  as number;\nconsole.log(n);\n",
    },
    {
      desc: "a pattern's as binding on the line after its pattern",
      source: "const v = 1;\nconst ok = v is 1\n  as n;\nconsole.log(ok);\n",
    },
    {
      desc: "a call of is on the next line",
      source: "const is = (n) => n;\nconst value = 5\nis(1);\nconsole.log(value);\n",
    },
    {
      desc: "a call of as on the next line",
      source: "const as = (n) => n;\nconst value = 5\nas(1);\nconsole.log(value);\n",
    },
  ] as const;

  // Each is reported at the continuation line, where the semicolon is missing.
  for (const { desc, source } of continued)
    assertSyntaxError(source, desc, [], { messageIncludes: 'Expected ";"', line: 3 });

  // Inside brackets no semicolon can end the line before, so the word on the
  // next line is where the bracket should have closed, with ASI as well.
  const bracketed = [
    {
      desc: "an assertion in call arguments continued on a line that starts with as",
      source: "const v = 1;\nconst s = String(v\n  as number);\nconsole.log(s);\n",
      messageIncludes: 'Expected ")"',
    },
    {
      desc: "an assertion in parentheses continued on a line that starts with satisfies",
      source: "const v = 1;\nconst s = (v\n  satisfies number);\nconsole.log(s);\n",
      messageIncludes: 'Expected ")"',
    },
    {
      desc: "an array pattern's as binding on the line after its pattern",
      source: "const v = [1];\nconst ok = v is [1\n  as n];\nconsole.log(ok);\n",
      messageIncludes: 'Expected "]"',
    },
    {
      desc: "a match clause's as binding on the line after its pattern",
      source: "const v = 1;\nconst r = match (v) { 1\n  as n: n; default: 0; };\nconsole.log(r);\n",
      messageIncludes: 'Expected ":"',
    },
  ] as const;

  for (const { desc, source, messageIncludes } of bracketed)
    for (const flags of [[], ["--compat-asi"]])
      assertSyntaxError(source, `${desc}${flags.length ? " (ASI)" : ""}`, flags, { messageIncludes, line: 3 });
}

// -- Pattern guards and line breaks (#2682) --------------------------------------

console.log("Pattern guards and line breaks...");
{
  // #2682: a postfix guard without `and` is read only on the line of its
  // pattern. Without ASI a line that starts with `if` after a pattern fails for
  // the missing semicolon at the `if` line (not after the guard's `)`), after
  // everything a semicolon ends except an expression statement, which the line
  // break ends (tests/language/pattern-matching/guards.js has that case).
  const missingSemicolon = [
    {
      desc: "an if statement on the line after an is match in a declaration",
      source: "const v = 3;\nconst r = v is 3\nif (r) { console.log(r); }\n",
      expectedColumn: 1,
    },
    {
      desc: "an if statement on the line after return with an is match",
      source: "const f = (v) => {\n  return v is 3\n  if (true) { return false; }\n};\n",
      expectedColumn: 3,
    },
    {
      desc: "an if statement on the line after an as binding in a pattern",
      source: "const v = 5;\nconst r = v is 5 as const n\nif (r) { console.log(r); }\n",
      expectedColumn: 1,
    },
    {
      desc: "an if statement on the line after a same-line postfix guard",
      source: "const v = 5;\nconst r = v is 5 if (v > 3)\nif (r) { console.log(r); }\n",
      expectedColumn: 1,
    },
    {
      desc: "an if statement on the line after throw with an is match",
      source: "const f = (v) => {\n  throw v is 5\n  if (v) { return 1; }\n};\n",
      expectedColumn: 3,
    },
    {
      desc: "a member named if on the line after a class field with an is match",
      source: "class A {\n  f = 5 is 5\n  if = 1;\n}\n",
      expectedColumn: 3,
    },
    {
      desc: "an if statement on the line after a default export with an is match",
      source: "const v = 5;\nexport default v is 5\nif (v) { console.log(v); }\n",
      expectedColumn: 1,
    },
  ] as const;

  for (const { desc, source, expectedColumn } of missingSemicolon)
    assertSyntaxError(source, desc, [], {
      messageIncludes: 'Expected ";"',
      line: 3,
      column: expectedColumn,
    });

  // Inside parentheses, brackets, match arms, for heads and catch clauses, no
  // statement can end before `if`, so a line break before a postfix guard is a
  // SyntaxError with or without ASI, reported at the `if` (3:3 in every row)
  // for the token expected there.
  const bracketed = [
    {
      desc: "a postfix guard on the next line inside an if condition",
      source: "const v = 5;\nif (v is 5\n  if (v > 3)) { console.log(v); }\n",
      messageIncludes: 'Expected ")" after if condition',
    },
    {
      desc: "a postfix guard on the next line in a match arm",
      source: "const v = 5;\nconst r = match (v) { 5\n  if (v > 3): 1; default: 0; };\nconsole.log(r);\n",
      messageIncludes: 'Expected ":"',
    },
    {
      desc: "a postfix guard on the next line in a for-of pattern filter",
      source: "const items = [5];\nfor (const item is 5\n  if (item > 3) of items) { console.log(item); }\n",
      messageIncludes: 'Expected "of"',
    },
    {
      desc: "a postfix guard on the next line in a catch pattern",
      source: "try { throw 5; }\ncatch (err is 5\n  if (err > 3)) { console.log(err); }\n",
      messageIncludes: 'Expected ")" after catch parameter',
    },
    {
      desc: "a postfix guard on the next line in an array pattern",
      source: "const v = [5];\nconst ok = v is [5\n  if (v[0] > 3)];\nconsole.log(ok);\n",
      messageIncludes: 'Expected "]"',
    },
    {
      desc: "a postfix guard on the next line in an object pattern",
      source: "const v = { a: 5 };\nconst ok = v is { a: 5\n  if (v.a > 3) };\nconsole.log(ok);\n",
      messageIncludes: 'Expected "}"',
    },
    {
      desc: "a postfix guard on the next line in a parenthesized pattern",
      source: "const v = 5;\nconst ok = v is (5\n  if (v > 3));\nconsole.log(ok);\n",
      messageIncludes: 'Expected ")" after pattern',
    },
    {
      desc: "a postfix guard on the next line in an extractor pattern",
      source: "const P = { [Symbol.customMatcher](v) { return [v]; } };\nconst ok = 5 is P(5\n  if (true));\nconsole.log(ok);\n",
      messageIncludes: 'Expected ")" after extractor pattern',
    },
  ] as const;

  for (const { desc, source, messageIncludes } of bracketed)
    for (const flags of [[], ["--compat-asi"]])
      assertSyntaxError(source, `${desc}${flags.length ? " (ASI)" : ""}`, flags, { messageIncludes, line: 3, column: 3 });

  // A traditional for head expects the `;` after its initializer there.
  const forInitializer =
    "const v = 5;\nfor (let r = v is 5\n  if (v > 3); r; r = false) { console.log(r); }\n";
  for (const flags of [[], ["--compat-asi"]])
    assertSyntaxError(
      forInitializer,
      `a postfix guard on the next line in a for-loop initializer${flags.length ? " (ASI)" : ""}`,
      ["--compat-traditional-for-loop", ...flags],
      { messageIncludes: "Expected ';' after for-init declaration", line: 3, column: 3 },
    );

  // Malformed draft IfPattern forms.
  const malformedGuards = [
    {
      desc: "standalone if pattern without parentheses",
      source: "const v = 5;\nconst ok = v is if;\n",
      messageIncludes: 'Expected "(" after pattern guard',
      line: 2,
      column: 19,
    },
    {
      desc: "and if pattern without parentheses",
      source: "const v = 5;\nconst ok = v is 5 and if;\n",
      messageIncludes: 'Expected "(" after pattern guard',
      line: 2,
      column: 25,
    },
    {
      desc: "standalone if pattern with empty condition",
      source: "const v = 5;\nconst ok = v is if ();\n",
      messageIncludes: "Expected expression",
      line: 2,
      column: 21,
    },
    {
      desc: "standalone if pattern missing closing parenthesis",
      source: "const v = 5;\nconst ok = v is if (v > 3;\n",
      messageIncludes: 'Expected ")" after pattern guard',
      line: 2,
      column: 26,
    },
  ] as const;

  for (const { desc, source, messageIncludes, line, column } of malformedGuards)
    assertSyntaxError(source, desc, [], { messageIncludes, line, column });
}

// -- A private-name membership test beside relational operators ------------------

console.log("Private-name membership test beside relational operators...");
{
  // #2672: `#x in obj` is a RelationalExpression, so it can be the left
  // operand of a relational operator
  // (tests/language/expressions/in/private-name-as-left-operand.js). It is not
  // a ShiftExpression, so it cannot be the right operand of one, and the
  // for-loop initializer's rule against `in` covers it. A parenthesized `#x`
  // is not a PrivateIdentifier, so it cannot be the left operand either
  // (#2676).
  const wrap = (expression: string) =>
    `class C {\n  #x = 1;\n  #y = 2;\n  static t(o, p) {\n    return ${expression};\n  }\n}\n`;
  const rejected = [
    { desc: "a membership test as the right operand of '<'", expression: "1 < #x in o" },
    { desc: "a second membership test after '<'", expression: "#x in o < #y in p" },
    { desc: "a private name as the right operand of in", expression: "#x in o in #y" },
    { desc: "a parenthesized private name as the left operand of in", expression: "(#x) in o" },
  ] as const;

  for (const { desc, expression } of rejected)
    assertSyntaxError(wrap(expression), desc, [], { line: 5 });

  assertSyntaxError(
    "class C {\n  #x = 1;\n  static t(o) {\n    for (let a = #x in o < 2; ;) return a;\n  }\n}\n",
    "a membership test in a for-loop initializer",
    ["--compat-traditional-for-loop"],
    { messageIncludes: "The 'in' operator is not allowed in this for-loop initializer" },
  );
}

// -- A private name right after an operand (#3213) -------------------------------

console.log("A private name right after an operand...");
{
  // ES2026 §13.3: only `.` and `?.` lead to a private member, so a private
  // name right after an operand is a SyntaxError
  // (tests/language/classes/private-members-across-lines.js has the ones after
  // a dot).
  for (const operand of ["this", "o", "o.p", "o?.p", "o[0]", "o()", "(o)", "new o"]) {
    const source = `class C {\n  #a = 1;\n  m(o) { return ${operand} #a; }\n}\n`;
    const at = { line: 3, column: 18 + operand.length };
    for (const args of [[], ["--compat-asi"]])
      assertSyntaxError(source, `a private name after ${operand} (${mode(args)})`, args, at);
  }
  // Under --compat-asi a line break ends the statement before the private name,
  // which alone is no expression.
  const nextLine = "class C { #a = 1; m() { return this\n#a; } }\n";
  assertSyntaxError(nextLine, `a private name on the line after this (${mode([])})`, [], { line: 2, column: 1 });
  assertSyntaxError(nextLine, `a private name on the line after this (${mode(["--compat-asi"])})`, ["--compat-asi"],
    { messageIncludes: 'Expected "in" after private field name', line: 2 });
  // An erased type does not take the private name after it along.
  for (const type of ["as C", "as C<T>", "satisfies C[]"])
    assertSyntaxError(`class C { #a = 1; m() { return this ${type} #a; } }\n`, `a private name after this ${type}`, [],
      { line: 1, column: 38 + type.length });
}

// -- Early errors of private names spelled like keywords (#2691) -----------------

console.log("Early errors of private names spelled like keywords...");
{
  // The names that are accepted are in
  // tests/language/classes/private-names-spelled-like-keywords.js.
  const rejected: [string, string, string, number][] = [
    ["an undeclared name", "class C { m() { return this.#in; } }", "Private field '#in' must be declared in an enclosing class", 30],
    ["a name outside a class", "this.#in;", "Private field '#in' must be declared in an enclosing class", 7],
    ["a name declared twice", "class C { #in; #in; }", "Duplicate private field '#in'", 17],
    ["a field and a method of one name", "class C { #var; #var() {} }", "Duplicate private field '#var'", 25],
    ["two getters", "class C { get #var() {} get #var() {} }", "Duplicate private field '#var'", 30],
    ["delete of an optional chain", "class C { #in; m() { delete this?.#in; } }", "Private fields can not be deleted", 33],
    ["an escaped spelling of the name constructor", "class C { #\\u{63}onstructor; }", "Classes may not have a private field named '#constructor'", 11],
    ["a name alone", "class C { #in; m() { return #in; } }", 'Expected "in" after private field name', 32],
    ["get as a private name before another name", "class C { #get x() {} }", 'Expected "(" for method', 16],
    ["set as a private name before a private name", "class C { #set #x(v) {} }", 'Expected "(" for method', 16],
  ];
  for (const [desc, source, messageIncludes, column] of rejected)
    assertSyntaxError(`${source}\n`, desc, [], { messageIncludes, line: 1, column });
}

// -- Assertions on a for-in or for-of target (#2674) -----------------------------

console.log("Assertions on a for-in or for-of target...");
{
  // The heads that run are in tests/language/types-as-comments/
  // for-target-assertions.ts and tests/language/for-in-loop/target-assertions.ts,
  // and with traditional loops enabled in tests/language/for-loop/
  // for-of-target-assertions.ts and tests/language/for-in-loop/traditional/
  // target-assertions.ts.
  const rejected = [
    {
      desc: "an as assertion with no type on a for-in target",
      source: "let x;\nfor (x as in {}) {}\n",
      messageIncludes: 'Expected type annotation after "as"',
    },
    {
      desc: "a satisfies assertion with no type on a for-in target",
      source: "let x;\nfor (x satisfies in {}) {}\n",
      messageIncludes: 'Expected type annotation after "satisfies"',
    },
    {
      desc: "an assertion on a for-of target that cannot be assigned to",
      source: "const f = () => 1;\nfor (f() as any of [1]) {}\n",
      messageIncludes: "Invalid destructuring target",
    },
    {
      desc: "an assertion on a for-in target without --compat-for-in-loop",
      source: "let key;\nfor (key as string in { p: 1 }) {}\n",
      messageIncludes: "'for...in' loops are not supported by default",
    },
    {
      desc: "a for-of target named async with no assertion",
      source: "const xs = [1];\nfor (async of xs) {}\n",
      messageIncludes: "The left-hand side of a for-of loop may not be 'let' or 'async'",
    },
  ] as const;

  for (const { desc, source, messageIncludes } of rejected)
    assertSyntaxError(source, desc, [], { messageIncludes, line: 2 });

  // The type of a target's assertion ends at `is`, as every asserted type
  // does, so no pattern filter follows it. And the word on the line after a
  // target is no assertion (#2675). Neither head is a for-of head then, and
  // with no `;` of its own it is no for(init; test; update) loop either
  // (#3067): the word stands where `of` or `in` goes, whether or not
  // traditional loops are enabled.
  const notForOf = [
    {
      desc: "a pattern filter after an assertion on a for-of target",
      source: "let x;\nfor (x as any is Number of [1]) {}\n",
      line: 2,
      column: 15,
    },
    {
      desc: "an as assertion on the line after a for-of target",
      source: "let x;\nfor (x\n  as any of [1]) {}\n",
      line: 3,
      column: 3,
    },
    {
      desc: "a satisfies assertion on the line after a for-of target",
      source: "let x;\nfor (x\n  satisfies any of [1]) {}\n",
      line: 3,
      column: 3,
    },
  ] as const;

  for (const { desc, source, line, column } of notForOf)
    for (const loops of [[], ["--compat-traditional-for-loop"]])
      for (const asi of [[], ["--compat-asi"]])
        assertSyntaxError(source, `${desc}${loops.length ? " (traditional loops)" : ""}${asi.length ? " (ASI)" : ""}`,
          [...loops, ...asi],
          { message: 'Expected "of" or "in" after the left-hand side of a for loop', line, column });
}

// -- A for head that starts with let in non-strict mode (#2970) ------------------

console.log("A for head that starts with let in non-strict mode...");
{
  // The heads that run are in tests/language/non-strict-mode/for-head-let/ and,
  // with --compat-asi, in its asi/ directory. A line break ends neither the
  // declaration nor the target, so each case is run with and without the flag.
  const nonStrict = ["--compat-non-strict-mode", "--compat-var", "--compat-for-in-loop"];
  const traditional = [...nonStrict, "--compat-traditional-for-loop"];
  const startsWithLet = "The left-hand side of a for-of loop may not start with 'let'";
  const isLet = "The left-hand side of a for-of loop may not be 'let' or 'async'";

  const rejected = [
    // ES2026 §14.7.5: for ( [lookahead ∉ { let, async of }] LeftHandSideExpression of
    // and for await ( [lookahead ≠ let] LeftHandSideExpression of. The target
    // may not start with `let`, and the error points at that `let`.
    {
      desc: "a member of let as a for-of target",
      source: "var let = {};\nfor (let.x of [5]) {}\n",
      messageIncludes: startsWithLet,
      line: 2,
      column: 6,
    },
    {
      desc: "a member of a call of let as a for-of target",
      source: "var let = () => ({});\nfor (let().x of [5]) {}\n",
      messageIncludes: startsWithLet,
      line: 2,
      column: 6,
    },
    {
      desc: "a member of a template tagged with let as a for-of target",
      source: "var let = () => ({});\nfor (let``.x of [5]) {}\n",
      messageIncludes: startsWithLet,
      line: 2,
      column: 6,
    },
    {
      desc: "a member on the line after let as a for-of target",
      source: "var let = {};\nfor (let\n  .x of [5]) {}\n",
      messageIncludes: startsWithLet,
      line: 2,
      column: 6,
    },
    {
      desc: "a member after let and a comment as a for-of target",
      source: "var let = {};\nfor (let /* c */ .x of [5]) {}\n",
      messageIncludes: startsWithLet,
      line: 2,
      column: 6,
    },
    {
      desc: "an optional member of let as a for-of target",
      source: "var let = {};\nfor (let?.x of [5]) {}\n",
      messageIncludes: startsWithLet,
      line: 2,
      column: 6,
    },
    {
      desc: "a member of let with an assertion as a for-of target",
      source: "var let = {};\nfor (let.x as any of [5]) {}\n",
      messageIncludes: startsWithLet,
      line: 2,
      column: 6,
    },
    {
      desc: "a non-null member of let as a for-of target",
      source: "var let = {};\nfor (let!.x of [5]) {}\n",
      messageIncludes: startsWithLet,
      line: 2,
      column: 6,
    },
    {
      desc: "a member of let as a for await target",
      source: "var let = {};\nconst run = async () => {\n  for await (let.x of [5]) {}\n};\n",
      messageIncludes: startsWithLet,
      line: 3,
      column: 14,
    },
    // `let of` declares `of` only where a declaration goes on after the name.
    // Anywhere else the head is the for-of loop whose target is `let`, and the
    // error points at its `of`.
    {
      desc: "let as the target of a for-of loop over a name",
      source: "var let;\nconst xs = [1];\nfor (let of xs) {}\n",
      messageIncludes: isLet,
      line: 3,
      column: 10,
    },
    {
      desc: "let as the target of a for-of loop over an array literal",
      source: "var let;\nfor (let of [1]) {}\n",
      messageIncludes: isLet,
      line: 2,
      column: 10,
    },
    {
      desc: "let as the target of a for-of loop with nothing to iterate",
      source: "var let;\nfor (let of) {}\n",
      messageIncludes: isLet,
      line: 2,
      column: 10,
    },
    {
      desc: "let as the target of a for-of loop whose of is on the next line",
      source: "var let;\nfor (let\n  of [1]) {}\n",
      messageIncludes: isLet,
      line: 3,
      column: 3,
    },
    {
      desc: "let as the target of a for await loop",
      source: "var let;\nconst run = async () => {\n  for await (let of [5]) {}\n};\n",
      messageIncludes: isLet,
      line: 3,
      column: 18,
    },
    {
      desc: "let of before an of written with an escape, which is a name",
      source: "var let;\nfor (let of \\u006ff [9]) {}\n",
      messageIncludes: isLet,
      line: 2,
      column: 10,
    },
    // A declared `of` still needs something to iterate.
    {
      desc: "a let binding named of with nothing to iterate",
      source: "for (let of of) {}\n",
      messageIncludes: "Expected expression",
      line: 1,
      column: 15,
    },
    // `let [` always starts a declaration (the lookahead `let [` of §14.7.4
    // and §14.7.5), so an element of a variable named let is never the target.
    {
      desc: "an element of let as a for-in target",
      source: "var let = [];\nfor (let[0] in { a: 1 }) {}\n",
      messageIncludes: "Expected destructuring pattern",
      line: 2,
      column: 10,
    },
    {
      desc: "an element of let as a for-of target",
      source: "var let = [];\nfor (let[0] of [1]) {}\n",
      messageIncludes: "Expected destructuring pattern",
      line: 2,
      column: 10,
    },
    // An escaped `let` is an identifier, so no binding follows it: the head is
    // a target and then a name, and is reported at the name (#3067).
    {
      desc: "a binding after let written with an escape",
      source: "const xs = [1];\nfor (l\\u0065t x of xs) {}\n",
      messageIncludes: 'Expected "of" or "in" after the left-hand side of a for loop',
      line: 2,
      column: 15,
    },
  ] as const;

  for (const { desc, source, messageIncludes, line, column } of rejected)
    for (const flags of [nonStrict, traditional])
      for (const asi of [[], ["--compat-asi"]])
        assertSyntaxError(
          source,
          `${desc}${flags === traditional ? " (traditional loops)" : ""}${asi.length ? " (ASI)" : ""}`,
          [...flags, ...asi],
          { messageIncludes, line, column },
        );

  // Heads that are only read once traditional loops are enabled.
  const rejectedTraditional = [
    // `let let` is a declaration whose name is the error (ES2026 §14.3.1.1), as in
    // strict mode code. Before `in` or `of` it is the binding of a for-in or
    // for-of head, reported the same way whatever the options are: those heads
    // are in the next section (#3054).
    {
      desc: "a counter named let",
      source: "for (let let = 0; ; ) {}\n",
      messageIncludes: "Expected variable name in for-init",
      line: 1,
      column: 10,
    },
    {
      desc: "an element of let assigned in the init expression",
      source: "var let = [];\nfor (let[0] = 0; ; ) {}\n",
      messageIncludes: "Expected destructuring pattern",
      line: 2,
      column: 10,
    },
    // `let of` before a division is no declaration, and the `/` is not read
    // as the start of a regular expression to find that out.
    {
      desc: "let of before a division in the init expression",
      source: "var let = 8, of = 2;\nfor (let of / 2; ; ) {}\n",
      messageIncludes: isLet,
      line: 2,
      column: 10,
    },
    {
      desc: "let of before a division assignment in the init expression",
      source: "var let = 8, of = 2;\nfor (let of /= 2; ; ) {}\n",
      messageIncludes: isLet,
      line: 2,
      column: 10,
    },
  ] as const;

  for (const { desc, source, messageIncludes, line, column } of rejectedTraditional)
    for (const asi of [[], ["--compat-asi"]])
      assertSyntaxError(source, `${desc}${asi.length ? " (ASI)" : ""}`,
        [...traditional, ...asi], { messageIncludes, line, column });

  // The token after `let of` may not scan at all. Looking at it never reports
  // that: the head is rejected as the for-of loop it would be, whether or not
  // traditional loops are enabled (#3067).
  const unscannable = [
    { desc: "an unterminated string after let of", source: "var let;\nfor (let of \"abc\n" },
    { desc: "an unterminated template after let of", source: "var let;\nfor (let of `abc\n" },
    { desc: "a character that starts no token after let of", source: "var let;\nfor (let of #) {}\n" },
  ] as const;

  for (const { desc, source } of unscannable)
    for (const flags of [nonStrict, traditional])
      for (const asi of [[], ["--compat-asi"]])
        assertSyntaxError(
          source,
          `${desc}${flags === traditional ? " (traditional loops)" : ""}${asi.length ? " (ASI)" : ""}`,
          [...flags, ...asi],
          { messageIncludes: isLet, line: 2, column: 10 },
        );
}

// -- A for-in or for-of head whose binding is no name (#3054) --------------------

console.log("A for-in or for-of head whose binding is no name...");
{
  // ES2026 §14.7.5.1: the BoundNames of a ForDeclaration may not contain "let",
  // and no reserved word or other token is a BindingIdentifier (ES2026 §13.1). A
  // declaration followed by `in`, `of` or the pattern filter's `is` is a for-in
  // or for-of head whatever stands where its binding goes, so the error is that
  // token's, the one `let let = 1;` reports. It is never the error of a
  // for(init; test; update) loop, whichever loop forms the options enable, and
  // warning recovery does not skip the loop.
  const noName = "Expected variable name";
  const noNameInInit = "Expected variable name in for-init";
  const noSemicolon = "Expected ';' after for-init expression";
  const traditionalDisabled =
    "Traditional 'for(;;)' loops are not supported by default in GocciaScript";
  const everyCompatFlag = [
    "--compat-annex-b", "--compat-arguments-object", "--compat-asi", "--compat-for-in-loop",
    "--compat-function", "--compat-label", "--compat-loose-equality", "--compat-non-strict-mode",
    "--compat-traditional-for-loop", "--compat-var", "--compat-while-loops",
  ];
  const nonStrict = ["--compat-non-strict-mode", "--compat-var", "--compat-for-in-loop"];
  const strictProfiles = [
    { name: "no options", flags: [] },
    { name: "for-in loops", flags: ["--compat-for-in-loop"] },
    { name: "traditional loops", flags: ["--compat-traditional-for-loop"] },
    { name: "for-in and traditional loops", flags: ["--compat-for-in-loop", "--compat-traditional-for-loop"] },
    { name: "ASI", flags: ["--compat-asi"] },
    {
      name: "every compatibility flag but non-strict mode",
      flags: everyCompatFlag.filter((flag) => flag !== "--compat-non-strict-mode"),
    },
    { name: "warning recovery", flags: ["--warning-unsupported-features"] },
    { name: "warning recovery and for-in loops", flags: ["--warning-unsupported-features", "--compat-for-in-loop"] },
    { name: "module code", flags: ["--source-type=module"] },
  ];
  const nonStrictProfiles = [
    { name: "non-strict mode", flags: ["--compat-non-strict-mode"] },
    { name: "non-strict mode, var and for-in loops", flags: nonStrict },
    {
      name: "non-strict mode, var, for-in and traditional loops",
      flags: [...nonStrict, "--compat-traditional-for-loop"],
    },
    {
      name: "non-strict mode, var, for-in and traditional loops, and ASI",
      flags: [...nonStrict, "--compat-traditional-for-loop", "--compat-asi"],
    },
    { name: "every compatibility flag", flags: everyCompatFlag },
  ];
  const everyProfile = [...strictProfiles, ...nonStrictProfiles];
  const inAsync = (head: string) => `const run = async () => {\n  ${head}\n};\n`;

  // The whole message, not a part of it: "Expected variable name in for-init"
  // is the error this head must not get.
  const assertRejected = (
    source: string, desc: string, flags: readonly string[], message: string, line: number, column: number,
  ) => assertSyntaxError(source, desc, [...flags], { message, line, column });

  // Rejected the same way in every profile.
  const noNameAnywhere = [
    { desc: "a let binding named let in a for-of head", source: "for (let let of []) {}\n", line: 1, column: 10 },
    { desc: "a const binding named let in a for-of head", source: "for (const let of []) {}\n", line: 1, column: 12 },
    { desc: "a let binding named let in a for-in head", source: "for (let let in {}) {}\n", line: 1, column: 10 },
    { desc: "a const binding named let in a for-in head", source: "for (const let in {}) {}\n", line: 1, column: 12 },
    {
      desc: "a let binding named let in a for await head",
      source: inAsync("for await (let let of []) {}"),
      line: 2,
      column: 18,
    },
    {
      desc: "a const binding named let in a for await head",
      source: inAsync("for await (const let of []) {}"),
      line: 2,
      column: 20,
    },
    { desc: "a binding named let on the line after let", source: "for (let\n  let of []) {}\n", line: 2, column: 3 },
    {
      desc: "a binding named let on the line after const",
      source: "for (const\n  let in {}) {}\n",
      line: 2,
      column: 3,
    },
    { desc: "a binding named let after a comment", source: "for (let /* c */ let of []) {}\n", line: 1, column: 18 },
    { desc: "a binding named let with nothing to iterate", source: "for (let let of) {}\n", line: 1, column: 10 },
    {
      desc: "a binding named let before a pattern filter",
      source: "for (const let is 1 of []) {}\n",
      line: 1,
      column: 12,
    },
    {
      desc: "a binding named let before an of written with an escape",
      source: "for (let let o\\u0066 []) {}\n",
      line: 1,
      column: 10,
    },
    {
      desc: "a binding named let before an in written with an escape",
      source: "for (let let \\u0069n {}) {}\n",
      line: 1,
      column: 10,
    },
    // ES2027 §14.7.5.1 says the same of a using declaration's binding in a
    // for-of head. A for-in head takes no using declaration at all (its
    // ForDeclaration is [~Using]); one whose binding is `let` is reported at
    // that binding all the same.
    { desc: "a using binding named let in a for-of head", source: "for (using let of []) {}\n", line: 1, column: 12 },
    { desc: "a using binding named let in a for-in head", source: "for (using let in {}) {}\n", line: 1, column: 12 },
    {
      desc: "a using binding named let in a for await head",
      source: inAsync("for await (using let of []) {}"),
      line: 2,
      column: 20,
    },
    {
      desc: "a using binding named let before an of written with an escape",
      source: "for (using let o\\u0066 []) {}\n",
      line: 1,
      column: 12,
    },
    {
      desc: "an await using binding named let in a for-of head",
      source: inAsync("for (await using let of []) {}"),
      line: 2,
      column: 20,
    },
    {
      desc: "an await using binding named let in a for-in head",
      source: inAsync("for (await using let in {}) {}"),
      line: 2,
      column: 20,
    },
    {
      desc: "an await using binding named let in a for await head",
      source: inAsync("for await (await using let of []) {}"),
      line: 2,
      column: 26,
    },
    // After `const` no token is anything but the binding.
    {
      desc: "a reserved word as a const binding in a for-of head",
      source: "for (const class of []) {}\n",
      line: 1,
      column: 12,
    },
    { desc: "in as a const binding in a for-of head", source: "for (const in of []) {}\n", line: 1, column: 12 },
    { desc: "a number as a const binding in a for-in head", source: "for (const 1 in {}) {}\n", line: 1, column: 12 },
    // A private name is two of the lexer's tokens, `#` and its name; the `#`
    // is the token reported.
    {
      desc: "a private name as a const binding in a for-of head",
      source: "for (const #x of []) {}\n",
      line: 1,
      column: 12,
    },
    {
      desc: "a private name as a const binding in a for-in head",
      source: "for (const #x in {}) {}\n",
      line: 1,
      column: 12,
    },
    // What the rest of the head holds changes nothing: a `;`, a bracket that is
    // not closed, a token that does not scan, a `/`. The token is no binding
    // in a for(init; test; update) head either, so this needs no look past the
    // word that follows it (#3067). Guards, the twelve rows: each was reported
    // this way before #3067 as well, and they hold that in place now that the
    // rest of a head is scanned for a `;` of its own.
    {
      desc: "a let binding named let before in and two semicolons",
      source: "for (let let in o; a; b) {}\n",
      line: 1,
      column: 10,
    },
    {
      desc: "a let binding named let before in and a division",
      source: "for (let let in a / b) {}\n",
      line: 1,
      column: 10,
    },
    {
      desc: "a let binding named let before in and a character that starts no token",
      source: "for (let let in #) {}\n",
      line: 1,
      column: 10,
    },
    {
      desc: "a let binding named let before a pattern filter and a bracket that is not closed",
      source: "for (let let is P in [1, 2) {}\n",
      line: 1,
      column: 10,
    },
    {
      desc: "a let binding named let before an in written with an escape and a bracket that is not closed",
      source: "for (let let \\u0069n [1, 2) {}\n",
      line: 1,
      column: 10,
    },
    {
      desc: "a reserved word as a const binding before in and a bracket that is not closed",
      source: "for (const class in [1, 2) {}\n",
      line: 1,
      column: 12,
    },
    {
      desc: "a reserved word as a const binding before a regular expression holding a semicolon",
      source: "for (const class of /a;b/) {}\n",
      line: 1,
      column: 12,
    },
    {
      desc: "a private name as a const binding before of and two semicolons",
      source: "for (const #x of o; a; b) {}\n",
      line: 1,
      column: 12,
    },
    {
      desc: "a using binding named let before in and two semicolons",
      source: "for (using let in o; a; b) {}\n",
      line: 1,
      column: 12,
    },
    {
      desc: "a using binding named let before of and a bracket that is not closed",
      source: "for (using let of [1, 2) {}\n",
      line: 1,
      column: 12,
    },
    {
      desc: "an await using binding named let before in and a bracket that is not closed",
      source: inAsync("for (await using let in [1, 2) {}"),
      line: 2,
      column: 20,
    },
    {
      desc: "an await using binding named let before of and two semicolons",
      source: inAsync("for (await using let of o; a; b) {}"),
      line: 2,
      column: 20,
    },
    // How the same name is reported outside a for head.
    { desc: "a let declaration named let", source: "let let = 1;\n", line: 1, column: 5 },
  ] as const;

  for (const { desc, source, line, column } of noNameAnywhere)
    for (const { name, flags } of everyProfile)
      assertRejected(source, `${desc} (${name})`, flags, noName, line, column);

  // In strict mode code `let` always starts a declaration. In non-strict code
  // it is a variable's name before a token that starts no binding, and that
  // head is not a declaration at all (#2970).
  const noNameInStrictCode = [
    { desc: "a reserved word as a let binding in a for-of head", source: "for (let enum of []) {}\n" },
    { desc: "in as a let binding in a for-of head", source: "for (let in of []) {}\n" },
    { desc: "a string as a let binding in a for-in head", source: "for (let 'a' in {}) {}\n" },
    { desc: "a private name as a let binding in a for-of head", source: "for (let #x of []) {}\n" },
    {
      desc: "a private name as a let binding before in and a bracket that is not closed",
      source: "for (let #x in [1, 2) {}\n",
    },
    { desc: "a reserved word as a let binding before in and two semicolons", source: "for (let class in o; a; b) {}\n" },
  ] as const;

  for (const { desc, source } of noNameInStrictCode)
    for (const { name, flags } of strictProfiles)
      assertRejected(source, `${desc} (${name})`, flags, noName, 1, 10);

  // `var` may bind `let` in non-strict code only
  // (tests/language/for-loop-var/sloppy-let/), and nothing else that is no name.
  const strictVarProfiles = [
    { name: "var", flags: ["--compat-var"] },
    { name: "var and for-in loops", flags: ["--compat-var", "--compat-for-in-loop"] },
    { name: "var and traditional loops", flags: ["--compat-var", "--compat-traditional-for-loop"] },
    { name: "var and warning recovery", flags: ["--compat-var", "--warning-unsupported-features"] },
  ];
  for (const { name, flags } of strictVarProfiles) {
    assertRejected("for (var let of []) {}\n", `a var binding named let in a for-of head (${name})`,
      flags, noName, 1, 10);
    assertRejected("for (var let in {}) {}\n", `a var binding named let in a for-in head (${name})`,
      flags, noName, 1, 10);
  }
  for (const { name, flags } of [...strictVarProfiles, ...nonStrictProfiles.slice(1)]) {
    assertRejected("for (var class of []) {}\n", `a reserved word as a var binding in a for-of head (${name})`,
      flags, noName, 1, 10);
    assertRejected("for (var #x of []) {}\n", `a private name as a var binding in a for-of head (${name})`,
      flags, noName, 1, 10);
    assertRejected("for (var class in [1, 2) {}\n",
      `a reserved word as a var binding before in and a bracket that is not closed (${name})`, flags, noName, 1, 10);
  }

  // A pattern's own element named `let` is reported at that `let` already.
  const patterns = [
    {
      desc: "let as an array-pattern element in a for-of head",
      source: "for (const [let] of [[1]]) {}\n",
      message: "Expected destructuring pattern",
      column: 13,
    },
    {
      desc: "let as an object-pattern shorthand in a for-of head",
      source: "for (const { let } of [{}]) {}\n",
      message: "Object pattern shorthand requires an identifier binding",
      column: 14,
    },
    {
      desc: "let as an object-pattern target in a for-of head",
      source: "for (const { a: let } of [{}]) {}\n",
      message: "Expected destructuring pattern",
      column: 17,
    },
    {
      desc: "let as an array-pattern element in a for-in head",
      source: "for (let [let] in {}) {}\n",
      message: "Expected destructuring pattern",
      column: 11,
    },
  ] as const;

  for (const { desc, source, message, column } of patterns)
    for (const { name, flags } of everyProfile)
      assertRejected(source, `${desc} (${name})`, flags, message, 1, column);

  // A name the grammar reserves only in some code keeps its own error.
  for (const { name, flags } of strictProfiles)
    assertRejected("for (let yield of []) {}\n", `a for-of binding named yield (${name})`, flags,
      "Unexpected reserved word 'yield'", 1, 10);

  // A let or const declaration named let in a head with a `;` of its own is
  // the for(init; test; update) loop's own error in every profile, as the
  // same name written with an escape is (#3087): the loop's option does not
  // decide it, and warning recovery does not skip the loop.
  const counterNamedLet = [
    { desc: "a counter named let", source: "for (let let = 0; false; ) {}\n", column: 10 },
    { desc: "a const counter named let", source: "for (const let = 0; false; ) {}\n", column: 12 },
    { desc: "a declaration named let before the first semicolon", source: "for (let let; false; ) {}\n", column: 10 },
    // In strict code `var` may not bind `let` either.
    { desc: "a var counter named let", source: "for (var let = 0; false; ) {}\n", column: 10, extra: ["--compat-var"] },
  ];
  for (const { desc, source, column, extra } of counterNamedLet as { desc: string; source: string; column: number; extra?: string[] }[])
    for (const { name, flags } of [
      { name: "no options", flags: [] },
      { name: "ASI", flags: ["--compat-asi"] },
      { name: "warning recovery", flags: ["--warning-unsupported-features"] },
      { name: "traditional loops", flags: ["--compat-traditional-for-loop"] },
      { name: "traditional loops, ASI", flags: ["--compat-traditional-for-loop", "--compat-asi"] },
    ])
      assertRejected(source, `${desc} (${name})`, [...(extra ?? []), ...flags], noNameInInit, 1, column);

  // Any other head with a `;` of its own stays the for(init; test; update)
  // loop it is: without the option the loop form is the error, at `for`, and
  // with it the head's own.
  const stillTraditional = [
    {
      desc: "a using declaration named let before the first semicolon",
      source: "for (using let; false; ) {}\n",
      message: noSemicolon,
      line: 1,
      column: 12,
    },
    {
      desc: "an await using declaration named let before the first semicolon",
      source: inAsync("for (await using let; false; ) {}"),
      message: noSemicolon,
      line: 2,
      column: 20,
      forColumn: 3,
    },
  ] as const;

  for (const testCase of stillTraditional) {
    const { desc, source, message, line, column } = testCase;
    const forLine = "forColumn" in testCase ? 2 : 1;
    const forColumn = "forColumn" in testCase ? testCase.forColumn : 1;
    for (const asi of [[], ["--compat-asi"]]) {
      const suffix = asi.length ? " (ASI)" : "";
      assertRejected(source, `${desc}${suffix}`, asi, traditionalDisabled, forLine, forColumn);
      assertRejected(source, `${desc} (traditional loops)${suffix}`,
        ["--compat-traditional-for-loop", ...asi], message, line, column);
    }
  }

  // Outside a for head `await using let` before `of` starts no declaration.
  assertRejected(inAsync("await using let of [];"), "await using let of as a statement", [],
    'Expected ";" between expressions', 2, 15);

  // The token after the one that is no name may not scan at all. Looking at
  // it never reports that. The head then has no `;` that can be found, so it
  // is a malformed for-in or for-of head, and the `let` is the name it cannot
  // be, in every profile (#3091).
  const unscannable = [
    {
      desc: "an unterminated string after a binding named let",
      source: "for (let let \"abc\n",
    },
    {
      desc: "a character that starts no token after a binding named let",
      source: "for (let let #) {}\n",
    },
  ] as const;

  for (const { desc, source } of unscannable) {
    assertRejected(source, desc, [], noName, 1, 10);
    assertRejected(source, `${desc} (traditional loops)`, ["--compat-traditional-for-loop"], noName, 1, 10);
    assertRejected(source, `${desc} (warning recovery)`, ["--warning-unsupported-features"], noName, 1, 10);
  }

  // A look at the token after the one that is no name is given back when the
  // head is no for-in or for-of head, which the loop's reading then refuses at
  // that token, with traditional loops on and under warning recovery alike.
  {
    const source = 'for (const (/)/.source); false; ) {}\nconsole.log("after");\n';
    for (const flags of [["--compat-traditional-for-loop"], ["--warning-unsupported-features"]])
      assertRejected(source, `a regular expression after a token that is no binding (${flags[0]})`, flags,
        noNameInInit, 1, 12);
  }
}

// -- A for head with no ';' of its own is no for(init; test; update) loop (#3067) -

console.log("A for head with no ';' of its own...");
{
  // The head of a for(init; test; update) loop has two `;` of its own (ES2026
  // §14.7.4) and a for-in or for-of head has none (ES2026 §14.7.5). A head
  // without one is therefore a for-in or for-of head, complete or not: where it
  // goes wrong it is a SyntaxError at that token, whichever loop forms the
  // options enable, and warning recovery does not skip it. A token that stands
  // where a declaration's binding goes is the name it cannot be, as in #3054;
  // any other token stands where `of` or `in` goes.
  //
  // #3067 left three kinds of head to the loop's reading, because a scan
  // ahead of the parse could not be relied on there: one whose brackets do
  // not pair up, one with a token that does not scan, and one in which the
  // scan meets a `/`. The parse reads every head now, and those heads follow
  // the same rule (#3091). A loop that runs holds a `/` often enough, so the
  // last part of this section runs such loops.
  //
  // A block or a row marked as a guard gave the same result before #3067. It
  // fails on neither build, and its comment says what it holds in place.
  const noName = "Expected variable name";
  const needsOfOrIn = 'Expected "of" or "in" after the left-hand side of a for loop';
  const forInDisabled = "'for...in' loops are not supported by default in GocciaScript";
  const traditionalDisabled =
    "Traditional 'for(;;)' loops are not supported by default in GocciaScript";
  const warningRecovery = "--warning-unsupported-features";
  const forInLoops = "--compat-for-in-loop";
  const traditionalLoops = "--compat-traditional-for-loop";
  const nonStrictMode = "--compat-non-strict-mode";
  const varDeclarations = "--compat-var";
  const moduleCode = "--source-type=module";
  const nonStrictVar = [nonStrictMode, varDeclarations];
  type Profile = { name: string; flags: string[] };
  const strictProfiles: Profile[] = [
    { name: "no options", flags: [] },
    { name: "warning recovery", flags: [warningRecovery] },
    { name: "for-in loops", flags: [forInLoops] },
    { name: "traditional loops", flags: [traditionalLoops] },
    {
      name: "warning recovery, for-in and traditional loops",
      flags: [warningRecovery, forInLoops, traditionalLoops],
    },
    { name: "ASI", flags: ["--compat-asi"] },
  ];
  const withFlags = (profiles: Profile[], label: string, flags: string[]): Profile[] =>
    profiles.map((profile) => ({ name: `${label}, ${profile.name}`, flags: [...flags, ...profile.flags] }));
  const nonStrictProfiles = withFlags(strictProfiles, "non-strict mode", [nonStrictMode]);
  const everyProfile = [
    ...strictProfiles,
    { name: "module code", flags: [moduleCode] },
    ...nonStrictProfiles,
  ];
  const inAsync = (head: string) => `const run = async () => {\n  ${head}\n};\n`;

  // The whole message, not a part of it: no other message starts with either.
  const assertRejected = (
    source: string, desc: string, flags: readonly string[], message: string, line: number, column: number,
  ) => assertSyntaxError(source, desc, [...flags], { message, line, column });

  // What a run that ends well printed, in order: the first line of each
  // warning, and the lines the sources below print themselves ("ran" and a
  // value from a loop's body, "after" from the statement past the loop). A
  // loop that is skipped prints its warning and no "ran" line. With
  // withPositions the position line under each warning or error counts too,
  // as `--> <stdin>:1:1`.
  const traditionalWarning = `Warning: ${traditionalDisabled}`;
  const forInWarning = `Warning: ${forInDisabled}`;
  const assertPrints = (
    source: string, desc: string, flags: readonly string[], expected: readonly string[], withPositions = false,
  ) => {
    const run = spawnSync([RUNNER, ...flags, "-"], {
      stdin: new TextEncoder().encode(source),
      stdout: "pipe",
      stderr: "pipe",
    });
    const printed = normalizeLineEndings(run.stdout.toString() + run.stderr.toString());
    const shown = withPositions ? /^(ran |after$|Warning: |\w*Error: |\s*--> )/ : /^(ran |after$|Warning: |\w*Error: )/;
    const lines = printed.split("\n").filter((line) => shown.test(line)).map((line) => line.trimStart());
    if (run.exitCode !== 0 || lines.length !== expected.length || lines.some((line, index) => line !== expected[index]))
      throw new Error(
        `${desc} (${flags.join(" ") || "no options"}) should print ${JSON.stringify(expected)}, got exit=${run.exitCode} ${JSON.stringify(lines)}\n${printed}`,
      );
  };

  // Rejected the same way in every profile. A row marked as a guard was
  // rejected this way before #3067 as well, by the rule of #3054: its token
  // stands directly before `in` or `of`.
  const rejected = [
    // After `using`, `await using`, and `let` where it may name a variable, the
    // token on their line stands where the binding goes.
    { desc: "a reserved word after using", source: "for (using class of []) {}\n", message: noName, line: 1, column: 12 },
    { desc: "enum after using", source: "for (using enum of []) {}\n", message: noName, line: 1, column: 12 },
    { desc: "a number after using", source: "for (using 1 of []) {}\n", message: noName, line: 1, column: 12 },
    { desc: "a pattern after using", source: "for (using {a} of []) {}\n", message: noName, line: 1, column: 12 },
    {
      desc: "a reserved word after await using",
      source: inAsync("for (await using class of []) {}"),
      message: noName,
      line: 2,
      column: 20,
    },
    {
      desc: "enum after await using",
      source: inAsync("for (await using enum of []) {}"),
      message: noName,
      line: 2,
      column: 20,
    },
    {
      desc: "a number after await using",
      source: inAsync("for (await using 1 of []) {}"),
      message: noName,
      line: 2,
      column: 20,
    },
    {
      desc: "a reserved word after using in a for await head",
      source: inAsync("for await (using class of []) {}"),
      message: noName,
      line: 2,
      column: 20,
    },
    // Guards in strict mode code, the next two; new in non-strict code, where
    // `let` may name a variable: neither token can follow one.
    { desc: "a reserved word after let", source: "for (let class of []) {}\n", message: noName, line: 1, column: 10 },
    { desc: "a number after let in a for-in head", source: "for (let 1 in {}) {}\n", message: noName, line: 1, column: 10 },
    // More than one token where the binding goes.
    { desc: "a negative number after const", source: "for (const -1 of []) {}\n", message: noName, line: 1, column: 12 },
    { desc: "a sum after const", source: "for (const 1 + 2 of []) {}\n", message: noName, line: 1, column: 12 },
    { desc: "a parenthesised name after const", source: "for (const (a) of []) {}\n", message: noName, line: 1, column: 12 },
    // Guards, the next two.
    { desc: "a string after const", source: "for (const 'a' of []) {}\n", message: noName, line: 1, column: 12 },
    { desc: "a template after const", source: "for (const `t` in {}) {}\n", message: noName, line: 1, column: 12 },
    // The scan for the head's own `;` passes one inside brackets.
    {
      desc: "a negative number after const before a function body",
      source: "for (const -1 of [() => { f(); }]) {}\n",
      message: noName,
      line: 1,
      column: 12,
    },
    // Nothing where the binding goes.
    { desc: "const alone in the head", source: "for (const) {}\n", message: noName, line: 1, column: 11 },
    { desc: "a declaration named let alone in the head", source: "for (let let) {}\n", message: noName, line: 1, column: 10 },
    {
      desc: "a declaration list that starts with let before of",
      source: "for (let let, x of []) {}\n",
      message: noName,
      line: 1,
      column: 10,
    },
    // A second name.
    { desc: "two names", source: "for (a b of []) {}\n", message: needsOfOrIn, line: 1, column: 8 },
    { desc: "a const binding and a name", source: "for (const x y of []) {}\n", message: needsOfOrIn, line: 1, column: 14 },
    {
      desc: "a let binding and a name in a for-in head",
      source: "for (let x y in {}) {}\n",
      message: needsOfOrIn,
      line: 1,
      column: 12,
    },
    { desc: "a using binding and a name", source: "for (using x y of []) {}\n", message: needsOfOrIn, line: 1, column: 14 },
    {
      desc: "an await using binding and a name",
      source: inAsync("for (await using x y of []) {}"),
      message: needsOfOrIn,
      line: 2,
      column: 22,
    },
    { desc: "a pattern and a name", source: "for (const [a] b of []) {}\n", message: needsOfOrIn, line: 1, column: 16 },
    { desc: "a member and a name", source: "for (x.y z of []) {}\n", message: needsOfOrIn, line: 1, column: 10 },
    // `using` is the target here, so the token after its member stands where
    // `of` or `in` goes and not where a binding does.
    {
      desc: "a reserved word after a member of using",
      source: "for (using.x class of []) {}\n",
      message: needsOfOrIn,
      line: 1,
      column: 14,
    },
    { desc: "a name after async", source: "for (async x of []) {}\n", message: needsOfOrIn, line: 1, column: 12 },
    {
      desc: "a const binding and a name in a for await head",
      source: inAsync("for await (const x y of []) {}"),
      message: needsOfOrIn,
      line: 2,
      column: 22,
    },
    {
      desc: "two names in a for await head",
      source: inAsync("for await (a b of []) {}"),
      message: needsOfOrIn,
      line: 2,
      column: 16,
    },
    // A line break ends no head, with or without ASI: no semicolon is ever
    // inserted as one of the two of a for(init; test; update) head (ES2026
    // §12.10.1).
    { desc: "a name on the line after a binding", source: "for (let x\n y of []) {}\n", message: needsOfOrIn, line: 2, column: 2 },
    { desc: "a name on the line after a name", source: "for (a\n b of []) {}\n", message: needsOfOrIn, line: 2, column: 2 },
    // `using` starts a declaration only before a name on its own line, and one
    // written with an escape is a name. Anything else after it is a second
    // name.
    { desc: "a name on the line after using", source: "for (using\n x of []) {}\n", message: needsOfOrIn, line: 2, column: 2 },
    { desc: "let on the line after using", source: "for (using\n  let of []) {}\n", message: needsOfOrIn, line: 2, column: 3 },
    {
      desc: "let after using written with an escape",
      source: "for (\\u0075sing let of []) {}\n",
      message: needsOfOrIn,
      line: 1,
      column: 17,
    },
    { desc: "let after a name other than using", source: "for (a let of []) {}\n", message: needsOfOrIn, line: 1, column: 8 },
    {
      desc: "using let after a name other than await",
      source: "for (a using let of []) {}\n",
      message: needsOfOrIn,
      line: 1,
      column: 8,
    },
    // An initializer, an operator or a second declaration where `of` or `in`
    // goes.
    { desc: "a let binding with an initializer", source: "for (let x = 1 of []) {}\n", message: needsOfOrIn, line: 1, column: 12 },
    {
      desc: "a const binding with an initializer in a for-in head",
      source: "for (const x = 1 in {}) {}\n",
      message: needsOfOrIn,
      line: 1,
      column: 14,
    },
    {
      desc: "a using binding with an initializer",
      source: "for (using x = 1 of []) {}\n",
      message: needsOfOrIn,
      line: 1,
      column: 14,
    },
    { desc: "a pattern with an initializer", source: "for (let [a] = [1] of []) {}\n", message: needsOfOrIn, line: 1, column: 14 },
    { desc: "two declarations", source: "for (let x, y of []) {}\n", message: needsOfOrIn, line: 1, column: 11 },
    { desc: "a type annotation on the binding", source: "for (const x: number of []) {}\n", message: needsOfOrIn, line: 1, column: 13 },
    { desc: "an assignment", source: "for (a = 1 of []) {}\n", message: needsOfOrIn, line: 1, column: 8 },
    { desc: "a sum", source: "for (a + b of []) {}\n", message: needsOfOrIn, line: 1, column: 8 },
    { desc: "a conditional", source: "for (x ? y : z of []) {}\n", message: needsOfOrIn, line: 1, column: 8 },
    // After a binding a `!` negates nothing, so the `of` after it still ends
    // the scan for the head's own `;`, before the one in the iterable.
    {
      desc: "an exclamation mark after a binding before a regular expression holding a semicolon",
      source: 'for (let x! of /a;b/.exec("a;b")) {}\n',
      message: needsOfOrIn,
      line: 1,
      column: 11,
    },
    { desc: "an assignment to a member in a for-in head", source: "for (x.y = 1 in {}) {}\n", message: needsOfOrIn, line: 1, column: 10 },
    // A head that ends where `of` or `in` goes, at its `)` or with the source.
    { desc: "a binding alone in the head", source: "for (let x) {}\n", message: needsOfOrIn, line: 1, column: 11 },
    { desc: "a name alone in the head", source: "for (x) {}\n", message: needsOfOrIn, line: 1, column: 7 },
    {
      desc: "a binding with an initializer alone in the head",
      source: "for (let x = 1) {}\n",
      message: needsOfOrIn,
      line: 1,
      column: 12,
    },
    { desc: "two names alone in the head", source: "for (x y) {}\n", message: needsOfOrIn, line: 1, column: 8 },
    { desc: "a binding at the end of the source", source: "for (let x", message: needsOfOrIn, line: 1, column: 11 },
    { desc: "two names at the end of the source", source: "for (a b", message: needsOfOrIn, line: 1, column: 8 },
    { desc: "const at the end of the source", source: "for (const", message: noName, line: 1, column: 11 },
    // The scan for the head's own `;` ends at the `of` after what can be a
    // target, so nothing past that `of` counts. The iterable may not scan: the
    // head is refused before it is reached. The first row is a guard.
    {
      desc: "a reserved word after const before a string that does not end",
      source: 'for (const class of "abc\n',
      message: noName,
      line: 1,
      column: 12,
    },
    { desc: "two names before a string that does not end", source: 'for (a b of "abc\n', message: needsOfOrIn, line: 1, column: 8 },
    {
      desc: "two names before a character that starts no token",
      source: "for (a b of #) {}\n",
      message: needsOfOrIn,
      line: 1,
      column: 8,
    },
    // Nor does a `/` there make the scan unsure of the head.
    { desc: "two names before a division", source: "for (a b of c / d) {}\n", message: needsOfOrIn, line: 1, column: 8 },
    {
      desc: "two names before a regular expression holding a semicolon",
      source: "for (x y of /a;b/) {}\n",
      message: needsOfOrIn,
      line: 1,
      column: 8,
    },
    // A `/` in a string or in the text of a template is no token of the head.
    { desc: "two names before a string holding a slash", source: "for (a b in 'c / d') {}\n", message: needsOfOrIn, line: 1, column: 8 },
    {
      desc: "two names before a template holding a slash in its text",
      source: "for (a b in `c / d`) {}\n",
      message: needsOfOrIn,
      line: 1,
      column: 8,
    },
  ] as const;

  for (const { desc, source, message, line, column } of rejected)
    for (const { name, flags } of everyProfile)
      assertRejected(source, `${desc} (${name})`, flags, message, line, column);

  // A `;` past the `of` that ends the search is not the head's own: the head
  // is refused at its second name, as without the `;`, and warning recovery
  // does not skip it, where before #3067 it skipped the head as a
  // for(init; test; update) loop.
  assertRejected('for (a b of xs; ; ) {}\nconsole.log("after");\n', "two names before of and two semicolons",
    [warningRecovery], needsOfOrIn, 1, 8);

  // After `let` alone the profiles part. In strict mode code `let` starts a
  // declaration, and the token after it stands where the binding goes. In
  // non-strict code `let` may name a variable, and a token that goes on with
  // an expression, or ends the head, then follows a target like any other: it
  // stands where `of` or `in` goes, as after the `x` of `for (x = 1 of [])`. A
  // token that cannot follow an operand is the name it cannot be in both
  // (above: `for (let class of [])`).
  const afterLetAlone = [
    { desc: "an operator after let", source: "for (let + 1 of []) {}\n", column: 10 },
    { desc: "an initializer after let", source: "for (let = 1 of []) {}\n", column: 10 },
    { desc: "a negated name after let", source: "for (let -x of []) {}\n", column: 10 },
    { desc: "let alone in the head", source: "for (let) {}\n", column: 9 },
  ] as const;

  for (const { desc, source, column } of afterLetAlone)
    for (const { name, flags } of everyProfile)
      assertRejected(source, `${desc} (${name})`, flags, flags.includes(nonStrictMode) ? needsOfOrIn : noName, 1, column);

  // The same with the variable declared, and after `using`, which names a
  // variable in strict mode code as well (above: `for (using class of [])`, a
  // token that cannot follow one). Reported where `of` or `in` goes with no
  // loop option, under warning recovery, which skips none of them, and with
  // traditional loops on, where none of them is that loop's.
  const afterVariableAlone = [
    { desc: "an initializer after a variable named let", source: "var let; for (let = 1 of [1]) ;\n", flags: nonStrictVar, column: 19 },
    { desc: "a variable named let alone in the head", source: "var let; for (let) ;\n", flags: nonStrictVar, column: 18 },
    { desc: "a sum after a variable named let", source: "var let; for (let + 1 of [1]) ;\n", flags: nonStrictVar, column: 19 },
    { desc: "a variable named using alone in the head", source: "var using; for (using) ;\n", flags: [varDeclarations], column: 22 },
    {
      desc: "a compound assignment after a variable named using",
      source: "var using; for (using += 1 in {}) ;\n",
      flags: [varDeclarations],
      column: 23,
    },
    {
      desc: "a conditional after a variable named using",
      source: "var using; for (using ? 1 : 2 of [1]) ;\n",
      flags: [varDeclarations],
      column: 23,
    },
  ] as const;

  for (const { desc, source, flags, column } of afterVariableAlone)
    for (const loops of [[], [warningRecovery], [traditionalLoops]])
      assertRejected(source, `${desc} (${[...flags, ...loops].join(" ")})`, [...flags, ...loops], needsOfOrIn, 1, column);

  // What a person reads, which the JSON read above does not carry: the
  // suggestion, the position and the caret under the token, for the two
  // messages a head with no `;` gets, and the suggestion under the warning of
  // each loop that warning recovery skips. The two warnings are guards: their
  // texts are those from before #3067, which every skip of a loop now takes
  // from one place.
  const assertShows = (
    source: string, desc: string, flags: readonly string[], exitCode: number, shown: readonly string[],
  ) => {
    const run = spawnSync([RUNNER, ...flags, "-"], {
      stdin: new TextEncoder().encode(source),
      stdout: "pipe",
      stderr: "pipe",
    });
    const printed = normalizeLineEndings(run.stdout.toString() + run.stderr.toString());
    if (run.exitCode !== exitCode || !printed.includes(`${shown.join("\n")}\n`))
      throw new Error(`${desc} should exit ${exitCode} and show ${JSON.stringify(shown)}, got exit=${run.exitCode}\n${printed}`);
  };
  const caretAt = (column: number) => `     | ${" ".repeat(column - 1)}^`;
  assertShows("for (a b of []) {}\n", "two names, as shown", [], 1, [
    `SyntaxError: ${needsOfOrIn}`,
    "  Suggestion: Use 'for (const item of iterable)'",
    "  --> <stdin>:1:8",
    "   1 | for (a b of []) {}",
    caretAt(8),
  ]);
  assertShows("for (const -1 of []) {}\n", "a negative number after const, as shown", [], 1, [
    `SyntaxError: ${noName}`,
    "  Suggestion: Provide a name for the variable (e.g., let myVar = ...)",
    "  --> <stdin>:1:12",
    "   1 | for (const -1 of []) {}",
    caretAt(12),
  ]);
  assertShows(
    'for (let i = 0; i < 1; i++) {}\nconsole.log("after");\n',
    "a for(init; test; update) loop that is skipped, as shown",
    [warningRecovery],
    0,
    [
      traditionalWarning,
      "  Suggestion: Use for...of/array methods, or enable --compat-traditional-for-loop",
      "  --> <stdin>:1:1",
      "after",
    ],
  );
  assertShows('for (const k in {}) {}\nconsole.log("after");\n', "a for-in loop that is skipped, as shown", [warningRecovery], 0, [
    forInWarning,
    "  Suggestion: Use Object.keys()/Object.entries() with for...of, or enable --compat-for-in-loop",
    "  --> <stdin>:1:1",
    "after",
  ]);

  // Warning recovery reads every head as the loop options and --compat-var
  // read it, and skips a loop once its head is read: with its kind's warning
  // at `for` while that kind is off, and with the `var` warning at the `var`
  // while its head declares with `var` and --compat-var is off (#3530). A
  // for(init; test; update) head is that loop's whatever its first token
  // (#3532), and in module code a head that starts with `await` is no target
  // (#2782). Without warning recovery each is the error it was: a head that
  // starts with an operator, or with `using of =`, is read as a target there,
  // and refused where that reading stops.
  const varWarning = "Warning: 'var' declarations are not supported in GocciaScript";
  const headsReadWhole = [
    {
      desc: "a for(;;) head that declares with var",
      source: 'for (var i = 0; i < 2; i++) console.log("ran", i);\nconsole.log("after");\n',
      kind: "loop",
      declaresVar: true,
      without: { message: "Expected expression", line: 1, column: 6 },
    },
    {
      desc: "a for(;;) head that declares two var bindings with a division",
      source: 'for (var i = 8 / 2, j = /;/; i < 2; i++) console.log("ran", i);\nconsole.log("after");\n',
      kind: "loop",
      declaresVar: true,
      without: { message: "Expected expression", line: 1, column: 6 },
    },
    {
      desc: "a for-of head that declares with var",
      source: 'for (var x of [1, 2]) console.log("ran", x);\nconsole.log("after");\n',
      kind: "of",
      declaresVar: true,
      without: { message: "Expected expression", line: 1, column: 6 },
    },
    {
      desc: "a for-of head that declares a pattern with var",
      source: 'for (var { k } of [{ k: 1 }]) console.log("ran", k);\nconsole.log("after");\n',
      kind: "of",
      declaresVar: true,
      without: { message: "Expected expression", line: 1, column: 6 },
    },
    {
      desc: "a for-in head that declares with var",
      source: 'for (var k in { a: 1 }) console.log("ran", k);\nconsole.log("after");\n',
      kind: "in",
      declaresVar: true,
      without: { message: "Expected expression", line: 1, column: 6 },
    },
    {
      desc: "a for(;;) head that starts with ++",
      source: 'let x = 0;\nfor (++x; x < 2; x++) console.log("ran", x);\nconsole.log("after");\n',
      kind: "loop",
      declaresVar: false,
      without: { message: "Expected expression", line: 2, column: 6 },
    },
    {
      desc: "a for(;;) head that starts with !",
      source: 'let x = 0;\nfor (!x; x < 2; x++) console.log("ran", x);\nconsole.log("after");\n',
      kind: "loop",
      declaresVar: false,
      without: { message: "Expected expression", line: 2, column: 6 },
    },
    {
      desc: "a for(;;) head that starts with ! before a regular expression holding a semicolon",
      source: 'let x = 0;\nfor (!/;/.test(";"); x < 1; x++) console.log("ran", x);\nconsole.log("after");\n',
      kind: "loop",
      declaresVar: false,
      without: { message: "Expected expression", line: 2, column: 6 },
    },
    {
      desc: "a for(;;) head that declares a binding named of with using",
      source: 'for (using of = null; ; ) { console.log("ran", of); break; }\nconsole.log("after");\n',
      kind: "loop",
      declaresVar: false,
      without: { message: "Expected expression", line: 1, column: 15 },
    },
    {
      desc: "a for(;;) head that starts with await, in module code",
      source: 'export {};\nfor (await 1; false; ) console.log("ran", 1);\nconsole.log("after");\n',
      kind: "loop",
      declaresVar: false,
      without: { message: traditionalDisabled, line: 2, column: 1 },
    },
    {
      desc: "a for(;;) head that starts with await using, in module code",
      source: 'export {};\nfor (await using r = { [Symbol.asyncDispose]() {} }; false; ) console.log("ran", 1);\nconsole.log("after");\n',
      kind: "loop",
      declaresVar: false,
      without: { message: traditionalDisabled, line: 2, column: 1 },
    },
  ] as const;

  for (const { desc, source, kind, declaresVar, without } of headsReadWhole) {
    assertRejected(source, desc, [], without.message, without.line, without.column);
    const kindFlag = kind === "loop" ? traditionalLoops : kind === "in" ? forInLoops : undefined;
    const kindWarning = kind === "loop" ? traditionalWarning : kind === "in" ? forInWarning : undefined;
    for (const kindOn of kindFlag ? [false, true] : [true]) {
      const flags = kindOn && kindFlag ? [kindFlag, warningRecovery] : [warningRecovery];
      const warnings = [...(kindOn ? [] : [kindWarning!]), ...(declaresVar ? [varWarning] : [])];
      if (warnings.length)
        assertPrints(source, `${desc}, skipped`, flags, [...warnings, "after"]);
    }
  }
  // The other module contexts of #2782: code that is a module by the option,
  // an await of a name, and an async arrow in a module.
  assertPrints('for (await 1; false; ) console.log("ran", 1);\nconsole.log("after");\n',
    "a for(;;) head that starts with await, in code that is a module by the option, skipped",
    [moduleCode, warningRecovery], [traditionalWarning, "after"]);
  assertPrints('export {};\nconst p = Promise.resolve(1);\nfor (await p; false; ) console.log("ran", 1);\nconsole.log("after");\n',
    "a for(;;) head that starts with await of a name, in module code, skipped",
    [warningRecovery], [traditionalWarning, "after"]);
  assertPrints('export {};\nconst f = async () => { for (await 1; false; ) console.log("ran", 1); console.log("after"); };\nf();\n',
    "a for(;;) head that starts with await, in an async arrow in module code, skipped",
    [warningRecovery], [traditionalWarning, "after"]);
  // Where the warnings point, and what the var warning suggests.
  assertShows('for (var i = 0; i < 2; i++) {}\nconsole.log("after");\n', "a for(;;) loop with a var head, skipped, as shown",
    [warningRecovery], 0, [
      traditionalWarning,
      "  Suggestion: Use for...of/array methods, or enable --compat-traditional-for-loop",
      "  --> <stdin>:1:1",
      varWarning,
      "  Suggestion: Use 'let' or 'const' instead",
      "  --> <stdin>:1:6",
      "after",
    ]);
  // With --compat-var and the loop on, each var head runs.
  assertPrints('for (var i = 0; i < 2; i++) console.log("ran", i);\nconsole.log("after");\n', "a for(;;) loop with a var head",
    [varDeclarations, traditionalLoops, warningRecovery], ["ran 0", "ran 1", "after"]);
  assertPrints('for (var x of [1]) console.log("ran", x);\nconsole.log("after");\n', "a for-of loop with a var head",
    [varDeclarations, warningRecovery], ["ran 1", "after"]);
  // A skipped head adds no warning for what it holds: the loop's stands for
  // the function, the loop and the `==` in this one.
  assertPrints(
    'for (let f = () => { for (var q of [1]) {} return 1 == 1; }; f() < 0; ) {}\nconsole.log("after");\n',
    "a for(;;) loop whose head holds a loop with a var head and ==, skipped",
    [warningRecovery], [traditionalWarning, "after"]);
  // A head that the loop's reading refuses is refused, and not skipped.
  assertRejected('for (let i = 0; i < ; i++) {}\nconsole.log("after");\n', "a for(;;) head with a test missing",
    [warningRecovery], "Expected expression", 1, 21);
  assertRejected('for (var i = 0; i < ; i++) {}\nconsole.log("after");\n', "a for(;;) head with a var binding and a test missing",
    [warningRecovery], "Expected expression", 1, 21);
  // A skipped body that is an expression statement ends at a line break it
  // cannot go on across, with or without ASI, as ExpressionStatement ends it,
  // and goes on across one before a `.` (#3584).
  for (const flags of [[warningRecovery], [warningRecovery, "--compat-asi"]]) {
    const asi = flags.length > 1 ? ", with ASI" : "";
    assertPrints('for (; false; ) console.log("ran")\nconsole.log("after");\n',
      `a skipped body that ends at its line break${asi}`, flags, [traditionalWarning, "after"]);
    assertPrints('for (; false; ) if (globalThis) console.log("ran")\nconsole.log("after");\n',
      `a skipped if statement that ends at its line break${asi}`, flags, [traditionalWarning, "after"]);
    assertPrints('for (; false; ) console.log("ran")\n  .toString(); console.log("ran after the body");\nconsole.log("after");\n',
      `a skipped body that goes on across a line break${asi}`, flags, [traditionalWarning, "ran after the body", "after"]);
    // A body on the line after the head starts there: the line break after
    // the head's `)` ends nothing.
    assertPrints('for (; false; )\n  console.log("ran");\nconsole.log("after");\n',
      `a skipped body on the line after its head${asi}`, flags, [traditionalWarning, "after"]);
    assertPrints('for (; false; )\n  if (globalThis)\n    console.log("ran");\n  else\n    console.log("ran");\nconsole.log("after");\n',
      `a skipped if statement over several lines${asi}`, flags, [traditionalWarning, "after"]);
    // After an arrow function's block body only a `,` or a `:` goes on.
    assertPrints('let x;\nfor (; false; ) x = () => {}\n[1].forEach(() => console.log("ran", 1));\nconsole.log("after");\n',
      `a skipped body that ends after an arrow function's block body${asi}`, flags,
      [traditionalWarning, "ran 1", "after"]);
    assertPrints('let x;\nfor (; false; ) x = 1\n  ? () => { }\n  : null;\nconsole.log("after");\n',
      `a skipped body whose conditional goes on after an arrow function's block body${asi}`, flags,
      [traditionalWarning, "after"]);
    // A type assertion's type ends where a type does, and at a conditional's `:`.
    // Without ASI the next line needs a `;` before it, as with the loop's own
    // option (#3585).
    if (asi)
      assertPrints('let x, y;\nfor (; false; ) x = y as Array<string>\nconsole.log("after");\n',
        `a skipped body that ends after a type assertion${asi}`, flags, [traditionalWarning, "after"]);
    else
      assertSyntaxError('let x, y;\nfor (; false; ) x = y as Array<string>\nconsole.log("after");\n',
        "a skipped body that ends after a type assertion, without ASI", flags,
        { messageIncludes: 'Unexpected "console" after a type', line: 3, column: 1 });
    assertPrints('let x, a, b, c;\nfor (; false; ) x = c ? a as number : b\n(console.log("ran", 1));\nconsole.log("after");\n',
      `a skipped body with an assertion in a conditional's first branch${asi}`, flags, [traditionalWarning, "after"]);
    // The block body of an async arrow at the statement's own level reads
    // `await` as the operator.
    assertPrints('let x;\nconst f = () => { for (; false; ) x = async (s) => { await /{/; }; };\nconsole.log("after");\n',
      `a skipped body with an async arrow's block body${asi}`, flags, [traditionalWarning, "after"]);
    // A function declaration as an if statement's body ends at its `}`.
    assertPrints('for (; false; ) if (globalThis) function g() {}\nconsole.log("after");\n',
      `a skipped if statement whose body declares a function${asi}`, [...flags, nonStrictMode], [traditionalWarning, "after"]);
  }
  // With ASI, a skipped var initializer goes on across a line break before a
  // conditional's `:` after an arrow function's block body.
  assertPrints('var h = 1\n  ? () => { }\n  : null;\nconsole.log("after");\n',
    "a skipped var initializer whose conditional goes on after an arrow function's block body, with ASI",
    [warningRecovery, "--compat-asi"], [varWarning, "after"]);
  // A head that starts with `yield` in a generator begins no target, so it
  // is a for(;;) head, as with traditional loops on.
  assertPrints('const g = { *m() { for (yield /re/.exec("s"); false; ) {} } };\nconsole.log("after");\n',
    "a for(;;) head that starts with yield and a regular expression, in a generator method, skipped",
    [warningRecovery], [traditionalWarning, "after"]);
  // The same with a `)` in the regular expression, which the search for the
  // head's `;` steps over, and in a generator declared with `function`
  // (#2783).
  assertPrints('function* g() { for (yield /[)]/; false;) {} console.log("after"); }\ng().next();\n',
    "a for(;;) head that starts with yield and a regular expression holding a ), in a generator declared with function, skipped",
    [warningRecovery, "--compat-function"], [traditionalWarning, "after"]);
  assertPrints('const o = { *g() { for (yield /[)]/; false;) {} console.log("after"); } };\no.g().next();\n',
    "a for(;;) head that starts with yield and a regular expression holding a ), in a generator method, skipped",
    [warningRecovery], [traditionalWarning, "after"]);

  // `await` begins no for-in or for-of head before a name, or before `using`
  // on another line than its binding (ES2027 §14.7.5). Module code refuses
  // `await` as a name before the head is read. A head that starts with
  // `await /` is further down, with the heads that hold a `/`.
  const afterAwait = [
    { desc: "a name after await in an async function", source: inAsync("for (await x of []) {}"), line: 2, column: 14 },
    {
      desc: "let on the line after await using",
      source: inAsync("for (await using\n    let of []) {}"),
      line: 2,
      column: 14,
    },
    {
      desc: "using let on the line after await",
      source: inAsync("for (await\n    using let of []) {}"),
      line: 3,
      column: 5,
    },
  ] as const;

  for (const { desc, source, line, column } of afterAwait)
    for (const { name, flags } of [...strictProfiles, ...nonStrictProfiles])
      assertRejected(source, `${desc} (${name})`, flags, needsOfOrIn, line, column);

  // In non-strict code `let` may be a variable, and a member of it is a
  // target with no binding after it.
  for (const { name, flags } of nonStrictProfiles)
    assertRejected("for (let.x 1 in {}) {}\n", `a number after a member of let (${name})`, flags, needsOfOrIn, 1, 12);

  // A `var` head is one more declaration.
  const strictVarProfiles = withFlags(strictProfiles, "var", [varDeclarations]);
  const nonStrictVarProfiles = withFlags(nonStrictProfiles, "var", [varDeclarations]);
  const rejectedVar = [
    // A guard.
    { desc: "a number after var in a for-in head", source: "for (var 1 in {}) {}\n", message: noName, column: 10 },
    { desc: "a negative number after var", source: "for (var -1 of []) {}\n", message: noName, column: 10 },
    { desc: "a var binding and a name", source: "for (var x y of []) {}\n", message: needsOfOrIn, column: 12 },
    // In non-strict code too: only `in` may follow the initializer of a `var`
    // binding (ES2026 B.3.5, below), so before `of` the `=` is where `of` or
    // `in` goes, as in strict mode code.
    { desc: "a var binding with an initializer", source: "for (var x = 1 of []) {}\n", message: needsOfOrIn, column: 12 },
    { desc: "two var declarations before in", source: "for (var x = 1, y in {}) {}\n", message: needsOfOrIn, column: 12 },
    {
      desc: "a var binding with an initializer alone in the head",
      source: "for (var x = 1) {}\n",
      message: needsOfOrIn,
      column: 12,
    },
    {
      desc: "a var pattern with an initializer in a for-in head",
      source: "for (var [a] = [1] in {}) {}\n",
      message: needsOfOrIn,
      column: 14,
    },
    {
      desc: "a var binding with an initializer in a for await head",
      source: inAsync("for await (var x = 1 of []) {}"),
      message: needsOfOrIn,
      line: 2,
      column: 20,
    },
  ] as const;

  for (const testCase of rejectedVar)
    for (const { name, flags } of [...strictVarProfiles, ...nonStrictVarProfiles])
      assertRejected(testCase.source, `${testCase.desc} (${name})`, flags, testCase.message,
        "line" in testCase ? testCase.line : 1, testCase.column);

  // ES2026 B.3.5: in non-strict code `for (var x = init in obj)` is a for-in
  // statement, the one head with no `;` that goes on with an initializer. In
  // strict mode code the initializer is where `in` goes.
  const initializerHead = 'var o = { a: 1 };\nfor (var x = 1 in o) console.log("ran", x);\nconsole.log("after");\n';
  for (const { name, flags } of [
    ...strictVarProfiles,
    { name: "var, module code", flags: [varDeclarations, "--source-type=module"] },
  ])
    assertRejected(initializerHead, `a for-in head with a var initializer in strict mode code (${name})`,
      flags, needsOfOrIn, 2, 12);
  // While for-in loops are off it is reported as the for-in loop it is, with
  // or without traditional loops, and warning recovery skips it as one.
  for (const { name, flags } of nonStrictVarProfiles.filter((profile) => !profile.flags.includes(forInLoops))) {
    const desc = `a for-in head with a var initializer while for-in loops are off (${name})`;
    if (flags.includes(warningRecovery))
      assertPrints(initializerHead, desc, flags, [forInWarning, "after"]);
    else
      assertRejected(initializerHead, desc, flags, forInDisabled, 2, 1);
  }
  // Warning recovery reads its head as the for-in loop does and then skips
  // the loop (#3530): what the initializer holds adds no warning of its own,
  // and a nest of such heads is read once. The first row once warned for its
  // inner loop first, and the second warned once per head, reading each
  // initializer once for every head around it.
  const unreadInitializers = [
    {
      desc: "a for-in head with a var initializer inside the initializer",
      source: 'for (var x = (() => { for (var y = 2 in {}) {} }) in {}) {}\nconsole.log("after");\n',
    },
    {
      desc: "200 nested for-in heads with var initializers",
      source: `${"for (var f = () => { ".repeat(200)}0;${" } in {}) {}".repeat(200)}\nconsole.log("after");\n`,
    },
  ] as const;

  for (const { desc, source } of unreadInitializers)
    for (const loops of [[], [traditionalLoops]]) {
      const name = `${desc} while for-in loops are off${loops.length ? " (traditional loops)" : ""}`;
      assertPrints(source, name, [...nonStrictVar, ...loops, warningRecovery],
        [forInWarning, "--> <stdin>:1:1", "after"], true);
      assertRejected(source, name, [...nonStrictVar, ...loops], forInDisabled, 1, 1);
    }
  // An early error in the initializer is reported there under warning
  // recovery, as with for-in loops on, and not skipped with the loop. Without
  // either the loop is refused at `for`, as before (#3530).
  {
    const source = 'for (var x = class { #a; #a; } in {}) {}\nconsole.log("after");\n';
    const desc = "a class with a duplicate private field in the initializer while for-in loops are off";
    for (const loops of [[], [traditionalLoops]]) {
      const name = `${desc}${loops.length ? " (traditional loops)" : ""}`;
      assertRejected(source, name, [...nonStrictVar, ...loops], forInDisabled, 1, 1);
      assertRejected(source, `${name}, under warning recovery`, [...nonStrictVar, ...loops, warningRecovery],
        "Duplicate private field '#a'", 1, 27);
    }
    assertRejected(source, `${desc} (for-in loops on)`, [...nonStrictVar, forInLoops],
      "Duplicate private field '#a'", 1, 27);
  }
  // With them on it runs, whichever other options are set. Guards: it ran
  // before #3067 too, and these hold in place that a head with no `;` which
  // goes on with an initializer is still read as this statement.
  for (const { name, flags } of nonStrictVarProfiles.filter((profile) => profile.flags.includes(forInLoops)))
    assertPrints(initializerHead, `a for-in head with a var initializer (${name})`, flags, ["ran a", "after"]);

  // While for-in loops are off a for-in head is reported as that loop at
  // `for`, and nothing past its `in` is checked: the loop is syntax that is
  // turned off. What is wrong past the `in` is reported once for-in loops are
  // on, and under warning recovery, which reads the head as that loop does
  // before it skips the loop (#3530).
  const uncheckedPastIn = [
    {
      desc: "a name after the object of a for-in head",
      source: 'for (const k in {a:1} extra) ;\nconsole.log("after");\n',
      flags: [],
      column: 23,
    },
    {
      desc: "a name after the object of a for-in head with a var initializer",
      source: 'for (var x = 1 in {a:1} extra) ;\nconsole.log("after");\n',
      flags: [nonStrictMode, varDeclarations],
      column: 25,
    },
  ] as const;

  for (const { desc, source, flags, column } of uncheckedPastIn)
    for (const loops of [[], [traditionalLoops]]) {
      const suffix = loops.length ? " (traditional loops)" : "";
      assertRejected(source, `${desc}${suffix}`, [...flags, ...loops], forInDisabled, 1, 1);
      assertRejected(source, `${desc} (warning recovery)${suffix}`, [...flags, ...loops, warningRecovery],
        'Expected ")" after for...in expression', 1, column);
      assertRejected(source, `${desc} (for-in loops)${suffix}`, [...flags, ...loops, forInLoops],
        'Expected ")" after for...in expression', 1, column);
    }

  // A head with a `;` of its own is still the for(init; test; update) loop: the
  // loop form is the error at `for`, and with traditional loops on the head
  // gets its own error or runs. Guards, every row: each gave these results
  // before #3067. Warning recovery reads the head as that loop does, so it
  // gets the same error (#3530).
  const stillLoops = [
    { desc: "one semicolon", source: "for (a; b) {}\n", message: "Expected ';' after for-condition", column: 10 },
    { desc: "a semicolon alone", source: "for (;) {}\n", message: "Expected expression", column: 7 },
    { desc: "two names before a semicolon", source: "for (a b; false; ) {}\n", message: "Expected ';' after for-init expression", column: 8 },
    {
      desc: "a const binding and a name before a semicolon",
      source: "for (const x y; false; ) {}\n",
      message: "'const' declaration in for-init must have an initializer",
      column: 6,
    },
    { desc: "a number after let before a semicolon", source: "for (let 1; false; ) {}\n", message: "Expected variable name in for-init", column: 10 },
  ] as const;

  for (const { desc, source, message, column } of stillLoops) {
    assertRejected(source, desc, [], traditionalDisabled, 1, 1);
    assertRejected(source, `${desc} (traditional loops)`, [traditionalLoops], message, 1, column);
    assertRejected(source, `${desc} (warning recovery)`, [warningRecovery], message, 1, column);
  }

  // The heads that #3067 left to the loop's reading, because a scan ahead of
  // the parse could not be relied on there (#3091). The parse reads the head
  // now, each token with the goal its place gives it, so none of them is left
  // over: a head with no `;` at its own depth is a malformed for-in or for-of
  // head in every profile, refused at the first token that fits no head.
  const readByTheParse = [
    // A `;` inside a bracket that is not closed is not at the head's own
    // depth, and neither is one at the head's depth after it: the head has
    // none. A token that fits no head may come before the bracket.
    {
      desc: "a semicolon inside a bracket that is not closed",
      source: "for (let i = [1; i < 2; i++) {}\n",
      message: needsOfOrIn,
      column: 12,
    },
    { desc: "a negative number after const before a bracket that is not closed", source: "for (const -1 of [1, 2) {}\n", message: noName, column: 12 },
    // A `/`, a `/=` and a regular expression, which a scan would take for a
    // division or for a regular expression by the token before them.
    { desc: "two names before in and a division", source: "for (a b in c / d) {}\n", message: needsOfOrIn, column: 8 },
    { desc: "a binding and a name before in and a division", source: "for (let x y in a / b) {}\n", message: needsOfOrIn, column: 12 },
    {
      desc: "two names before in and a regular expression holding a semicolon",
      source: "for (x y in /a;b/) {}\n",
      message: needsOfOrIn,
      column: 8,
    },
    { desc: "two names before in and a template that divides", source: "for (a b in `${c / d}`) {}\n", message: needsOfOrIn, column: 8 },
    { desc: "a division and a name before of", source: "for (a / b c of []) {}\n", message: needsOfOrIn, column: 8 },
    { desc: "a division assignment before of", source: "for (x /= 2 of []) {}\n", message: needsOfOrIn, column: 8 },
    { desc: "an initializer that divides before of", source: "for (const x = 1 / 2 of []) {}\n", message: needsOfOrIn, column: 14 },
    { desc: "a division in an initializer before of", source: "for (let i = n / 2 of xs) {}\n", message: needsOfOrIn, column: 12 },
    { desc: "an initializer that is a regular expression before of", source: "for (let x = /a/ of []) {}\n", message: needsOfOrIn, column: 12 },
    {
      desc: "an initializer before of and a regular expression holding a semicolon",
      source: "for (let x = 1 of /a;b/) {}\n",
      message: needsOfOrIn,
      column: 12,
    },
    { desc: "a negative number after const before in and a division", source: "for (const -1 in a / b) {}\n", message: noName, column: 12 },
    { desc: "a negative number after const before of and a division", source: "for (const -1 of a / b) {}\n", message: noName, column: 12 },
    // A token that does not scan is reported where the parse meets it, so not
    // when a token before it fits no head already.
    { desc: "a character that starts no token after two names", source: "for (a b # of []) {}\n", message: needsOfOrIn, column: 8 },
    { desc: "a string that does not end after two names", source: 'for (a b "abc\n of []) {}\n', message: needsOfOrIn, column: 8 },
  ] as const;

  for (const { desc, source, message, column } of readByTheParse)
    for (const { name, flags } of everyProfile)
      assertRejected(source, `${desc} (${name})`, flags, message, 1, column);

  // A head that starts with `await /` takes `await` for the operator, and the
  // `/` starts a regular expression, which here never ends: that token's error
  // where for(;;) heads are read, and that loop's SyntaxError at `for` while it
  // is off and warning recovery is not on, as before the parse read heads.
  for (const { name, flags } of everyProfile) {
    const readsLoop = flags.includes(traditionalLoops) || flags.includes(warningRecovery);
    assertRejected("for (await / 2 of []) {}\n", `a division after await before of (${name})`, flags,
      readsLoop ? "Unterminated regular expression literal" : traditionalDisabled, 1, readsLoop ? 25 : 1);
  }

  // In an async function `await` is the operator and the `/` after it starts a
  // regular expression. That is no target, and the head has no `;`, so it is
  // refused where `of` or `in` goes after the `await` it begins with.
  for (const { name, flags } of [...strictProfiles, ...nonStrictProfiles])
    assertRejected('const run = async () => {\n  for (await /x/ of []) {}\n};\nconsole.log("after");\n',
      `a regular expression after await before of, in an async function (${name})`, flags, needsOfOrIn, 2, 14);

  // A `var` head is no other, in strict mode code or not and with for-in loops
  // on or off: before `of` the `=` is where `of` or `in` goes.
  const varHeadsWithDivisions = [
    { desc: "a var initializer that divides before of", source: "for (var x = 1 / 2 of []) {}\n" },
    { desc: "a var initializer before of and a division", source: "for (var x = 1 of a / b) {}\n" },
  ] as const;

  for (const { desc, source } of varHeadsWithDivisions)
    for (const { name, flags } of [
      { name: "var", flags: [varDeclarations] },
      { name: "non-strict mode, var", flags: [nonStrictMode, varDeclarations] },
      { name: "non-strict mode, var, for-in loops", flags: [nonStrictMode, varDeclarations, forInLoops] },
    ])
      for (const more of [[], [traditionalLoops], [warningRecovery]])
        assertRejected(source, `${desc} (${[name, ...more].join(", ")})`, [...flags, ...more], needsOfOrIn, 1, 12);

  // The head of ES2026 B.3.5 with a `/` in its initializer runs while for-in
  // loops are on. While they are off it is reported as the for-in loop it is,
  // with or without traditional loops, and warning recovery skips it as one.
  {
    const source = 'for (var x = 8 / 2 in { a: 1 }) console.log("ran", x);\nconsole.log("after");\n';
    const desc = "a for-in head with a var initializer that divides";
    for (const flags of [
      [forInLoops],
      [forInLoops, traditionalLoops],
      [forInLoops, warningRecovery],
      [forInLoops, warningRecovery, traditionalLoops],
    ])
      assertPrints(source, desc, [...nonStrictVar, ...flags], ["ran a", "after"]);
    assertRejected(source, `${desc}, while for-in loops are off`, nonStrictVar, forInDisabled, 1, 1);
    assertRejected(source, `${desc}, while for-in loops are off (traditional loops)`,
      [...nonStrictVar, traditionalLoops], forInDisabled, 1, 1);
    assertPrints(source, `${desc}, while for-in loops are off`, [...nonStrictVar, warningRecovery],
      [forInWarning, "after"]);
  }

  // Loops that run once traditional loops are on: the body runs once and prints
  // a value the head made. Guards, every row: each ran, and was skipped under
  // warning recovery, before #3067. They hold in place that the scan for the
  // head's own `;` refuses no loop: it finds the `;` of a plain head, and gives
  // a head up at a regular expression, which may hold a `;` or a bracket that
  // pairs up with none of the head's.
  const loopsThatRun = [
    { desc: "a let counter", head: "let i = 0; i < 1; i++", shows: "i", prints: "ran 0" },
    { desc: "a pattern with an initializer", head: "let [a, b] = [1, 2]; a < 2; a++", shows: "a + b", prints: "ran 3" },
    { desc: "a using declaration", declares: "let n = 0;", head: "using x = null; n < 1; n++", shows: "x", prints: "ran null" },
    { desc: "a semicolon in a regular expression", head: "let re = /;/; re; re = null", shows: "re.source", prints: "ran ;" },
    { desc: "a semicolon in a template", head: 'let s = `${1};`; s; s = ""', shows: "s", prints: "ran 1;" },
    {
      desc: "a semicolon in a function body",
      declares: "let n = 0;",
      head: "let f = () => { n++; return n; }; f() < 2; ",
      shows: "n",
      prints: "ran 1",
    },
    {
      desc: "a closing parenthesis in a regular expression after an if condition",
      head: 'let f = () => { if (true) /[)]/.test(""); return 1; }, i = 0; i < f(); i++',
      shows: "i",
      prints: "ran 0",
    },
    {
      desc: "a closing bracket in a regular expression after an if condition",
      head: 'let f = () => { if (true) /]/.test(""); return 1; }, i = 0; i < f(); i++',
      shows: "i",
      prints: "ran 0",
    },
    {
      desc: "two closing braces in a regular expression after an if condition",
      head: 'let f = () => { if (true) /}}/.test(""); return 1; }, i = 0; i < f(); i++',
      shows: "i",
      prints: "ran 0",
    },
    {
      desc: "two opening parentheses in a regular expression after an if condition",
      head: 'let f = () => { if (true) /[(][(]/.test(""); return 1; }, i = 0; i < f(); i++',
      shows: "i",
      prints: "ran 0",
    },
  ] as const;

  for (const loop of loopsThatRun) {
    const { desc, head, shows, prints } = loop;
    const declares = "declares" in loop ? `${loop.declares}\n` : "";
    const source = `${declares}for (${head}) console.log("ran", ${shows});\nconsole.log("after");\n`;
    assertRejected(source, `a loop with ${desc}`, [], traditionalDisabled, declares ? 2 : 1, 1);
    assertPrints(source, `a loop with ${desc}, skipped`, [warningRecovery], [traditionalWarning, "after"]);
    for (const flags of [[traditionalLoops], [warningRecovery, traditionalLoops]])
      assertPrints(source, `a loop with ${desc}`, flags, [prints, "after"]);
  }

  // -- A head read no further than its end ---------------------------------------
  //
  // The parse reads a head once, each token with the goal its place gives it
  // (#3091). Before that a scan looked for a `;` of the head's own ahead of
  // the parse, took a `/` for a division or a regular expression by the token
  // before it, and where that guess was wrong it read on past the head, to
  // the end of the source, once for every loop (#3085). A head that is a
  // SyntaxError is still scanned for its `;`, to report it as the loop it
  // was meant to be, and that scan stops at the head's end too.
  //
  // Guards that nothing reads past a head. Each is a loop with a regular
  // expression in its head that the guess takes for a division, followed by a
  // statement nothing that reads by the guess gets past: by the same guess its
  // regular expression is a division by 1,100 templates, each inside the one
  // before, which is more nesting than the parser takes. A read that leaves
  // the head therefore ends the program with that error, on any machine and
  // under any load, where a time bound would only run long. The statement
  // stands in the function the loop is in: a read that has left a head stops
  // at the closing brace of the function around it.
  const tooDeep = "Nesting exceeds the supported limit";
  const nestedTemplates = "`${".repeat(1100);
  const noScanGetsPast = `if (c) /[${nestedTemplates}]/.test("");\n`;
  const functionWithRegExp = '(() => { if (c) /[(]/.test("("); return null; })()';
  const afterLoop = (loop: string, declares = "") =>
    `let c = false; ${declares}\n${loop}\n${noScanGetsPast}console.log("after");\n`;
  const afterLoopInAsyncFunction = (loop: string, declares = "") =>
    `let c = false; ${declares}\nconst run = async () => {\n${loop}\n${noScanGetsPast}};\nrun().then(() => console.log("after"));\n`;
  const headsLeftAtTheirEnd = [
    {
      desc: "a let initializer that is a function",
      source: afterLoop('for (let f = () => { if (c) /[(]/.test("("); }; false; ) {}'),
      runs: [[traditionalLoops]],
      skips: [[warningRecovery]],
    },
    {
      desc: "an initializer that assigns a function",
      source: afterLoop('for (f = () => { if (c) /[(]/.test("("); }; false; ) {}', "let f;"),
      runs: [[traditionalLoops]],
      skips: [[warningRecovery]],
    },
    {
      desc: "a let initializer that awaits a regular expression",
      source: afterLoop("for (let x = await /[(]/; false; ) {}"),
      runs: [[moduleCode, traditionalLoops]],
      skips: [[moduleCode, warningRecovery]],
    },
    {
      desc: "a var initializer that calls a function",
      source: afterLoop(`for (var x = ${functionWithRegExp}; x; ) {}`),
      runs: [[...nonStrictVar, traditionalLoops]],
      skips: [[...nonStrictVar, warningRecovery]],
    },
    // The skip that reads a template stops at a `/` in a substitution too, and
    // in a template inside it. The regular expression holds a brace here: the
    // skip counts no other bracket.
    {
      desc: "a let initializer that is a template",
      source: afterLoop('for (let s = `${(() => { if (c) /[{]/.test("{"); return 1; })()}`; false; ) {}'),
      runs: [[traditionalLoops]],
      skips: [[warningRecovery]],
    },
    {
      desc: "a let initializer that is a template in a template",
      source: afterLoop('for (let s = `${`${(() => { if (c) /[{]/.test("{"); return 1; })()}`}`; false; ) {}'),
      runs: [[traditionalLoops]],
      skips: [[warningRecovery]],
    },
    {
      desc: "a using declaration",
      source: afterLoop(`for (using x = ${functionWithRegExp}; false; ) {}`),
      runs: [[traditionalLoops]],
      skips: [[warningRecovery]],
    },
    {
      desc: "an await using declaration, in an async function",
      source: afterLoopInAsyncFunction(`for (await using x = ${functionWithRegExp}; false; ) {}`),
      runs: [[traditionalLoops]],
      skips: [[warningRecovery]],
    },
    {
      desc: "a head that awaits a difference of a variable named using, in an async function",
      source: afterLoopInAsyncFunction(`for (await using - ${functionWithRegExp}; false; ) {}`, "const using = 8;"),
      runs: [[traditionalLoops]],
      skips: [[warningRecovery]],
    },
  ] as const;

  for (const { desc, source, runs, skips } of headsLeftAtTheirEnd) {
    for (const flags of runs)
      assertPrints(source, `a loop with ${desc}, before a statement no scan gets past`, flags, ["after"]);
    for (const flags of skips)
      assertPrints(source, `a loop with ${desc}, before a statement no scan gets past, skipped`, flags,
        [traditionalWarning, "after"]);
  }

  // Three heads that are refused, by their own error and not by that one. Two
  // are `var` heads while for-in loops are on, which are read as the for-in
  // statement of ES2026 B.3.5 first: a loop, and a head with `of` after its
  // initializer, which has no `;` of its own and so is a malformed for-of
  // head, refused where its `of` would go (#3091). The third is a head with a
  // number where its binding goes, which warning recovery reads as the loop
  // does (#3530).
  assertRejected(afterLoop(`for (var x = ${functionWithRegExp}; x; ) {}`),
    "a loop with a var initializer that calls a function, before a statement no scan gets past (for-in loops)",
    [...nonStrictVar, forInLoops], traditionalDisabled, 2, 1);
  assertRejected(afterLoop(`for (var x = 1 of ${functionWithRegExp}) {}`),
    "a head with a var initializer before of, before a statement no scan gets past (for-in loops)",
    [...nonStrictVar, forInLoops], 'Expected "of" or "in" after the left-hand side of a for loop', 2, 12);
  {
    const source = afterLoop(`for (let 1 = ${functionWithRegExp}; false; ) {}`);
    const desc = "a head with a number after let, before a statement no scan gets past";
    for (const flags of [[traditionalLoops], [warningRecovery]])
      assertRejected(source, `${desc} (${flags[0]})`, flags, "Expected variable name in for-init", 2, 10);
  }

  // The statement is what these rows take it for: alone it runs, and its
  // templates are refused where a template may stand.
  assertPrints(afterLoop(""), "the statement no scan gets past, alone", [], ["after"]);
  assertSyntaxError(`const t = ${nestedTemplates}\n`, "1,100 templates, each inside the one before", [],
    { messageIncludes: tooDeep, line: 1 });

  // -- Loops that hold a `/` ----------------------------------------------------
  //
  // Guards, but for the one row named at the end of this comment: each loop
  // here ran, or was skipped with its warning, before #3067 too. They hold in
  // place that a `/` in a head gets no loop refused, and none taken for
  // another kind of loop. Each row puts a division or a regular expression
  // after one kind of token, the token a scan's guess goes by, in one part of
  // a loop. The regular expression holds an opening parenthesis, which leaves
  // a bracket open where it is taken for a division.
  //
  // The parse reads every `/` with the goal its place gives it (#3091), so no
  // token before a `/` decides anything. For a `/` that the guess gets right,
  // one for-of and one for-in loop stand for the rest: each starts with its
  // target and runs with traditional loops on. Where the guess goes wrong
  // (`misread`) the `/` goes in each part of each kind of loop, which runs
  // with the loop on and, where warning recovery skips that kind, is skipped:
  // those are the heads a scan ahead of the parse refused, or handed to
  // another loop's reading.
  //
  // The row that is no guard: before #3067 the for-in loop that starts with its
  // target and goes over a division after the `>` of a cast was refused with
  // both loop options on (`Unterminated regular expression literal`).
  const regExp = "/[(]/";
  type SlashContext = {
    after: string;
    // An expression that holds the `/`, and String() of its value.
    expression: string;
    shown: string;
    declares?: string;
    flags?: string[];
    // The expression holds `yield`: the loop goes into a generator.
    inGenerator?: boolean;
    // What the guess takes this `/` for, where it is wrong.
    misread?: "as a division" | "as a regular expression";
  };
  const slashContexts: SlashContext[] = [
    // A division.
    { after: "the ) of a call", expression: "f() / 2", shown: "4", declares: "const f = () => 8;" },
    { after: "a ]", expression: "arr[0] / 2", shown: "4", declares: "const arr = [8];" },
    { after: "the } of an object", expression: "{ valueOf: () => 8 } / 2", shown: "4" },
    { after: "a name", expression: "n / 2", shown: "4", declares: "const n = 8;" },
    { after: "a name spelled of", expression: "of / 2", shown: "4", declares: "const of = 8;" },
    { after: "a number", expression: "8 / 2", shown: "4" },
    { after: "a string", expression: '"8" / 2', shown: "4" },
    { after: "a template", expression: "`8` / 2", shown: "4" },
    { after: "++", expression: "p++ / 2", shown: "4", declares: "let p = 8;" },
    {
      after: "the > of a cast",
      expression: "a as Array<number> / 2",
      shown: "4",
      declares: "const a = 8;",
      misread: "as a regular expression",
    },
    { after: "a non-null !", expression: "m! / 2", shown: "4", declares: "const m: number | undefined = 8;" },
    // A regular expression.
    { after: "await", expression: `await ${regExp}`, shown: regExp, flags: [moduleCode], misread: "as a division" },
    { after: "yield", expression: `yield ${regExp}`, shown: regExp, inGenerator: true },
    { after: "typeof", expression: `typeof ${regExp}`, shown: "object" },
    { after: "a (", expression: `(${regExp})`, shown: regExp },
    { after: "a comma", expression: `(0, ${regExp})`, shown: regExp },
    { after: "=", expression: `q = ${regExp}`, shown: regExp, declares: "let q;" },
    { after: "the : of a conditional", expression: `no ? 0 : ${regExp}`, shown: regExp, declares: "const no = false;" },
    { after: "the ? of a conditional", expression: `yes ? ${regExp} : 0`, shown: regExp, declares: "const yes = true;" },
    { after: "&&", expression: `yes && ${regExp}`, shown: regExp, declares: "const yes = true;" },
    { after: "in", expression: `("lastIndex" in ${regExp})`, shown: "true" },
    {
      after: "the ) of an if",
      expression: `(() => { let r = 0; if (yes) ${regExp}.test("(") && (r = 8); return r; })()`,
      shown: "8",
      declares: "const yes = true;",
      misread: "as a division",
    },
    {
      after: "the } of a block",
      expression: `(() => { { } ${regExp}.test("("); return 8; })()`,
      shown: "8",
      misread: "as a division",
    },
    {
      after: "the of of a for-of head",
      expression: `(() => { for (const c of ${regExp}.source) return c; return ""; })()`,
      shown: "[",
      misread: "as a division",
    },
  ];

  type SlashLoop = {
    kind: "loop" | "of" | "in";
    part: string;
    loop: string;
    prints: string[];
    declares?: string;
    startsWithTarget?: boolean;
    // The options a loop with a misread `/` runs under, one run each: the
    // loop on, and warning recovery where it skips this kind of loop.
    misreadRuns: string[][];
  };
  const printsX = '{ console.log("ran", String(x)); }';
  // The update of the for(init; test; update) loops divides: where the scan
  // takes an earlier `/` for the start of a regular expression, that regular
  // expression ends at the update's `/`, with both of the head's `;` inside it.
  const loopsAround = (expression: string, shown: string): SlashLoop[] => [
    {
      kind: "loop",
      part: "the initializer of a declaration",
      loop: `for (let x = ${expression}, i = 0; i < 1; i += 2 / 2) ${printsX}`,
      prints: [`ran ${shown}`],
      misreadRuns: [[traditionalLoops], [warningRecovery]],
    },
    {
      kind: "loop",
      part: "an initializer that assigns",
      declares: "let x, i;",
      loop: `for (x = ${expression}, i = 0; i < 1; i += 2 / 2) ${printsX}`,
      prints: [`ran ${shown}`],
      startsWithTarget: true,
      misreadRuns: [[traditionalLoops], [warningRecovery]],
    },
    {
      kind: "loop",
      part: "the test",
      loop: `for (let x = 0, i = 0; x = ${expression}, i < 1; i += 2 / 2) ${printsX}`,
      prints: [`ran ${shown}`],
      misreadRuns: [[traditionalLoops]],
    },
    {
      kind: "loop",
      part: "the update",
      loop: `for (let x = 0, i = 0; i < 2; x = ${expression}, i += 2 / 2) ${printsX}`,
      prints: ["ran 0", `ran ${shown}`],
      misreadRuns: [[traditionalLoops]],
    },
    {
      kind: "of",
      part: "the iterable after a declaration",
      loop: `for (const x of [${expression}]) ${printsX}`,
      prints: [`ran ${shown}`],
      misreadRuns: [[]],
    },
    {
      kind: "of",
      part: "the iterable after a target",
      declares: "let x;",
      loop: `for (x of [${expression}]) ${printsX}`,
      prints: [`ran ${shown}`],
      startsWithTarget: true,
      misreadRuns: [[traditionalLoops]],
    },
    {
      kind: "in",
      part: "the object after a declaration",
      loop: `for (const x in [${expression}]) ${printsX}`,
      prints: ["ran 0"],
      misreadRuns: [[forInLoops], [warningRecovery]],
    },
    {
      kind: "in",
      part: "the object after a target",
      declares: "let x;",
      loop: `for (x in [${expression}]) ${printsX}`,
      prints: ["ran 0"],
      startsWithTarget: true,
      misreadRuns: [[forInLoops, traditionalLoops]],
    },
  ];

  // The `/` directly after the head's own `of` or `in`, and after the other
  // tokens outside every bracket of what the loop goes over: a string, whose
  // characters a for-of loop prints and whose indices a for-in loop prints.
  type SlashIterable = Omit<SlashContext, "expression" | "shown"> & { iterable: string; text: string };
  const regExpText = "[(]";
  const slashIterables: SlashIterable[] = [
    { after: "the head's of or in", iterable: `${regExp}.source`, text: regExpText },
    {
      after: "await",
      iterable: `await ${regExp}.source`,
      text: regExpText,
      flags: [moduleCode],
      misread: "as a division",
    },
    { after: "yield", iterable: `yield ${regExp}.source`, text: regExpText, inGenerator: true },
    { after: "typeof", iterable: `typeof ${regExp}`, text: "object" },
    { after: "=", iterable: `q = ${regExp}.source`, text: regExpText, declares: "let q;" },
    { after: "the ? of a conditional", iterable: `yes ? ${regExp}.source : ""`, text: regExpText, declares: "const yes = true;" },
    { after: "the : of a conditional", iterable: `no ? "" : ${regExp}.source`, text: regExpText, declares: "const no = false;" },
    { after: "&&", iterable: `yes && ${regExp}.source`, text: regExpText, declares: "const yes = true;" },
  ];
  const loopsOver = ({ iterable, text }: SlashIterable): SlashLoop[] =>
    (["of", "in"] as const).flatMap((kind) =>
      [false, true].map((startsWithTarget) => ({
        kind,
        part: `what the loop goes over, after a ${startsWithTarget ? "target" : "declaration"}`,
        declares: startsWithTarget ? "let x;" : undefined,
        loop: `for (${startsWithTarget ? "" : "const "}x ${kind} ${iterable}) ${printsX}`,
        prints: [...text].map((character, index) => `ran ${kind === "of" ? character : index}`),
        startsWithTarget,
        misreadRuns:
          kind === "of" ? [startsWithTarget ? [traditionalLoops] : []]
          : startsWithTarget ? [[forInLoops, traditionalLoops]]
          : [[forInLoops], [warningRecovery]],
      })));

  // The runs of one loop: the options, and whether a `;` follows the loop.
  type SlashRun = { flags: string[]; semicolonAfter: boolean };
  const slashRuns = (context: SlashContext | SlashIterable, loop: SlashLoop): SlashRun[] => {
    if (context.misread === undefined) {
      if (loop.kind === "loop" || loop.startsWithTarget !== true) return [];
      return [{ flags: loop.kind === "of" ? [traditionalLoops] : [forInLoops, traditionalLoops], semicolonAfter: false }];
    }
    const runs = loop.misreadRuns.map((flags) => ({ flags, semicolonAfter: false }));
    // A loop whose head starts with its target is run before a `;` as well. A
    // scan ahead of the parse read on past such a head where a regular
    // expression taken for a division left a bracket open, as far as a `;`
    // after the loop, and handed a for-in loop to the for(init; test; update)
    // reading (#3084, and #3085 for the reading on). The parse reads each
    // loop as the loop it is, whatever follows it.
    if (loop.kind !== "of" && loop.startsWithTarget === true && context.misread === "as a division")
      runs.push({ flags: loop.kind === "loop" ? [traditionalLoops] : [forInLoops, traditionalLoops], semicolonAfter: true });
    return runs;
  };
  const drive = "const drive = (it, v) => { const s = it.next(v); if (!s.done) drive(it, s.value); };";

  const slashRows = [
    ...slashContexts.flatMap((context) =>
      loopsAround(context.expression, context.shown).map((loop) => ({ context, loop }))),
    ...slashIterables.flatMap((context) => loopsOver(context).map((loop) => ({ context, loop }))),
  ];
  for (const { context, loop } of slashRows)
    for (const { flags, semicolonAfter } of slashRuns(context, loop)) {
      const declares = [context.declares, loop.declares].filter((text) => text !== undefined).join(" ");
      const end = semicolonAfter ? ";" : "";
      // In a generator the loop is the last statement, and only the brackets
      // of the call that drives it follow.
      const source = context.inGenerator
        ? `${drive}\n${declares}\nconsole.log(drive({ *g() { ${loop.loop} } }.g()) || "after")${end}`
        : `${declares}\n${loop.loop}\nconsole.log("after")${end}`;
      const skipped =
        loop.kind === "loop" && !flags.includes(traditionalLoops) ? traditionalWarning
        : loop.kind === "in" && !flags.includes(forInLoops) ? forInWarning
        : undefined;
      assertPrints(
        source,
        `a ${loop.kind === "loop" ? "for(init; test; update)" : `for-${loop.kind}`} loop with a / after ${context.after} in ${loop.part}, ${semicolonAfter ? "before a semicolon" : "with no semicolon after it"}`,
        [...(context.flags ?? []), ...flags],
        skipped === undefined ? [...loop.prints, "after"] : [skipped, "after"],
      );
    }

  // Loops the table has no row for. Guards: each ran, and was skipped under
  // warning recovery, before #3067. The first two are the loops of the report
  // that found a scan refusing them: nothing but a call follows the first, and
  // the `/` of the second's update ends what the scan takes for a regular
  // expression.
  const alsoRun = [
    {
      desc: "a let initializer that awaits a regular expression",
      source: `for (let r = await ${regExp}; r; r = null) { console.log("ran", String(r)); }\nconsole.log("after")`,
      flags: [moduleCode],
      prints: ["ran /[(]/", "after"],
    },
    {
      desc: "a let initializer that divides a cast",
      source: 'const a = 8;\nfor (let x = a as Array<number> / 2, i = 0; i < 1; i = 2 / 2) { console.log("ran", String(x)); }\nconsole.log("after")',
      flags: [],
      prints: ["ran 4", "after"],
    },
    {
      desc: "a var initializer that divides a cast",
      source: 'const a = 8;\nfor (var x = a as Array<number> / 2, i = 0; i < 1; i += 2 / 2) { console.log("ran", String(x)); }\nconsole.log("after")',
      flags: [varDeclarations],
      prints: ["ran 4", "after"],
    },
    {
      desc: "a const initializer that divides a cast",
      source: 'const a = 8;\nfor (const x = a as Array<number> / 2, o = { i: 0 }; o.i < 1; o.i += 2 / 2) { console.log("ran", String(x)); }\nconsole.log("after")',
      flags: [],
      prints: ["ran 4", "after"],
    },
    {
      desc: "a using initializer that divides a cast",
      source: 'const a = 8; let n = 0;\nfor (using x = a as Array<number> / 2 > 9 ? null : undefined; n < 1; n += 2 / 2) { console.log("ran", String(x)); }\nconsole.log("after")',
      flags: [],
      prints: ["ran undefined", "after"],
    },
    // In script code `await` may name a variable, and the head starts with a
    // division of it.
    {
      desc: "an initializer that divides a variable named await",
      source: 'let await = 16, i = 0;\nfor (await / 2; i < 1; i = 2 / 1) { console.log("ran", String(i)); }\nconsole.log("after")',
      flags: [],
      prints: ["ran 0", "after"],
    },
    // A loop in a callback, as a test file has it: the regular expression's
    // `(` and `{` pair up with the callback's `}` and the call's `)`.
    {
      desc: "a let initializer that awaits a regular expression, in a callback",
      source: 'const call = async (f) => { await f(); console.log("after"); };\ncall(async () => { let n = 0; for (let r = await /[({]/; r; r = null) { n++; } console.log("ran", String(n)); });\n',
      flags: [],
      prints: ["ran 1", "after"],
      skipped: ["ran 0", "after"],
    },
    // `await using` before a token that is no binding declares nothing in a
    // head with a `;` of its own: `using` is a variable here.
    {
      desc: "an initializer that awaits a difference of a variable named using, in a callback",
      source: 'const using = 8;\nconst call = async (f) => { await f(); console.log("after"); };\ncall(async () => { let n = 0; for (await using - (await /[({]/).lastIndex; n < 1; n += 2 / 2) { console.log("ran", String(n)); } });\n',
      flags: [],
      prints: ["ran 0", "after"],
    },
  ] as const;

  for (const row of alsoRun) {
    const { desc, source, flags, prints } = row;
    assertPrints(source, `a loop with ${desc}`, [...flags, traditionalLoops], prints);
    assertPrints(source, `a loop with ${desc}, skipped`, [...flags, warningRecovery],
      [traditionalWarning, ...("skipped" in row ? row.skipped : ["after"])]);
  }
}

// -- A for head is read once, as the loop it is (#3091, #3084, #3085, #3595) -----

console.log("A for head is read once, as the loop it is...");
{
  // The parse reads a head once, each token with the goal its place gives it,
  // and the token after the head's first part, its first binding or its
  // target, says which loop the head is: `of`, `in`, or anything else for a
  // for(init; test; update) head (ADR 0365). The section before this one
  // holds the heads that are refused; this one runs each kind of head in each
  // kind of file, the heads of #3084 that a scan ahead of the parse misread,
  // and the cost of reading heads in heads (#3085, #3595).
  const needsOfOrIn = 'Expected "of" or "in" after the left-hand side of a for loop';
  const needsOf = 'Expected "of" after the left-hand side of a for await loop';
  const forInDisabled = "'for...in' loops are not supported by default in GocciaScript";
  const traditionalDisabled = "Traditional 'for(;;)' loops are not supported by default in GocciaScript";
  const forInWarning = `Warning: ${forInDisabled}`;
  const traditionalWarning = `Warning: ${traditionalDisabled}`;
  const warningRecovery = "--warning-unsupported-features";
  const forInLoops = "--compat-for-in-loop";
  const traditionalLoops = "--compat-traditional-for-loop";
  const nonStrictMode = ["--compat-non-strict-mode", "--compat-var"];
  const dir = mkdtemp("goccia-for-heads-");

  // What a run that ends well printed, in order: the first line of each
  // warning and the lines the sources print themselves ("ran ..." and
  // "after").
  const assertPrints = (source: string, desc: string, flags: readonly string[], expected: readonly string[]) => {
    const run = spawnSync([RUNNER, ...flags, "-"], {
      stdin: new TextEncoder().encode(source),
      stdout: "pipe",
      stderr: "pipe",
    });
    const printed = normalizeLineEndings(run.stdout.toString() + run.stderr.toString());
    const lines = printed.split("\n").filter((line) => /^(ran |after$|Warning: |\w*Error: )/.test(line));
    if (run.exitCode !== 0 || JSON.stringify(lines) !== JSON.stringify(expected))
      throw new Error(`${desc} should print ${JSON.stringify(expected)}, got exit=${run.exitCode} ${JSON.stringify(lines)}\n${printed}`);
  };

  // Runs a source as a file with the given extension, and returns what it
  // printed: the lines its loops print themselves ("ran ...") and the first
  // line of each warning, each in order.
  const runAs = (ext: string, source: string, flags: readonly string[]) => {
    const path = join(dir, `case${ext}`);
    writeFileSync(path, source);
    const run = spawnSync([RUNNER, ...flags, path], { stdout: "pipe", stderr: "pipe" });
    const lines = (text: string, shown: RegExp) =>
      normalizeLineEndings(text).split("\n").map((line) => line.trimStart()).filter((line) => shown.test(line));
    return {
      exitCode: run.exitCode,
      ran: lines(run.stdout.toString(), /^ran /),
      warnings: lines(run.stdout.toString() + run.stderr.toString(), /^Warning: /),
      printed: run.stdout.toString() + run.stderr.toString(),
      path,
    };
  };

  try {
    // -- Each kind of head, in each kind of file, with each loop option ------
    //
    // Every head below is valid ECMAScript, or TypeScript where `ts` says so,
    // and its body prints one line. A for-of loop runs in every profile. A
    // for-in or for(;;) loop runs with its option on, is skipped with its
    // warning under warning recovery, and is that loop's SyntaxError at `for`
    // otherwise, never another loop's. Strict and non-strict code read them
    // the same. The async ones run in an async function after the rest.
    type Kind = "of" | "in" | "loop";
    // A head that starts with a token that begins no target is refused at
    // that token while for(;;) loops are neither on nor skipped (offError).
    type Head = {
      kind: Kind; loop: string; ran: string; ts?: boolean; jsx?: boolean; async?: boolean;
      offError?: { message: string; column: number };
    };
    const prelude = 'const createElement = () => ({});\nlet a, b, n, x, k1, m1 = 0, m2 = 0, c1 = 0, o = { k: 1 }, xs = [1];\n';
    const heads: Head[] = [
      // for-of heads: a target, a declaration, patterns with defaults.
      { kind: "of", loop: 'for (x of xs) console.log("ran of a target", x);', ran: "ran of a target 1" },
      { kind: "of", loop: 'for (const [p = 1, { q = 2 } = {}] of [[]]) console.log("ran of a pattern", p + q);', ran: "ran of a pattern 3" },
      { kind: "of", loop: 'for ([a = 1, { b = 2 } = {}] of [[]]) console.log("ran of a target pattern", a + b);', ran: "ran of a target pattern 3" },
      { kind: "of", loop: 'for (const r of [/[;)]/]) console.log("ran of a regular expression", r.source);', ran: "ran of a regular expression [;)]" },
      { kind: "of", loop: 'for (using u of [null]) console.log("ran of using", u);', ran: "ran of using null" },
      // for-in heads.
      { kind: "in", loop: 'for (const k in o) console.log("ran in a declaration", k);', ran: "ran in a declaration k" },
      { kind: "in", loop: 'for (k1 in o) console.log("ran in a target", k1);', ran: "ran in a target k" },
      { kind: "in", loop: 'for ({ length: n = 0 } in { ab: 1 }) console.log("ran in a target pattern", n);', ran: "ran in a target pattern 2" },
      { kind: "in", loop: 'for (o.p in { m: 1 }) console.log("ran in a member", o.p);', ran: "ran in a member m" },
      // for(init; test; update) heads, with `in` inside parentheses, brackets,
      // an arrow function's body and a template's substitution, where it is
      // the operator.
      { kind: "loop", loop: 'for (let i = ("k" in o) ? 0 : 1; i < 1; i++) console.log("ran loop with in in parentheses", i);', ran: "ran loop with in in parentheses 0" },
      { kind: "loop", loop: 'for (let i = ["k" in o][0] ? 0 : 1; i < 1; i++) console.log("ran loop with in in brackets", i);', ran: "ran loop with in in brackets 0" },
      { kind: "loop", loop: 'for (let f = () => { return "k" in o; }, i = 0; f() && i < 1; i++) console.log("ran loop with in in an arrow body", i);', ran: "ran loop with in in an arrow body 0" },
      { kind: "loop", loop: 'for (let s = `${"k" in o}`, i = 0; i < 1; i++) console.log("ran loop with in in a template", s);', ran: "ran loop with in in a template true" },
      // A target first, then the rest of the expression; no init; an
      // operator first; a `/` after a `)`; a regular expression holding a
      // `;` and a `)`; an async arrow with a parameter named `of`; a pattern
      // with a default.
      { kind: "loop", loop: 'for (m1 = 0; m1 < 1; m1++) console.log("ran loop with a target first", m1);', ran: "ran loop with a target first 0" },
      { kind: "loop", loop: 'for (; m2 < 1; m2++) console.log("ran loop with no init", m2);', ran: "ran loop with no init 0" },
      { kind: "loop", loop: 'for (++c1; c1 < 2; c1++) console.log("ran loop with an operator first", c1);', ran: "ran loop with an operator first 1", offError: { message: "Expected expression", column: 6 } },
      { kind: "loop", loop: 'for (let i = (4) / 2; i < 3; i++) console.log("ran loop with a division after a parenthesis", i);', ran: "ran loop with a division after a parenthesis 2" },
      { kind: "loop", loop: 'for (let r = /[;)]/, i = 0; i < 1; i++) console.log("ran loop with a regular expression", r.source);', ran: "ran loop with a regular expression [;)]" },
      { kind: "loop", loop: 'for (async of => of; m2 < 2; m2++) console.log("ran loop with an async arrow", m2);', ran: "ran loop with an async arrow 1" },
      { kind: "loop", loop: 'for (let [p = 2] = [], i = 0; i < 1; i++) console.log("ran loop with a pattern", p);', ran: "ran loop with a pattern 2" },
      { kind: "loop", loop: 'for (using u = null; !u; ) { console.log("ran loop with using", u); break; }', ran: "ran loop with using null" },
      // TypeScript: `as`, `satisfies` and `!` on a target, and annotations
      // and assertions in a for(;;) head.
      { kind: "of", ts: true, loop: 'for (x as any of xs) console.log("ran of a target with as", x);', ran: "ran of a target with as 1" },
      { kind: "of", ts: true, loop: 'for (x satisfies unknown of xs) console.log("ran of a target with satisfies", x);', ran: "ran of a target with satisfies 1" },
      { kind: "of", ts: true, loop: 'for (x! of xs) console.log("ran of a target with !", x);', ran: "ran of a target with ! 1" },
      { kind: "in", ts: true, loop: 'for ((k1 as any) in { k: 1 }) console.log("ran in a target with as", k1);', ran: "ran in a target with as k" },
      { kind: "loop", ts: true, loop: 'for (let i: number = 0; i < 1; i++) console.log("ran loop with an annotation", i);', ran: "ran loop with an annotation 0" },
      { kind: "loop", ts: true, loop: 'for (let i = 0 as number; i < 1; i++) console.log("ran loop with as", i);', ran: "ran loop with as 0" },
      { kind: "loop", ts: true, loop: 'for (let [p, q]: [number, number] = [1, 2]; p < 2; p++) console.log("ran loop with an annotated pattern", q);', ran: "ran loop with an annotated pattern 2" },
      { kind: "loop", ts: true, loop: 'for (x! = 0; x! < 1; x!++) console.log("ran loop with !", x);', ran: "ran loop with ! 0" },
      // JSX in a head.
      { kind: "of", jsx: true, loop: 'for (const e of [<b />]) console.log("ran of an element", typeof e);', ran: "ran of an element object" },
      { kind: "loop", jsx: true, loop: 'for (let e = <b />, i = 0; i < 1; i++) console.log("ran loop with an element", typeof e);', ran: "ran loop with an element object" },
      // Async heads.
      { kind: "of", async: true, loop: 'for await (const v of [1]) console.log("ran for await", v);', ran: "ran for await 1" },
      { kind: "of", async: true, loop: 'for (await using u of [null]) console.log("ran of await using", u);', ran: "ran of await using null" },
      { kind: "loop", async: true, loop: 'for (await using u = null; !u; ) { console.log("ran loop with await using", u); break; }', ran: "ran loop with await using null" },
      { kind: "loop", async: true, loop: 'for (let i = await /[;)]/.source.length; i < 5; i++) console.log("ran loop with await", i);', ran: "ran loop with await 4" },
      { kind: "in", async: true, loop: 'for (k1 in await /a;b/.exec("a;b")) { console.log("ran in after await", k1); break; }', ran: "ran in after await 0" },
    ];
    const extensions = [".js", ".jsx", ".ts", ".tsx"];
    const sourceOf = (selected: Head[]) => {
      const sync = selected.filter((head) => !head.async).map((head) => head.loop);
      const later = selected.filter((head) => head.async).map((head) => `  ${head.loop}`);
      return `${prelude}${sync.join("\n")}\nconst later = async () => {\n${later.join("\n")}\n};\nlater();\n`;
    };
    const loopProfiles = [
      { name: "no options", flags: [] as string[] },
      { name: "for-in loops", flags: [forInLoops] },
      { name: "traditional loops", flags: [traditionalLoops] },
      { name: "for-in and traditional loops", flags: [forInLoops, traditionalLoops] },
      { name: "warning recovery", flags: [warningRecovery] },
      { name: "warning recovery, for-in and traditional loops", flags: [warningRecovery, forInLoops, traditionalLoops] },
    ];
    for (const ext of extensions) {
      const inFile = heads.filter((head) => (!head.ts || ext.startsWith(".ts")) && (!head.jsx || ext.endsWith("x")));
      for (const strictness of [{ name: "strict", flags: [] as string[] }, { name: "non-strict", flags: nonStrictMode }])
        for (const { name, flags } of loopProfiles) {
          const on = (kind: Kind) => kind === "of" || flags.includes(kind === "in" ? forInLoops : traditionalLoops);
          const warns = flags.includes(warningRecovery);
          // A file of the heads that run or are skipped here. The others are
          // their loop's SyntaxError, each run on its own below.
          const selected = inFile.filter((head) => on(head.kind) || warns);
          const run = runAs(ext, sourceOf(selected), [...strictness.flags, ...flags]);
          const ordered = [...selected.filter((head) => !head.async), ...selected.filter((head) => head.async)];
          const ran = ordered.filter((head) => on(head.kind)).map((head) => head.ran);
          const warnings = selected.filter((head) => !on(head.kind))
            .map((head) => (head.kind === "in" ? forInWarning : traditionalWarning));
          if (run.exitCode !== 0 || JSON.stringify(run.ran) !== JSON.stringify(ran) ||
              JSON.stringify(run.warnings) !== JSON.stringify(warnings))
            throw new Error(`the heads in a ${ext} file (${strictness.name}, ${name}) should print ` +
              `${JSON.stringify(ran)} with warnings ${JSON.stringify(warnings)}, got exit=${run.exitCode} ` +
              `${JSON.stringify(run.ran)} ${JSON.stringify(run.warnings)}\n${run.printed}`);
          if (warns) continue;
          // Each refused head on its own in one kind of file: `.js`, or the
          // first that reads its syntax.
          const firstExt = (head: Head) => (head.ts ? ".ts" : head.jsx ? ".jsx" : ".js");
          for (const head of inFile.filter((each) => !on(each.kind) && firstExt(each) === ext)) {
            const source = sourceOf([head]);
            // The prelude takes two lines, and the async ones run in a
            // function after the line the sync ones would take.
            const line = head.async ? 5 : 3;
            const column = head.async ? 3 : (head.offError?.column ?? 1);
            const path = join(dir, `case${ext}`);
            writeFileSync(path, source);
            assertSyntaxError("", `${JSON.stringify(head.loop)} in a ${ext} file (${strictness.name}, ${name})`,
              [...strictness.flags, ...flags, path],
              { message: head.offError?.message ?? (head.kind === "in" ? forInDisabled : traditionalDisabled), line, column });
          }
        }
    }

    // Heads that are refused, in strict and non-strict code, with every loop
    // option on and off. `for (let of xs)` declares a
    // binding named `of` in strict mode code, after which `xs` stands where
    // `of` or `in` goes, and is a target that is only `let` in non-strict code
    // (ES2026 §14.7.5 [lookahead ∉ { let, async of }]); `nonStrict` gives the
    // error there. `let [` always starts a declaration (§14.7.4, §14.7.5), so
    // `let[0]` is a pattern that is not one. In strict mode code `for (let in
    // o)` declares a binding named `in`, which no binding may be.
    const refusedEverywhere: {
      desc: string; loop: string; message: string; column: number; async?: boolean; ts?: boolean;
      nonStrict?: { message: string; column: number } | null;
    }[] = [
      {
        desc: "let before of", loop: "for (let of xs) {}", message: needsOfOrIn, column: 13,
        nonStrict: { message: "The left-hand side of a for-of loop may not be 'let' or 'async'", column: 10 },
      },
      { desc: "an element of let before in", loop: "for (let[0] in o) {}", message: "Expected destructuring pattern", column: 10 },
      { desc: "an element of let before of", loop: "for (let[0] of xs) {}", message: "Expected destructuring pattern", column: 10 },
      // In non-strict code it is the for-in loop whose target is `let`, run below.
      { desc: "let before in", loop: "for (let in o) {}", message: "Expected variable name", column: 10, nonStrict: null },
      { desc: "async before of", loop: "for (async of xs) {}", message: "The left-hand side of a for-of loop may not be 'let' or 'async'", column: 12 },
      // A for await head with no `;` of its own is a malformed for-of head, as
      // a for head is; one with a `;` is refused where its `of` goes.
      { desc: "a for await head with a division", loop: "for await (x / y) {}", message: needsOfOrIn, column: 14, async: true },
      { desc: "a for await head with an initializer", loop: "for await (let i = 0; ; ) {}", message: needsOf, column: 18, async: true },
      { desc: "a for await head with a semicolon", loop: "for await (x; ; ) {}", message: needsOf, column: 13, async: true },
      // An `await` that begins its head is the operator, and the head that of
      // the for await loop, whose `of` it lacks.
      { desc: "a for await head that begins with await", loop: "for await (await 1; ; ) {}", message: needsOf, column: 12, async: true },
      { desc: "a for await head with in", loop: "for await (x in o) {}", message: "'for await...in' is not valid JavaScript syntax", column: 1, async: true },
      { desc: "a type annotation on a for-of binding", loop: "for (const y: number of xs) {}", message: needsOfOrIn, column: 13, ts: true },
    ];
    // In a `.js` file and in a `.tsx` file, which reads TypeScript and JSX.
    for (const ext of [".js", ".tsx"])
      for (const { desc, loop, message, column, async, ts, nonStrict } of refusedEverywhere) {
        if (ts && !ext.startsWith(".ts")) continue;
        const source = async ? `const run = async () => {\n  ${loop}\n};\n` : `${loop}\n`;
        const line = async ? 2 : 1;
        const at = async ? column + 2 : column;
        const path = join(dir, `case${ext}`);
        writeFileSync(path, source);
        for (const strictness of [[], nonStrictMode]) {
          const expected = strictness.length && nonStrict !== undefined ? nonStrict : { message, column: at };
          if (!expected) continue;
          for (const flags of [[], [warningRecovery], [forInLoops, traditionalLoops], [warningRecovery, forInLoops, traditionalLoops]])
            assertSyntaxError("", `${desc} in a ${ext} file (${[...strictness, ...flags].join(" ") || "no options"})`,
              [...strictness, ...flags, path],
              { message: expected.message, line, column: async && expected.column === 1 ? 3 : expected.column });
        }
      }

    // `for (let in o)` in non-strict code: a for-in loop whose target is a
    // variable named `let`, as any for-in loop is with its option on and off.
    for (const ext of [".js", ".tsx"])
      for (const flags of [[], [forInLoops], [warningRecovery], [warningRecovery, forInLoops], [traditionalLoops]]) {
        const run = runAs(ext, 'var let;\nfor (let in { k: 1 }) console.log("ran in let", let);\n', [...nonStrictMode, ...flags]);
        const desc = `for (let in o) in a non-strict ${ext} file (${flags.join(" ") || "no options"})`;
        if (flags.includes(forInLoops)) {
          if (run.exitCode !== 0 || JSON.stringify(run.ran) !== '["ran in let k"]' || run.warnings.length)
            throw new Error(`${desc} should run once, got exit=${run.exitCode} ${JSON.stringify(run.ran)}\n${run.printed}`);
        } else if (flags.includes(warningRecovery)) {
          if (run.exitCode !== 0 || run.ran.length || JSON.stringify(run.warnings) !== JSON.stringify([forInWarning]))
            throw new Error(`${desc} should be skipped with its warning, got exit=${run.exitCode}\n${run.printed}`);
        } else
          assertSyntaxError("", desc, [...nonStrictMode, ...flags, run.path], { message: forInDisabled, line: 2, column: 1 });
      }

    // -- The rows of #3091 -------------------------------------------------
    //
    // Each was read as a for(init; test; update) loop and skipped under
    // warning recovery. The section before this one runs the first six in
    // every profile; the last is a for await head in a module, which takes a
    // for-of head only (ES2026 §14.7.5) and was read again from `await` as a
    // for(;;) head. Without a `;` of its own it is a malformed for-of head.
    // A for await head with one is refused where its `of` goes, in a module
    // as in an async function: the head of a for(;;) loop is no for await
    // head.
    for (const flags of [[], [warningRecovery], [traditionalLoops], [warningRecovery, forInLoops, traditionalLoops]]) {
      const path = join(dir, "entry.mjs");
      writeFileSync(path, 'for await (x / y) {}\nconsole.log("after");\n');
      assertSyntaxError("", `a for await head with a division in a module (${flags.join(" ") || "no options"})`,
        [...flags, path], { message: needsOfOrIn, line: 1, column: 14 });
      writeFileSync(path, 'let i;\nfor await (i = 0; i < 1; i++) {}\nconsole.log("after");\n');
      assertSyntaxError("", `a for await head with a semicolon in a module (${flags.join(" ") || "no options"})`,
        [...flags, path], { message: needsOf, line: 2, column: 14 });
    }

    // -- The rows of #3084 -------------------------------------------------
    //
    // A for-in head whose iterable holds a regular expression after `await` or
    // after an `if (...)`, which a scan took for a division whose `;` it
    // counted as the head's own. Each runs with for-in loops on, with and
    // without traditional loops, and so does the same iterable in a for-of
    // head; warning recovery skips the for-in loop as the for-in loop it is.
    const afterAwait = 'let x; for (x in await /a;b/.exec("a;b")) { console.log("ran", x); }\nconsole.log("after");\n';
    const afterIf = 'let x; const o = {a: 1}; for (x in (() => { if (true) /;/.test(""); return o; })()) { console.log("ran", x); }\nconsole.log("after");\n';
    const afterAwaitOf = 'let x; for (x of Object.keys(await /a;b/.exec("a;b"))) { console.log("ran", x); }\nconsole.log("after");\n';
    const afterIfOf = 'let x; const o = {a: 1}; for (x of Object.keys((() => { if (true) /;/.test(""); return o; })())) { console.log("ran", x); }\nconsole.log("after");\n';
    const execKeys = ["ran 0", "ran index", "ran input", "ran groups", "after"];
    const inModule = (flags: string[]) => ["--source-type=module", ...flags];
    const named = (flags: string[]) => flags.join(" ") || "no options";
    for (const flags of [[forInLoops], [forInLoops, traditionalLoops], [forInLoops, traditionalLoops, warningRecovery]]) {
      assertPrints(afterAwait, `a for-in head with a regular expression after await (${named(flags)})`, inModule(flags), execKeys);
      assertPrints(afterIf, `a for-in head with a regular expression after an if condition (${named(flags)})`, flags,
        ["ran a", "after"]);
    }
    for (const flags of [[], [traditionalLoops], [warningRecovery], [warningRecovery, traditionalLoops]]) {
      assertPrints(afterAwaitOf, `a for-of head with a regular expression after await (${named(flags)})`, inModule(flags), execKeys);
      assertPrints(afterIfOf, `a for-of head with a regular expression after an if condition (${named(flags)})`, flags,
        ["ran a", "after"]);
    }
    for (const flags of [[warningRecovery], [warningRecovery, traditionalLoops]]) {
      assertPrints(afterAwait, `a for-in head with a regular expression after await, skipped (${named(flags)})`,
        inModule(flags), [forInWarning, "after"]);
      assertPrints(afterIf, `a for-in head with a regular expression after an if condition, skipped (${named(flags)})`,
        flags, [forInWarning, "after"]);
    }

    // -- Heads the comparison with Node found --------------------------------
    //
    // `async of` is a for await head's target and `of` unless `=>` follows,
    // so a `/` after it starts the iterable's regular expression; it was read
    // as a division to look for that `=>`. Every profile reads it: for await
    // loops are always on.
    const asyncOfRegExp = 'let async = "a";\nconst run = async () => {\n  for await (async of /x/.exec("x")) console.log("ran", async);\n};\nrun();\n';
    for (const flags of [[], [warningRecovery], [forInLoops, traditionalLoops], nonStrictMode])
      assertPrints(asyncOfRegExp, `async of before a regular expression in a for await head (${named(flags)})`, flags, ["ran x"]);
    // The init of a for(init; test; update) head takes no `in` operator
    // (ES2026 §14.7.4 LexicalDeclaration[~In]), in a using declaration as in
    // let and const: there the head would be a for-in head with an
    // initializer, which no declaration but a non-strict var may have.
    for (const flags of [[traditionalLoops], [traditionalLoops, forInLoops], [warningRecovery, traditionalLoops]])
      for (const decl of ["using u = null in o", "using u = 'k' in o, v = null"]) {
        const source = `const o = {};\nfor (${decl}; ; ) break;\n`;
        assertSyntaxError(source, `${JSON.stringify(decl)} as a for(;;) head's init (${named(flags)})`, flags,
          { message: 'Expected ";" after using declaration', line: 2, column: decl.indexOf(" in ") + 7 });
      }
    // A for(;;) head that holds a loop of a kind that is off, in an arrow
    // function, is refused at that loop, as anywhere else, while for(;;) loops
    // are read, and at its own `for` while they are not. It is no malformed
    // head, though the search for a head's own `;` reads the regular
    // expression after `if (true)` as a division, and a bracket in it as one
    // that does not close.
    const nestedForIn = 'let k; const o = { a: 1 };\nfor (let i = 0, f = () => { for (k in o) {} }, g = () => { if (true) /[}]/.test(""); }; i < 1; i++) console.log("ran", i);\n';
    const innerFor = nestedForIn.split("\n")[1].indexOf("for (k") + 1;
    for (const flags of [[traditionalLoops], [traditionalLoops, ...nonStrictMode]])
      assertSyntaxError(nestedForIn, `a for-in loop in a for(;;) head (${named(flags)})`, flags,
        { message: forInDisabled, line: 2, column: innerFor });
    for (const flags of [[], [forInLoops]])
      assertSyntaxError(nestedForIn, `a for-in loop in a for(;;) head (${named(flags)})`, flags,
        { message: traditionalDisabled, line: 2, column: 1 });
    assertPrints(nestedForIn, "a for-in loop in a for(;;) head (traditional and for-in loops)", [traditionalLoops, forInLoops], ["ran 0"]);
    // An `await` or `yield` operator that begins a head without a `;` of its
    // own, before `of` or `in`, is reported as the name it cannot be, where
    // for(;;) loops are read as where they are not: the head is malformed,
    // and warning recovery does not skip it. Before `in`, while for-in loops
    // are off and warning recovery is not on, it is that loop's error, as a
    // for-in head is not read past its `in` there.
    const operatorTargets = [
      { desc: "yield before of in a generator", source: 'const g = { *m() {\n  for (yield of (yield o)) {}\n} };\n', word: "yield" },
      { desc: "yield before in in a generator", source: 'const g = { *m() {\n  for (yield in o) {}\n} };\n', word: "yield" },
      { desc: "await before of in an async function", source: 'const run = async () => {\n  for (await of (x)) {}\n};\n', word: "await" },
      { desc: "await before in in an async function", source: 'const run = async () => {\n  for (await in o) {}\n};\n', word: "await" },
      { desc: "await before a template in an async function", source: 'const run = async () => {\n  for (await `t` of xs) {}\n};\n', word: "await" },
    ];
    for (const { desc, source, word } of operatorTargets)
      for (const flags of [[traditionalLoops], [warningRecovery], [traditionalLoops, forInLoops]]) {
        const forInOff = source.includes(" in o)") && !flags.includes(forInLoops) && !flags.includes(warningRecovery);
        assertSyntaxError(source, `${desc} (${named(flags)})`, flags, forInOff
          ? { message: forInDisabled, line: 2, column: 3 }
          : { message: `Unexpected reserved word '${word}'`, line: 2, column: 8 });
      }

    // A head that starts with an `await` or `yield` operator is a for(;;)
    // head with every loop option, and that loop's own error while it is off,
    // whatever its regular expressions hold. Read as a target, the word was a
    // name, the head went on to the search for its `;`, and that search took
    // the `/` after a block in a class body for a division and found none.
    const operatorHeads = [
      {
        desc: "an await operator, in an async function",
        source: 'const run = async () => {\n  for (await await class { m() { { } /[/]/.test("/"); } }; false; ) {}\n};\nrun().then(() => console.log("after"));\n',
      },
      {
        desc: "a yield operator, in a generator",
        source: 'const g = { *m() {\n  for (yield class { m() { { } /[/]/.test("/"); } }; false; ) {}\n} };\n[...g.m()];\nconsole.log("after");\n',
      },
    ];
    for (const { desc, source } of operatorHeads) {
      const name = `a for(;;) head that starts with ${desc}`;
      assertPrints(source, `${name} (traditional loops)`, [traditionalLoops], ["after"]);
      assertPrints(source, `${name}, skipped`, [warningRecovery], [traditionalWarning, "after"]);
      assertSyntaxError(source, `${name} (no loop option)`, [], { message: traditionalDisabled, line: 2, column: 3 });
    }

    // -- Heads with await, class bodies, using and initializers ---------------
    //
    // A variable named `await` in a script, read without --source-type, which
    // detection reads as a module first: `await` is the operator there only
    // before an operand, and where the module reading fails the script reading
    // runs the loop.
    const awaitNamed = [
      { desc: "a member of a variable named await before of", source: 'let await = { x: 0 };\nfor (await.x of [1, 2]) console.log("ran", await.x);\nconsole.log("after");\n', flags: [], prints: ["ran 1", "ran 2", "after"] },
      { desc: "a variable named await before in", source: 'let await;\nfor (await in { a: 1 }) console.log("ran", await);\nconsole.log("after");\n', flags: [forInLoops], prints: ["ran a", "after"] },
      { desc: "a member of a variable named await before in, skipped", source: 'let await = {};\nfor (await.x in { a: 1 }) {}\nconsole.log("after");\n', flags: [warningRecovery], prints: [forInWarning, "after"] },
      { desc: "a variable named await divided", source: 'let await = 4;\nif (false) { for (await / 2; false; ) {} }\nconsole.log("after");\n', flags: [traditionalLoops], prints: ["after"] },
    ];
    for (const { desc, source, flags, prints } of awaitNamed)
      assertPrints(source, `${desc}, in a script (${named(flags)})`, flags, prints);
    assertSyntaxError('let await = 4;\nif (false) { for (await / 2; false; ) {} }\n', "a variable named await divided, in a script (no options)",
      [], { message: traditionalDisabled, line: 2, column: 14 });

    // A token that does not scan in a for(;;) head: that loop's SyntaxError
    // at `for` while it is off and warning recovery is not on, as before the
    // parse read heads, and the token's own error where the loop is read.
    const badEscape = '"\\u{zz}"';
    for (const head of [`x = ${badEscape}; ;`, `x + ${badEscape} of y`, `a, ${badEscape}; ;`,
      `let x = ${badEscape}; ;`, `let x = ${badEscape} of y`, `using x = ${badEscape}; ;`]) {
      const source = `for (${head}) {}\n`;
      for (const flags of [[], [forInLoops]])
        assertSyntaxError(source, `a token that does not scan in for (${head}) (${named(flags)})`, flags,
          { message: traditionalDisabled, line: 1, column: 1 });
      for (const flags of [[traditionalLoops], [warningRecovery]])
        assertSyntaxError(source, `a token that does not scan in for (${head}) (${named(flags)})`, flags,
          { message: "Invalid unicode escape", line: 1, column: source.indexOf("}") + 1 });
    }

    // `in` in a class body in a head: the class body takes it wherever it
    // holds an expression (ES2026 §15.7), in a static block and a computed
    // key, also where the head around the class takes none.
    const classBodies = [
      { desc: "a static block in a for-of target", source: 'let r = 0;\nfor (class { static { r = "a" in { a: 1 }; } }.z of [1]) {}\nconsole.log("ran", r);\n', flags: [], prints: ["ran true"] },
      { desc: "a static block in a let initializer", source: 'let r = 0;\nfor (let x = class { static { r = "a" in { a: 1 }; } }; false; ) {}\nconsole.log("ran", r);\n', flags: [traditionalLoops], prints: ["ran true"] },
      { desc: "a static block in a using initializer", source: 'let r = 0;\nfor (using x = class { static { r = "a" in { a: 1 }; } } ? null : null; false; ) {}\nconsole.log("ran", r);\n', flags: [traditionalLoops], prints: ["ran true"] },
      { desc: "a computed key in a let initializer", source: 'let r;\nfor (let x = class { ["a" in { a: 1 } ? "k" : "j"]() {} }; !r; ) r = Object.getOwnPropertyNames(x.prototype)[1];\nconsole.log("ran", r);\n', flags: [traditionalLoops], prints: ["ran k"] },
    ];
    for (const { desc, source, flags, prints } of classBodies)
      assertPrints(source, `in in ${desc} (${named(flags)})`, flags, prints);

    // `using` and a name, then a `/`, which divides after the name: a
    // malformed for-of head without a `;` of its own, refused at the `/` in
    // every profile; with one, a for await head is refused there as needing
    // its `of`. `using as/2` declares `as` as well: a `/` starts no type,
    // so it is no assertion on `using`.
    for (const flags of [[], [warningRecovery], [traditionalLoops]]) {
      assertSyntaxError("for (using x/2 of []) {}\n", `using and a name before a division (${named(flags)})`, flags,
        { message: needsOfOrIn, line: 1, column: 13 });
      const forAwait = "const f = async () => { for await (using x/2;;) {} };\n";
      assertSyntaxError(forAwait, `a for await head with using and a name before a division (${named(flags)})`, flags,
        { message: needsOf, line: 1, column: forAwait.indexOf("/") + 1 });
      assertSyntaxError("for (using as/2 of xs) {}\n", `using as before a division (${named(flags)})`, flags,
        { message: needsOfOrIn, line: 1, column: 14 });
    }
    // `using as+1` declares `as` without an initializer, as TypeScript reads
    // it; a type annotation on a using declaration named `of` declares it.
    for (const flags of [[traditionalLoops], [warningRecovery]])
      assertSyntaxError("for (using as+1; ; ) {}\n", `using as before an operator (${named(flags)})`, flags,
        { message: '"using" declarations must have an initializer', line: 1, column: 14 });
    {
      const run = runAs(".ts", 'for (using of: null = null; false; ) {}\nconsole.log("after");\n', [traditionalLoops]);
      if (run.exitCode !== 0 || !run.printed.includes("after"))
        throw new Error(`a using declaration named of with a type annotation should run, got exit=${run.exitCode}\n${run.printed}`);
    }

    // `using as T` or `using satisfies T` before no `of` or `in` is the using
    // declaration of `as` or `satisfies`, refused where its initializer goes,
    // as TypeScript 5.9.3 reads it: no assertion on a variable named `using`.
    for (const word of ["as", "satisfies"]) {
      const source = `let using = 1, T; for (using ${word} T; using < 3; using++) {}\n`;
      for (const flags of [[traditionalLoops], [warningRecovery]])
        assertSyntaxError(source, `using ${word} T before a semicolon (${named(flags)})`, flags,
          { message: '"using" declarations must have an initializer', line: 1, column: source.lastIndexOf(" T;") + 2 });
    }

    // A var head with an initializer that is read whole, then a token that is
    // no `in`: a malformed for-in head, refused where its `in` would go, in
    // non-strict code as in strict code.
    for (const flags of [[forInLoops], [forInLoops, traditionalLoops]])
      assertSyntaxError("for (var x = a b in obj) {}\n", `a var initializer and a second name before in (${named(flags)})`,
        [...nonStrictMode, ...flags], { message: needsOfOrIn, line: 1, column: 12 });

    // An `await` in a function that is not async, before an operand: the
    // operator it can only have meant.
    for (const flags of [[traditionalLoops], [warningRecovery]])
      assertSyntaxError("const q = () => { for (await f(); ; ) {} };\n", `await before an operand in a sync function (${named(flags)})`, flags,
        { message: "'await' is only valid in async functions and at the top level of modules", line: 1, column: 24 });
    // While for(init; test; update) heads are not read, the word is a name
    // there, and the head that loop's: its SyntaxError at `for`.
    for (const flags of [[], [forInLoops]])
      assertSyntaxError("const q = () => { for (await f(); ; ) {} };\n", `await before an operand in a sync function (${named(flags)})`, flags,
        { message: traditionalDisabled, line: 1, column: 19 });
    // Without a `;` of its own the head is a for-of or for-in head in every
    // profile, and the word a name there: refused after it, where `of` or `in`
    // goes.
    for (const head of ["for (await y of []) {}", "for (await y in {}) {}"])
      for (const strictness of [[], nonStrictMode])
        for (const flags of [[], [forInLoops], [traditionalLoops], [forInLoops, traditionalLoops], [warningRecovery],
          [warningRecovery, forInLoops, traditionalLoops]])
          assertSyntaxError(`const q = () => { ${head} };\n`, `${head} in a sync function (${named([...strictness, ...flags])})`,
            [...strictness, ...flags], { message: needsOfOrIn, line: 1, column: 30 });

    // A head that starts with a `yield` operator, without a `;` of its own,
    // whose reading fails inside the brackets after the word: that error, as
    // where the target was read again, at each head of a nest, which is not
    // read again for each head around it, and no nesting is left entered.
    {
      const levels = 20;
      const nest = `const g = { *g() {\n${"for (yield [{ *g() { ".repeat(levels)}1 2;${" } }]) {}".repeat(levels)}\n} };\n`;
      for (const flags of [[], [traditionalLoops]])
        assertSyntaxError(nest, `a nest of ${levels} heads led by yield with an error inside (${named(flags)})`, flags,
          { message: "Unexpected numeric literal after expression", line: 2, column: nest.indexOf(" 2;") - nest.indexOf("\n") + 1 });
      const brackets = `const g = { *g() {\n  for (yield ${"[".repeat(900)}x y${"]".repeat(900)}) {}\n} };\n`;
      assertSyntaxError(brackets, "a head led by yield with 900 brackets and an error inside", [],
        { message: 'Expected "]" after array elements', line: 2, column: brackets.indexOf(" y") - brackets.indexOf("\n") + 1 });
    }

    // A feature that is off in a malformed head of a for-of loop is no loop:
    // the head is searched for its `;` past it. A loop that is off in it is
    // reported by its own head, and the head around it is this loop's
    // SyntaxError while this loop is off, without a search.
    assertSyntaxError("for (x.a == 1 of xs) {}\n", "loose equality in a malformed for-of head (traditional loops)",
      [traditionalLoops], { message: needsOfOrIn, line: 1, column: 10 });
    assertSyntaxError("for (x = () => { for (;;) {} } of xs) {}\n", "a for(;;) loop in a malformed for-of head (no options)",
      [], { message: traditionalDisabled, line: 1, column: 1 });

    // `in` after the first part of a head makes it a for-in head, a `;` of its
    // own included, and an arrow function before `in` is taken for that part.
    assertSyntaxError("for (x in {}; x < 1; x++) {}\n", "a for-in head with a semicolon of its own (traditional loops)",
      [traditionalLoops], { message: forInDisabled, line: 1, column: 1 });
    assertSyntaxError("for (() => 1 in {}) {}\n", "an arrow function before in (no options)",
      [], { message: forInDisabled, line: 1, column: 1 });
    assertSyntaxError("for (x => x in {}; ; ) {}\n", "an arrow function with a parameter before in (no options)",
      [], { message: traditionalDisabled, line: 1, column: 1 });

    // An initializer of a using or await using declaration takes no `in`
    // outside brackets (LexicalDeclaration[~In]): refused at the `in`, also
    // under warning recovery alone.
    for (const flags of [[traditionalLoops], [warningRecovery]]) {
      const plain = "for (using u = null in {}; ; ) {}\n";
      assertSyntaxError(plain, `a using initializer before in (${named(flags)})`, flags,
        { message: 'Expected ";" after using declaration', line: 1, column: plain.indexOf(" in ") + 2 });
      const awaited = "const f = async () => { for (await using u = null in {}; ; ) {} };\n";
      assertSyntaxError(awaited, `an await using initializer before in (${named(flags)})`, flags,
        { message: 'Expected ";" after using declaration', line: 1, column: awaited.indexOf(" in ") + 2 });
    }
  } finally {
    clean(dir);
  }

  // -- The cost of reading heads (#3085, #3595) -----------------------------
  //
  // Each head is read once, whatever its loops hold, so a file of such loops,
  // or a nest of loops in heads, parses in time that grows with its size:
  // one parse of a source eight times as large takes about as long as eight of
  // the smaller one, in one process (scripts/test-cli/growth.ts), with
  // traditional loops on, under warning recovery and with no loop option.
  // Function() parses with the run's options. Before #3091 a scan ahead of
  // the parse read a head that holds a regular expression with a bracket
  // after an `if (...)` on to the end of the source, once for every loop
  // (#3085), and each loop around a head scanned it again (#3595).
  const growthTmp = mkdtemp("goccia-for-head-growth-");
  // The source `open` repeated `size` times between `before` and `inner`,
  // then `close` as many times and `after`: a run of loops, or a nest.
  const growthOf = (shape: NestedText, unit: string, flags: string[]) => ({
    source: `const shape = ${JSON.stringify(shape)};
const prepare = (size) => shape.before + shape.open.repeat(size) + shape.inner + shape.close.repeat(size) + shape.after;
const work = (text) => Function(text);`,
    unit,
    run: "parse",
    runs: "parses",
    args: [...flags, "--unsafe-function-constructor"],
  });
  try {
    const ones = "1, ".repeat(40);
    // The shapes of #3085 and #3595, each as a for(init; test; update) loop,
    // which runs with the loop options and is skipped under warning recovery,
    // and as the for-of loop that runs with no option. On `main` before #3091
    // the loops grew too fast with the loop options (one parse of the larger
    // source took 7.8 and 4.6 times as long as the eight of the smaller) and
    // the nest under warning recovery as well (4.1); here each ratio was
    // between 0.9 and 1.2. The for-of rows and the loops under warning
    // recovery are guards.
    const shapes = [
      {
        desc: "loops whose init holds a regular expression with a bracket after an if condition",
        unit: "loops",
        small: 250,
        loops: { before: "let c = false; let f;\n", open: 'for (f = () => { if (c) /[(]/.test("(") }; false; ) {}\n', inner: "", close: "", after: "" },
        forOf: { before: "let c = false; let f;\n", open: 'for (f of [() => { if (c) /[(]/.test("(") }]) {}\n', inner: "", close: "", after: "" },
      },
      {
        desc: "a nest of loops in arrow functions in loop heads",
        unit: "levels",
        small: 25,
        loops: { before: "const f = ", open: `() => { for (let a = [${ones}`, inner: "0", close: "]; ;) {} }", after: ";\n" },
        forOf: { before: "const f = ", open: `() => { for (const a of [${ones}`, inner: "0", close: "]) {} }", after: ";\n" },
      },
    ];
    for (const { desc, unit, small, loops, forOf } of shapes) {
      expectGrowsLinearly(`${desc} (traditional and for-in loops)`, growthTmp,
        growthOf(loops, unit, [traditionalLoops, forInLoops]), small, { bound: 2.5, timeout: 180_000 });
      expectGrowsLinearly(`${desc} (warning recovery)`, growthTmp,
        growthOf(loops, unit, [warningRecovery]), small, { bound: 2.5, timeout: 180_000 });
      expectGrowsLinearly(`${desc}, as for-of loops (no options)`, growthTmp,
        growthOf(forOf, unit, []), small, { bound: 2.5, timeout: 180_000 });
    }

    // The nest refused with no option, where each for(init; test; update)
    // loop is that loop's SyntaxError: each head around the innermost one
    // reports its own loop without searching itself for a `;` again. A guard:
    // `main` grew linearly here as well.
    const nest = shapes[1].loops;
    expectGrowsLinearly("a nest of loops in arrow functions in loop heads, refused (no options)", growthTmp, {
      source: `const shape = ${JSON.stringify(nest)};
const prepare = (size) => shape.before + shape.open.repeat(size) + shape.inner + shape.close.repeat(size) + shape.after;
const work = (text) => { try { Function(text); } catch (error) { if (!(error instanceof SyntaxError)) throw error; } };`,
      unit: "levels",
      run: "parse",
      runs: "parses",
      args: ["--unsafe-function-constructor"],
    }, shapes[1].small, { bound: 2.5, timeout: 180_000 });

    // A SyntaxError deep in a nest of heads (#3642): the handler of each head
    // around the failing one searches its own head for a `;` of its own, or,
    // for a `var x = init in obj` head of ES2026 B.3.5 in non-strict code,
    // for its `in`, and each such search holds every head inside it. Each
    // search steps over the groups and template literals an earlier one
    // passed whole, or read to the end of the source, so the error is
    // reported in time that grows with the size of the source, with the loop
    // options and under warning recovery: also where a group holds a `/` the
    // parse read and another that each search lexes, which it gives back; in
    // a nest that is never closed; and where the error is followed by a
    // closing bracket with none of its kind open, a pair of brackets of two
    // kinds, a token that does not scan or a string that is never closed. A
    // nest each of whose levels lacks one of its closing brackets is not among
    // them: each search reads part of it again (docs/language.md). On `main`
    // before #3642 one parse of the larger source took at least about 3.9
    // times as long as the eight of the smaller for each row.
    // The error each reports, and its place, is the one `main` reported: the
    // array's at the inner `0 0`, or the for-of head's at the outermost `=`
    // where the inner text ends the nest's reading before that.
    type Expected = [string, (source: string) => number];
    const atInner = (inner: string): Expected => [arrayError, (source) => source.indexOf(inner) + 3];
    const atOuterAssign: Expected = [needsOfOrIn, (source) => source.indexOf("=", source.indexOf("for")) + 1];
    const refusedNests: { desc: string; nest: NestedText; flags: string[]; error?: Expected; unflagged?: Expected }[] = [
      {
        desc: "a nest of loops in arrow functions in loop heads, with an error in the innermost",
        nest: { before: "const f = ", open: `() => { for (let a = [${ones}`, inner: "0 0", close: "]; ;) {} }", after: ";\n" },
        flags: [] as string[],
      },
      {
        desc: "the same nest, each head's test a regular expression",
        nest: { before: "let s = ''; const f = ", open: `() => { for (let a = [${ones}`, inner: "0 0", close: "]; /a/.test(s); ) {} }", after: ";\n" },
        flags: [] as string[],
      },
      {
        desc: "the same nest, each head's update a division",
        nest: { before: "let i = 1; const f = ", open: `() => { for (let a = [${ones}`, inner: "0 0", close: "]; ; i /= 2) {} }", after: ";\n" },
        flags: [] as string[],
      },
      {
        desc: "the same nest, each array opening with a regular expression the parse reads",
        nest: { before: "const f = ", open: `() => { for (let a = [/a/, ${ones}`, inner: "0 0", close: "]; ;) {} }", after: ";\n" },
        flags: [] as string[],
      },
      {
        desc: "the same nest, each initializer a template literal",
        nest: { before: "const f = ", open: `() => { for (let a = \`\${[${ones}`, inner: "0 0", close: "]}`; ;) {} }", after: ";\n" },
        flags: [] as string[],
      },
      {
        desc: "the same nest, each array opening with a division the parse reads, each head's test another",
        nest: { before: "let n = 1; const f = ", open: `() => { for (let a = [n / 2, ${ones}`, inner: "0 0", close: "]; a < n / 2; ) {} }", after: ";\n" },
        flags: [] as string[],
      },
      {
        desc: "the same nest, each array holding a regular expression before the inner loop and a template after it",
        nest: { before: "let b = 0; const f = ", open: `() => { for (let a = [/a/, ${ones}`, inner: "0 0", close: ", `${b}`]; ;) {} }", after: ";\n" },
        flags: [] as string[],
      },
      {
        desc: "a nest of var x = init in obj heads in non-strict code",
        nest: { before: "var o = {}; var f = ", open: `function () { for (var a = [${ones}`, inner: "0 0", close: "] in o) {} }", after: ";\n" },
        flags: ["--compat-function", "--compat-non-strict-mode", "--compat-var"],
      },
      {
        desc: "a nest of var x = init in obj heads in non-strict code, each array holding a division before the inner head and after it",
        nest: { before: "var n = 1, o = {}; var f = ", open: `function () { for (var a = [n / 2, ${ones}`, inner: "0 0", close: ", n / 2] in o) {} }", after: ";\n" },
        flags: ["--compat-function", "--compat-non-strict-mode", "--compat-var"],
      },
      {
        desc: "the nest of loops with a closing brace after the error, with none open in the innermost head",
        nest: { before: "const f = ", open: `() => { for (let a = [${ones}`, inner: "0 0 }", close: "]; ;) {} }", after: ";\n" },
        flags: [] as string[],
        error: atOuterAssign,
        unflagged: atOuterAssign,
      },
      {
        desc: "the nest of loops with a token that does not scan after the error",
        nest: { before: "const f = ", open: `() => { for (let a = [${ones}`, inner: "0 0 #", close: "]; ;) {} }", after: ";\n" },
        flags: [] as string[],
        error: atOuterAssign,
        unflagged: atOuterAssign,
      },
      {
        desc: "the nest of loops with a string that is never closed after the error",
        nest: { before: "const f = ", open: `() => { for (let a = [${ones}`, inner: "0 0 '", close: "]; ;) {} }", after: ";\n" },
        flags: [] as string[],
        error: atOuterAssign,
        unflagged: atOuterAssign,
      },
      {
        desc: "the nest of loops with a pair of brackets of two kinds after the error",
        nest: { before: "const f = ", open: `() => { for (let a = [${ones}`, inner: "0 0, ([)]", close: "]; ;) {} }", after: ";\n" },
        flags: [] as string[],
      },
      {
        desc: "a nest of var x = init in obj heads in non-strict code, with a token that does not scan after the error",
        nest: { before: "var o = {}; var f = ", open: `function () { for (var a = [${ones}`, inner: "0 0 #", close: "] in o) {} }", after: ";\n" },
        flags: ["--compat-function", "--compat-non-strict-mode", "--compat-var"],
        error: atOuterAssign,
        unflagged: atOuterAssign,
      },
    ];
    const refusingWork = (shape: NestedText, flags: string[]) => ({
      source: `const shape = ${JSON.stringify(shape)};
const prepare = (size) => shape.before + shape.open.repeat(size) + shape.inner + shape.close.repeat(size) + shape.after;
const work = (text) => { try { Function(text); } catch (error) { if (!(error instanceof SyntaxError)) throw error; } };`,
      unit: "levels",
      run: "parse",
      runs: "parses",
      args: [...flags, "--unsafe-function-constructor"],
    });
    const arrayError = 'Expected "]" after array elements';
    for (const { desc, nest, flags, error, unflagged } of refusedNests) {
      const source = nest.before + nest.open.repeat(3) + nest.inner + nest.close.repeat(3) + nest.after;
      const [message, columnOf] = error ?? atInner(nest.inner);
      const optionSets: [string, string[], string, number][] = [
        ["traditional and for-in loops", [traditionalLoops, forInLoops], message, columnOf(source)],
        ["warning recovery", [warningRecovery], message, columnOf(source)],
      ];
      // The B.3.5 nest is that for-in loop's SyntaxError at its outermost
      // `for` while for-in loops are off, found by the same search, and so
      // are the others where no `of` or `in` follows the outermost target.
      if (unflagged)
        optionSets.push(["no loop options", [], unflagged[0], unflagged[1](source)]);
      else if (flags.length > 0)
        optionSets.push(["no loop options", [], forInDisabled, source.indexOf("for") + 1]);
      for (const [name, options, message, column] of optionSets) {
        expectGrowsLinearly(`${desc} (${name})`, growthTmp,
          refusingWork(nest, [...flags, ...options]), 25, { bound: 2.5, timeout: 180_000 });
        assertSyntaxError(source, `${desc}, three levels deep (${name})`, [...flags, ...options],
          { message, line: 1, column });
      }
    }

    // The same nest never closed, read by goccia:ast: Function would close
    // the innermost arrow function's body with the `}` it wraps the source
    // in. Each search reads to the end of the source, so the next one steps
    // from the group around it, or the template literal, to the end. The
    // error is a for-of head's, at the outermost `=`, as on `main`, where one
    // parse of the larger source took about 4.5 times as long as the eight of
    // the smaller.
    for (const [shapeName, unclosed] of [
      ["", { before: "const f = ", open: `() => { for (let a = [${ones}`, inner: "0 0", close: "", after: "" }],
      [", each level in a template literal", { before: "const f = ", open: `() => { for (let a = [${ones}\`\${`, inner: "0 0", close: "", after: "" }],
    ] as [string, NestedText][])
    for (const [name, compat, flags] of [
      ["traditional and for-in loops", ["traditional-for-loop", "for-in-loop"], [traditionalLoops, forInLoops]],
      ["no loop options", [], []],
    ] as [string, string[], string[]][]) {
      expectGrowsLinearly(`a nest of loops in arrow functions in loop heads, never closed${shapeName} (${name})`, growthTmp, {
        source: `import { parse } from "goccia:ast";
const shape = ${JSON.stringify(unclosed)};
const prepare = (size) => shape.before + shape.open.repeat(size) + shape.inner;
const work = (text) => { try { parse(text, { compat: ${JSON.stringify(compat)} }); } catch (error) { if (!(error instanceof SyntaxError)) throw error; } };`,
        unit: "levels",
        run: "read",
        runs: "reads",
        args: [traditionalLoops, "--experimental-ast"],
      }, 25, { bound: 2.5, timeout: 180_000 });
      const source = unclosed.before + unclosed.open.repeat(3) + unclosed.inner;
      assertSyntaxError(source, `a nest of loops in arrow functions in loop heads, never closed${shapeName}, three levels deep (${name})`,
        flags, { message: needsOfOrIn, line: 1, column: source.indexOf("=", source.indexOf("let a")) + 1 });
    }

    // A search steps over a group only to the bracket that ends it: one that
    // stopped inside, at the `;` of the loop in the first arrow function,
    // would find the head its own `;` and report it as a for(;;) loop's.
    {
      const source = "for (let a = [() => { for (;;) {} }, () => { for (let a = [1, 0 0]) {} }]) {}\n";
      for (const [name, options] of [
        ["traditional and for-in loops", [traditionalLoops, forInLoops]],
        ["warning recovery", [warningRecovery]],
      ] as [string, string[]][])
        assertSyntaxError(source, `a for-of head holding a loop before a malformed one (${name})`, options,
          { message: needsOfOrIn, line: 1, column: 12 });
    }

    // Mixtures, with the loop options: heads in templates in class bodies,
    // and for-in loops whose iterables hold loops after `await`. Guards: they
    // grew linearly before #3091 as well.
    const mixtures = [
      {
        desc: "a nest of loops with regular expressions in class bodies in templates in loop heads",
        unit: "levels",
        small: 12,
        loops: { before: "let x = ", open: "`${class { m() { for (let r = /[(]/, a = ", inner: "0", close: "; ;) {} } }}`", after: ";\n" },
      },
      {
        desc: "for-in loops whose iterables hold loops after await",
        unit: "loops",
        small: 250,
        loops: { before: "const g = async (k, o) => {\n", open: "for (k in await (async () => { for (const v of [/[(]/]) {} return o; })()) {}\n", inner: "", close: "", after: "};\n" },
      },
    ];
    for (const { desc, unit, small, loops } of mixtures)
      expectGrowsLinearly(`${desc} (traditional and for-in loops)`, growthTmp,
        growthOf(loops, unit, [traditionalLoops, forInLoops]), small, { bound: 2.5, timeout: 180_000 });
  } finally {
    clean(growthTmp);
  }
}

// A reserved word as written with one \u escape, as the engine reads it.
const unescapeWord = (word: string) => word.replace(/\\u(\w{4})/, (_, hex) => String.fromCharCode(parseInt(hex, 16)));
// The source with a name where `@` stands in a template, and the line and
// column of that name; and a body in an async arrow function. The two
// sections on a binding named `let` through an escape share them.
const placeName = (template: string, name: string) => {
  const at = template.indexOf("@");
  return {
    source: template.replace("@", name),
    line: template.slice(0, at).split("\n").length,
    column: at - template.lastIndexOf("\n", at),
  };
};
const inAsyncBody = (body: string) => `const run = async () => {\n  ${body}\n};\n`;

// -- A binding named let through an escape, in strict code (#3087, #3086) -------

console.log("A binding named let through an escape, in strict code...");
{
  // ES2026 §13.1.1: in strict mode code no BindingIdentifier has the
  // StringValue "let", in which an escape is resolved (§13.1.2), so
  // `l\u0065t` is refused wherever strict code binds a name. The compiler
  // reported it in the loops it compiled, so a loop of a kind that is off,
  // reported or skipped before its head reached the compiler, let it through
  // (#3087), and an import binding was never checked for it (#3086).
  const reservedLet = "Unexpected strict mode reserved word 'let'";
  const importLet = "Strict mode code must not bind reserved word 'let'";
  const escaped = "l\\u0065t";
  const profiles = [
    { name: "no options", flags: [] as string[] },
    { name: "warning recovery", flags: ["--warning-unsupported-features"] },
    { name: "for-in loops", flags: ["--compat-for-in-loop"] },
    { name: "traditional loops", flags: ["--compat-traditional-for-loop"] },
    {
      name: "warning recovery, for-in and traditional loops",
      flags: ["--warning-unsupported-features", "--compat-for-in-loop", "--compat-traditional-for-loop"],
    },
    { name: "ASI", flags: ["--compat-asi"] },
  ];

  // Every binding a loop head has, in every profile: the loop's option does
  // not decide it, and warning recovery does not skip the loop. The for-of
  // rows are guards: for-of loops are always on.
  const loopHeads = [
    { desc: "a const binding in a for-of head", template: "for (const @ of []) {}\n" },
    { desc: "a using binding in a for-of head", template: "for (using @ of []) {}\n" },
    { desc: "a const binding in a for-in head", template: "for (const @ in {}) {}\n" },
    { desc: "a name in a let pattern in a for-in head", template: "for (let [@] in {}) {}\n" },
    { desc: "the first binding of a for(;;) head", template: "for (let @ = 0; false; ) {}\n" },
    { desc: "a const binding in a for(;;) head", template: "for (const @ = 0; false; ) {}\n" },
    { desc: "a name in a pattern in a for(;;) head", template: "for (let { a: @ } = {}; false; ) {}\n" },
    { desc: "the second declarator of a for(;;) head", template: "for (let a = 0, @ = 1; false; ) {}\n" },
    { desc: "a using binding in a for(;;) head", template: "for (using @ = null; false; ) {}\n" },
    { desc: "an await using binding in a for(;;) head", template: inAsyncBody("for (await using @ = null; false; ) {}") },
    { desc: "a var binding in a for(;;) head", template: "for (var @ = 0; false; ) {}\n", flags: ["--compat-var"] },
    { desc: "a var binding in a for-in head", template: "for (var @ in {}) {}\n", flags: ["--compat-var"] },
    { desc: "a name in a var pattern in a for-in head", template: "for (var [@] in {}) {}\n", flags: ["--compat-var"] },
    { desc: "a var binding in a for-of head", template: "for (var @ of []) {}\n", flags: ["--compat-var"] },
  ];
  for (const { desc, template, flags: extra } of loopHeads) {
    const { source, line, column } = placeName(template, escaped);
    for (const { name, flags } of profiles)
      assertSyntaxError(source, `${desc} (${name})`, [...(extra ?? []), ...flags], { message: reservedLet, line, column });
  }

  // The rows of #3087.
  for (const { name, flags } of profiles) {
    assertSyntaxError(`for (let ${escaped} = 0; false; ) {}\nconsole.log("after");\n`, `#3087's for(;;) row (${name})`,
      flags, { message: reservedLet, line: 1, column: 10 });
    assertSyntaxError(`for (const ${escaped} in {}) {}\nconsole.log("after");\n`, `#3087's for-in row (${name})`,
      flags, { message: reservedLet, line: 1, column: 12 });
  }

  // An import binding is a binding in module code, which is strict: each form
  // of it is refused with the message the other strict mode reserved words
  // get there. A type-only specifier binds no value, and TypeScript 5.9.3
  // refuses it all the same (TS1214), so it is refused too, as it is in an
  // erased `import type` statement (#3641; see the section after this one).
  // An export name is an IdentifierName and may be `let`.
  const dir = mkdtemp("goccia-import-let-");
  try {
    writeFileSync(join(dir, "m.js"), "export const x = 1;\nexport default 2;\nexport { x as let, x as static, x as yield };\n");
    const imports = [
      { desc: "an import binding after as", template: "import { x as @ } from './m.js';\n", file: "entry.mjs" },
      { desc: "a default import binding", template: "import @ from './m.js';\n", file: "entry.mjs" },
      { desc: "a namespace import binding", template: "import * as @ from './m.js';\n", file: "entry.mjs" },
      { desc: "a shorthand import binding", template: "import { @ } from './m.js';\n", file: "entry.mjs" },
      { desc: "a namespace import binding after a default one", template: "import d, * as @ from './m.js';\n", file: "entry.mjs" },
      { desc: "a deferred namespace import binding", template: "import defer * as @ from './m.js';\n", file: "entry.mjs" },
      { desc: "a source import binding", template: "import source @ from './m.js';\n", file: "entry.mjs" },
      { desc: "a type-only import binding after as", template: "import { type x as @ } from './m.js';\n", file: "entry.mts" },
      { desc: "a shorthand type-only import binding", template: "import { type @ } from './m.js';\n", file: "entry.mts" },
    ];
    for (const { desc, template, file } of imports) {
      const { source, line, column } = placeName(template, escaped);
      const path = join(dir, file);
      writeFileSync(path, `${source}console.log("after");\n`);
      assertSyntaxError("", `${desc} written ${escaped}`, [path], { message: importLet, line, column });
    }
    // A guard: an export name is no binding.
    {
      const path = join(dir, "entry.mjs");
      writeFileSync(path, `const a = 1;\nexport { a as ${escaped} };\nconsole.log("after");\n`);
      const { exitCode, json } = runLoaderJson("", [path]);
      if (exitCode !== 0 || normalizeLineEndings(json.output) !== "after\n")
        throw new Error(`an export name written ${escaped} should be valid, got exit=${exitCode} ${JSON.stringify(json.error)}`);
    }

    // The other strict mode reserved words written with an escape, at the same
    // places: refused in every profile, at a loop head as at an import
    // (guards: each was refused before #3087 and #3086 as well, except in a
    // for(;;) head's second declarator, which was that loop's error while it
    // was off, and is reported at the name as the first is). `yield` is
    // refused at an import; in the head of a loop of a kind that is off it is
    // the compiler's early error and so that loop's, as ADR 0358 decides.
    const otherWords = ["st\\u0061tic", "impl\\u0065ments", "interf\\u0061ce", "p\\u0061ckage", "priv\\u0061te",
      "prot\\u0065cted", "publ\\u0069c"];
    // One word in every profile; the others reach the same check, and run in one.
    for (const [index, word] of otherWords.entries()) {
      const message = `Strict mode code must not bind reserved word '${unescapeWord(word)}'`;
      for (const template of ["for (const @ in {}) {}\n", "for (let @ = 0; false; ) {}\n", "for (let [@] = []; false; ) {}\n",
        "for (let a = 0, @ = 1; false; ) {}\n"]) {
        const { source, line, column } = placeName(template, word);
        for (const { name, flags } of index === 0 ? profiles : profiles.slice(0, 1))
          assertSyntaxError(source, `${JSON.stringify(source)} (${name})`, flags, { message, line, column });
      }
      const { source, line, column } = placeName("import { x as @ } from './m.js';\n", word);
      const path = join(dir, "entry.mjs");
      writeFileSync(path, source);
      assertSyntaxError("", `an import binding written ${word}`, [path], { message, line, column });
    }
    {
      const { source, line, column } = placeName("import { x as @ } from './m.js';\n", "yi\\u0065ld");
      const path = join(dir, "entry.mjs");
      writeFileSync(path, source);
      assertSyntaxError("", "an import binding written yi\\u0065ld", [path],
        { message: "Strict mode code must not bind reserved word 'yield'", line, column });
    }
  } finally {
    clean(dir);
  }

  // Guards: the other places strict code binds a name refused `l\u0065t`
  // before, each with the error it keeps.
  const elsewhere = [
    { desc: "a function's name", template: "function @() {}\n", flags: ["--compat-function"], message: `${reservedLet} as a function name` },
    { desc: "a function expression's name", template: "(function @() {});\n", flags: ["--compat-function"], message: `${reservedLet} as a function name` },
    { desc: "a parameter", template: "const f = (@) => 0;\n", message: reservedLet },
    { desc: "a rest parameter", template: "const f = (...@) => 0;\n", message: reservedLet, at: 12 },
    { desc: "a name in a parameter's pattern", template: "const f = ({ a: @ }) => 0;\n", message: reservedLet },
    { desc: "a method's parameter", template: "({ m(@) {} });\n", message: `${reservedLet} in parameters`, at: 4 },
    { desc: "a catch parameter", template: "try {} catch (@) {}\n", message: reservedLet },
    { desc: "a name in a catch parameter's pattern", template: "try {} catch ({ a: @ }) {}\n", message: reservedLet },
    { desc: "a class's name", template: "class @ {}\n", message: reservedLet },
    { desc: "a class expression's name", template: "(class @ {});\n", message: reservedLet },
    { desc: "a let declaration", template: "let @ = 1;\n", message: reservedLet },
    { desc: "a var declaration", template: "var @ = 1;\n", flags: ["--compat-var"], message: reservedLet },
    { desc: "a shorthand property in a const pattern", template: "const { @ } = {};\n", message: reservedLet },
    { desc: "an assignment target", template: "[@] = [1];\n", message: reservedLet },
  ];
  for (const { desc, template, flags, message, at } of elsewhere) {
    const { source, line, column } = placeName(template, escaped);
    assertSyntaxError(source, `${desc} written ${escaped}`, flags ?? [], { message, line, column: at ?? column });
  }
  // The name is reported where it is bound, before an error further on.
  assertSyntaxError(`let ${escaped} = 1;\nlet b = ;\n`, `a let declaration written ${escaped} before a later error`, [],
    { message: reservedLet, line: 1, column: 5 });
}

// -- A binding named let, or another reserved word, in an erased import (#3641)

console.log("A reserved word as the binding of an import, erased or not...");
{
  // An import binding is a BindingIdentifier in module code, which is strict
  // (ES2026 §13.1.1, §16.2.2), so `let` and the strict mode reserved words
  // are refused where an import binds them, in an `import type` statement
  // too, which binds no value and is erased: TypeScript 5.9.3 refuses each
  // (TS1214), at the name. `let` is refused by name in each place, where it
  // was `Expected "{" after "import"` or `Expected local name after "as"`;
  // the other words were refused in every form but TypeScript's
  // `import type A = require("m")`. An export name is an IdentifierName, so
  // `export type { x as let }` stays valid. A word a section above already
  // tests in a form (`yield` and `l\u0065t` where a value import binds it,
  // `st\u0061tic` after `as`) is left out of it here.
  const dir = mkdtemp("goccia-import-reserved-");
  try {
    writeFileSync(join(dir, "m.js"), "export const x = 1;\nexport default 2;\n");
    const words = ["let", "yield", "static", "implements", "l\\u0065t", "st\\u0061tic"];
    const testedAbove = ["yield", "l\\u0065t"];
    const forms: [string, string[]][] = [
      ["import @ from './m.js';", testedAbove],
      ["import * as @ from './m.js';", testedAbove],
      ["import { x as @ } from './m.js';", [...testedAbove, "st\\u0061tic"]],
      ["import d, * as @ from './m.js';", testedAbove],
      ["import d, { x as @ } from './m.js';", []],
      ["import defer * as @ from './m.js';", ["yield", "l\\u0065t"]],
      ["import source @ from './m.js';", ["yield", "l\\u0065t"]],
      ["import type @ from './m.js';", []],
      ["import type * as @ from './m.js';", []],
      ["import type { x as @ } from './m.js';", []],
      ["import { type x as @ } from './m.js';", ["l\\u0065t"]],
      ["import type @ = require('./m.js');", []],
    ];
    for (const [form, skipped] of forms) {
      for (const word of words.filter((w) => !skipped.includes(w))) {
        const { source, line, column } = placeName(form, word);
        const path = join(dir, "entry.mts");
        writeFileSync(path, `${source}\nconsole.log("after");\n`);
        assertSyntaxError("", `${JSON.stringify(source)}`, [path],
          { message: `Strict mode code must not bind reserved word '${unescapeWord(word)}'`, line, column });
      }
    }
    // Guards: valid erased forms, and `eval` or `arguments` in a type-only
    // import, which binds no variable (IsErasedEvalOrArgumentsSpecifier).
    for (const source of [
      "import type d from './m.js';",
      "import type * as n from './m.js';",
      "import type { x as y } from './m.js';",
      "import type T = require('./m.js');",
      "import type eval = require('./m.js');",
      "export type { x as let } from './m.js';",
    ]) {
      const path = join(dir, "entry.mts");
      writeFileSync(path, `${source}\nconsole.log("after");\n`);
      const { exitCode, json } = runLoaderJson("", [path]);
      if (exitCode !== 0 || normalizeLineEndings(json.output) !== "after\n")
        throw new Error(`${JSON.stringify(source)} should be valid, got exit=${exitCode} ${JSON.stringify(json.error)}`);
    }
  } finally {
    clean(dir);
  }
}

// -- Operands ECMAScript refuses: an arrow function before `?` (#3633), and a
//    postfix update before a member access, a call or a template (#3593) ------

console.log("An arrow function as a conditional's test, and a postfix update before a member access, call or template...");
{
  // ES2026 §13.14: the test of a ConditionalExpression is a
  // ShortCircuitExpression, and an ArrowFunction or AsyncArrowFunction is an
  // AssignmentExpression only (§15.3, §15.9), so it is refused there as it is
  // before a binary operator. ES2026 §13.4: `LeftHandSideExpression ++` is an
  // UpdateExpression, which no member access, call, optional chain or tagged
  // template continues, and TypeScript 5.9.3 puts no non-null `!` after it
  // either (TS1005). Each is refused, with its message and place, wherever
  // code is read: in a script, a module and a TypeScript file, in an arrow
  // function's body, which is compiled when it is first called, in the body
  // of a `while` loop warning recovery skips, and in source goccia:ast reads.
  // One row of each message runs in each of those places (`full`); the
  // others reach the same check and run once, in a script. At a line break
  // the update ends (ES2026 §12.10), so a `.` or `?.` on the next line starts
  // no statement, a `[` in an array literal continues none, and without
  // `--compat-asi` a declaration there lacks its `;`.
  const arrowOperand = "An arrow function or yield expression must be parenthesized to be an operand";
  const afterUpdate = (what: string, op = "++") => `${what} cannot follow a postfix "${op}"`;
  const pre = "let x = 0, a = 1, b = { c: 1 }, r; const f = (v) => v;";
  type Row = { desc: string; line: string; column: number; message: string; ts?: boolean; full?: boolean; lineOffset?: number };
  const refused: Row[] = [
    { desc: "an arrow function as a conditional's test", line: "r = () => {} ? 1 : 2;", column: 5, message: arrowOperand, full: true },
    { desc: "an async arrow function as a conditional's test", line: "r = async () => { return 1; } ? 1 : 2;", column: 5, message: arrowOperand },
    { desc: "an async arrow function with a parameter as a conditional's test", line: "r = async (v) => {} ? 1 : 2;", column: 5, message: arrowOperand },
    { desc: "an arrow function before a conditional's `?.5`", line: "r = () => {} ?.5 : 1;", column: 5, message: arrowOperand },
    { desc: "an arrow function as the test of an if statement's conditional", line: "if (() => {} ? 1 : 2) {}", column: 5, message: arrowOperand },
    { desc: "an arrow function as a conditional's test in an array", line: "r = [() => {} ? 1 : 2];", column: 6, message: arrowOperand },
    // V8 accepts this one; the grammar has no ShortCircuitExpression there
    // either, and TypeScript refuses it (TS1005).
    { desc: "an arrow function as the test of a conditional in an alternate", line: "r = a ? 1 : () => {} ? 2 : 3;", column: 13, message: arrowOperand },
    { desc: "a return-typed arrow function as a conditional's test", line: "r = (): void => {} ? 1 : 2;", column: 5, message: arrowOperand, ts: true },
    { desc: "a member access after a postfix ++", line: "x++.toString;", column: 4, message: afterUpdate('"."'), full: true },
    { desc: "an index after a postfix ++", line: "x++[0];", column: 4, message: afterUpdate('"["'), full: true },
    { desc: "a call after a postfix ++", line: "x++();", column: 4, message: afterUpdate('"("'), full: true },
    { desc: "a template after a postfix ++", line: "x++`t`;", column: 4, message: afterUpdate("A template"), full: true },
    { desc: "a template with a substitution after a postfix ++", line: "x++`${1}`;", column: 4, message: afterUpdate("A template") },
    { desc: "an optional chain after a postfix ++", line: "x++?.c;", column: 4, message: afterUpdate('"?."'), full: true },
    { desc: "a member access after a postfix --", line: "x--.y;", column: 4, message: afterUpdate('"."', "--"), full: true },
    { desc: "a call after a postfix --", line: "x--(1);", column: 4, message: afterUpdate('"("', "--"), full: true },
    { desc: "a member access after a postfix ++ on a member", line: "b.c++.d;", column: 6, message: afterUpdate('"."') },
    { desc: "an index after a postfix ++ in a call's argument", line: "r = f(x++[0]);", column: 10, message: afterUpdate('"["') },
    { desc: "a non-null assertion after a postfix ++", line: "x++!;", column: 4, message: afterUpdate('"!"'), ts: true, full: true },
    { desc: "a non-null assertion and a division after a postfix ++ in a parameter's default", line: "const g = (n: number = x++! / 2) => n;", column: 27, message: afterUpdate('"!"'), ts: true },
    { desc: "a member access on the line after a postfix ++", line: "x++\n.y;", lineOffset: 1, column: 1, message: "Expected expression" },
    { desc: "an optional chain on the line after a postfix ++", line: "x++\n?.c;", lineOffset: 1, column: 1, message: "Expected expression" },
    { desc: "an index on the line after a postfix ++ in an array", line: "r = [x++\n[0]];", lineOffset: 1, column: 1, message: 'Expected "]" after array elements' },
    { desc: "an index on the line after a postfix ++ that ends a declaration", line: "const z = x++\n[0];", lineOffset: 1, column: 1, message: 'Expected ";" after variable declaration' },
  ];
  // Each runs and prints what is shown. Each but the last two printed the
  // same before #3633 and #3593 as well (guards). In the last two, with
  // `--compat-asi`, a postfix update at a line break before a `[` was read as
  // `(x++)[0]`: the first failed at run time and the second printed
  // `undefined 1`. The `[`, `(` and template forms are tested in
  // tests/language/expressions/postfix-update-at-line-break.js.
  const valid: { line: string; prints: string; ts?: boolean; flags?: string[] }[] = [
    { line: "r = (v) => v ? 1 : 2; console.log(r(1));", prints: "1" },
    { line: "r = (() => {}) ? 1 : 2; console.log(r);", prints: "1" },
    { line: "r = a ? () => {} : 2; console.log(typeof r);", prints: "function" },
    { line: "r = () => 1 ? 2 : 3; console.log(r());", prints: "2" },
    { line: "r = () => ({}) ? 1 : 2; console.log(r());", prints: "1" },
    { line: "r = (0, () => {}) ? 1 : 2; console.log(r);", prints: "1" },
    { line: "r = (): number => 1 ? 2 : 3; console.log(r());", prints: "2", ts: true },
    { line: "r = ++b.c; console.log(r, b.c);", prints: "2 2" },
    { line: "r = ++x + 1; console.log(r, x);", prints: "2 1" },
    { line: "r = x++ + 1; console.log(r, x);", prints: "1 1" },
    { line: "r = x++ ? 1 : 2; console.log(r, x);", prints: "2 1" },
    { line: "r = x++?.5:1; console.log(r, x);", prints: "1 1" },
    { line: "r = (x++).toString(); console.log(r, x);", prints: "0 1" },
    { line: "r = x++ / 2; console.log(r, x);", prints: "0 1" },
    { line: "r = x++ < 1; console.log(r, x);", prints: "true 1" },
    { line: "r = (x++)! / 2; console.log(r, x);", prints: "0 1", ts: true },
    { line: "x++\n[0].forEach((v) => console.log(v, x));", prints: "0 1", flags: ["--compat-asi"] },
    { line: "const z = x++\n[0]; console.log(z, x);", prints: "0 1", flags: ["--compat-asi"] },
  ];

  const dir = mkdtemp("goccia-refused-operands-");
  try {
    const places = (line: string) => [
      { where: "a script", source: `${pre}\n${line}\n`, line: 2, flags: [] as string[] },
      { where: "an arrow function's body", source: `${pre}\nconst g = () => {\n${line}\n};\n`, line: 3, flags: [] as string[] },
      {
        where: "a while loop warning recovery skips",
        source: `${pre}\nwhile (false) {\n${line}\n}\n`,
        line: 3,
        flags: ["--warning-unsupported-features"],
      },
    ];
    for (const { desc, line, column, message, ts, full, lineOffset } of refused) {
      for (const place of full ? places(line) : places(line).slice(0, 1)) {
        const files = ts ? ["case.ts", "case.mts"] : ["case.js", "case.mjs", "case.ts"];
        for (const file of full ? files : files.slice(0, 1)) {
          const path = join(dir, file);
          writeFileSync(path, place.source);
          assertSyntaxError("", `${desc}, in ${place.where} (${file})`, [...place.flags, path],
            { message, line: place.line + (lineOffset ?? 0), column });
        }
      }
    }
    // The refusal of a member access, a call or a template after the update
    // suggests the parentheses that keep its result.
    {
      const path = join(dir, "case.js");
      writeFileSync(path, `${pre}\nx++.toString();\n`);
      const text = (await $`${RUNNER} ${path} 2>&1`.nothrow().quiet()).text();
      if (!text.includes("Suggestion: Wrap the update in parentheses to use its result, e.g. (x++).toString()"))
        throw new Error(`x++.toString() should suggest parentheses, got ${text}`);
    }
    for (const { line, prints, ts, flags } of valid) {
      const path = join(dir, ts ? "case.ts" : "case.js");
      writeFileSync(path, `${pre}\n${line}\n`);
      const { exitCode, json } = runLoaderJson("", [...(flags ?? []), path]);
      if (exitCode !== 0 || normalizeLineEndings(json.output) !== `${prints}\n`)
        throw new Error(`${JSON.stringify(line)} should print ${prints}, got exit=${exitCode} ${JSON.stringify(json.output)} ${JSON.stringify(json.error)}`);
    }

    // goccia:ast reports the same refusal at the same place.
    const astCases = refused.map(({ line, ts }) => ({ source: `${pre}\n${line}\n`, fileName: ts ? "c.ts" : "c.js" }));
    const astPath = join(dir, "ast.js");
    writeFileSync(astPath,
      `import { parse } from "goccia:ast";\n` +
      `for (const { source, fileName } of ${JSON.stringify(astCases)}) {\n` +
      `  try { parse(source, { fileName }); console.log("parsed"); } catch (e) { console.log(e.name + ": " + e.message); }\n` +
      `}\n`);
    const ast = runLoaderJson("", ["--experimental-ast", astPath]);
    const astLines = normalizeLineEndings(ast.json.output).split("\n");
    refused.forEach(({ desc, column, message, lineOffset }, index) => {
      const expected = `SyntaxError: ${message} (${2 + (lineOffset ?? 0)}:${column})`;
      if (astLines[index] !== expected)
        throw new Error(`${desc}, read by goccia:ast, should be ${JSON.stringify(expected)}, got ${JSON.stringify(astLines[index])}`);
    });
  } finally {
    clean(dir);
  }
}

// -- Invalid private member destructuring targets (#2697) ------------------------

console.log("Invalid private member destructuring targets...");
{
  const rejected = [
    {
      desc: "optional chain private member with default in array destructuring",
      source: "class C {\n  #x = 0;\n  m() {\n    [this?.#x = 1] = [];\n  }\n}\n",
      messageIncludes: "Invalid assignment target",
      line: 4,
    },
    {
      desc: "optional chain private member with default in object destructuring",
      source: "class C {\n  #x = 0;\n  m() {\n    ({ a: this?.#x = 1 } = {});\n  }\n}\n",
      messageIncludes: "Invalid assignment target",
      line: 4,
    },
    {
      desc: "chained optional private member with default in array destructuring",
      source: "class C {\n  #x = 0;\n  m(a) {\n    [a?.b.#x = 1] = [];\n  }\n}\n",
      messageIncludes: "Invalid assignment target",
      line: 4,
    },
    {
      desc: "optional chain bare private member in array destructuring",
      source: "class C {\n  #x = 0;\n  m() {\n    [this?.#x] = [1];\n  }\n}\n",
      messageIncludes: "Invalid destructuring target",
      line: 4,
    },
    {
      desc: "optional chain bare private member in object destructuring",
      source: "class C {\n  #x = 0;\n  m() {\n    ({ a: this?.#x } = { a: 1 });\n  }\n}\n",
      messageIncludes: "Invalid destructuring target",
      line: 4,
    },
    {
      desc: "parenthesized private member assignment expression in array destructuring",
      source: "class C {\n  #x = 0;\n  m() {\n    [(this.#x = 1)] = [];\n  }\n}\n",
      messageIncludes: "Parenthesized destructuring target",
      line: 4,
    },
    {
      desc: "parenthesized private member assignment expression in object destructuring",
      source: "class C {\n  #x = 0;\n  m() {\n    ({ a: (this.#x = 1) } = {});\n  }\n}\n",
      messageIncludes: "Parenthesized destructuring target",
      line: 4,
    },
    {
      desc: "undeclared private member with default in array destructuring",
      source: "class C {\n  #x = 0;\n  m() {\n    [this.#y = 1] = [];\n  }\n}\n",
      messageIncludes: "Private field '#y' must be declared in an enclosing class",
      line: 4,
    },
    {
      desc: "parenthesized optional chain private member with default in array destructuring",
      source: "class C {\n  #x = 0;\n  m() {\n    [(this?.#x) = 1] = [];\n  }\n}\n",
      messageIncludes: "Invalid assignment target",
      line: 4,
    },
    {
      desc: "compound assignment to a private member in array destructuring",
      source: "class C {\n  #x = 0;\n  m() {\n    [this.#x += 1] = [];\n  }\n}\n",
      messageIncludes: "Invalid destructuring target",
      line: 4,
    },
  ] as const;

  for (const { desc, source, messageIncludes, line } of rejected)
    assertSyntaxError(source, desc, [], { messageIncludes, line });

  // Rest elements and rest properties with a private member default are
  // rejected by the parser at the rest element (#2710), as public member rest
  // targets such as [...o.x = 1] = [] are.
  for (const { desc, source, column } of [
    {
      desc: "array rest element with private member default",
      source: "class C {\n  #x = 0;\n  m() {\n    [...this.#x = 1] = [];\n  }\n}\n",
      column: 6,
    },
    {
      desc: "object rest property with private member default",
      source: "class C {\n  #x = 0;\n  m() {\n    ({ ...this.#x = 1 } = {});\n  }\n}\n",
      column: 8,
    },
  ] as const)
    assertSyntaxError(source, desc, [], { message: "Rest element may not have a default initializer", line: 4, column });
}

// -- Nesting limit (#1500, #1501) ------------------------------------------------
//
// The parser, the bytecode compiler and the RegExp compiler are recursive
// descent, and the production build has no stack check of its own: source or
// a pattern nested deeply enough used to kill the process with SIGSEGV. Past
// 1,024 levels of nesting, or a syntax tree taller than 4,096 levels counting
// each link of an operator or call chain, the parser now reports a
// SyntaxError through the ordinary error envelope. The JS suite covers each construct through
// ShadowRealm.prototype.evaluate (tests/language/nesting-limit); these cases
// check the top-level script path that no JS test can reach.

console.log("Nesting limit...");
{
  const NESTING = "Nesting exceeds the supported limit of 1024 levels";
  const HEIGHT = "counting each link of operator and call chains, exceeds the supported limit of 4096 levels";
  const deep = 30000;
  const shapes: Array<[string, string]> = [
    ["arrays", `console.log(${"[".repeat(deep)}${"]".repeat(deep)}.length);\n`],
    ["objects", `console.log(typeof ${"{ o: ".repeat(deep)}1${" }".repeat(deep)});\n`],
    ["calls", `const id = (v) => v;\nconsole.log(${"id(".repeat(deep)}1${")".repeat(deep)});\n`],
    ["templates", `console.log(${"`${".repeat(deep)}1${"}`".repeat(deep)});\n`],
    ["blocks", `${"{ ".repeat(deep)}${"} ".repeat(deep)}\n`],
    ["unary operators", `console.log(${"!".repeat(deep)}true);\n`],
    ["conditionals", `console.log(${"true ? ".repeat(deep)}1${" : 0".repeat(deep)});\n`],
    ["an addition chain", `console.log(1${" + 1".repeat(deep)});\n`],
    ["a call chain", `const f = () => f;\nconsole.log(typeof f${"()".repeat(deep)});\n`],
  ];
  for (const [desc, source] of shapes)
    assertSyntaxError(source, `${desc} nested ${deep} deep`, [], {
      messageIncludes: desc.startsWith("an addition") || desc.startsWith("a call") ? HEIGHT : NESTING,
      line: desc === "calls" || desc === "a call chain" ? 2 : 1,
    });

  // Nested arrow parameter groups (#2872): the arrow probe at each "(" steps
  // over a nested group it has already read, so these are refused after one
  // pass over the source instead of one pass per level. The columns are the
  // ones the parser reported before that change, which must not move. The
  // timeout only stops a hang; the cost is checked by verifyArrowProbeBound in
  // test-cli-profiling.ts, which counts probe tokens instead of timing a run.
  const arrowShapes: Array<[string, string, string, string, number, string]> = [
    ["arrow defaults", "(a = ", "1", ") => 1", 5126, NESTING],
    ["second-parameter defaults", "((a, b = ", "1", ") => 1)", 4611, NESTING],
    ["object pattern defaults", "({a = ", "1", "}) => 1", 3078, NESTING],
    ["array pattern defaults", "([a = ", "1", "]) => 1", 3078, NESTING],
    ["parenthesized object values", "({a: (", "1", ")})", 2057, NESTING],
    ["parenthesized arrays", "([", "1", "])", 1034, NESTING],
    ["async arrow defaults", "async (a = ", "1", ") => 1", 11264, NESTING],
    ["arrow defaults in object patterns", "(a = ({b = ", "1", "}) => 1) => 1", 3762, NESTING],
  ];
  for (const [desc, open, inner, close, column, message] of arrowShapes)
    assertSyntaxError(`const f = ${open.repeat(deep)}${inner}${close.repeat(deep)};\n`,
      `${desc} nested ${deep} deep`, [], { messageIncludes: message, line: 1, column, timeout: 60_000 });

  // A return-typed arrow in a conditional's consequent is probed for where its
  // body ends, and the probe reads a function or class head by calls into its
  // own scan: each head is a level of nesting there too (ADR 0361). Without
  // that level these crash the process at 100,000 levels; with it the parse
  // refuses them where it refuses the same body in an arrow with no return
  // type, which is not probed.
  const headShapes: Array<[string, string, string, string]> = [
    ["function parameter defaults", "function (a = ", "1", ") {}"],
    ["superclass groups", "class extends (", "Object", ") {}"],
    ["function heads in superclasses", "class extends (function (a = ", "1", ") {}) {}"],
    ["superclasses in function parameter defaults", "function (p = class extends (", "Object", ") {}) {}"],
  ];
  const returnType = ": number";
  for (const [desc, open, inner, close] of headShapes) {
    const nest = `${open.repeat(100_000)}${inner}${close.repeat(100_000)}`;
    const untyped = runLoaderJson(`const c = true;\nconst r = c ? (p) => ${nest} : 0;\n`, ["--compat-function"],
      { timeout: 60_000 });
    if (untyped.json?.error?.type !== "SyntaxError" || !String(untyped.json.error.message).includes(NESTING))
      throw new Error(`${desc} nested 100,000 deep in an untyped arrow's body should be refused for its nesting`);
    assertSyntaxError(`const c = true;\nconst r = c ? (p)${returnType} => ${nest} : 0;\n`,
      `${desc} nested 100,000 deep in a return-typed arrow's body`, ["--compat-function"],
      { messageIncludes: NESTING, line: 2, column: untyped.json.error.column + returnType.length, timeout: 60_000 });
  }

  // A malformed group deep inside nested defaults: the probe's verdict at each
  // enclosing "(" and the parser's error position stay what they were.
  const malformed: Array<[string, string, string, string, number, string]> = [
    ["a mismatched bracket in nested defaults", "(a = ", "[1)", ") => 1", 1013, "Expected \"]\" after array elements"],
    ["a mismatched brace in nested patterns", "({a = ", "(1}", "}) => 1", 1213, "Expected \")\" after expression"],
    ["a regular expression before a mismatched bracket", "(a = ", "/)/ + [1)", ") => 1", 1019, "Expected \"]\" after array elements"],
  ];
  for (const [desc, open, inner, close, column, message] of malformed)
    assertSyntaxError(`const f = ${open.repeat(200)}${inner}${close.repeat(200)};\n`,
      `${desc} 200 deep`, [], { messageIncludes: message, line: 1, column });

  // A stray "]" ends the inner default's look-ahead there, so the "[x, y]" the
  // outer probe has recorded is not stepped over and the "=>" not reached: the
  // inner "(" is no arrow's parameter list, and the parser reports the ":"
  // where a parenthesized expression needs ")".
  assertSyntaxError("const f = (a = (b: T = ] [x, y] [) => 1) => 1;\n",
    "a stray bracket before a recorded group in a nested default", [],
    { messageIncludes: "Expected \")\" after expression", line: 1, column: 18 });

  // The ")" after "[" closes a bracket of another kind, so the inner default
  // cannot be read ahead. After "(c: T" the group can only be parameters, so
  // the parser reads the default and reports that ")".
  assertSyntaxError("const f = (b = (c: T = ([) )) => 1;\n",
    "a mismatched bracket inside a group in a nested default", [],
    { messageIncludes: "Expected expression", line: 1, column: 26 });

  // Below the limits the same shapes run: nested arrays, and a chain of
  // 2,000 method calls, the shape of the Unicode tables in Babel's bundle.
  const belowLimit: Array<[string, string, string]> = [
    ["1,000 nested arrays", `console.log(${"[".repeat(1000)}${"]".repeat(1000)}.length);\n`, "1\n"],
    ["2,000 chained method calls",
      `const set = { n: 0, addRange(a, b) { this.n += b - a; return this; } };\n` +
      `console.log(set${".addRange(1, 2)".repeat(2000)}.n);\n`, "2000\n"],
  ];
  for (const [desc, source, expected] of belowLimit) {
    const res = runLoaderJson(source);
    if (res.exitCode !== 0)
      throw new Error(`${desc} should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error)}`);
    if (normalizeLineEndings(res.json.output) !== expected)
      throw new Error(`${desc} printed ${JSON.stringify(res.json.output)}`);
  }

  // A regular expression literal compiles its pattern when it is evaluated.
  {
    const { exitCode, json } = runLoaderJson(`/${"(".repeat(deep)}a${")".repeat(deep)}/.test("a");\n`);
    if (exitCode !== 1 || json.error?.type !== "SyntaxError" ||
        !String(json.error?.message).includes("nesting exceeds the supported limit of 1024 levels"))
      throw new Error(`deep regular expression literal should be a SyntaxError, got exit ${exitCode} ${JSON.stringify(json.error)}`);
  }

  // Source parsed, and a pattern compiled, at the bottom of a recursion that
  // has used up the native stack: the Array.prototype.map callbacks are native
  // re-entries of the bytecode VM. The limit then comes from the stack that is
  // left, still as a SyntaxError the script can catch.
  //
  // The recursion has to end because the native stack ran out, not at the
  // default --max-stack of 2,200 calls: the call cap would come first and
  // leave megabytes of stack below it, and the expression then simply runs.
  // 200,000 is the most calls the engine holds. The thread a file runs on has
  // a stack of 64 MiB, which a re-entry of 519 bytes (a production x86-64
  // build) uses up after 129,217 of them. The VM's NATIVE_STACK_RESERVE check
  // still ends the recursion before the stack overflows.
  const LOW_STACK_ARGS = ["--max-stack=200000"];
  const lowStack = (expression: string): string =>
    "let result = \"none\";\n" +
    "const down = () => { try { return [0].map(down)[0]; } catch (e) { if (result === \"none\") { " +
    `try { result = String(${expression}); } catch (inner) { result = inner.constructor.name + ": " + inner.message; } ` +
    "} return 0; } };\ndown();\nconsole.log(result);\n";
  const lowStackCases: Array<[string, string, readonly string[]]> = [
    ["new RegExp", `new RegExp("(".repeat(1000) + "a" + ")".repeat(1000)).test("a")`, []],
    ["ShadowRealm.prototype.evaluate", `new ShadowRealm().evaluate("[".repeat(1000) + "]".repeat(1000) + ".length")`, ["--unsafe-shadowrealm"]],
    // A chain costs the parser no stack but the passes after it recurse once
    // per link, some without a stack check of their own (the compiler's
    // closure scan of a loop body, freeing the tree).
    ["a 4,000-link member chain", `new ShadowRealm().evaluate("const o = {}; o.o = o; typeof o" + ".o".repeat(4000))`, ["--unsafe-shadowrealm"]],
    ["a 4,000-link member chain in a loop body", `new ShadowRealm().evaluate("const o = {}; o.o = o; for (const x of []) { o" + ".o".repeat(4000) + "; } 1")`, ["--unsafe-shadowrealm"]],
  ];
  for (const [desc, expression, args] of lowStackCases) {
    const res = runLoaderJson(lowStack(expression), [...LOW_STACK_ARGS, ...args], { timeout: 60000 });
    const printed = normalizeLineEndings(res.json.output);
    if (res.exitCode !== 0 || !/^SyntaxError: .*native stack.*\n$/.test(printed))
      throw new Error(`${desc} on a nearly exhausted native stack should throw a SyntaxError, got exit ${res.exitCode} ${JSON.stringify(printed)} ${JSON.stringify(res.json.error)}`);
  }

  // The same chains evaluated a few native re-entries above the bottom of
  // that recursion. Where the recursion ends inside a re-entry's frame
  // depends on the frames below the run, so the room left above the reserve
  // differs by build and platform; with a few re-entries of room the checked
  // passes can accept a chain that an unchecked one then runs off the end of
  // the stack. Whatever the room, the chain either evaluates or is the
  // native-stack SyntaxError, never a crash. One function measures the depth
  // and then descends: compiled code's native frame differs from one function
  // to another (ADR 0276 keeps the JIT on under --max-stack), so a depth
  // measured with another function can be out by more than the levels of
  // room. It measures twice, the second time as the descent runs it (compiled
  // once it is hot).
  const aboveBottom = (levels: number, expression: string): string =>
    "let maxDepth = 0;\nlet target = 0;\nlet result = \"none\";\n" +
    "const walk = (d) => { if (target === 0) { maxDepth = d; try { return [d + 1].map(walk)[0]; } catch (e) { return 0; } } " +
    "if (d >= target) { " +
    `try { result = String(${expression}); } catch (inner) { result = inner.constructor.name + ": " + inner.message; } ` +
    "return 0; } return [d + 1].map(walk)[0]; };\n" +
    "walk(1);\nwalk(1);\n" +
    `target = maxDepth - ${levels};\n` +
    "walk(1);\nconsole.log(result);\n";
  for (const [desc, expression, args] of lowStackCases.slice(2)) {
    for (const levels of [2, 4, 16]) {
      const res = runLoaderJson(aboveBottom(levels, expression), [...LOW_STACK_ARGS, ...args], { timeout: 60000 });
      const printed = normalizeLineEndings(res.json.output);
      if (res.exitCode !== 0 || !/^(object|1|SyntaxError: .*native stack.*)\n$/.test(printed))
        throw new Error(`${desc} ${levels} re-entries above a nearly exhausted native stack should evaluate or throw a SyntaxError, got exit ${res.exitCode} ${JSON.stringify(printed)} ${JSON.stringify(res.json.error)}`);
    }
  }

  // A pattern compiled on a shallow stack and matched both there and at the
  // bottom of that recursion: matching recurses once per nested lookaround,
  // and running out of stack there is the call stack's RangeError, not a
  // SyntaxError (the pattern is valid) or a plain Error (as the step and
  // backtrack limits are). The pattern consumes the "a" after its
  // lookarounds, so every match is non-empty and the shallow result is
  // distinct from no output. Each case reaches the VM through a different
  // entry point.
  const lowStackMatch = (flags: string, expression: string): string =>
    `const re = new RegExp("(?=".repeat(1000) + "a" + ")".repeat(1000) + "a", "${flags}");\n` +
    `console.log(String(${expression}));\n` +
    lowStack(expression);
  const lowStackMatchCases: Array<[string, string, string, string]> = [
    ["RegExp.prototype.test", "", `re.test("a")`, "true"],
    ["RegExp.prototype.exec", "", `re.exec("a")`, "a"],
    ["String.prototype.search", "", `"aaa".search(re)`, "0"],
    ["a global String.prototype.replace", "g", `"aaa".replace(re, "b")`, "bbb"],
    ["a global String.prototype.match", "g", `"aaa".match(re)`, "a,a,a"],
  ];
  for (const [desc, flags, expression, matched] of lowStackMatchCases) {
    const res = runLoaderJson(lowStackMatch(flags, expression), LOW_STACK_ARGS, { timeout: 60000 });
    const printed = normalizeLineEndings(res.json.output);
    if (res.exitCode !== 0 || printed !== `${matched}\nRangeError: Maximum call stack size exceeded\n`)
      throw new Error(`${desc} with nested lookarounds should match on a shallow stack and throw a RangeError on a nearly exhausted native stack, got exit ${res.exitCode} ${JSON.stringify(printed)} ${JSON.stringify(res.json.error)}`);
  }
}

// -- Object literal modifiers before spread (#2713) -----------------------------

console.log("Object literal modifiers before spread...");
{
  const rejected = [
    {
      desc: "async before object spread",
      source: "const o = { a: 1 };\nconst x = ({async ...o});\n",
      messageIncludes: "Expected property name",
      line: 2,
      column: 19,
    },
    {
      desc: "generator star before object spread",
      source: "const o = { a: 1 };\nconst x = ({*...o});\n",
      messageIncludes: "Expected property name",
      line: 2,
      column: 14,
    },
    {
      desc: "async generator before object spread",
      source: "const o = { a: 1 };\nconst x = ({async *...o});\n",
      messageIncludes: "Expected property name",
      line: 2,
      column: 20,
    },
    {
      desc: "async before second-member object spread",
      source: "const o = { b: 2 };\nconst x = ({a: 1, async ...o});\n",
      messageIncludes: "Expected property name",
      line: 2,
      column: 25,
    },
    {
      desc: "generator star before second-member object spread",
      source: "const o = { b: 2 };\nconst x = ({a: 1, *...o});\n",
      messageIncludes: "Expected property name",
      line: 2,
      column: 20,
    },
    {
      desc: "async generator before second-member object spread",
      source: "const o = { b: 2 };\nconst x = ({a: 1, async *...o});\n",
      messageIncludes: "Expected property name",
      line: 2,
      column: 26,
    },
    {
      desc: "generator star followed by line break before object spread",
      source: "const o = { a: 1 };\nconst x = ({*\n...o});\n",
      messageIncludes: "Expected property name",
      line: 3,
      column: 1,
    },
    {
      desc: "async generator star followed by line break before object spread",
      source: "const o = { a: 1 };\nconst x = ({async *\n...o});\n",
      messageIncludes: "Expected property name",
      line: 3,
      column: 1,
    },
    {
      desc: "async before rest in destructuring assignment cover grammar",
      source: "const o = { a: 1 };\nlet r;\n({async ...r} = o);\n",
      messageIncludes: "Expected property name",
      line: 3,
      column: 9,
    },
    {
      desc: "generator star before rest in destructuring assignment cover grammar",
      source: "const o = { a: 1 };\nlet r;\n({*...r} = o);\n",
      messageIncludes: "Expected property name",
      line: 3,
      column: 4,
    },
    {
      desc: "async generator before rest in destructuring assignment cover grammar",
      source: "const o = { a: 1 };\nlet r;\n({async *...r} = o);\n",
      messageIncludes: "Expected property name",
      line: 3,
      column: 10,
    },
    // Guards: neighbouring rejected forms keep their existing diagnostics.
    {
      desc: "get before object spread",
      source: "const o = { a: 1 };\nconst x = ({get ...o});\n",
      messageIncludes: "Expected property name",
      line: 2,
      column: 17,
    },
    {
      desc: "set before object spread",
      source: "const o = { a: 1 };\nconst x = ({set ...o});\n",
      messageIncludes: "Expected property name",
      line: 2,
      column: 17,
    },
    {
      desc: "static before object spread",
      source: "const o = { a: 1 };\nconst x = ({static ...o});\n",
      messageIncludes: 'Expected "}" after object properties',
      line: 2,
      column: 20,
    },
    {
      desc: "class body async before spread",
      source: "class C { async ...o }\n",
      messageIncludes: "Expected method or property name",
      line: 1,
      column: 17,
    },
    {
      desc: "class body generator star before spread",
      source: "class C { *...o }\n",
      messageIncludes: "Expected method or property name",
      line: 1,
      column: 12,
    },
    {
      desc: "class body async generator before spread",
      source: "class C { async *...o }\n",
      messageIncludes: "Expected method or property name",
      line: 1,
      column: 18,
    },
    {
      desc: "class body plain spread",
      source: "class C { ...o }\n",
      messageIncludes: "Expected method or property name",
      line: 1,
      column: 11,
    },
    {
      desc: "class body get before spread",
      source: "class C { get ...o }\n",
      messageIncludes: 'Expected property name after "get"',
      line: 1,
      column: 15,
    },
    {
      desc: "class body static before spread",
      source: "class C { static ...o }\n",
      messageIncludes: "Expected method or property name",
      line: 1,
      column: 18,
    },
  ] as const;

  for (const { desc, source, messageIncludes, line, column } of rejected)
    assertSyntaxError(source, desc, [], { messageIncludes, line, column });

  for (const flags of [[], ["--compat-asi"]])
    assertSyntaxError(
      "const async = 1;\nconst o = { a: 1 };\nconst x = ({async\n...o});\n",
      `async followed by line break before object spread${flags.length ? " (ASI)" : ""}`,
      flags,
      {
        messageIncludes: 'Expected "}" after object properties',
        line: 4,
        column: 1,
      },
    );
}

// -- Comma after rest element in binding patterns (#2714) ---------------------

console.log("Comma after rest element in binding patterns...");
{
  const ARRAY_REST_MSG = "Rest element must be the last element";
  const OBJECT_REST_MSG = "Rest property must be the last property";

  const rejected: ReadonlyArray<{
    desc: string;
    source: string;
    args?: readonly string[];
    messageIncludes: string;
    line: number;
    column: number;
  }> = [
    // Array binding patterns across every binding-pattern reader
    {
      desc: "const array binding pattern with trailing comma after rest",
      source: "const [...r,] = [1, 2];\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 8,
    },
    {
      desc: "const array binding pattern with element then rest and trailing comma",
      source: "const [a, ...r,] = [1, 2];\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 11,
    },
    {
      desc: "let array binding pattern with trailing comma after rest",
      source: "let [...r,] = [1, 2];\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 6,
    },
    {
      desc: "var array binding pattern with trailing comma after rest",
      source: "var [...r,] = [1, 2];\n",
      args: ["--compat-var"],
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 6,
    },
    {
      desc: "arrow parameter array binding pattern with trailing comma after rest",
      source: "const f = ([...r,]) => r;\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "async arrow parameter array binding pattern with trailing comma after rest",
      source: "const f = async ([...r,]) => r;\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 19,
    },
    {
      desc: "arrow parameter array binding pattern with default and trailing comma after rest",
      source: "const f = ([...r,] = []) => r;\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "rest parameter containing array binding pattern with trailing comma after rest",
      source: "const f = (...[...r,]) => r;\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 16,
    },
    {
      desc: "function parameter array binding pattern with trailing comma after rest",
      source: "function f([...r,]) { return r; }\n",
      args: ["--compat-function"],
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "object method parameter array binding pattern with trailing comma after rest",
      source: "const o = { m([...r,]) { return r; } };\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 16,
    },
    {
      desc: "setter parameter array binding pattern with trailing comma after rest",
      source: "const o = { set x([...r,]) {} };\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 20,
    },
    {
      desc: "class constructor parameter array binding pattern with trailing comma after rest",
      source: "class C { constructor([...r,]) {} }\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 24,
    },
    {
      desc: "for-of array binding pattern with trailing comma after rest",
      source: "for (const [...r,] of [[1]]) {}\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "traditional for-init array binding pattern with trailing comma after rest",
      source: "for (const [...r,] = [1]; false;) {}\n",
      args: ["--compat-traditional-for-loop"],
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "for-in array binding pattern with trailing comma after rest",
      source: "for (const [...r,] in { a: 1 }) {}\n",
      args: ["--compat-for-in-loop"],
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "for-await-of array binding pattern with trailing comma after rest",
      source: "for await (const [...r,] of [[1]]) {}\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 19,
    },
    {
      desc: "catch array binding pattern with trailing comma after rest",
      source: "try { throw [1]; } catch ([...r,]) {}\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 28,
    },
    {
      desc: "nested array binding pattern with trailing comma after rest",
      source: "const [[...r,]] = [[1]];\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 9,
    },
    {
      desc: "nested array rest inside array rest with trailing comma",
      source: "const [...[...r,]] = [[1]];\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 12,
    },
    {
      desc: "nested array binding pattern with default and trailing comma after rest",
      source: "const { a: [...r,] = [] } = {};\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "array binding pattern with element after rest reports positioned parser error",
      source: "const [...r, a] = [1, 2];\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 8,
    },
    {
      desc: "array binding pattern with elision after rest reports positioned parser error",
      source: "const [...r, ,] = [1, 2];\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 8,
    },
    {
      desc: "multiline array binding pattern with trailing comma after rest",
      source: "const [\n  ...r,\n] = [1, 2];\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 2,
      column: 3,
    },

    // Object binding patterns across every binding-pattern reader
    {
      desc: "const object binding pattern with trailing comma after rest",
      source: "const {...r,} = { a: 1 };\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 8,
    },
    {
      desc: "const object binding pattern with property then rest and trailing comma",
      source: "const { a, ...r, } = { a: 1, b: 2 };\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 12,
    },
    {
      desc: "let object binding pattern with trailing comma after rest",
      source: "let {...r,} = { a: 1 };\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 6,
    },
    {
      desc: "var object binding pattern with trailing comma after rest",
      source: "var {...r,} = { a: 1 };\n",
      args: ["--compat-var"],
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 6,
    },
    {
      desc: "arrow parameter object binding pattern with trailing comma after rest",
      source: "const f = ({...r,}) => r;\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "async arrow parameter object binding pattern with trailing comma after rest",
      source: "const f = async ({...r,}) => r;\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 19,
    },
    {
      desc: "arrow parameter object binding pattern with default and trailing comma after rest",
      source: "const f = ({...r,} = {}) => r;\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "object method parameter object binding pattern with trailing comma after rest",
      source: "const o = { m({...r,}) { return r; } };\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 16,
    },
    {
      desc: "setter parameter object binding pattern with trailing comma after rest",
      source: "const o = { set x({...r,}) {} };\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 20,
    },
    {
      desc: "class constructor parameter object binding pattern with trailing comma after rest",
      source: "class C { constructor({...r,}) {} }\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 24,
    },
    {
      desc: "for-of object binding pattern with trailing comma after rest",
      source: "for (const {...r,} of [{ a: 1 }]) {}\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "for-in object binding pattern with trailing comma after rest",
      source: "for (const {...r,} in { a: 1 }) {}\n",
      args: ["--compat-for-in-loop"],
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "for-await-of object binding pattern with trailing comma after rest",
      source: "for await (const {...r,} of [{ a: 1 }]) {}\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 19,
    },
    {
      desc: "catch object binding pattern with trailing comma after rest",
      source: "try { throw { a: 1 }; } catch ({...r,}) {}\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 33,
    },
    {
      desc: "rest parameter containing object binding pattern with trailing comma after rest",
      source: "const f = (...{...r,}) => r;\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 16,
    },
    {
      desc: "function parameter object binding pattern with trailing comma after rest",
      source: "function f({...r,}) { return r; }\n",
      args: ["--compat-function"],
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "traditional for-init object binding pattern with trailing comma after rest",
      source: "for (const {...r,} = { a: 1 }; false;) {}\n",
      args: ["--compat-traditional-for-loop"],
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "nested object binding pattern with trailing comma after rest",
      source: "const { a: { ...r, } } = { a: { x: 1 } };\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 14,
    },
    {
      desc: "object binding pattern nested inside array binding pattern with trailing comma after rest",
      source: "const [{ ...r, }] = [{ x: 1 }];\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 10,
    },
    {
      desc: "object binding pattern with property after rest reports positioned parser error",
      source: "const {...r, a} = { a: 1 };\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 8,
    },
    {
      desc: "multiline object binding pattern with trailing comma after rest",
      source: "const {\n  ...r,\n} = { a: 1 };\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 2,
      column: 3,
    },

    // Existing guards that must keep their exact messages and positions
    {
      desc: "array assignment pattern with trailing comma after rest",
      source: "let r; [...r,] = [1, 2];\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 9,
    },
    {
      desc: "object assignment pattern with trailing comma after rest",
      source: "let r; ({...r,} = { a: 1 });\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 10,
    },
    {
      desc: "arrow rest parameter with trailing comma keeps parameter-list error",
      source: "const f = (...r,) => r;\n",
      messageIncludes: 'Expected ")" after parameters',
      line: 1,
      column: 16,
    },
  ];

  for (const { desc, source, args, messageIncludes, line, column } of rejected)
    assertSyntaxError(source, desc, [...(args ?? [])], {
      messageIncludes,
      line,
      column,
    });

  // The suggestion under the error names the fix, in a binding pattern and in
  // an assignment pattern alike. A rest element with an initializer has a
  // message and a hint of its own; a rest property whose target is a pattern
  // is another mistake and keeps the general hint.
  const REST_HINT = "Suggestion: Nothing may follow a rest element or rest property: remove what comes after it";
  const TARGET_HINT = "Suggestion: Destructuring targets must be variables or properties, not expressions";
  const DEFAULT_HINT = 'Suggestion: A rest element or rest property takes what is left and has no default: remove the "= value"';
  for (const [source, hint] of [
    ["const [...r,] = [1];", REST_HINT],
    ["const [...r, a] = [1];", REST_HINT],
    ["const {...r,} = { a: 1 };", REST_HINT],
    ["let r; [...r,] = [1];", REST_HINT],
    ["let r; ({...r,} = { a: 1 });", REST_HINT],
    ["let r; [...r = 1] = [1];", DEFAULT_HINT],
    ["let r; ({...r = 1} = {});", DEFAULT_HINT],
    ["let a; ({...[a]} = { a: 1 });", TARGET_HINT],
  ] as const) {
    const shown = await $`printf '%s\n' ${source} | ${RUNNER} - 2>&1`.nothrow().quiet();
    if (shown.exitCode === 0 || !shown.text().includes(hint))
      throw new Error(`${JSON.stringify(source)} should show "${hint}", got ${shown.text()}`);
  }

  // TypeScript sources with type annotations on the pattern
  const tsRejected: ReadonlyArray<{
    desc: string;
    source: string;
    messageIncludes: string;
    line: number;
    column: number;
  }> = [
    {
      desc: "typed const array binding pattern with trailing comma after rest",
      source: "const [...r,]: number[] = [1, 2];\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 8,
    },
    {
      desc: "typed const object binding pattern with trailing comma after rest",
      source: "const {...r,}: { a: number } = { a: 1 };\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 8,
    },
    {
      desc: "typed arrow array binding pattern with trailing comma after rest",
      source: "const f = ([...r,]: number[]) => r;\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "typed arrow object binding pattern with trailing comma after rest",
      source: "const f = ({...r,}: { a: number }) => r;\n",
      messageIncludes: OBJECT_REST_MSG,
      line: 1,
      column: 13,
    },
    {
      desc: "generic arrow array binding pattern with trailing comma after rest",
      source: "const f = <T>([...r,]: T[]) => r;\n",
      messageIncludes: ARRAY_REST_MSG,
      line: 1,
      column: 16,
    },
  ];

  const tmp = mkdtemp("goccia-binding-rest-comma-");
  try {
    for (const { desc, source, messageIncludes, line, column } of tsRejected) {
      const path = join(tmp, "case.ts");
      writeFileSync(path, source);
      assertSyntaxError("", desc, [path], { messageIncludes, line, column });
    }
  } finally {
    clean(tmp);
  }
}

// -- Strict mode rejects eval and arguments as BindingIdentifiers ---------------

console.log("Strict mode rejects eval and arguments as BindingIdentifiers...");
{
  const MSG = "Unexpected eval or arguments in strict mode";
  const cases: ReadonlyArray<readonly [string, string, number, readonly string[]]> = [
    // Lexical declarations
    ["const eval = 1;\n", "const eval", 7, []],
    ["let eval;\n", "let eval", 5, []],
    ["let arguments = 1;\n", "let arguments", 5, []],
    ["const \\u0065val = 1;\n", "escaped eval lexical binding", 7, []],
    ["{ using eval = { [Symbol.dispose]() {} }; }\n", "using eval", 9, []],
    ["const f = async () => { await using arguments = { [Symbol.asyncDispose]() {} }; };\n", "await using arguments", 37, []],

    // var declarations
    ["var eval = 1;\n", "var eval", 5, ["--compat-var"]],
    ["var { arguments } = { arguments: 1 };\n", "var object pattern arguments", 7, ["--compat-var"]],

    // function declarations and expressions
    ["function eval() {}\n", "function declaration eval", 10, ["--compat-function"]],
    ["const f = function eval() {};\n", "function expression eval", 20, ["--compat-function"]],
    ["function* arguments() {}\n", "generator declaration arguments", 11, ["--compat-function"]],
    ["const f = function* arguments() {};\n", "generator expression arguments", 21, ["--compat-function"]],
    ["async function eval() {}\n", "async function declaration eval", 16, ["--compat-function"]],
    ["const f = async function eval() {};\n", "async function expression eval", 26, ["--compat-function"]],
    ["const f = async function* arguments() {};\n", "async generator expression arguments", 27, ["--compat-function"]],
    ["function f(eval) {}\n", "function declaration parameter eval", 12, ["--compat-function"]],
    ["const g = async (a, eval) => 1;\n", "async arrow second parameter eval", 21, []],
    ["export class arguments {}\n", "exported class arguments", 14, ["--source-type=module"]],
    ["export default class eval {}\n", "default-exported class eval", 22, ["--source-type=module"]],

    // Class declarations and expressions
    ["class eval {}\n", "class declaration eval", 7, []],
    ["const a = class eval {};\n", "class expression eval", 17, []],
    ["const d = (x) => x; @d class arguments {}\n", "decorated class declaration arguments", 30, []],

    // Destructuring binding patterns
    ["const [eval] = [1];\n", "array pattern eval", 8, []],
    ["const [a, eval = 2] = [1];\n", "array pattern default eval", 11, []],
    ["const [...eval] = [1];\n", "array rest pattern eval", 11, []],
    ["const [...arguments] = [1];\n", "array rest pattern arguments", 11, []],
    ["const [[...eval]] = [[1]];\n", "nested array rest pattern eval", 12, []],
    ["const { eval } = { eval: 1 };\n", "object shorthand pattern eval", 9, []],
    ["const { a: eval } = { a: 1 };\n", "object renamed pattern eval", 12, []],
    ["const { ...eval } = { a: 1 };\n", "object rest pattern eval", 12, []],
    ["const { a: [...eval] } = { a: [1] };\n", "nested object array rest pattern eval", 16, []],

    // Loop heads
    ["for (const eval of [1]) {}\n", "for-of const eval", 12, []],
    ["for (const [...eval] of [[1]]) {}\n", "for-of destructuring rest eval", 16, []],
    ["for (using eval of []) {}\n", "for-of using eval", 12, []],
    ["const f = async () => { for (await using arguments of []) {} };\n", "for-of await using arguments", 42, []],
    ["const f = async () => { for await (const eval of []) {} };\n", "for-await-of const eval", 42, []],
    ["for (const eval in { a: 1 }) {}\n", "for-in const eval", 12, ["--compat-for-in-loop"]],
    ["for (let arguments = 0; arguments < 1; arguments++) {}\n", "for(;;) let arguments", 10, ["--compat-traditional-for-loop"]],
    ["for (var x = 0, eval = 1; x < 1; x++) {}\n", "for(;;) var eval", 17, ["--compat-var", "--compat-traditional-for-loop"]],

    // catch parameters
    ["try { throw 1; } catch (eval) {}\n", "catch identifier eval", 25, []],
    ["try { throw [1]; } catch ([...eval]) {}\n", "catch array rest eval", 31, []],
    ["try {} catch ({ a: arguments }) {}\n", "catch object renamed arguments", 20, []],
    ["try {} catch (e is const eval) {}\n", "catch match pattern eval", 26, []],

    // Arrow, method, constructor, and setter parameters
    ["const f = eval => 1;\n", "bare arrow param eval", 11, []],
    ["const f = async arguments => 1;\n", "async bare arrow param arguments", 17, []],
    ["const f = (eval) => 1;\n", "parenthesized arrow param eval", 12, []],
    ["const f = (a, eval) => 1;\n", "second arrow param eval", 15, []],
    ["const f = (eval = 1) => 1;\n", "default arrow param eval", 12, []],
    ["const f = (...eval) => 1;\n", "rest arrow param eval", 15, []],
    ["const f = async (...eval) => 1;\n", "async rest arrow param eval", 21, []],
    ["const f = ([eval]) => 1;\n", "arrow array pattern param eval", 13, []],
    ["const f = ([...eval]) => 1;\n", "arrow array rest pattern param eval", 16, []],
    ["const f = (...[arguments]) => 1;\n", "arrow rest pattern param arguments", 16, []],
    ["const f = ({ eval }) => 1;\n", "arrow object shorthand param eval", 14, []],
    ["const f = ({ a: eval }) => 1;\n", "arrow object renamed param eval", 17, []],
    ["const f = ({ ...eval }) => 1;\n", "arrow object rest param eval", 17, []],
    ["class C { constructor(eval) {} }\n", "class constructor param eval", 23, []],
    ["class C { m(...eval) {} }\n", "class method rest param eval", 16, []],
    ["const o = { m([...arguments]) {} };\n", "object method pattern param arguments", 19, []],
    ["const o = { *m(eval) {} };\n", "object generator method param eval", 16, []],
    ["const o = { async m(arguments) {} };\n", "object async method param arguments", 21, []],
    ["const o = { set x(eval) {} };\n", "object setter param eval", 19, []],

    // Import bindings
    ['import eval from "./dep.mjs";\n', "default import eval", 8, ["--source-type=module"]],
    ['import * as eval from "./dep.mjs";\n', "namespace import eval", 13, ["--source-type=module"]],
    ['import { eval } from "./dep.mjs";\n', "shorthand named import eval", 10, ["--source-type=module"]],
    ['import { v as arguments } from "./dep.mjs";\n', "renamed import arguments", 15, ["--source-type=module"]],
    ['import defer * as eval from "./dep.mjs";\n', "deferred namespace import eval", 19, ["--source-type=module"]],
    ['import source arguments from "./dep.mjs";\n', "source phase import arguments", 15, ["--source-type=module"]],
    ['import eval from "./dep.mjs";\n', "script import eval under compat-non-strict-mode", 8, ["--compat-non-strict-mode", "--source-type=script"]],

    // Enum and pattern matching
    ["enum eval { A = 1 }\n", "enum declaration eval", 6, []],
    ["const r = match (1) { const eval: eval; };\n", "match binding pattern eval", 29, []],
    ["const r = match (1) { 1 as arguments: arguments; };\n", "match as pattern arguments", 28, []],

    // Strict contexts inside --compat-non-strict-mode: "use strict", class, module
    ['"use strict"; const eval = 1;\n', "use strict top-level const eval", 21, ["--compat-non-strict-mode"]],
    ['function eval() { "use strict"; }\n', "use strict function declaration name eval", 10, ["--compat-non-strict-mode", "--compat-function"]],
    ['const f = function eval() { "use strict"; };\n', "use strict function expression name eval", 20, ["--compat-non-strict-mode", "--compat-function"]],
    ['const f = async function eval() { "use strict"; };\n', "use strict async function expression name eval", 26, ["--compat-non-strict-mode", "--compat-function"]],
    ['const f = function* arguments() { "use strict"; };\n', "use strict generator expression name arguments", 21, ["--compat-non-strict-mode", "--compat-function"]],
    ['function f(a, eval) { "use strict"; }\n', "use strict function parameter eval", 15, ["--compat-non-strict-mode", "--compat-function"]],
    ['const f = (a, eval) => { "use strict"; };\n', "use strict parenthesized arrow param eval", 15, ["--compat-non-strict-mode"]],
    ['const f = eval => { "use strict"; };\n', "use strict bare arrow param eval", 11, ["--compat-non-strict-mode"]],
    ['const f = async arguments => { "use strict"; };\n', "use strict async bare arrow param arguments", 17, ["--compat-non-strict-mode"]],
    ['const o = { m(eval) { "use strict"; } };\n', "use strict object method param eval", 15, ["--compat-non-strict-mode"]],
    ['const o = { set x(arguments) { "use strict"; } };\n', "use strict object setter param arguments", 19, ["--compat-non-strict-mode"]],
    ["class eval {}\n", "class declaration eval under compat-non-strict-mode", 7, ["--compat-non-strict-mode"]],
    ["var a = class arguments {};\n", "class expression arguments under compat-non-strict-mode", 15, ["--compat-non-strict-mode", "--compat-var"]],
    ["class C { m(eval) {} }\n", "class method param eval under compat-non-strict-mode", 13, ["--compat-non-strict-mode"]],
    ["class C { static { let eval = 1; } }\n", "class static block let eval under compat-non-strict-mode", 24, ["--compat-non-strict-mode"]],
    ["class C extends ((eval) => 1) {}\n", "class extends arrow param eval under compat-non-strict-mode", 19, ["--compat-non-strict-mode"]],
    ["const eval = 1;\n", "explicit module const eval under compat-non-strict-mode", 7, ["--compat-non-strict-mode", "--source-type=module"]],
    ["const eval = 1; export {};\n", "detected module const eval under compat-non-strict-mode", 7, ["--compat-non-strict-mode"]],
  ];
  for (const [source, desc, column, args] of cases) {
    assertSyntaxError(source, desc, [...args], {
      messageIncludes: MSG,
      line: 1,
      column,
    });
  }

  // In a .ts file: a generic arrow (where <T> is type syntax, not JSX), and an overload signature, whose parameter
  // names are checked like its implementation's (as `function g(implements: number): void;` is, and as tsc does).
  const tsRejected: { desc: string; source: string; flags: string[]; column: number }[] = [
    { desc: "generic arrow eval param", source: "const f = <T>(eval: T) => eval;\n", flags: [], column: 15 },
    {
      desc: "overload signature eval param",
      source: "function g(eval: number): void;\nfunction g(x) { return x; }\n",
      flags: ["--compat-function"],
      column: 12,
    },
  ];
  const tsDir = mkdtemp("goccia-ts-eval-param-");
  try {
    for (const { desc, source, flags, column } of tsRejected) {
      const tsFile = join(tsDir, "case.ts");
      writeFileSync(tsFile, source);
      assertSyntaxError("", desc, [...flags, tsFile], { messageIncludes: MSG, line: 1, column });
    }
  } finally {
    clean(tsDir);
  }
}

// -- A lexical binding named let, written with an escape (#3068) -----------------

console.log("A lexical binding named let, written with an escape...");
{
  // ES2026 §14.3.1.1 and §14.7.5.1: a let or const declaration, as a statement
  // or in a for head, may not bind the name "let". The ES2027 draft says the
  // same of a using and an await using declaration (§14.3.1.1, §14.7.5.1), and
  // TC39 Pattern Matching §30.1.1 of a let or const binding in a match pattern. A
  // bound name is the binding's StringValue (ES2026 §13.1.2), in which an escape
  // is resolved, so the name written with one is the same name. Non-strict
  // code, where `let` may name a variable, reports this rule; strict code
  // reports the name as the reserved word it is there. Either error is at the
  // binding. What the name may still be in non-strict code is in
  // tests/language/non-strict-mode/escaped-let/.
  const lexicalName = "let is disallowed as a lexically bound name";
  const reservedWord = "Unexpected strict mode reserved word 'let'";
  const loops = ["--compat-for-in-loop", "--compat-traditional-for-loop"];
  const nonStrict = ["--compat-non-strict-mode", ...loops];
  // `let` with an escape in each letter, and with the braced form of one.
  const spellings = ["\\u006cet", "l\\u0065t", "le\\u0074", "l\\u{65}t"];
  const oneSpelling = spellings[1];
  const nonStrictAlone = ["--compat-non-strict-mode"];
  const assertNamedLet = (
    desc: string, template: string, name: string, flags: readonly string[], message: string,
  ) => {
    const { source, line, column } = placeName(template, name);
    assertSyntaxError(source, `${desc}, written ${name}`, [...flags], { message, line, column });
  };

  // One form for each place the parser takes a lexical binding's name.
  const sites = [
    { desc: "a let declaration", template: "let @ = 1;\n" },
    { desc: "a const declaration", template: "const @ = 1;\n" },
    { desc: "a name in a let pattern", template: "let [@] = [1];\n" },
    { desc: "a using declaration", template: "{ using @ = null; }\n" },
    { desc: "a let binding in a for-of head", template: "for (let @ of [1]) {}\n" },
    { desc: "a name in a const pattern in a for-of head", template: "for (const [@] of [[1]]) {}\n" },
    { desc: "a using binding in a for-of head", template: "for (using @ of [null]) {}\n" },
    {
      desc: "an await using binding in a for-of head",
      template: inAsyncBody("for (await using @ of [null]) {}"),
    },
    // The first binding of a for(;;) head is read by the check that looks for
    // `in` or `of` after it. The loop's own reading takes the later declarators.
    { desc: "the first binding of a for(;;) head", template: "for (let @ = 0; false; ) {}\n" },
    { desc: "a name in the first pattern of a for(;;) head", template: "for (const [@] = [1]; false; ) {}\n" },
    { desc: "the second declarator of a for-init", template: "for (let a = 0, @ = 1; false; ) {}\n" },
    {
      desc: "a name in the pattern of a for-init's second declarator",
      template: "for (const a = 0, [@] = [1]; false; ) {}\n",
    },
    { desc: "a let binding in a match pattern", template: "const x = 1;\nif (x is let @) {}\n" },
    { desc: "a binding after as in a match pattern", template: "const x = 1;\nif (x is 1 as @) {}\n" },
  ];

  // The other forms a binding takes.
  const forms = [
    // Declarations.
    { desc: "a let declaration with no initializer", template: "let @;\n" },
    { desc: "the second declarator of a let declaration", template: "let a = 1, @ = 2;\n" },
    { desc: "the second declarator of a const declaration", template: "const a = 1, @ = 2;\n" },
    { desc: "a let binding on the line after let", template: "let\n@ = 1;\n" },
    { desc: "a const binding on the line after const", template: "const\n  @ = 1;\n" },
    { desc: "a const declaration in an arrow function", template: "const f = () => { const @ = 1; };\n" },
    // Every kind of element a binding pattern has.
    { desc: "a name in a const array pattern", template: "const [@] = [1];\n" },
    { desc: "a renamed property", template: "const { a: @ } = { a: 1 };\n" },
    { desc: "a shorthand property", template: "const { @ } = { let: 1 };\n" },
    { desc: "an array element with a default", template: "let [@ = 2] = [];\n" },
    { desc: "a renamed property with a default", template: "const { a: @ = 2 } = {};\n" },
    { desc: "a shorthand property with a default", template: "let { @ = 2 } = {};\n" },
    { desc: "an array rest element", template: "const [...@] = [1];\n" },
    { desc: "an object rest property", template: "let { ...@ } = { a: 1 };\n" },
    { desc: "a name in a nested array pattern", template: "const [[@]] = [[1]];\n" },
    { desc: "a name in a nested object pattern", template: "let { a: { b: @ } } = { a: { b: 1 } };\n" },
    { desc: "a name in an array pattern in an object pattern", template: "const { a: [@] } = { a: [1] };\n" },
    { desc: "a name in an object pattern in an array pattern", template: "let [{ a: @ }] = [{ a: 1 }];\n" },
    { desc: "a property with a computed key", template: 'let { ["a"]: @ } = { a: 1 };\n' },
    { desc: "a name in the pattern of a second declarator", template: "let a = 1, [@] = [2];\n" },
    // Loop heads.
    { desc: "a const binding in a for-of head", template: "for (const @ of [1]) {}\n" },
    { desc: "a let binding in a for-in head", template: "for (let @ in { k: 1 }) {}\n" },
    { desc: "a const binding in a for-in head", template: "for (const @ in { k: 1 }) {}\n" },
    { desc: "a name in a let pattern in a for-of head", template: "for (let { a: @ } of [{ a: 1 }]) {}\n" },
    { desc: "a name in a const pattern in a for-in head", template: "for (const [@] in { k: 1 }) {}\n" },
    { desc: "a binding before a pattern filter", template: "for (const @ is 1 of [1]) {}\n" },
    { desc: "a const binding in a for-init", template: "for (const @ = 0; false; ) {}\n" },
    { desc: "a name in a let pattern in a for-init", template: "for (let { a: @ } = { a: 1 }; false; ) {}\n" },
    { desc: "a using binding in a for-init", template: "for (using @ = null; false; ) {}\n" },
    { desc: "a const binding in a for await head", template: inAsyncBody("for await (const @ of [1]) {}") },
    {
      desc: "a name in a let pattern in a for await head",
      template: inAsyncBody("for await (let [@] of [[1]]) {}"),
    },
    { desc: "a using binding in a for await head", template: inAsyncBody("for await (using @ of [null]) {}") },
    {
      desc: "an await using binding in a for await head",
      template: inAsyncBody("for await (await using @ of [null]) {}"),
    },
    {
      desc: "an await using binding in a for-init",
      template: inAsyncBody("for (await using @ = null; false; ) {}"),
    },
    // using and await using declarations.
    { desc: "the second declarator of a using declaration", template: "{ using a = null, @ = null; }\n" },
    { desc: "an await using declaration", template: inAsyncBody("await using @ = null;") },
    {
      desc: "the second declarator of an await using declaration",
      template: inAsyncBody("await using a = null, @ = null;"),
    },
    // Match patterns.
    { desc: "a const binding in a match pattern", template: "const x = 1;\nif (x is const @) {}\n" },
    { desc: "a let binding after as in a match pattern", template: "const x = 1;\nif (x is 1 as let @) {}\n" },
    { desc: "a const binding after as in a match pattern", template: "const x = 1;\nif (x is 1 as const @) {}\n" },
    {
      desc: "a let binding in an object match pattern",
      template: "const x = { a: 1 };\nif (x is { a: let @ }) {}\n",
    },
    { desc: "a const binding in an array match pattern", template: "const x = [1];\nif (x is [const @]) {}\n" },
    { desc: "a let binding in a match clause", template: "const r = match (1) { let @: 1; default: 2; };\n" },
    {
      desc: "a const binding in a for-of head's pattern filter",
      template: "for (const item is { id: const @ } of [{ id: 1 }]) {}\n",
    },
  ];

  for (const { desc, template } of [...sites, ...forms])
    assertNamedLet(desc, template, oneSpelling, nonStrict, lexicalName);

  // How the escape is written decides nothing: the lexer resolves it before
  // the parser takes the name. One site is run with each other spelling.
  for (const name of spellings.filter((spelling) => spelling !== oneSpelling))
    assertNamedLet("a let declaration", "let @ = 1;\n", name, nonStrict, lexicalName);

  // Guards: strict code reports the reserved word at the binding, with one
  // check for each kind of site. They pass on a build without the change.
  const strictGuards = [
    { desc: "a let declaration", template: "let @ = 1;\n" },
    { desc: "a name in a const pattern", template: "const [@] = [1];\n" },
    { desc: "a using declaration", template: "{ using @ = null; }\n" },
    { desc: "a const binding in a for-of head", template: "for (const @ of [1]) {}\n" },
    { desc: "a let binding in a for-init", template: "for (let @ = 0; false; ) {}\n" },
    { desc: "a let binding in a match pattern", template: "const x = 1;\nif (x is let @) {}\n" },
    { desc: "a binding after as in a match pattern", template: "const x = 1;\nif (x is 1 as @) {}\n" },
  ];
  for (const { desc, template } of strictGuards)
    assertNamedLet(`${desc} in strict code`, template, oneSpelling, loops, reservedWord);

  // The loop options do not decide it, nor ASI, and warning recovery does not
  // skip the loop: a for-in head with for-in loops off and a for(;;) head with
  // that loop off are reported at their binding too. These are the rows a
  // profile could decide; one declaration is run with non-strict mode alone.
  assertNamedLet("a let declaration (non-strict mode alone)", "let @ = 1;\n", oneSpelling, nonStrictAlone,
    lexicalName);
  const otherProfiles = [
    { name: "non-strict mode alone", flags: nonStrictAlone },
    { name: "non-strict mode and ASI", flags: ["--compat-non-strict-mode", "--compat-asi"] },
    {
      name: "non-strict mode and warning recovery",
      flags: ["--compat-non-strict-mode", "--warning-unsupported-features"],
    },
  ];
  const withoutLoopOptions = [
    { desc: "a let binding on the line after let", template: "let\n@ = 1;\n" },
    { desc: "a const binding in a for-in head", template: "for (const @ in { k: 1 }) {}\n" },
    { desc: "a name in a let pattern in a for-in head", template: "for (let [@] in { k: 1 }) {}\n" },
    { desc: "the first binding of a for(;;) head", template: "for (let @ = 0; false; ) {}\n" },
  ];
  for (const { name, flags } of otherProfiles)
    for (const { desc, template } of withoutLoopOptions)
      assertNamedLet(`${desc} (${name})`, template, oneSpelling, flags, lexicalName);

  // A using declaration is no for-in head's, which strict code reports first.
  // Non-strict code reports the name, where it stands before that `in`.
  for (const template of ["for (using @ in { k: 1 }) {}\n", inAsyncBody("for (await using @ in { k: 1 }) {}")])
    assertNamedLet("a using binding in a for-in head", template, oneSpelling, nonStrict, lexicalName);

  // Code that is strict inside a non-strict program reports the reserved word
  // (guards as well).
  const strictInside = [
    {
      desc: "a let declaration after a use strict directive",
      template: '"use strict";\nlet @ = 1;\n',
      flags: ["--compat-non-strict-mode"],
    },
    {
      desc: "a let declaration in a function with a use strict directive",
      template: 'function f() { "use strict"; let @ = 1; }\n',
      flags: ["--compat-non-strict-mode", "--compat-function"],
    },
    {
      desc: "a const pattern in a class body",
      template: "class C { m() { const [@] = [1]; } }\n",
      flags: ["--compat-non-strict-mode"],
    },
    {
      desc: "a for-of head in module code",
      template: "for (const @ of [1]) {}\n",
      flags: ["--compat-non-strict-mode", "--source-type=module"],
    },
  ];
  for (const { desc, template, flags } of strictInside)
    assertNamedLet(desc, template, oneSpelling, flags, reservedWord);

  // A source with no --source-type is read as a non-strict Script first, and
  // as strict code once it is found to be a module, so the name is held until
  // the goal is known. A module reports the reserved word, as it does with
  // --source-type=module (guards as well).
  const detectedModules = [
    { desc: "a let declaration before an export", template: "let @ = 1;\nexport {};\n" },
    { desc: "a let declaration after an export", template: "export {};\nlet @ = 1;\n" },
    { desc: "an exported const declaration", template: "export const @ = 1;\n" },
    {
      desc: "a let binding in a match pattern before an export",
      template: "const x = 1;\nif (x is let @) {}\nexport {};\n",
    },
    { desc: "a let declaration before a top-level await", template: "let @ = 1;\nawait 0;\n" },
  ];
  for (const { desc, template } of detectedModules)
    assertNamedLet(`${desc}, in a detected module`, template, oneSpelling, nonStrictAlone, reservedWord);

  // With --source-type=script there is no goal to wait for, so nothing is
  // held: the name is reported where it is met.
  assertNamedLet("a let declaration in an explicit Script", "let @ = 1;\n", oneSpelling,
    [...nonStrictAlone, "--source-type=script"], lexicalName);

  // Held is not skipped. A Script that stops on a later error reports the
  // name, which it met first, and of two held errors the one that comes first.
  for (const { desc, template } of [
    { desc: "a let declaration before a syntax error", template: "let @ = 1;\nif (\n" },
    { desc: "a let declaration before import.meta in a Script", template: "let @ = 1;\nimport.meta;\n" },
  ])
    assertNamedLet(desc, template, oneSpelling, nonStrictAlone, lexicalName);
  // Guards: what stood before the name was checked still stands. import.meta
  // before the name is the first error of a Script, and a source already read
  // as a module keeps the error its first reading stops on.
  assertSyntaxError(`import.meta;\nlet ${oneSpelling} = 1;\n`, "import.meta before a let declaration named let",
    nonStrictAlone, { message: "import.meta is only allowed in module code", line: 1, column: 1 });
  for (const { desc, source } of [
    { desc: "an export, the name, then a syntax error", source: `export {};\nlet ${oneSpelling} = 1;\nif (\n` },
    { desc: "the name, a top-level await, then a syntax error", source: `let ${oneSpelling} = 1;\nawait 0;\nif (\n` },
    {
      desc: "the name, a top-level for await, then a syntax error",
      source: `let ${oneSpelling} = 1;\nfor await (const x of []) {}\nif (\n`,
    },
  ])
    assertSyntaxError(source, desc, nonStrictAlone, { message: "Expected expression", line: 4, column: 1 });

  // The same from a .js file and a .ts file (the checks above read standard
  // input), and in a .ts file with a type annotation after the name.
  const dir = mkdtemp("goccia-lexical-let-");
  try {
    for (const template of ["let @ = 1;\n", "for (const [@] of [[1]]) {}\n"]) {
      const { source, line, column } = placeName(template, oneSpelling);
      for (const { where, stdin, args } of sourceInputs(dir, source).filter((input) => input.where !== "stdin"))
        assertSyntaxError(stdin, `${JSON.stringify(source)} from ${where}`, [...nonStrict, ...args],
          { message: lexicalName, line, column });
    }
    const annotated = [
      { desc: "an annotated let declaration", template: "let @: number = 1;\n" },
      { desc: "an annotated const pattern", template: "const [@]: number[] = [1];\n" },
      { desc: "an annotated using declaration", template: "{ using @: null = null; }\n" },
      { desc: "a for-of head over an asserted array", template: "for (const @ of [1] as number[]) {}\n" },
      { desc: "an annotated for-init", template: "for (let @: number = 0; false; ) {}\n" },
    ];
    const tsFile = join(dir, "annotated.ts");
    for (const { desc, template } of annotated) {
      const { source, line, column } = placeName(template, oneSpelling);
      writeFileSync(tsFile, source);
      assertSyntaxError("", `${desc} in a .ts file`, [...nonStrict, tsFile],
        { message: lexicalName, line, column });
    }
  } finally {
    clean(dir);
  }
}

// -- Reject async / * before getters, setters, and non-method members (#2723) ---

console.log("Modifier before getter, setter, or non-method member...");
{
  const METHOD_PAREN_MSG = 'Expected "(" after a method name';
  const METHOD_PAREN_HINT = "Suggestion: Add '(' to start the method parameter list";

  const rejected: ReadonlyArray<{
    desc: string;
    source: string;
    args?: readonly string[];
    messageIncludes: string;
    line: number;
    column: number;
  }> = [
    // Issue #2723 forms: object literals
    {
      desc: "object literal async before identifier getter",
      source: "const a = { async get x() { return 1; } };\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 23,
    },
    {
      desc: "object literal async before identifier setter",
      source: "const b = { async set x(v) {} };\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 23,
    },
    {
      desc: "object literal async before computed getter",
      source: "const c = { async get [Symbol.iterator]() { return 1; } };\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 23,
    },
    {
      desc: "object literal async before string getter",
      source: 'const d = { async get "x"() { return 1; } };\n',
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 23,
    },
    {
      desc: "object literal async before numeric getter",
      source: "const e = { async get 1() { return 1; } };\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 23,
    },
    // Issue #2723 forms: class bodies
    {
      desc: "class async before getter",
      source: "class A { async get x() { return 1; } }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 21,
    },
    {
      desc: "class async before setter",
      source: "class B { async set x(v) {} }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 21,
    },
    {
      desc: "class static async before getter",
      source: "class C { static async get x() { return 1; } }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 28,
    },
    {
      desc: "class async before private getter",
      source: "class D { async get #x() { return 1; } }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 21,
    },
    {
      desc: "class generator star before getter",
      source: "class E { *get x() { return 1; } }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 16,
    },
    {
      desc: "class static generator star before setter",
      source: "class F { static *set x(v) {} }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 23,
    },
    {
      desc: "class async generator before getter",
      source: "class G { async *get x() { return 1; } }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 22,
    },
    // Additional object-literal and class-body combinations
    {
      desc: "object literal async before getter named get",
      source: "const o = { async get get() { return 1; } };\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 23,
    },
    {
      desc: "object literal async get followed by method on next line",
      source: "const o = { async get\n  y() { return 2; } };\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 2,
      column: 3,
    },
    {
      desc: "class expression async before getter",
      source: "const C = class { async get x() { return 1; } };\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 29,
    },
    {
      desc: "class expression static async generator before computed setter",
      source: 'const k = "k"; const C = class { static async *set [k](v) {} };\n',
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 52,
    },
    {
      desc: "class static async before private setter",
      source: "class C { static async set #x(v) {} }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 28,
    },
    {
      desc: "class generator star before string getter",
      source: 'class C { *get "x"() { return 1; } }\n',
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 16,
    },
    {
      desc: "class async generator before numeric setter",
      source: "class C { async *set 1(v) {} }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 22,
    },
    {
      desc: "class generator star before private getter",
      source: "class C { *get #x() { return 1; } }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 16,
    },
    {
      desc: "class async generator before private getter",
      source: "class C { async *get #x() { return 1; } }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 22,
    },
    {
      desc: "class async before private method name followed by second identifier",
      source: "class C { async #get x() { return 1; } }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 22,
    },
    {
      desc: "class generator star across line break before getter",
      source: "class C {\n  *\n  get x() { return 1; }\n}\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 3,
      column: 7,
    },
    {
      desc: "class static generator star across line break before setter",
      source: "class C {\n  static *\n  set x(v) {}\n}\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 3,
      column: 7,
    },
    {
      desc: "class async get followed by method on next line",
      source: "class C {\n  async get\n  y() { return 2; }\n}\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 3,
      column: 3,
    },
    {
      desc: "class async get followed by method on next line under ASI",
      source: "class C {\n  async get\n  y() { return 2; }\n}\n",
      args: ["--compat-asi"],
      messageIncludes: METHOD_PAREN_MSG,
      line: 3,
      column: 3,
    },
    {
      desc: "class async get followed by generator method on next line under ASI",
      source: "class C {\n  async get\n  *x() {}\n}\n",
      args: ["--compat-asi"],
      messageIncludes: METHOD_PAREN_MSG,
      line: 3,
      column: 3,
    },
    {
      desc: "class async before field initializer",
      source: "class C { async get = 1; }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 21,
    },
    {
      desc: "class async before field declaration",
      source: "class C { async get; }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 20,
    },
    {
      desc: "class async before bare member name at closing brace",
      source: "class C { async get }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 21,
    },
    {
      desc: "class generator star before field initializer",
      source: "class C { *x = 1; }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 14,
    },
    {
      desc: "class async generator before field declaration",
      source: "class C { async *x; }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 19,
    },
    {
      desc: "class async before identifier followed by method on next line under ASI",
      source: "class C {\n  async x\n  y() {}\n}\n",
      args: ["--compat-asi"],
      messageIncludes: METHOD_PAREN_MSG,
      line: 3,
      column: 3,
    },

    // Existing rejected guards that must keep their messages and positions
    {
      desc: "object literal generator star before getter",
      source: "({ *get x() {} });\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 9,
    },
    {
      desc: "object literal async generator before getter",
      source: "({ async *get x() {} });\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 15,
    },
    {
      desc: "object literal star after get",
      source: "({ get *x() {} });\n",
      messageIncludes: "Accessor methods cannot be generator methods",
      line: 1,
      column: 8,
    },
    {
      desc: "class star after get",
      source: "class C { get *x() {} }\n",
      messageIncludes: 'Expected property name after "get"',
      line: 1,
      column: 15,
    },
    {
      desc: "class field named async without semicolon before getter in default mode",
      source: "class C {\n  async\n  get x() { return 1; }\n}\n",
      messageIncludes: 'Expected "(" for method, "=" for property assignment, or ";" for property declaration',
      line: 3,
      column: 3,
    },
    // a class method whose type parameter list is not followed by "(" reports the same message
    {
      desc: "class method type parameters followed by a name",
      source: "class C { m<T> x }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 16,
    },
  ];

  for (const { desc, source, args, messageIncludes, line, column } of rejected)
    assertSyntaxError(source, desc, [...(args ?? [])], {
      messageIncludes,
      line,
      column,
    });

  for (const source of [
    "const a = { async get x() { return 1; } };",
    "({ *get x() {} });",
    "class A { async get x() { return 1; } }",
    "class E { *get x() { return 1; } }",
  ]) {
    const shown = await $`printf '%s\n' ${source} | ${RUNNER} - 2>&1`.nothrow().quiet();
    if (shown.exitCode === 0 || !shown.text().includes(METHOD_PAREN_HINT))
      throw new Error(`${JSON.stringify(source)} should show "${METHOD_PAREN_HINT}", got ${shown.text()}`);
  }

  // TypeScript sources with modifiers, decorators, and annotations
  const tsRejected: ReadonlyArray<{
    desc: string;
    source: string;
    messageIncludes: string;
    line: number;
    column: number;
  }> = [
    {
      desc: "typed class public async before getter",
      source: "class C { public async get x(): Promise<number> { return 1; } }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 28,
    },
    {
      desc: "typed class private generator star before setter",
      source: "class C { private *set x(v: number) {} }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 24,
    },
    {
      desc: "decorated class async before getter",
      source: "const dec = (v: unknown) => v; class C { @dec async get x() { return 1; } }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 57,
    },
    {
      desc: "abstract class abstract async before getter",
      source: "abstract class C { abstract async get x(): Promise<number>; }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 39,
    },
    {
      desc: "typed class async before typed field",
      source: "class C { async get: number = 1; }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 20,
    },
    {
      desc: "typed class generator star before typed field",
      source: "class C { *get: number = 1; }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 15,
    },
    {
      desc: "typed class async before optional typed field",
      source: "class C { async get?: number; }\n",
      messageIncludes: METHOD_PAREN_MSG,
      line: 1,
      column: 20,
    },
  ];

  const tmp = mkdtemp("goccia-modifier-accessor-");
  try {
    for (const { desc, source, messageIncludes, line, column } of tsRejected) {
      const path = join(tmp, "case.ts");
      writeFileSync(path, source);
      assertSyntaxError("", desc, [path], { messageIncludes, line, column });
    }
  } finally {
    clean(tmp);
  }
}

// -- Class expression reserved-word names match declaration diagnostics ----------

console.log("Class expression reserved-word names...");
{
  const cases: ReadonlyArray<readonly [string, string, string, number, readonly string[]]> = [
    // the declaration's diagnostics, which each expression case below matches
    [
      "class static {}\n",
      "class declaration named static",
      "Strict mode code must not bind reserved word 'static'",
      7,
      [],
    ],
    [
      "class enum {}\n",
      "class declaration named enum",
      "Expected class name",
      7,
      [],
    ],
    [
      "const C = class static {};\n",
      "class expression named static",
      "Strict mode code must not bind reserved word 'static'",
      17,
      [],
    ],
    [
      "const C = class static {};\n",
      "class expression named static under compat-non-strict-mode",
      "Strict mode code must not bind reserved word 'static'",
      17,
      ["--compat-non-strict-mode"],
    ],
    [
      "export default class static {}\n",
      "default-exported class named static",
      "Strict mode code must not bind reserved word 'static'",
      22,
      ["--source-type=module"],
    ],
    [
      "const C = class enum {};\n",
      "class expression named enum",
      "Expected class name",
      17,
      [],
    ],
    [
      "const C = class if {};\n",
      "class expression named if",
      "Expected class name",
      17,
      [],
    ],
    [
      "const C = class let {};\n",
      "class expression named let",
      "Expected class name",
      17,
      [],
    ],
    [
      "const C = class let {};\n",
      "class expression named let under compat-non-strict-mode",
      "Expected class name",
      17,
      ["--compat-non-strict-mode"],
    ],
    [
      "export default class enum {}\n",
      "default-exported class named enum",
      "Expected class name",
      22,
      ["--source-type=module"],
    ],
    [
      "const C = class await {};\n",
      "class expression named await in module",
      "Module code must not use await as an identifier",
      17,
      ["--source-type=module"],
    ],
    [
      "const C = class \\u0065xtends Object {};\n",
      "class expression named escaped extends",
      "Keyword must not contain escaped characters",
      17,
      [],
    ],
    [
      "const C = class;\n",
      "class expression missing body after semicolon",
      'Expected "{" before class body',
      16,
      [],
    ],
    // `implements` is the class name unless an identifier token, `as`, `from` or `static` follows it (an
    // `implements` clause on an anonymous class expression)
    [
      "class implements {}\n",
      "class declaration named implements",
      "Strict mode code must not bind reserved word 'implements'",
      7,
      [],
    ],
    [
      "const C = class implements {};\n",
      "class expression named implements",
      "Strict mode code must not bind reserved word 'implements'",
      17,
      [],
    ],
    [
      "const C = class implements {};\n",
      "class expression named implements under compat-non-strict-mode",
      "Strict mode code must not bind reserved word 'implements'",
      17,
      ["--compat-non-strict-mode"],
    ],
    [
      "export default class implements {}\n",
      "default-exported class named implements",
      "Strict mode code must not bind reserved word 'implements'",
      22,
      ["--source-type=module"],
    ],
    [
      "class B {} class implements extends B {}\n",
      "class declaration named implements with extends",
      "Strict mode code must not bind reserved word 'implements'",
      18,
      [],
    ],
    [
      "class B {} const C = class implements extends B {};\n",
      "class expression named implements with extends",
      "Strict mode code must not bind reserved word 'implements'",
      28,
      [],
    ],
    [
      "class B {} export default class implements extends B {}\n",
      "default-exported class named implements with extends",
      "Strict mode code must not bind reserved word 'implements'",
      33,
      ["--source-type=module"],
    ],
    [
      "class implements I {}\n",
      "class declaration with implements and no name",
      "Strict mode code must not bind reserved word 'implements'",
      7,
      [],
    ],
    [
      "const C = class implements<T> {};\n",
      "class expression named implements with type parameters",
      "Strict mode code must not bind reserved word 'implements'",
      17,
      [],
    ],
    [
      "const C = class \\u0069mplements I {};\n",
      "class expression with escaped implements",
      "Strict mode code must not bind reserved word 'implements'",
      17,
      [],
    ],
    [
      "const C = class implements void {};\n",
      "class expression named implements before a reserved word",
      "Strict mode code must not bind reserved word 'implements'",
      17,
      [],
    ],
    [
      "(class implements / {});\n",
      "class expression named implements before a division sign",
      "Strict mode code must not bind reserved word 'implements'",
      8,
      [],
    ],
  ];

  for (const [source, desc, messageIncludes, column, args] of cases) {
    assertSyntaxError(source, desc, [...args], {
      messageIncludes,
      line: 1,
      column,
    });
  }
}

// -- Class implements clause validation -----------------------------------------

console.log("Class implements clause validation...");
{
  const EXPECT_NAME_AFTER_IMPLEMENTS = 'Expected interface name after "implements"';
  const EXPECT_NAME_AFTER_COMMA = 'Expected interface name after ","';
  const EXPECT_NAME_AFTER_DOT = 'Expected interface name after "."';
  const EXPECT_COMMA_OR_BRACE = 'Expected "," or "{" after implemented interface';
  const UNEXPECTED_SEMICOLON = 'Unexpected ";" in type syntax';

  // Run each case as a .ts file so `<...>` is always parsed as type syntax,
  // never as JSX.
  const dir = mkdtemp("goccia-implements-");
  try {
    const cases: ReadonlyArray<{
      source: string;
      desc: string;
      messageIncludes: string;
      line: number;
      column: number;
      args?: readonly string[];
      suggestionIncludes?: string;
    }> = [
      {
        source: "class B { b = 1 } class N implements I extends B {}\n",
        desc: "extends clause after implements",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 1,
        column: 40,
        suggestionIncludes: "Put the 'extends' clause before 'implements'",
      },
      {
        source: "class N implements I; const D = 1; {}\n",
        desc: "semicolon and declaration after implements",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 1,
        column: 21,
      },
      {
        source: "let n = 0; const f = () => { n++; return 1; }; class N implements I; f(); {}\n",
        desc: "semicolon and call after implements",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 1,
        column: 68,
      },
      {
        source: "let n = 0; const f = () => { n++; return 1; };\nclass N implements I\nf();\n{}\n",
        desc: "multiline call after implements without ASI",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 3,
        column: 1,
      },
      {
        source: "let n = 0; const f = () => { n++; return 1; };\nclass N implements I\nf();\n{}\n",
        desc: "multiline call after implements with ASI",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 3,
        column: 1,
        args: ["--compat-asi"],
      },
      {
        source: "let n = 0; class N implements (n = 5) {}\n",
        desc: "parenthesized assignment expression after implements",
        messageIncludes: EXPECT_NAME_AFTER_IMPLEMENTS,
        line: 1,
        column: 31,
      },
      {
        source: "class N implements {}\n",
        desc: "empty implements list",
        messageIncludes: EXPECT_NAME_AFTER_IMPLEMENTS,
        line: 1,
        column: 20,
      },
      {
        source: "class N implements I J K {}\n",
        desc: "missing comma between implemented interfaces",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 1,
        column: 22,
      },
      {
        source: "class N implements I implements J {}\n",
        desc: "duplicate implements clause",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 1,
        column: 22,
      },
      {
        source: "class N implements I, {}\n",
        desc: "trailing comma in implements clause",
        messageIncludes: EXPECT_NAME_AFTER_COMMA,
        line: 1,
        column: 23,
      },
      {
        source: "class N implements 1 + 2 {}\n",
        desc: "literal and binary operator after implements",
        messageIncludes: EXPECT_NAME_AFTER_IMPLEMENTS,
        line: 1,
        column: 20,
      },
      {
        source: "class N implements I = 3 {}\n",
        desc: "assignment operator after implemented interface",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 1,
        column: 22,
      },
      {
        source: "class N implements I / 2 {}\n",
        desc: "division operator after implemented interface",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 1,
        column: 22,
      },
      {
        source: "class N implements / 2 {}\n",
        desc: "division operator directly after implements",
        messageIncludes: EXPECT_NAME_AFTER_IMPLEMENTS,
        line: 1,
        column: 20,
      },
      {
        source: "class N implements void {}\n",
        desc: "reserved keyword void after implements",
        messageIncludes: EXPECT_NAME_AFTER_IMPLEMENTS,
        line: 1,
        column: 20,
      },
      {
        source: "class N implements \\u0076oid {}\n",
        desc: "escaped reserved keyword after implements",
        messageIncludes: "Keyword must not contain escaped characters",
        line: 1,
        column: 20,
      },
      {
        source: "class N implements debugger {}\n",
        desc: "reserved word debugger after implements",
        messageIncludes: 'Unexpected reserved word "debugger"',
        line: 1,
        column: 20,
      },
      // Strict-mode reserved words in class heritage (including under --compat-non-strict-mode).
      {
        source: "class N implements static {}\n",
        desc: "strict reserved word static after implements",
        messageIncludes: "Strict mode code must not use reserved word 'static' as an identifier",
        line: 1,
        column: 20,
      },
      {
        source: "class N implements static {}\n",
        desc: "strict reserved word static after implements under compat-non-strict-mode",
        messageIncludes: "Strict mode code must not use reserved word 'static' as an identifier",
        line: 1,
        column: 20,
        args: ["--compat-non-strict-mode"],
      },
      {
        source: "class N implements yield {}\n",
        desc: "strict reserved word yield after implements",
        messageIncludes: "Strict mode code must not use reserved word 'yield' as an identifier",
        line: 1,
        column: 20,
      },
      {
        source: "class N implements let {}\n",
        desc: "strict reserved word let after implements",
        messageIncludes: "Strict mode code must not use reserved word 'let' as an identifier",
        line: 1,
        column: 20,
      },
      {
        source: "class N implements \\u006cet {}\n",
        desc: "escaped strict reserved word let after implements",
        messageIncludes: "Strict mode code must not use reserved word 'let' as an identifier",
        line: 1,
        column: 20,
      },
      {
        source: "class N implements I, static {}\n",
        desc: "strict reserved word as second implemented interface",
        messageIncludes: "Strict mode code must not use reserved word 'static' as an identifier",
        line: 1,
        column: 23,
      },
      {
        source: "function* g() { class N implements yield {} }\n",
        desc: "strict reserved word yield after implements in generator",
        messageIncludes: "Strict mode code must not use reserved word 'yield' as an identifier",
        line: 1,
        column: 36,
        args: ["--compat-function"],
      },
      {
        source: "export class N implements await {}\n",
        desc: "await as implemented interface in module",
        messageIncludes: "Module code must not use await as an identifier",
        line: 1,
        column: 27,
        args: ["--source-type=module"],
      },
      {
        source: "class N implements await {}\nexport {};\n",
        desc: "await as implemented interface at detected module top level",
        messageIncludes: "Module code must not use await as an identifier",
        line: 1,
        column: 20,
      },
      {
        source: "const f = async () => { class N implements await {} };\n",
        desc: "await as implemented interface in async arrow",
        messageIncludes: "Unexpected reserved word 'await'",
        line: 1,
        column: 44,
      },
      {
        source: "async function f() { class N implements await {} }\n",
        desc: "await as implemented interface in async function",
        messageIncludes: "Unexpected reserved word 'await'",
        line: 1,
        column: 41,
        args: ["--compat-function"],
      },
      {
        source: "class Outer { async m() { class N implements await {} } }\n",
        desc: "await as implemented interface in async method",
        messageIncludes: "Unexpected reserved word 'await'",
        line: 1,
        column: 46,
      },
      {
        source: "class Outer { static { class N implements await {} } }\n",
        desc: "await as implemented interface in class static block",
        messageIncludes: "Unexpected reserved word 'await'",
        line: 1,
        column: 43,
      },
      {
        source: "class Outer { x = class { static { class N implements await {} } }; }\n",
        desc: "await as implemented interface in static block nested in field initializer",
        messageIncludes: "Unexpected reserved word 'await'",
        line: 1,
        column: 55,
      },
      {
        source: "const f = async (x = class implements await {}) => {};\n",
        desc: "await as implemented interface in async arrow parameter default",
        messageIncludes: "Unexpected reserved word 'await'",
        line: 1,
        column: 39,
      },
      {
        source: "const g = async () => { const f = (a = async (b = class C implements await {}) => 1) => 1; };\n",
        desc: "await as implemented interface in async arrow parameter default nested in plain arrow parameter",
        messageIncludes: "Unexpected reserved word 'await'",
        line: 1,
        column: 70,
      },
      {
        source: "const g = async () => { const f = (a = class { static { class C implements await {} } }) => 1; };\n",
        desc: "await as implemented interface in static block nested in plain arrow parameter",
        messageIncludes: "Unexpected reserved word 'await'",
        line: 1,
        column: 76,
      },
      // Anonymous class expressions reaching the same implements reader.
      {
        source: "const C = class implements static {};\n",
        desc: "anonymous class expression implementing strict reserved word static",
        messageIncludes: "Strict mode code must not use reserved word 'static' as an identifier",
        line: 1,
        column: 28,
      },
      {
        source: "export default class implements static {}\n",
        desc: "default-exported anonymous class implementing strict reserved word static",
        messageIncludes: "Strict mode code must not use reserved word 'static' as an identifier",
        line: 1,
        column: 33,
        args: ["--source-type=module"],
      },
      // Qualified names, type arguments, and EOF.
      {
        source: "class N implements ns. {}\n",
        desc: "qualified interface missing name after dot",
        messageIncludes: EXPECT_NAME_AFTER_DOT,
        line: 1,
        column: 24,
      },
      {
        source: "class N implements I<string>.J {}\n",
        desc: "member access after interface type arguments",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 1,
        column: 29,
      },
      {
        source: "class N implements I() {}\n",
        desc: "call expression after implemented interface",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 1,
        column: 21,
      },
      {
        source: "class N implements",
        desc: "end of file right after implements",
        messageIncludes: EXPECT_NAME_AFTER_IMPLEMENTS,
        line: 1,
        column: 19,
      },
      {
        source: "class N implements I",
        desc: "end of file after implemented interface",
        messageIncludes: EXPECT_COMMA_OR_BRACE,
        line: 1,
        column: 21,
      },
      {
        source: "class N implements I,",
        desc: "end of file after comma in implements clause",
        messageIncludes: EXPECT_NAME_AFTER_COMMA,
        line: 1,
        column: 22,
      },
      {
        source: "class N implements I<> {}\n",
        desc: "empty type argument list in implements",
        messageIncludes: "Type argument list cannot be empty",
        line: 1,
        column: 22,
      },
      {
        source: "class N implements I<Array<>> {}\n",
        desc: "nested empty type argument list in implements",
        messageIncludes: "Type argument list cannot be empty",
        line: 1,
        column: 28,
      },
      {
        source: "class N implements I<string,> {}\n",
        desc: "trailing comma in implements type arguments",
        messageIncludes: 'Expected a type after ","',
        line: 1,
        column: 29,
      },
      {
        source: "class N implements I<string; f();> {}\n",
        desc: "semicolon at top level of implements type arguments",
        messageIncludes: UNEXPECTED_SEMICOLON,
        line: 1,
        column: 28,
      },
      {
        source: "class N implements I<Array<string; n++;>> {}\n",
        desc: "semicolon inside nested implements type arguments",
        messageIncludes: UNEXPECTED_SEMICOLON,
        line: 1,
        column: 34,
      },
      {
        source: "let v: Array<string; n++;> = [];\n",
        desc: "semicolon inside annotation type arguments",
        messageIncludes: UNEXPECTED_SEMICOLON,
        line: 1,
        column: 20,
      },
      {
        source: "let v: Array<Box<string; n++;>> = [];\n",
        desc: "semicolon inside nested annotation type arguments",
        messageIncludes: UNEXPECTED_SEMICOLON,
        line: 1,
        column: 24,
      },
      {
        source: "let n = 0; const v = 1 as Array<number; n++>;\n",
        desc: "semicolon inside as assertion type arguments",
        messageIncludes: UNEXPECTED_SEMICOLON,
        line: 1,
        column: 39,
      },
      {
        source: "let n = 0; const v = 1 satisfies Array<number; n++>;\n",
        desc: "semicolon inside satisfies assertion type arguments",
        messageIncludes: UNEXPECTED_SEMICOLON,
        line: 1,
        column: 46,
      },
      {
        source: "let n = 0; const f = <T extends Array<number; n++>>(x: T) => x;\n",
        desc: "semicolon inside generic arrow type parameter list",
        messageIncludes: UNEXPECTED_SEMICOLON,
        line: 1,
        column: 45,
      },
      {
        source: 'let v: [string; number] = ["a", 1];\n',
        desc: "semicolon inside tuple type annotation",
        messageIncludes: UNEXPECTED_SEMICOLON,
        line: 1,
        column: 15,
      },
      {
        source: 'let v: (string; number) = "a";\n',
        desc: "semicolon inside parenthesized type annotation",
        messageIncludes: UNEXPECTED_SEMICOLON,
        line: 1,
        column: 15,
      },
      {
        source: "let n = 0; const f = (x: number; n++) => x;\n",
        desc: "semicolon at top level of parameter type annotation",
        messageIncludes: UNEXPECTED_SEMICOLON,
        line: 1,
        column: 32,
      },
      {
        source: "class N implements I<string>> {}\n",
        desc: "extra closing angle bracket after implements type arguments",
        messageIncludes: 'Expected "," or "{" after implemented interface',
        line: 1,
        column: 29,
      },
      {
        source: "class N implements I<Array<string>>> {}\n",
        desc: "extra closing angle bracket in >>> after nested type arguments",
        messageIncludes: 'Expected "," or "{" after implemented interface',
        line: 1,
        column: 36,
      },
      {
        source: "class N implements I<string",
        desc: "end of file inside implements type arguments",
        messageIncludes: 'Unclosed "<" in type syntax',
        line: 1,
        column: 21,
      },
      {
        source: "class N implements I<string)> {}\n",
        desc: "unmatched closing paren inside implements type arguments",
        messageIncludes: 'Unexpected ")" in type syntax',
        line: 1,
        column: 28,
      },
      {
        source: "class N implements I<string number> {}\n",
        desc: "two adjacent type names inside implements type arguments",
        messageIncludes: 'Unexpected "number" after the type "string"',
        line: 1,
        column: 29,
      },
      {
        source: "class N implements I<number(f())> {}\n",
        desc: "call expression inside implements type arguments",
        messageIncludes: 'Unexpected "(" after the type "number"',
        line: 1,
        column: 28,
      },
    ];

    let index = 0;
    for (const c of cases) {
      const filePath = join(dir, `case-${index++}.ts`);
      writeFileSync(filePath, c.source);
      assertSyntaxError("", c.desc, [...(c.args ?? []), filePath], {
        messageIncludes: c.messageIncludes,
        line: c.line,
        column: c.column,
      });
      if (c.suggestionIncludes !== undefined) {
        const res = spawnSync([RUNNER, ...(c.args ?? []), filePath], {
          stdout: "pipe",
          stderr: "pipe",
        });
        const out = normalizeLineEndings(res.stdout.toString() + res.stderr.toString());
        if (res.exitCode !== 1 || !out.includes(c.suggestionIncludes)) {
          throw new Error(
            `${c.desc} should include suggestion "${c.suggestionIncludes}", got: ${out}`,
          );
        }
      }
    }
  } finally {
    clean(dir);
  }
}

// -- Shorthand property initializers named async, get, or set outside patterns --

console.log("Shorthand property initializers named async, get, or set outside patterns...");
{
  const SHORTHAND_INIT_MSG = "Invalid shorthand property initializer";
  const COVER_INIT_MSG = "Cover initialized names are only valid in destructuring patterns";

  const nonPatternGroups: ReadonlyArray<{
    plain: string;
    cases: ReadonlyArray<{ desc: string; source: string }>;
  }> = [
    {
      plain: "({ a = 1 });\n",
      cases: [
        { desc: "parenthesized object literal with async shorthand initializer", source: "({ async = 1 });\n" },
        { desc: "parenthesized object literal with get shorthand initializer", source: "({ get = 1 });\n" },
        { desc: "parenthesized object literal with set shorthand initializer", source: "({ set = 1 });\n" },
      ],
    },
    {
      plain: "const o = { a = 1 };\n",
      cases: [
        { desc: "object literal initializer with async shorthand initializer", source: "const o = { async = 1 };\n" },
        { desc: "object literal initializer with get shorthand initializer", source: "const o = { get = 1 };\n" },
        { desc: "object literal initializer with set shorthand initializer", source: "const o = { set = 1 };\n" },
      ],
    },
    {
      plain: "const f = (x) => x; f({ a = 1 });\n",
      cases: [
        { desc: "call argument object literal with get shorthand initializer", source: "const f = (x) => x; f({ get = 1 });\n" },
        { desc: "call argument object literal with async shorthand initializer", source: "const f = (x) => x; f({ async = 1 });\n" },
        { desc: "call argument object literal with set shorthand initializer", source: "const f = (x) => x; f({ set = 1 });\n" },
      ],
    },
  ];

  // The message is pinned. The compiler raises this early error, and its line
  // and column are not pinned as numbers: they are compared with those of the
  // same source using the name `a`. The check holds whether such an error
  // carries no position (both are null) or one at the start of the property.
  for (const group of nonPatternGroups) {
    const plain = runLoaderJson(group.plain);
    if (
      plain.exitCode !== 1 ||
      plain.json.ok !== false ||
      plain.json.error?.type !== "SyntaxError" ||
      plain.json.error?.message !== SHORTHAND_INIT_MSG
    ) {
      throw new Error(
        `Plain shorthand baseline ${JSON.stringify(group.plain)} should fail with ${SHORTHAND_INIT_MSG}, got exit=${plain.exitCode} error=${JSON.stringify(plain.json.error)}`,
      );
    }

    for (const { desc, source } of group.cases) {
      const res = runLoaderJson(source);
      if (
        res.exitCode !== 1 ||
        res.json.ok !== false ||
        res.json.error?.type !== "SyntaxError" ||
        res.json.error?.message !== SHORTHAND_INIT_MSG ||
        res.json.error?.line !== plain.json.error?.line ||
        res.json.error?.column !== plain.json.error?.column
      ) {
        throw new Error(
          `${desc} should match ${JSON.stringify(group.plain)} (${SHORTHAND_INIT_MSG} at ${plain.json.error?.line}:${plain.json.error?.column}), got exit=${res.exitCode} error=${JSON.stringify(res.json.error)}`,
        );
      }
    }
  }

  for (const { desc, source, messageIncludes, line, column } of [
    {
      desc: "member destructuring target with async cover initialized name",
      source: "[{ async = 1 }.x] = [1];\n",
      messageIncludes: COVER_INIT_MSG,
      line: 1,
      column: 16,
    },
    {
      desc: "member destructuring target with get cover initialized name",
      source: "[{ get = 1 }.x] = [1];\n",
      messageIncludes: COVER_INIT_MSG,
      line: 1,
      column: 14,
    },
    {
      desc: "member destructuring target with set cover initialized name",
      source: "[{ set = 1 }.x] = [1];\n",
      messageIncludes: COVER_INIT_MSG,
      line: 1,
      column: 14,
    },
    // A guard that held before `=` was added to the look-aheads: after
    // `async`, `get` is a method's name, so a `=` cannot follow it.
    {
      desc: "object destructuring assignment with async modifier before get shorthand default",
      source: "({ async get = 1 } = {});\n",
      messageIncludes: 'Expected "(" after a method name',
      line: 1,
      column: 14,
    },
  ]) {
    assertSyntaxError(source, desc, [], { messageIncludes, line, column });
  }
}

// -- Enum member names (#2901) ------------------------------------------------
// TC39 proposal-enum takes any IdentifierName or StringLiteral as a member name,
// so a reserved word names a member. A number, a computed name, a template
// literal and a private name still do not, and a later initializer reaches a
// member named with a reserved word only through the enum: written bare it is
// still the reserved word, refused where it stands. The same holds for a member
// named arguments or await where a reference to that name is an early error.

console.log("Enum member names...");
{
  const accepted = runLoaderJson("const z = 0;\nenum E {\n  A = 1,\n  yield = 2\n}\nconsole.log(E.yield);\n");
  if (accepted.exitCode !== 0 || accepted.json.ok !== true || normalizeLineEndings(accepted.json.output) !== "2\n")
    throw new Error(`a multi-line enum member named yield should be declared, got: ${JSON.stringify(accepted.json)}`);

  // Where yield, let and static are valid variable names, such members stay bindings of later initializers.
  const sloppy = runLoaderJson(
    "enum E { yield = 1, let = 2, static = 3, B = yield + let + static }\nconsole.log(E.B);\n",
    ["--compat-non-strict-mode"],
  );
  if (sloppy.exitCode !== 0 || sloppy.json.ok !== true || normalizeLineEndings(sloppy.json.output) !== "6\n")
    throw new Error(
      `--compat-non-strict-mode: B should name yield, let and static, got: ${JSON.stringify(sloppy.json)}`,
    );

  // In a generator, yield is reserved in the body and a variable name in an arrow function there: the arrow reads
  // the member, not an outer variable of that name.
  const nested = runLoaderJson(
    "const yield = 9;\nconst g = { *run() { enum E { yield = 1, B = (() => yield)() } return E.B; } };\n" +
      "console.log(g.run().next().value);\n",
    ["--compat-non-strict-mode"],
  );
  if (nested.exitCode !== 0 || nested.json.ok !== true || normalizeLineEndings(nested.json.output) !== "1\n")
    throw new Error(
      `--compat-non-strict-mode: an arrow in a generator should read member yield, got: ${JSON.stringify(nested.json)}`,
    );

  const MEMBER_HINT =
    'Name an enum member with an identifier or a string literal (e.g., enum Color { Red = 0, "dark red" = 1 }); ' +
    "a number, a computed name, a template literal or a private name cannot name one";
  for (const [desc, source, message, line, column, hint] of [
    ["a number as an enum member name", "enum E {\n  A = 1,\n  2 = 2\n}\n", "Expected enum member name", 3, 3, MEMBER_HINT],
    ["a BigInt as an enum member name", "enum E {\n  1n = 1\n}\n", "Expected enum member name", 2, 3, MEMBER_HINT],
    ["a computed enum member name", 'enum E {\n  ["a"] = 1\n}\n', "Expected enum member name", 2, 3, MEMBER_HINT],
    ["a template literal as an enum member name", "enum E {\n  `a` = 1\n}\n", "Expected enum member name", 2, 3,
      MEMBER_HINT],
    ["a private name as an enum member name", "enum E {\n  #a = 1\n}\n", "Expected enum member name", 2, 3,
      MEMBER_HINT],
    ["a later initializer naming a member called class", "enum E {\n  class = 1,\n  B = class\n}\n",
      'Expected "{" before class body', 4, 1, "Add '{' to start the class body"],
    ["a later initializer naming a member called yield", "enum E {\n  yield = 1,\n  B = yield\n}\n",
      "Unexpected reserved word 'yield'", 3, 7, ""],
    ["a later initializer naming a member called let", "enum E {\n  let = 1,\n  B = let\n}\n",
      "Expected expression", 3, 7, "Expected a value, variable, or expression here"],
    ["a later initializer naming a member called class with an escape",
      'enum E {\n  "class" = 1,\n  B = cl\\u0061ss\n}\n', "Keyword must not contain escaped characters", 3, 7, ""],
    ["a later initializer naming a member called arguments in a class static block",
      "class K {\n  static {\n    enum S {\n      arguments = 1,\n      B = arguments\n    }\n  }\n}\n",
      "'arguments' is not allowed in class field initializer or static initialization block", 5, 11, ""],
    ["a later initializer naming a member called arguments in a class field initializer",
      "class K {\n  x = (() => {\n    enum S {\n      arguments = 1,\n      B = arguments\n    }\n  })();\n}\n",
      "'arguments' is not allowed in class field initializer or static initialization block", 5, 11, ""],
    ["a later initializer naming a member called await in a class static block",
      "class K {\n  static {\n    enum S {\n      await = 1,\n      B = await\n    }\n  }\n}\n",
      "Unexpected reserved word 'await'", 5, 11, ""],
  ] as const) {
    assertSyntaxError(source, desc, [], { messageIncludes: message, line, column });
    if (hint === "") continue;
    const text = spawnSync([RUNNER, "-"], { stdin: new TextEncoder().encode(source), stdout: "pipe", stderr: "pipe" });
    const out = normalizeLineEndings(text.stdout.toString() + text.stderr.toString());
    if (!out.includes(`Suggestion: ${hint}`))
      throw new Error(`${desc} should suggest "${hint}", got: ${out}`);
  }
}

// -- Enum member names repeated (#2908) --------------------------------------
// TC39 proposal-enum, Enum Member Names: "An enum may not have duplicate member
// names." Names are compared as string values, so an identifier, a string and
// either written with escapes name one member. The error is at the second
// member and comes before any code runs: nothing is printed.

console.log("Enum member names repeated...");
{
  const DUPLICATE_HINT =
    'Give each enum member a name of its own; an identifier and a string literal with the same text (A and "A") ' +
    "name the same member";
  const enumOf = (members: string) => `console.log("start");\nenum E {\n  ${members}\n}\n`;
  const cases: Array<[string, string, string, number, number, string[]]> = [
    ["an enum with two members named A", enumOf("A = 1,\n  A = 2"), "A", 4, 3, []],
    ["an enum with members named A and \"A\"", enumOf('A = 1,\n  "A" = 2,\n  B = A'), "A", 4, 3, []],
    ["an enum whose later member A names a member between", enumOf("A = 1,\n  B = 2,\n  A = B"), "A", 5, 3, []],
    ["an enum with A and A written with a Unicode escape", enumOf("A = 1,\n  \\u0041 = 2"), "A", 4, 3, []],
    ["an enum with A and A written with a braced Unicode escape", enumOf("A = 1,\n  \\u{41} = 2"), "A", 4, 3, []],
    ["an enum with A and a string with a Unicode escape", enumOf('A = 1,\n  "\\u0041" = 2'), "A", 4, 3, []],
    ["an enum with A and a single-quoted 'A'", enumOf("A = 1,\n  'A' = 2"), "A", 4, 3, []],
    ["an enum with class and \"class\"", enumOf('class = 1,\n  "class" = 2'), "class", 4, 3, []],
    ["an enum with class and an escaped class", enumOf("class = 1,\n  cl\\u0061ss = 2"), "class", 4, 3, []],
    ["an enum with __proto__ twice", enumOf("__proto__ = 1,\n  __proto__ = 2"), "__proto__", 4, 3, []],
    ["an enum with \"__proto__\" and __proto__", enumOf('"__proto__" = 1,\n  __proto__ = 2'), "__proto__", 4, 3, []],
    ["an enum with \"1\" twice", enumOf('"1" = 1,\n  "1" = 2'), "1", 4, 3, []],
    ["an enum with the empty name twice", enumOf('"" = 1,\n  "" = 2'), "", 4, 3, []],
    ["an enum with three members named A", enumOf("A = 1,\n  A = 2,\n  A = 3"), "A", 4, 3, []],
    ["an enum in a function", 'console.log("start");\nconst f = () => {\n  enum E { A = 1, A = 2 }\n};\n',
      "A", 3, 19, []],
    ["an enum in a block", 'console.log("start");\n{\n  enum E { A = 1, A = 2 }\n}\n', "A", 3, 19, []],
    ["an enum in a block that never runs", 'console.log("start");\nif (false) {\n  enum E { A = 1, A = 2 }\n}\n',
      "A", 3, 19, []],
    ["an enum in a class method that is never called",
      'console.log("start");\nclass C {\n  m() {\n    enum E { A = 1, A = 2 }\n  }\n}\n', "A", 4, 21, []],
    ["an exported enum", 'console.log("start");\nexport enum E {\n  A = 1,\n  A = 2\n}\n', "A", 4, 3,
      ["--source-type=module"]],
    ["an enum in a module", enumOf("A = 1,\n  A = 2"), "A", 4, 3, ["--source-type=module"]],
  ];
  for (const [desc, source, name, line, column, args] of cases) {
    assertSyntaxError(source, desc, args, { messageIncludes: `Duplicate enum member '${name}'`, line, column });
    const { json } = runLoaderJson(source, args);
    if (normalizeLineEndings(json.output) !== "")
      throw new Error(`${desc} should run no code, got output: ${JSON.stringify(json.output)}`);
  }
  const [desc, source] = cases[0];
  const text = spawnSync([RUNNER, "-"], { stdin: new TextEncoder().encode(source), stdout: "pipe", stderr: "pipe" });
  const out = normalizeLineEndings(text.stdout.toString() + text.stderr.toString());
  if (!out.includes(`Suggestion: ${DUPLICATE_HINT}`))
    throw new Error(`${desc} should suggest "${DUPLICATE_HINT}", got: ${out}`);

  // A repeated member that does not parse reports its own grammar error: the
  // name is compared once the member has parsed, as an import attribute's is.
  assertSyntaxError(enumOf("A = 1,\n  A"), "a repeated enum member without an initializer", [],
    { messageIncludes: "Duplicate enum member 'A'", line: 4, column: 3 });
  assertSyntaxError(enumOf("A = 1,\n  A = )"), "a repeated enum member whose initializer does not parse", [],
    { messageIncludes: "Expected expression", line: 4, column: 7 });

  // Text given to the Function constructor is parsed when the constructor is
  // called: the code before the call has run, and the call throws the error.
  const res = runLoaderJson(
    'console.log("start");\ntry {\n  new Function("enum E { A = 1, A = 2 }");\n  console.log("made");\n} catch (e) {\n' +
    '  console.log(e.name + "|" + e.message);\n}\n',
    ["--unsafe-function-constructor"],
  );
  if (res.exitCode !== 0)
    throw new Error(`a caught duplicate enum member from the Function constructor should exit 0, got ${res.exitCode}: ` +
      JSON.stringify(res.json.error));
  if (normalizeLineEndings(res.json.output) !== "start\nSyntaxError|Duplicate enum member 'A'\n")
    throw new Error(`the Function constructor should throw the duplicate enum member error, got: ` +
      JSON.stringify(res.json.output));
}

// -- Enum members without an initializer (#1551) ------------------------------
// A member without an initializer counts up from the previous member's value,
// as in TypeScript: 0 when it is the first member, the previous value plus one
// when that is a Number. After a member whose initializer is a literal of
// another type (a string, a template, a BigInt, a boolean or null) there is no
// number to count from, which the parser reports at the member, before any
// code runs, as TypeScript reports "Enum member must have initializer". Any
// other previous value is checked when the declaration runs
// (tests/language/enums/enum-auto-initializers.js).

console.log("Enum members without an initializer...");
{
  const message = (member: string, before: string) =>
    `Enum member '${member}' has no initializer, and the member before it, '${before}', is not a number`;
  const cases: [string, string, string, string, number, number, string[]][] = [
    ["after a string", 'console.log("start");\nenum E {\n  A = "a",\n  B\n}\n', "B", "A", 4, 3, []],
    ["after a single-quoted string", "console.log(\"start\");\nenum E { A = 'a', B }\n", "B", "A", 2, 19, []],
    ["after a parenthesized string", 'console.log("start");\nenum E { A = ("a"), B }\n', "B", "A", 2, 21, []],
    ["after a template", 'console.log("start");\nenum E { A = `a`, B }\n', "B", "A", 2, 19, []],
    ["after a template with a substitution", 'console.log("start");\nenum E { A = `a${1}`, B }\n', "B", "A", 2, 23, []],
    ["after a BigInt", 'console.log("start");\nenum E { A = 1n, B }\n', "B", "A", 2, 18, []],
    ["after a boolean", 'console.log("start");\nenum E { A = true, B }\n', "B", "A", 2, 20, []],
    ["after null", 'console.log("start");\nenum E { A = null, B }\n', "B", "A", 2, 20, []],
    ["after numbered members and a string", 'console.log("start");\nenum E { A, B = "b", C, D }\n', "C", "B", 2, 22, []],
    ["named by a string", 'console.log("start");\nenum E { A = "a", "b c" }\n', "b c", "A", 2, 19, []],
    ["in a function that is never called", 'console.log("start");\nconst f = () => {\n  enum E { A = "a", B }\n};\n',
      "B", "A", 3, 21, []],
    ["in an exported enum", 'console.log("start");\nexport enum E { A = "a", B }\n', "B", "A", 2, 26,
      ["--source-type=module"]],
  ];
  for (const [desc, source, member, before, line, column, args] of cases) {
    assertSyntaxError(source, `an enum member without an initializer ${desc}`, args,
      { messageIncludes: message(member, before), line, column });
    const { json } = runLoaderJson(source, args);
    if (normalizeLineEndings(json.output) !== "")
      throw new Error(`an enum member without an initializer ${desc} should run no code, got output: ` +
        JSON.stringify(json.output));
  }
  const text = spawnSync([RUNNER, "-"],
    { stdin: new TextEncoder().encode('enum E { A = "a", B }\n'), stdout: "pipe", stderr: "pipe" });
  const out = normalizeLineEndings(text.stdout.toString() + text.stderr.toString());
  const hint = "Give the member a value of its own (MemberName = value): a member without one counts up from the " +
    "number before it, or is 0 when it comes first";
  if (!out.includes(`Suggestion: ${hint}`))
    throw new Error(`an enum member without an initializer after a string should suggest "${hint}", got: ${out}`);
  // A repeated name is the duplicate-member error, whatever the member before it is.
  assertSyntaxError('console.log("start");\nenum E { A = "a", A }\n',
    "a repeated enum member without an initializer after a string", [],
    { messageIncludes: "Duplicate enum member 'A'", line: 2, column: 19 });
  // The TypeError when the declaration runs is reported at the member without an initializer, not at the
  // initializer before it.
  const late = spawnSync([RUNNER, "-"],
    { stdin: new TextEncoder().encode('const s = "a";\nenum E { A = s, B }\n'), stdout: "pipe", stderr: "pipe" });
  const lateOut = normalizeLineEndings(late.stdout.toString() + late.stderr.toString());
  if (!lateOut.includes(message("B", "A")) || !/:2:17\b/.test(lateOut))
    throw new Error(`an enum member without an initializer after a string variable should throw at 2:17, got: ${lateOut}`);
}

// -- A "/" after an unparenthesized new expression divides -----------------------

console.log('A "/" after an unparenthesized new expression divides...');
{
  // Accepted divisions live in tests/language/expressions/new/. The first two
  // sources here are ones the division goal makes a SyntaxError: reading the
  // "/" as an operator leaves the rest of the line to be parsed as an
  // expression, and there is no expression there. The third guards a
  // diagnostic the same change touched.
  const header = "class Ten { valueOf() { return 10; } }\n";

  // `new Ten` + line break + `/1/.test("1")` is `new Ten / 1 / .test("1")`:
  // no automatic semicolon is inserted, because "/" continues the expression,
  // and "." has no operand before it. V8 refuses it at the same place.
  refused(
    "a regular expression literal on the line after a bare new",
    `${header}new Ten\n/1/.test("1")\n`,
    [],
    { message: "Expected expression", line: 3, column: 4 },
  );

  // The same line break before "/=", which is one token: the declaration's
  // initializer becomes `new Ten /= 2 / console.log(quotient)`, whose target
  // is a new expression. V8 points at `new Ten` here too.
  refused(
    "a divide-assign on the line after a bare new",
    `${header}let quotient = new Ten\n/=2/\nconsole.log(quotient);\n`,
    [],
    { message: "Invalid assignment target", line: 2, column: 16 },
  );

  // "?." lexes the same under either goal, so this case is refused on an engine
  // without the change too. It is a guard, not a goal test: the look for "?."
  // past the callee moved to the division goal with the rest, and this pins
  // that its message and position came through that move unchanged.
  refused(
    "optional chaining in an unparenthesized new expression",
    `${header}const box = { Ten };\nnew box?.Ten;\n`,
    [],
    {
      message: "Optional chaining is not allowed in an unparenthesized new expression",
      line: 3,
      column: 8,
    },
  );
}

// -- An arrow function after await needs parentheses ----------------------------

console.log("An arrow function after await needs parentheses...");
{
  // ES2026 §15.8 AwaitExpression : await UnaryExpression, and an arrow function
  // is an AssignmentExpression. V8 and TypeScript refuse each of these too. The
  // parenthesized ones run in tests/language/async-await/await-operand-start.js.
  const message = "An arrow function or yield expression must be parenthesized to be an operand";
  for (const [desc, operand] of [
    ["a generic arrow function", "<T,>(x: T): T => x"],
    ["a generic async arrow function", "async <T,>(x: T) => x"],
    ["an arrow function", "(x) => x"],
    ["an arrow function without parameters", "() => 1"],
    ["an async arrow function", "async (x) => x"],
    ["an async arrow function with a bare parameter", "async x => x"],
  ] as const) {
    refused(`${desc} after await in an async function`,
      `const f = async () => await ${operand};\n`, [], { message, line: 1, column: 29 });
    refused(`${desc} after await at a module's top level`,
      `await ${operand};\n`, ["--source-type=module"], { message, line: 1, column: 7 });
    refused(`${desc} after await in a file an import makes a module`,
      `import "goccia:json";\nawait ${operand};\n`, [], { message, line: 2, column: 7 });
    // Parentheses would not help here: ES2026 §15.7.1 refuses the await itself.
    refused(`${desc} after await in a class static block`,
      `class C { static { await ${operand}; } }\n`, [],
      { message: "await is not allowed in a class static block", line: 1, column: 20 });
  }

  // `await x` is a whole operand here, so the "=>" after it is what does not
  // fit, as in `void x => x`.
  refused("an arrow function with a bare parameter after await",
    "const f = async () => await x => x;\n", [],
    { message: 'Expected ";" after variable declaration', line: 1, column: 31 });
  // An async arrow function in a static block has an await of its own.
  refused("an arrow function after await in an async arrow function in a class static block",
    "class C { static { const f = async () => await (x) => x; } }\n", [], { message, line: 1, column: 48 });

  // A file whose goal is still being detected: await with an operand makes it a
  // module, except before "<", where await can also be a name that is compared.
  refused("an arrow function after await in a file read by detection",
    "await (x) => x;\n", [], { message, line: 1, column: 7 });
  refused("a generic arrow function after await in a file read by detection",
    "await <T,>(x: T): T => x;\n", [], { message: "Expected expression", line: 1, column: 10 });
  refused("a generic arrow function after a name await in a script",
    "const await = 1;\nawait <T,>(x) => x;\n", ["--source-type=script"],
    { message: "Expected expression", line: 2, column: 10 });

  // Any other "<" is no operand, and in a script "await" is a name it compares.
  refused("a comparison sign after await in an async function",
    "const f = async () => await < 3;\n", [], { message: 'Expected expression after "await"', line: 1, column: 23 });
  const script = runLoaderJson("const await = 1, T = 2; console.log(await < 3, await < T > (0));\n",
    ["--source-type=script"]);
  if (script.exitCode !== 0 || normalizeLineEndings(script.json.output) !== "true true\n")
    throw new Error(`await < 3 in a script should compare, got ${JSON.stringify(script.json)}`);
}

// -- Compiler early SyntaxErrors carry source positions -------------------------

console.log("Compiler early SyntaxErrors carry source positions...");
{
  const earlyCases: Array<{
    desc: string;
    source: string;
    args?: string[];
    messageIncludes: string;
    line: number;
    column: number;
  }> = [
    {
      desc: "arguments in class field initializer",
      source: "class C {\n  x = arguments;\n}\n",
      messageIncludes: "'arguments' is not allowed in class field initializer or static initialization block",
      line: 2,
      column: 7,
    },
    {
      desc: "arguments in class static block",
      source: "class C {\n  static {\n    arguments;\n  }\n}\n",
      messageIncludes: "'arguments' is not allowed in class field initializer or static initialization block",
      line: 3,
      column: 5,
    },
    {
      desc: "arguments in arrow inside class field initializer",
      source: "class C {\n  x = () => arguments;\n}\n",
      messageIncludes: "'arguments' is not allowed in class field initializer or static initialization block",
      line: 2,
      column: 13,
    },
    {
      desc: "typeof arguments in class field initializer",
      source: "class C {\n  x = typeof arguments;\n}\n",
      messageIncludes: "'arguments' is not allowed in class field initializer or static initialization block",
      line: 2,
      column: 14,
    },
    {
      desc: "await identifier in class static block",
      source: "class C {\n  static {\n    const x = await;\n  }\n}\n",
      messageIncludes: "Unexpected reserved word 'await'",
      line: 3,
      column: 15,
    },
    {
      desc: "await arrow parameter in class static block",
      source: "class C {\n  static {\n    const f = (await) => {};\n  }\n}\n",
      messageIncludes: "Unexpected reserved word 'await'",
      line: 3,
      column: 16,
    },
    {
      desc: "hoisted let await in class static block",
      source: "class C {\n  static {\n    const a = 1;\n    let await = 2;\n  }\n}\n",
      messageIncludes: "Unexpected reserved word 'await'",
      line: 4,
      column: 9,
    },
    {
      desc: "destructured await binding in class static block",
      source: "class C {\n  static {\n    const { a: await } = { a: 1 };\n  }\n}\n",
      messageIncludes: "Unexpected reserved word 'await'",
      line: 3,
      column: 16,
    },
    {
      desc: "hoisted var await in class static block",
      source: "class C {\n  static {\n    const a = 1;\n    var await = 2;\n  }\n}\n",
      args: ["--compat-var"],
      messageIncludes: "Unexpected reserved word 'await'",
      line: 4,
      column: 9,
    },
    {
      desc: "yield identifier in strict mode",
      source: "const a = 1;\nconst x = yield;\n",
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 2,
      column: 11,
    },
    {
      desc: "yield identifier in class method under non-strict script",
      source: "class C {\n  m() {\n    const x = yield;\n  }\n}\n",
      args: ["--compat-non-strict-mode"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 3,
      column: 15,
    },
    {
      desc: "strict mode reserved word label",
      source: "const x = 1;\npackage: {}\n",
      args: ["--compat-label"],
      messageIncludes: "Unexpected strict mode reserved word 'package'",
      line: 2,
      column: 1,
    },
    {
      desc: "yield label in strict mode",
      source: "outer:\nfor (const a of [1]) { yield: { break outer; } }\n",
      args: ["--compat-label"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 2,
      column: 24,
    },
    {
      desc: "await label in class static block",
      source: "class C {\n  static {\n    await: {}\n  }\n}\n",
      args: ["--compat-label"],
      messageIncludes: "Unexpected reserved word 'await'",
      line: 3,
      column: 5,
    },
    {
      desc: "stacked labels with invalid outer strict mode reserved word",
      source: "package:\nouter: {}\n",
      args: ["--compat-label"],
      messageIncludes: "Unexpected strict mode reserved word 'package'",
      line: 1,
      column: 1,
    },
    {
      desc: "stacked labels with invalid inner strict mode reserved word",
      source: "outer:\npackage: {}\n",
      args: ["--compat-label"],
      messageIncludes: "Unexpected strict mode reserved word 'package'",
      line: 2,
      column: 1,
    },
    {
      desc: "stacked labels on same line with invalid inner strict mode reserved word",
      source: "outer: package: {}\n",
      args: ["--compat-label"],
      messageIncludes: "Unexpected strict mode reserved word 'package'",
      line: 1,
      column: 8,
    },
    {
      desc: "super property access outside method",
      source: "const f = () =>\n  super.x;\n",
      messageIncludes: "'super' keyword unexpected here",
      line: 2,
      column: 3,
    },
    {
      desc: "super() in non-derived class constructor",
      source: "class C {\n  constructor() {\n    super();\n  }\n}\n",
      messageIncludes: "'super' keyword unexpected here",
      line: 3,
      column: 5,
    },
    {
      desc: "super() in derived class method",
      source: "class C extends Object {\n  m() {\n    super();\n  }\n}\n",
      messageIncludes: "'super' keyword unexpected here",
      line: 3,
      column: 5,
    },
    {
      desc: "new.target at top level",
      source: "const x = 1;\nnew.target;\n",
      messageIncludes: "new.target expression is not allowed here",
      line: 2,
      column: 1,
    },
    {
      desc: "eval parameter in strict arrow function",
      source: "const f = (\n  a,\n  eval\n) => {};\n",
      messageIncludes: "Unexpected eval or arguments in strict mode",
      line: 3,
      column: 3,
    },
    {
      desc: "async function expression named await",
      source: "const x = 1;\nconst f = async function await() {};\n",
      args: ["--compat-function"],
      messageIncludes: "Unexpected reserved word 'await'",
      line: 2,
      column: 26,
    },
    {
      desc: "generator function expression named yield",
      source: "const x = 1;\nconst f = function* yield() {};\n",
      args: ["--compat-function", "--compat-non-strict-mode"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 2,
      column: 21,
    },
    {
      desc: "break inside class static block",
      source: "while (true) {\n  class C {\n    static {\n      break;\n    }\n  }\n}\n",
      args: ["--compat-while-loops"],
      messageIncludes: "Illegal break or continue statement: no such target",
      line: 4,
      column: 7,
    },
    {
      desc: "labelled break across class static block",
      source: "a: while (true) {\n  class C {\n    static {\n      break a;\n    }\n  }\n}\n",
      args: ["--compat-while-loops", "--compat-label"],
      messageIncludes: "Illegal break or continue statement: no such target",
      line: 4,
      column: 7,
    },
    {
      desc: "await label in module",
      source: "export const x = 1;\nawait: {}\n",
      args: ["--compat-label"],
      messageIncludes: "Unexpected reserved word 'await'",
      line: 2,
      column: 1,
    },
    {
      desc: "stacked labels in module with invalid outer await label",
      source: "export const x = 1;\nawait:\nouter: {}\n",
      args: ["--compat-label"],
      messageIncludes: "Unexpected reserved word 'await'",
      line: 2,
      column: 1,
    },
    {
      desc: "stacked labels in module with invalid inner await label",
      source: "export const x = 1;\nouter:\nawait: {}\n",
      args: ["--compat-label"],
      messageIncludes: "Unexpected reserved word 'await'",
      line: 3,
      column: 1,
    },
    {
      desc: "labelled async function declaration",
      source: "a:\n  async function f() {}\n",
      args: ["--compat-label", "--compat-function", "--compat-non-strict-mode"],
      messageIncludes: "Labelled function declarations are only allowed for plain functions in non-strict code",
      line: 2,
      column: 3,
    },
    {
      desc: "labelled generator function declaration",
      source: "a:\n  function* f() {}\n",
      args: ["--compat-label", "--compat-function", "--compat-non-strict-mode"],
      messageIncludes: "Labelled function declarations are only allowed for plain functions in non-strict code",
      line: 2,
      column: 3,
    },
    {
      desc: "duplicate default clause in switch",
      source: "switch (1) {\n  default: break;\n  default: break;\n}\n",
      messageIncludes: "More than one default clause in switch statement",
      line: 3,
      column: 3,
    },
    {
      desc: "using declaration directly in switch case",
      source: "switch (1) {\n  case 1:\n    using x = null;\n}\n",
      messageIncludes: "using declarations are not allowed directly in a switch case clause",
      line: 3,
      column: 5,
    },
    {
      desc: "private method named #constructor",
      source: "class C {\n  #constructor() {}\n}\n",
      messageIncludes: "Classes may not have a private field named '#constructor'",
      line: 2,
      column: 3,
    },
    {
      desc: "static private field named #constructor",
      source: "class C {\n  static #constructor = 1;\n}\n",
      messageIncludes: "Classes may not have a private field named '#constructor'",
      line: 2,
      column: 10,
    },
    {
      desc: "instance private field named #constructor",
      source: "class C {\n  #constructor = 1;\n}\n",
      messageIncludes: "Classes may not have a private field named '#constructor'",
      line: 2,
      column: 3,
    },
    {
      desc: "static field named constructor",
      source: "class C {\n  static constructor = 1;\n}\n",
      messageIncludes: "Classes may not have a field named 'constructor'",
      line: 2,
      column: 10,
    },
    {
      desc: "instance field named constructor",
      source: "class C {\n  constructor = 1;\n}\n",
      messageIncludes: "Classes may not have a field named 'constructor'",
      line: 2,
      column: 3,
    },
    {
      desc: "static method named prototype",
      source: "class C {\n  static prototype() {}\n}\n",
      messageIncludes: "Classes may not have a static property named 'prototype'",
      line: 2,
      column: 10,
    },
    {
      desc: "static field named prototype",
      source: "class C {\n  static prototype = 1;\n}\n",
      messageIncludes: "Classes may not have a static property named 'prototype'",
      line: 2,
      column: 10,
    },
    {
      desc: "async constructor",
      source: "class C {\n  async constructor() {}\n}\n",
      messageIncludes: "Class constructor may not be an accessor, a generator or async",
      line: 2,
      column: 9,
    },
    {
      desc: "generator constructor",
      source: "class C {\n  *constructor() {}\n}\n",
      messageIncludes: "Class constructor may not be an accessor, a generator or async",
      line: 2,
      column: 4,
    },
    {
      desc: "getter constructor",
      source: "class C {\n  get constructor() {}\n}\n",
      messageIncludes: "Class constructor may not be an accessor, a generator or async",
      line: 2,
      column: 7,
    },
    {
      desc: "auto-accessor constructor",
      source: "class C {\n  accessor constructor = 1;\n}\n",
      messageIncludes: "Class constructor may not be an accessor, a generator or async",
      line: 2,
      column: 12,
    },
    {
      desc: "duplicate class constructor",
      source: "class C {\n  constructor() {}\n  constructor() {}\n}\n",
      messageIncludes: "A class may only have one constructor",
      line: 3,
      column: 3,
    },
    {
      desc: "class declaration with strict mode reserved word name",
      source: "const a = 1;\nclass yield {}\n",
      args: ["--compat-non-strict-mode"],
      messageIncludes: "Unexpected strict mode reserved word 'yield'",
      line: 2,
      column: 7,
    },
    {
      desc: "class expression with strict mode reserved word name",
      source: "const a = 1;\nconst C = class yield {};\n",
      args: ["--compat-non-strict-mode"],
      messageIncludes: "Unexpected strict mode reserved word 'yield'",
      line: 2,
      column: 17,
    },
    {
      desc: "unparenthesized arrow function as class heritage",
      source: "const a = 1;\nclass C extends () => {} {}\n",
      messageIncludes: "Unexpected token: an arrow function is not a class heritage",
      line: 2,
      column: 17,
    },
    {
      desc: "lexical declaration in single-statement if body",
      source: "if (true)\n  let x = 1;\n",
      messageIncludes: "Lexical declaration cannot appear in a single-statement context",
      line: 2,
      column: 3,
    },
    {
      desc: "class declaration in single-statement if body",
      source: "if (true)\n  class C {}\n",
      messageIncludes: "Lexical declaration cannot appear in a single-statement context",
      line: 2,
      column: 3,
    },
    {
      desc: "async function declaration in single-statement if body",
      source: "if (true)\n  async function f() {}\n",
      args: ["--compat-function", "--compat-non-strict-mode"],
      messageIncludes: "In strict mode code or a loop body, functions can only be declared at top level or inside a block",
      line: 2,
      column: 3,
    },
    {
      desc: "delete private field",
      source: "class C {\n  #x = 1;\n  m() {\n    delete this.#x;\n  }\n}\n",
      messageIncludes: "Private fields can not be deleted",
      line: 4,
      column: 16,
    },
    {
      desc: "delete private field at the end of a parenthesized optional chain",
      source: "class C {\n  #x = 1;\n  m() {\n    delete ((this?.a.#x));\n  }\n}\n",
      messageIncludes: "Private fields can not be deleted",
      line: 4,
      column: 21,
    },
    {
      desc: "assignment to a parenthesized optional chain",
      source: "const o = {};\n(o?.a) = 1;\n",
      messageIncludes: "Invalid assignment target",
      line: 2,
      column: 5,
    },
    {
      desc: "logical assignment to a parenthesized optional chain",
      source: "const o = {};\n(o?.a) ??= 1;\n",
      messageIncludes: "Invalid assignment target",
      line: 2,
      column: 5,
    },
    {
      desc: "increment of a parenthesized optional chain",
      source: "const o = {};\n((o?.a))++;\n",
      messageIncludes: "Invalid target for increment/decrement",
      line: 2,
      column: 9,
    },
    {
      desc: "array destructuring into a parenthesized optional chain",
      source: "const o = {};\n[(o?.a)] = [];\n",
      messageIncludes: "Invalid destructuring target",
      line: 2,
      column: 6,
    },
    {
      desc: "object destructuring into a parenthesized optional chain",
      source: "const o = {};\n({ x: (o?.a) } = {});\n",
      messageIncludes: "Invalid destructuring target",
      line: 2,
      column: 11,
    },
    {
      desc: "for...of loop over a parenthesized optional chain",
      source: "const o = {};\nfor ((o?.a) of []) {}\n",
      messageIncludes: "Invalid destructuring target",
      line: 2,
      column: 10,
    },
    {
      desc: "unparenthesized optional chain as a template tag",
      source: "const o = {};\no?.a.b`x`;\n",
      messageIncludes: "Optional chains cannot be used as unparenthesized template tags",
      line: 2,
      column: 7,
    },
    {
      desc: "too many arguments in one call",
      source: `const f = () => {};\nf(${Array(65536).fill("0").join(",")});\n`,
      messageIncludes: "Too many arguments in one call: more than 65535",
      line: 2,
      column: 1,
    },
    {
      desc: "new with import()",
      source: "const a = 1;\nnew import('./a.js');\n",
      messageIncludes: "Cannot use new with import",
      line: 2,
      column: 5,
    },
    {
      desc: "new with import().member()",
      source: "const a = 1;\nnew import('./a.js').foo();\n",
      messageIncludes: "Cannot use new with import",
      line: 2,
      column: 5,
    },
    {
      desc: "shorthand property initializer in object literal",
      source: "const o = {\n  a = 1\n};\n",
      messageIncludes: "Invalid shorthand property initializer",
      line: 2,
      column: 3,
    },
    {
      desc: "duplicate __proto__ fields in object literal",
      source: "const o = {\n  __proto__: null,\n  __proto__: null\n};\n",
      messageIncludes: "Duplicate __proto__ fields are not allowed in object literals",
      line: 3,
      column: 3,
    },
    {
      desc: "too many substitutions in tagged template",
      source: `const t = () => {};\nt\`${Array(65535).fill("${0}").join("")}\`;\n`,
      messageIncludes: "Too many substitutions in one tagged template: more than 65534",
      line: 2,
      column: 2,
    },
    {
      desc: "invalid regular expression literal",
      source: "const r =\n  /(?<a>x)(?<a>y)/;\n",
      messageIncludes: "Invalid regular expression",
      line: 2,
      column: 3,
    },
    {
      desc: "yield in class static block inside generator",
      source: "const o = {\n  *g() {\n    class C {\n      static {\n        yield 1;\n      }\n    }\n  }\n};\n",
      messageIncludes: "Unexpected yield expression here",
      line: 5,
      column: 9,
    },
    {
      desc: "await in class static block inside async function",
      source: "const f = async () => {\n  class C {\n    static {\n      await 1;\n    }\n  }\n};\n",
      messageIncludes: "await is not allowed in a class static block",
      line: 4,
      column: 7,
    },
    // An async arrow in a static block has an await of its own (#3195), which reaches neither the block of a class
    // inside that arrow, nor a plain arrow beside it, nor the arrow's own parameters.
    {
      desc: "await in the static block of a class inside an async arrow in a static block",
      source: "class C {\n  static {\n    async () => { class D { static { await 1; } } };\n  }\n}\n",
      messageIncludes: "await is not allowed in a class static block",
      line: 3,
      column: 38,
    },
    {
      desc: "await in a plain arrow in a static block inside an async function",
      source: "const f = async () => {\n  class C {\n    static {\n      () => { await 1; };\n    }\n  }\n};\n",
      messageIncludes: "'await' is only valid in async functions and at the top level of modules",
      line: 4,
      column: 15,
    },
    {
      desc: "await in the parameters of an async arrow in a static block",
      source: "class C {\n  static {\n    async (x = await 1) => x;\n  }\n}\n",
      messageIncludes: "await is not allowed in function parameters",
      line: 3,
      column: 11,
    },
    // ES2026 §15.3 ArrowParameters[?Await]: a plain arrow's parameters directly in a static block are the block's
    // code, so an await there is the block's error, at the await, and not a name with something unexpected after it.
    {
      desc: "await in a plain arrow's parameter default in a static block",
      source: "class C {\n  static {\n    (x = await 1) => x;\n  }\n}\n",
      messageIncludes: "await is not allowed in a class static block",
      line: 3,
      column: 10,
    },
    {
      desc: "await in a plain arrow's object pattern default in a static block",
      source: "class C {\n  static {\n    ({ a = await 1 }) => a;\n  }\n}\n",
      messageIncludes: "await is not allowed in a class static block",
      line: 3,
      column: 12,
    },
    {
      desc: "await in a plain arrow's array pattern default in a static block",
      source: "class C {\n  static {\n    ([a = await 1]) => a;\n  }\n}\n",
      messageIncludes: "await is not allowed in a class static block",
      line: 3,
      column: 11,
    },
    {
      desc: "await in a plain arrow's computed pattern key in a static block",
      source: "class C {\n  static {\n    ({ [await 1]: a }) => a;\n  }\n}\n",
      messageIncludes: "await is not allowed in a class static block",
      line: 3,
      column: 9,
    },
    {
      desc: "await in a nested plain arrow's parameter default in a static block",
      source: "class C {\n  static {\n    (x = (y = await 1) => y) => x;\n  }\n}\n",
      messageIncludes: "await is not allowed in a class static block",
      line: 3,
      column: 15,
    },
    {
      desc: "await in a computed class key in a plain arrow's parameters in a static block",
      source: "class C {\n  static {\n    (x = class { [await 1]() {} }) => x;\n  }\n}\n",
      messageIncludes: "await is not allowed in a class static block",
      line: 3,
      column: 19,
    },
    {
      desc: "await before a parenthesis in a plain arrow's parameter default in a static block",
      source: "class C {\n  static {\n    (x = await (1)) => x;\n  }\n}\n",
      messageIncludes: "await is not allowed in a class static block",
      line: 3,
      column: 10,
    },
    {
      desc: "await in a plain arrow's parameter default in a static block in module code",
      source: "class C {\n  static {\n    (x = await 1) => x;\n  }\n}\n",
      args: ["--source-type=module"],
      messageIncludes: "await is not allowed in a class static block",
      line: 3,
      column: 10,
    },
    {
      desc: "await in a plain arrow's parameters in a static block inside an async function",
      source: "const f = async () => {\n  class C {\n    static {\n      (x = await 1) => x;\n    }\n  }\n};\n",
      messageIncludes: "await is not allowed in a class static block",
      line: 4,
      column: 12,
    },
    // The arrow's body is not the block's code: it has no await, and the message is the one for that.
    {
      desc: "await in a plain arrow's body beside its parameters in a static block",
      source: "class C {\n  static {\n    (x = 1) => { await 1; };\n  }\n}\n",
      messageIncludes: "'await' is only valid in async functions and at the top level of modules",
      line: 3,
      column: 18,
    },
    // A field initializer runs as a method of its own, where await is a name, in a static block and at the top level of
    // a module too (#2839).
    {
      desc: "await in an instance field at the top level of a module",
      source: "class O { x = await 1; }\n",
      args: ["--source-type=module"],
      messageIncludes: "await is not allowed in a class field initializer",
      line: 1,
      column: 15,
    },
    {
      desc: "await in a static field at the top level of a module",
      source: "class O { static x = await 1; }\n",
      args: ["--source-type=module"],
      messageIncludes: "await is not allowed in a class field initializer",
      line: 1,
      column: 22,
    },
    {
      desc: "await in a private field at the top level of a module",
      source: "class O { #p = await 1; }\n",
      args: ["--source-type=module"],
      messageIncludes: "await is not allowed in a class field initializer",
      line: 1,
      column: 16,
    },
    {
      desc: "await in an accessor field at the top level of a module",
      source: "class O { accessor x = await 1; }\n",
      args: ["--source-type=module"],
      messageIncludes: "await is not allowed in a class field initializer",
      line: 1,
      column: 24,
    },
    {
      desc: "await in a parenthesized field initializer at the top level of a module",
      source: "class O { x = (await 1); }\n",
      args: ["--source-type=module"],
      messageIncludes: "await is not allowed in a class field initializer",
      line: 1,
      column: 16,
    },
    {
      desc: "await in an array in a field initializer at the top level of a module",
      source: "class O { static s = [await 2]; }\n",
      args: ["--source-type=module"],
      messageIncludes: "await is not allowed in a class field initializer",
      line: 1,
      column: 23,
    },
    // In a Script the name is valid and the token after it is not. The rows pin that reading and a position, not the
    // message's wording.
    {
      desc: "await in a field initializer, read as a Script",
      source: "class O { x = await 1; }\n",
      messageIncludes: "await is not allowed in a class field initializer",
      line: 1,
      column: 15,
    },
    {
      desc: "await in a field initializer in a static block",
      source: "class C { static { class D { y = await 1; } } }\n",
      messageIncludes: "await is not allowed in a class field initializer",
      line: 1,
      column: 34,
    },
    // A class in the parameters evaluates its heritage, computed keys and decorators in them.
    {
      desc: "await in a class heritage in the parameters of an async arrow in a static block",
      source: "class C {\n  static {\n    async (x = class extends (await 1) {}) => x;\n  }\n}\n",
      messageIncludes: "await is not allowed in function parameters",
      line: 3,
      column: 11,
    },
    {
      desc: "await in a computed class key in the parameters of an async arrow under a plain one in a static block",
      source: "class C {\n  static {\n    () => async (x = class { [await 1]() {} }) => x;\n  }\n}\n",
      messageIncludes: "await is not allowed in function parameters",
      line: 3,
      column: 17,
    },
    {
      desc: "await in a computed static field key in the parameters of an async arrow",
      source: "async (x = class { static [await 1] = 2 }) => x;\n",
      messageIncludes: "await is not allowed in function parameters",
      line: 1,
      column: 7,
    },
    {
      desc: "await in a class decorator in the parameters of an async arrow",
      source: "async (x = @(await 1) class {}) => x;\n",
      messageIncludes: "await is not allowed in function parameters",
      line: 1,
      column: 7,
    },
    {
      desc: "await in a member decorator in the parameters of an async arrow",
      source: "async (x = class { @(await 1) m() {} }) => x;\n",
      messageIncludes: "await is not allowed in function parameters",
      line: 1,
      column: 7,
    },
    {
      desc: "yield in a computed class key in a generator method's parameters",
      source: "({ *g(x = class { [yield 1]() {} }) {} });\n",
      messageIncludes: "yield is not allowed in function parameters",
      line: 1,
      column: 4,
    },
    {
      desc: "bare super expression",
      source: "class C extends Object {\n  m() {\n    const x = super;\n  }\n}\n",
      messageIncludes: "'super' keyword unexpected here",
      line: 3,
      column: 15,
    },
    {
      desc: "super private member access",
      source: "class C extends Object {\n  #x = 1;\n  m() {\n    return super.#x;\n  }\n}\n",
      messageIncludes: "'super' keyword unexpected here",
      line: 4,
      column: 12,
    },
    {
      desc: "object rest with default initializer in destructuring assignment",
      source: "let o = {};\n({ ...o.x = 1 } = {});\n",
      messageIncludes: "Rest element may not have a default initializer",
      line: 2,
      column: 4,
    },
    {
      desc: "array rest with member target default in destructuring assignment",
      source: "let o = {};\n[...o.x = 1] = [];\n",
      messageIncludes: "Rest element may not have a default initializer",
      line: 2,
      column: 2,
    },
    {
      desc: "export of undefined local binding",
      source: "const a = 1;\nexport { missing };\n",
      messageIncludes: "Export 'missing' is not defined in module",
      line: 2,
      column: 10,
    },
    {
      desc: "duplicate script-companion import binding",
      source: "import { a } from './m.js';\nimport { a } from './m.js';\n",
      args: ["--source-type=script"],
      messageIncludes: "Identifier 'a' has already been declared",
      line: 2,
      column: 10,
    },
    {
      desc: "import binding named eval",
      source: "const a = 1;\nimport { x as eval } from './m.js';\n",
      messageIncludes: "Unexpected eval or arguments in strict mode",
      line: 2,
      column: 15,
    },
    {
      desc: "duplicate local export name",
      source: "const x = 1;\nexport { x };\nexport { x };\n",
      messageIncludes: "Duplicate export of 'x'",
      line: 3,
      column: 10,
    },
    {
      desc: "duplicate indirect re-export name",
      source: "export { x } from './a.js';\nexport { x } from './b.js';\n",
      messageIncludes: "Duplicate export of 'x'",
      line: 2,
      column: 10,
    },
    // From 16 names on a module's export names are found through a table (#3001): the first duplicate is still the
    // one reported, at its own position, whichever of the earlier names it repeats.
    {
      desc: "duplicate local export name among 40 exports",
      source: `${Array.from({ length: 40 }, (_, i) => `export const k${i} = ${i};`).join("\n")}\nexport { k7 };\nexport { k9 };\n`,
      messageIncludes: "Duplicate export of 'k7'",
      line: 41,
      column: 10,
    },
    {
      desc: "the first duplicate in an export list of 40 names",
      source: `${Array.from({ length: 40 }, (_, i) => `const k${i} = ${i};`).join("\n")}\nexport {\n${Array.from({ length: 40 }, (_, i) => `  k${i},`).join("\n")}\n  k39,\n  k0,\n};\n`,
      messageIncludes: "Duplicate export of 'k39'",
      line: 82,
      column: 3,
    },
    {
      desc: "duplicate alias among 40 exports",
      source: `const v = 1;\n${Array.from({ length: 40 }, (_, i) => `export { v as a${i} };`).join("\n")}\nexport { v as a20 };\n`,
      messageIncludes: "Duplicate export of 'a20'",
      line: 42,
      column: 10,
    },
    {
      desc: "duplicate indirect re-export name among 40 re-exports",
      source: `export { ${Array.from({ length: 40 }, (_, i) => `k${i}`).join(", ")} } from './a.js';\nexport { k31 } from './b.js';\n`,
      messageIncludes: "Duplicate export of 'k31'",
      line: 2,
      column: 10,
    },
    {
      desc: "a local export that repeats one of 40 re-exported names",
      source: `export { ${Array.from({ length: 40 }, (_, i) => `k${i}`).join(", ")} } from './a.js';\nexport const k12 = 1;\n`,
      messageIncludes: "Duplicate export of 'k12'",
      line: 2,
      column: 14,
    },
    {
      desc: "duplicate default export",
      source: "export default 1;\nexport default 2;\n",
      messageIncludes: "Duplicate export of 'default'",
      line: 2,
      column: 1,
    },
    {
      desc: "detected module with compiler early error",
      source: "export const x = 1;\nclass C {\n  constructor() {}\n  constructor() {}\n}\n",
      messageIncludes: "A class may only have one constructor",
      line: 4,
      column: 3,
    },
    {
      desc: "catch parameter reserved word on one line",
      source: "function* g() {\n  try {} catch (yield) {}\n}\n",
      args: ["--compat-function"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 2,
      column: 17,
    },
    {
      desc: "catch parameter reserved word across lines",
      source: "function* g() {\n  try {} catch (\n    yield) {}\n}\n",
      args: ["--compat-function"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 3,
      column: 5,
    },
    {
      desc: "destructured catch parameter reserved word across lines",
      source: "function* g() {\n  try {} catch (\n    [a, yield]) {}\n}\n",
      args: ["--compat-function"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 3,
      column: 9,
    },
    {
      desc: "multi-line undefined local export specifier",
      source: "const a = 1;\nexport {\n  a,\n  missing\n};\n",
      messageIncludes: "Export 'missing' is not defined in module",
      line: 4,
      column: 3,
    },
    {
      desc: "multi-line undefined local export specifier after type-only specifier",
      source: "const a = 1;\nexport {\n  type T,\n  a,\n  missing\n};\n",
      messageIncludes: "Export 'missing' is not defined in module",
      line: 5,
      column: 3,
    },
    {
      desc: "multi-line import specifier named eval",
      source: "import {\n  x as eval\n} from './m.js';\n",
      messageIncludes: "Unexpected eval or arguments in strict mode",
      line: 2,
      column: 8,
    },
    {
      desc: "multi-line namespace import named eval",
      source: "import\n  * as eval\nfrom './m.js';\n",
      messageIncludes: "Unexpected eval or arguments in strict mode",
      line: 2,
      column: 8,
    },
    {
      desc: "multi-line default import named eval",
      source: "import\n  eval\nfrom './m.js';\n",
      messageIncludes: "Unexpected eval or arguments in strict mode",
      line: 2,
      column: 3,
    },
    {
      desc: "multi-line duplicate local export across statements",
      source: "const x = 1, y = 2;\nexport { x };\nexport {\n  y as x\n};\n",
      messageIncludes: "Duplicate export of 'x'",
      line: 4,
      column: 3,
    },
    {
      desc: "multi-line duplicate indirect re-export specifier",
      source: "export { x } from './a.js';\nexport {\n  a,\n  y as x\n} from './b.js';\n",
      messageIncludes: "Duplicate export of 'x'",
      line: 4,
      column: 3,
    },
    {
      desc: "multi-line duplicate namespace re-export",
      source: "export const ns = 1;\nexport * as\n  ns from './m.js';\n",
      messageIncludes: "Duplicate export of 'ns'",
      line: 3,
      column: 3,
    },
    {
      desc: "multi-line let declarator list with reserved word",
      source: "function* g() {\n  let a = 1,\n    b = 2,\n    yield = 3;\n}\n",
      args: ["--compat-function"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 4,
      column: 5,
    },
    {
      desc: "multi-line var declarator list with reserved word",
      source: "function* g() {\n  var a = 1,\n    b = 2,\n    yield = 3;\n}\n",
      args: ["--compat-function", "--compat-var"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 4,
      column: 5,
    },
    {
      desc: "multi-line for-of binding with reserved word",
      source: "for (let\n  yield of []) {}\n",
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 2,
      column: 3,
    },
    {
      desc: "multi-line for-in var binding with reserved word",
      source: "function* g() {\n  for (var\n    yield in {}) {}\n}\n",
      args: ["--compat-function", "--compat-var", "--compat-for-in-loop"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 3,
      column: 5,
    },
    {
      desc: "multi-line new with import()",
      source: "const a = 1;\nnew\n  import('./a.js');\n",
      messageIncludes: "Cannot use new with import",
      line: 3,
      column: 3,
    },
    {
      desc: "stacked reserved labels report the first label in source order",
      source: '"use strict";\nprivate: public: ;\n',
      args: ["--compat-label"],
      messageIncludes: "Unexpected strict mode reserved word 'private'",
      line: 2,
      column: 1,
    },
    {
      desc: "multi-line assignment to reserved word",
      source: "const a = 1;\nyield =\n  foo(1);\n",
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 2,
      column: 1,
    },
    {
      desc: "multi-line compound assignment to reserved word",
      source: "const a = 1;\nyield\n  += foo(1);\n",
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 2,
      column: 1,
    },
    {
      desc: "multi-line global var initializer with reserved word",
      source: "const a = 1;\nvar\n  yield =\n    foo(1);\n",
      args: ["--compat-var"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 3,
      column: 3,
    },
    {
      desc: "multi-line destructuring assignment target with reserved word",
      source: "let b;\n[b,\n  yield] = [];\n",
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 3,
      column: 3,
    },
    {
      desc: "multi-line match binding with reserved word",
      source: "const x = 1;\nmatch (x) {\n  when (1): 0,\n  when (const\n    yield): 1\n}\n",
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 5,
      column: 5,
    },
    {
      desc: "multi-line match as binding with reserved word",
      source: "const x = 1;\nmatch (x) {\n  when (1): 0,\n  when (2 as\n    yield): 1\n}\n",
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 5,
      column: 5,
    },
    {
      desc: "multi-line for-in let binding with reserved word",
      source: "for (let\n  yield\n  in {}) {}\n",
      args: ["--compat-for-in-loop"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 2,
      column: 3,
    },
    {
      desc: "multi-line global var for-in binding with reserved word",
      source: "const obj = {};\nfor (var\n  yield in\n    obj) {}\n",
      args: ["--compat-var", "--compat-for-in-loop"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 3,
      column: 3,
    },
    {
      desc: "multi-line global var for-of binding with reserved word",
      source: "const arr = [];\nfor (var\n  yield of\n    arr) {}\n",
      args: ["--compat-var"],
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 3,
      column: 3,
    },
    {
      desc: "duplicate script-companion import after merged duplicate in same declaration",
      source: 'import { b } from "./m2.js";\nimport { a, a,\n  b } from "./m2.js";\n',
      args: ["--source-type=script"],
      messageIncludes: "Identifier 'b' has already been declared",
      line: 3,
      column: 3,
    },
    {
      desc: "multi-line class declaration with reserved word name",
      source: "const k = 1;\nclass\n  yield {}\n",
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 3,
      column: 3,
    },
    {
      desc: "multi-line class expression with reserved word name",
      source: "const k = 1;\nconst C = class\n  yield {};\n",
      args: ["--compat-non-strict-mode"],
      messageIncludes: "Unexpected strict mode reserved word 'yield'",
      line: 3,
      column: 3,
    },
    {
      desc: "multi-line class named await in class static block",
      source: "class C {\n  static {\n    class\n      await {}\n  }\n}\n",
      messageIncludes: "Unexpected reserved word 'await'",
      line: 4,
      column: 7,
    },
    {
      desc: "multi-line enum declaration with reserved word name",
      source: "const z = 0;\nenum\n  yield {}\n",
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 3,
      column: 3,
    },
    {
      desc: "multi-line enum named await in class static block",
      source: "class C {\n  static {\n    enum\n      await {}\n  }\n}\n",
      messageIncludes: "Unexpected reserved word 'await'",
      line: 4,
      column: 7,
    },
    {
      desc: "multi-line duplicate export of class",
      source: "const x = 1; export { x as A };\nexport class\n  A {}\n",
      messageIncludes: "Duplicate export of 'A'",
      line: 3,
      column: 3,
    },
    {
      desc: "multi-line duplicate export of enum",
      source: "const x = 1; export { x as E };\nexport enum\n  E {}\n",
      messageIncludes: "Duplicate export of 'E'",
      line: 3,
      column: 3,
    },
    {
      desc: "multi-line decorated class with reserved word name",
      source: "const d = (c) => c;\n@d\nclass\n  yield {}\n",
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 4,
      column: 3,
    },
    {
      desc: "multi-line export default class with reserved word name",
      source: "export default class\n  yield {}\n",
      messageIncludes: "Unexpected reserved word 'yield'",
      line: 2,
      column: 3,
    },
  ];

  for (const c of earlyCases) {
    assertSyntaxError(c.source, c.desc, c.args, {
      messageIncludes: c.messageIncludes,
      line: c.line,
      column: c.column,
    });
  }

  // Module-goal entry from stdin reports <stdin> as fileName, matching parser errors.
  assertSyntaxError("export const a = 1;\nnew.target;\n", "module-goal entry from stdin keeps <stdin> as fileName", undefined, {
    messageIncludes: "new.target expression is not allowed here",
    line: 2,
    column: 1,
    fileName: "<stdin>",
  });

  // Imported module early error names the imported file (both static and uncaught dynamic),
  // caught dynamic import keeps the script-visible SyntaxError unchanged, JSX translates
  // through the source map, and GocciaTestRunner formats the error with location and caret.
  // The engine names an imported module by its resolved path, so the expected
  // names come from the native realpath: it resolves macOS's /var symlink and
  // expands the 8.3 short names (RUNNER~1) a Windows temp directory can have.
  const dir = realpathSync.native(mkdtemp("goccia-early-err-"));
  try {
    const depPath = join(dir, "dup-ctor.js");
    const entryPath = join(dir, "entry.js");
    const dynEntryPath = join(dir, "dyn-entry.js");
    const dynCatchPath = join(dir, "dyn-catch.js");
    const jsxPath = join(dir, "comp.jsx");
    const jsxModPath = join(dir, "m.js");
    const jsxReExportPath = join(dir, "reexport.jsx");
    const jsxImportEvalPath = join(dir, "import-eval.jsx");
    const jsxImportEntryPath = join(dir, "import-jsx-entry.js");
    const jsxUndefExportPath = join(dir, "undef-export.jsx");
    writeFileSync(depPath, "class C {\n  constructor() {}\n  constructor() {}\n}\n");
    writeFileSync(entryPath, 'import "./dup-ctor.js";\n');
    writeFileSync(dynEntryPath, 'await import("./dup-ctor.js");\n');
    writeFileSync(
      dynCatchPath,
      'try {\n  await import("./dup-ctor.js");\n} catch (e) {\n' +
      '  console.log(e.name + "|" + e.message + "|" + Object.getOwnPropertyNames(e).join(","));\n}\n',
    );
    writeFileSync(
      jsxPath,
      "const h = () => null;\nconst el = <div>\n  <span>hello</span>\n</div>;\n" +
      "class C {\n  constructor() {}\n  constructor() {}\n}\n",
    );
    writeFileSync(jsxModPath, "export const x = 1;\n");
    writeFileSync(
      jsxReExportPath,
      "const el = <div>\n  <span/>\n</div>;\n" +
      'export { x } from "./m.js";\nexport { x } from "./m.js";\n',
    );
    writeFileSync(
      jsxImportEvalPath,
      "const el = <div>\n  <span/>\n</div>;\n" +
      'import {\n  x as eval\n} from "./m.js";\n',
    );
    writeFileSync(jsxImportEntryPath, 'import "./import-eval.jsx";\n');
    writeFileSync(
      jsxUndefExportPath,
      "const el = <div>\n  <span/>\n</div>;\n" +
      "export {\n  missing\n};\n",
    );

    assertSyntaxError("", "static import of module with early error", [entryPath], {
      messageIncludes: "A class may only have one constructor",
      line: 3,
      column: 3,
      fileName: depPath,
    });
    assertSyntaxError("", "uncaught dynamic import of module with early error", [dynEntryPath], {
      messageIncludes: "A class may only have one constructor",
      line: 3,
      column: 3,
      fileName: depPath,
    });
    assertSyntaxError("", "JSX file early error mapped to original source line", [jsxPath], {
      messageIncludes: "A class may only have one constructor",
      line: 7,
      column: 3,
      fileName: jsxPath,
    });
    assertSyntaxError("", "JSX module duplicate re-export mapped once to original source", [jsxReExportPath], {
      messageIncludes: "Duplicate export of 'x'",
      line: 5,
      column: 10,
      fileName: jsxReExportPath,
    });
    assertSyntaxError("", "JSX module import named eval mapped once to original source", [jsxImportEvalPath], {
      messageIncludes: "Unexpected eval or arguments in strict mode",
      line: 5,
      column: 8,
      fileName: jsxImportEvalPath,
    });
    assertSyntaxError("", "static import of JSX module with import named eval mapped once", [jsxImportEntryPath], {
      messageIncludes: "Unexpected eval or arguments in strict mode",
      line: 5,
      column: 8,
      fileName: jsxImportEvalPath,
    });
    assertSyntaxError("", "JSX module undefined export mapped once to original source", [jsxUndefExportPath], {
      messageIncludes: "Export 'missing' is not defined in module",
      line: 5,
      column: 3,
      fileName: jsxUndefExportPath,
    });

    // An error on the line where an element ends names its own token (#2753).
    const jsxSameLine: Array<[string, string, number, number]> = [
      ["an element with attributes", 'const e = <p a="1" b="2">x</p>; let 1 = 2;\n', 1, 37],
      ["an element without attributes", "const e = <p>x</p>; let 1 = 2;\n", 1, 25],
      ["a fragment", "const e = <><b>x</b></>; let 1 = 2;\n", 1, 30],
      ["two elements", "const e = <p>x</p>; const g = <i>y</i>; let 1 = 2;\n", 1, 45],
      ["an element over three lines", 'const e = (\n  <p a="1"\n     b="2">x</p>); let 1 = 2;\n', 3, 24],
      ["an attribute text over two lines", 'const e = <p\n  d="a\nb">x</p>; let 1 = 2;\n', 3, 15],
      ["an element on the line before", 'const e = <p a="1">x</p>;\nconst f = 1; let 1 = 2;\n', 2, 18],
    ];
    for (const [index, [desc, source, line, column]] of jsxSameLine.entries()) {
      for (const ext of ["jsx", "tsx"]) {
        const path = join(dir, `same-line-${index}.${ext}`);
        writeFileSync(path, source);
        assertSyntaxError("", `error after ${desc} (.${ext})`, [path], {
          message: "Expected variable name",
          line,
          column,
          fileName: path,
        });
      }
    }
    const jsxEarlyPath = join(dir, "same-line-early.jsx");
    writeFileSync(jsxEarlyPath, "const e = <p c={<b>x</b>}>x</p>; const f = 1; const f = 2;\n");
    assertSyntaxError("", "early error after an element inside an attribute", [jsxEarlyPath], {
      messageIncludes: "Identifier 'f' has already been declared",
      line: 1,
      column: 53,
      fileName: jsxEarlyPath,
    });

    const jsxHuman = spawnSync([RUNNER, jsxReExportPath], { stdout: "pipe", stderr: "pipe" });
    const jsxHumanOut = normalizeLineEndings(jsxHuman.stdout.toString() + jsxHuman.stderr.toString());
    if (
      jsxHuman.exitCode !== 1 ||
      !jsxHumanOut.includes(`--> ${jsxReExportPath}:5:10`) ||
      !jsxHumanOut.includes('   5 | export { x } from "./m.js";\n     |          ^\n')
    )
      throw new Error(`JSX module duplicate re-export should print code frame at 5:10, got:\n${jsxHumanOut}`);

    // Relative entry path keeps the relative name on module early errors, matching parser errors.
    const relEarlyPath = join(dir, "rel-early.mjs");
    writeFileSync(relEarlyPath, "export const a = 1;\nnew.target;\n");
    const relProc = spawnSync([resolve(RUNNER), "rel-early.mjs", "--output=json"], {
      cwd: dir,
      stdout: "pipe",
      stderr: "pipe",
    });
    const relJson = JSON.parse(relProc.stdout.toString());
    if (
      relProc.exitCode !== 1 ||
      relJson.error?.type !== "SyntaxError" ||
      relJson.error?.line !== 2 ||
      relJson.error?.column !== 1 ||
      relJson.error?.fileName !== "rel-early.mjs"
    )
      throw new Error(`relative module entry early error should keep relative fileName, got:\n${relProc.stdout.toString()}`);

    const caughtRes = runLoaderJson("", [dynCatchPath]);
    if (caughtRes.exitCode !== 0)
      throw new Error(`caught dynamic import should succeed, got exit ${caughtRes.exitCode}: ${JSON.stringify(caughtRes.json.error)}`);
    if (normalizeLineEndings(caughtRes.json.output) !== "SyntaxError|A class may only have one constructor|message,stack\n")
      throw new Error(`caught dynamic import error changed: ${JSON.stringify(caughtRes.json.output)}`);

    const humanRunner = spawnSync([RUNNER, depPath], { stdout: "pipe", stderr: "pipe" });
    const humanOut = normalizeLineEndings(humanRunner.stdout.toString() + humanRunner.stderr.toString());
    if (
      humanRunner.exitCode !== 1 ||
      !humanOut.includes(`--> ${depPath}:3:3`) ||
      !humanOut.includes("   3 |   constructor() {}\n     |   ^\n")
    )
      throw new Error(`GocciaRunner should format compiler early error with location and caret, got:\n${humanOut}`);

    const testRunner = spawnSync([TESTRUNNER, depPath], { stdout: "pipe", stderr: "pipe" });
    const testOut = normalizeLineEndings(testRunner.stdout.toString() + testRunner.stderr.toString());
    if (
      testRunner.exitCode !== 1 ||
      !testOut.includes(`--> ${depPath}:3:3`) ||
      !testOut.includes("   3 |   constructor() {}\n     |   ^\n")
    )
      throw new Error(`GocciaTestRunner should format compiler early error with location and caret, got:\n${testOut}`);
  } finally {
    clean(dir);
  }

  // Caught Function constructor early error preserves name, message, and own properties.
  {
    const res = runLoaderJson(
      'try {\n  new Function("class C {\\n  constructor() {}\\n  constructor() {}\\n}");\n} catch (e) {\n' +
      '  console.log(e.name + "|" + e.message + "|" + Object.getOwnPropertyNames(e).join(","));\n}\n',
      ["--unsafe-function-constructor"],
    );
    if (res.exitCode !== 0)
      throw new Error(`caught Function early error should succeed, got exit ${res.exitCode}: ${JSON.stringify(res.json.error)}`);
    if (normalizeLineEndings(res.json.output) !== "SyntaxError|A class may only have one constructor|message,stack\n")
      throw new Error(`caught Function early error changed: ${JSON.stringify(res.json.output)}`);
  }
}

// -- Namespaces (#1551) --------------------------------------------------------
// A namespace body runs as the function tsc emits for it, so what TypeScript
// refuses there (this, arguments, new.target, return, export forms other than
// a declaration) is a SyntaxError before any code runs. A namespace merges with
// an earlier function, class or namespace of its name, never with a let, const
// or later class, and never adds to an enum, which is frozen once declared
// (ADR 0305).

console.log("Namespaces...");
{
  const start = 'console.log("start");\n';
  const exportForm = "Export declarations are not permitted in a namespace";
  const declared = "Identifier 'N' has already been declared";
  const lexical = "Lexical declaration cannot appear in a single-statement context";
  const cases: [string, string, string, number, number, string[]][] = [
    ["this in a namespace body", "namespace N {\n  const t = this;\n}\n", "'this' cannot be referenced in a namespace body", 3, 13, []],
    ["this in an arrow function in a namespace body", "namespace N { const f = () => this; }\n",
      "'this' cannot be referenced in a namespace body", 2, 31, []],
    ["arguments in a namespace body", "namespace N { const a = arguments; }\n",
      "'arguments' cannot be referenced in a namespace body", 2, 25, []],
    ["new.target in a namespace body", "namespace N { const t = new.target; }\n",
      "new.target cannot be used in a namespace body", 2, 25, []],
    ["return in a namespace body", "namespace N { return; }\n", "Illegal return statement", 2, 15, []],
    ["export default in a namespace", "namespace N { export default 1; }\n", exportForm, 2, 15, []],
    ["an export list in a namespace", "namespace N { const x = 1; export { x }; }\n", exportForm, 2, 28, []],
    ["a re-export in a namespace", 'namespace N { export * from "./m.ts"; }\n', exportForm, 2, 15, ["--source-type=module"]],
    ["a let before a namespace of its name", "let N = 1;\nnamespace N { export const x = 1; }\n", declared, 3, 11, []],
    ["a let after a namespace of its name", "namespace N { export const x = 1; }\nlet N = 1;\n", declared, 3, 5, []],
    ["a class after a namespace of its name", "namespace N { export const x = 1; }\nclass N {}\n", declared, 3, 1, []],
    ["a namespace after an enum of its name", "enum N { A }\nnamespace N { export const x = 1; }\n",
      "Namespace 'N' cannot add to the enum of its name: an enum is frozen when its declaration ends", 3, 1, []],
    ["a property of this in a namespace body", "namespace N { export const v = this.x; }\n",
      "'this' cannot be referenced in a namespace body", 2, 32, []],
    ["typeof this in a namespace body", "namespace N { console.log(typeof this); }\n",
      "'this' cannot be referenced in a namespace body", 2, 34, []],
    ["a method call on this in a namespace body", "namespace N { this.m(); }\n",
      "'this' cannot be referenced in a namespace body", 2, 15, []],
    ["a namespace as an if statement's body", "if (true) namespace N { export const a = 1; }\n", lexical, 2, 11, []],
    ["a namespace as an else clause", "if (false) {} else namespace N { export const a = 1; }\n", lexical, 2, 20, []],
    ["a namespace as a for-of body", "for (const x of [1]) namespace N { export const a = x; }\n", lexical, 2, 22, []],
    ["a namespace as an if statement's body in a function",
      "const f = () => { if (true) namespace N { export const a = 1; } };\n", lexical, 2, 29, []],
    ["an enum as an if statement's body", "if (true) enum E { A }\n", lexical, 2, 11, []],
    ["export = in a namespace", "namespace N { export = 1; }\n", exportForm, 2, 15, []],
    ["export import in a namespace", "namespace N { export import X = Y; }\n", exportForm, 2, 15, []],
    ["export type of a list in a namespace", "namespace N { export type { }; }\n", exportForm, 2, 15, []],
    ["an import in a namespace", 'namespace N { import x from "./a.ts"; }\n',
      "An import declaration may only appear at the top level of a module", 2, 15, []],
    ["a const before a namespace of its name", "const N = 1;\nnamespace N { export const x = 1; }\n", declared, 3, 11, []],
    ["a var before a namespace of its name", "var N = 1;\nnamespace N { export const x = 1; }\n", declared, 3, 11,
      ["--compat-var"]],
    ["an enum after a namespace of its name", "namespace N { export const x = 1; }\nenum N { A }\n", declared, 3, 6, []],
    ["an exported enum in a second block of a namespace",
      "namespace N { export enum E { A } }\nnamespace N { export enum E { B = 1 } }\n",
      "Enum 'E' is already exported by another block of this namespace, and an enum is frozen when its declaration ends",
      3, 22, []],
    ["an exported namespace after another block's exported enum",
      "namespace N { export enum E { A } }\nnamespace N { export namespace E { export const x = 1; } }\n",
      "Namespace 'E' cannot add to the enum of its name: an enum is frozen when its declaration ends", 3, 22, []],
    ["a labelled namespace", "foo: namespace N { export const x = 1; }\n", "Invalid labeled declaration", 2, 1,
      ["--compat-label"]],
    ["an export list's name before an exported namespace", "const foo = 1;\nexport { foo as N };\nexport namespace N { export const x = 1; }\n",
      "Duplicate export of 'N'", 4, 8, ["--source-type=module"]],
  ];
  for (const [desc, source, message, line, column, args] of cases) {
    assertSyntaxError(start + source, desc, args, { messageIncludes: message, line, column });
    const { json } = runLoaderJson(start + source, args);
    if (normalizeLineEndings(json.output) !== "")
      throw new Error(`${desc} should run no code, got output: ${JSON.stringify(json.output)}`);
  }
  const suggestionOf = (source: string) => {
    const res = spawnSync([RUNNER, "-"], { stdin: new TextEncoder().encode(source), stdout: "pipe", stderr: "pipe" });
    return normalizeLineEndings(res.stdout.toString() + res.stderr.toString());
  };
  const enumHint = "Make the values members of the enum, or give the namespace a name of its own";
  const enumOut = suggestionOf("enum N { A }\nnamespace N { export const x = 1; }\n");
  if (!enumOut.includes(`Suggestion: ${enumHint}`))
    throw new Error(`a namespace after an enum of its name should suggest "${enumHint}", got: ${enumOut}`);
  const exportHint = "Export a declaration from a namespace";
  const exportOut = suggestionOf("namespace N { export default 1; }\n");
  if (!exportOut.includes(`Suggestion: ${exportHint}`))
    throw new Error(`export default in a namespace should suggest "${exportHint}", got: ${exportOut}`);
  // A namespace of types alone emits nothing, so it merges with whatever shares its name.
  for (const [desc, source] of [
    ["a namespace of types after an enum of its name", "enum N { A }\nnamespace N { export type T = 1; }\nconsole.log(N.A);\n"],
    ["a namespace of types after a const of its name", "const N = 0;\nnamespace N { export type T = 1; }\nconsole.log(N);\n"],
  ]) {
    const res = runLoaderJson(source, []);
    if (res.exitCode !== 0 || normalizeLineEndings(res.json.output) !== "0\n")
      throw new Error(`${desc} should run, got exit ${res.exitCode}: ${JSON.stringify(res.json)}`);
  }
  // What runs: a namespace after a default-exported class merges with it; delete of an exported name deletes the
  // namespace's property and never a global; a top-level read before the declaration is a ReferenceError; and
  // `namespace` stays a name where no declaration follows it on its line.
  for (const [desc, source, args, expected] of [
    ["a namespace after a default-exported class of its name",
      "export default class C {}\nnamespace C { export const x = 1; }\nconsole.log(C.x);\n", ["--source-type=module"], "1\n"],
    ["delete of an exported name",
      "globalThis.x = 1;\nnamespace N { export let x = 2; export const drop = () => delete x; }\n" +
        "console.log(N.drop(), \"x\" in N, globalThis.x, N.drop());\n",
      ["--compat-non-strict-mode"], "true false 1 true\n"],
    ["namespace as a name on a line of its own", "const namespace = 5;\nnamespace\nconsole.log(namespace + 1);\n",
      ["--compat-asi"], "6\n"],
    ["namespace as a name in an expression", "const namespace = { N: 1 };\nconsole.log(namespace.N);\n", [], "1\n"],
  ] as [string, string, string[], string][]) {
    const res = runLoaderJson(source, args);
    if (res.exitCode !== 0 || normalizeLineEndings(res.json.output) !== expected)
      throw new Error(`${desc} should print ${JSON.stringify(expected)}, got exit ${res.exitCode}: ${JSON.stringify(res.json)}`);
  }
  {
    const res = runLoaderJson("console.log(typeof N);\nnamespace N { export const x = 1; }\n", []);
    if (res.exitCode === 0 || res.json.error?.type !== "ReferenceError" || normalizeLineEndings(res.json.output) !== "")
      throw new Error(`a top-level read before a namespace should be a ReferenceError, got: ${JSON.stringify(res.json)}`);
  }
  // Seventy nested namespaces that each export x: each body reads its own namespace's property.
  {
    const depth = 70;
    let source = "";
    for (let i = 0; i < depth; i++) source += `${i > 0 ? "export " : ""}namespace N${i} { export const x = ${i}; `;
    source += "export const read = () => x; ";
    source += "}".repeat(depth) + "\n";
    let path = "N0";
    for (let i = 1; i < depth; i++) path += `.N${i}`;
    source += `console.log(${path}.read(), ${path}.x);\n`;
    const res = runLoaderJson(source, []);
    if (res.exitCode !== 0 || normalizeLineEndings(res.json.output) !== `${depth - 1} ${depth - 1}\n`)
      throw new Error(`seventy nested namespaces should read their own x, got exit ${res.exitCode}: ${JSON.stringify(res.json)}`);
  }
  // More with statements around one name than the compiler tracks is a SyntaxError, not a write past its table.
  {
    const depth = 65;
    const source = "const o = {};\n" + "with (o) ".repeat(depth) + "x;\n";
    assertSyntaxError(source, "sixty-five with statements around one name", ["--compat-non-strict-mode"],
      { messageIncludes: "Too many with statements around one name: more than 64" });
  }
  // An exported const behind a with statement in the body stays read-only when no with object holds it.
  {
    const res = runLoaderJson(
      "namespace N {\n  export const c = 1;\n  with ({}) { c = 2; }\n}\n", ["--compat-non-strict-mode"]);
    if (res.exitCode === 0 || !JSON.stringify(res.json.error).includes("Assignment to constant variable 'c'"))
      throw new Error(`assigning a namespace's exported const inside a with should throw, got: ${JSON.stringify(res.json)}`);
    const held = runLoaderJson(
      "namespace N {\n  export const c = 1;\n  const o = { c: 0 };\n  with (o) { c = 2; }\n  console.log(o.c, c);\n}\n",
      ["--compat-non-strict-mode"]);
    if (held.exitCode !== 0 || normalizeLineEndings(held.json.output) !== "2 1\n")
      throw new Error(`a with object that holds the name should take the write, got: ${JSON.stringify(held.json)}`);
  }
  // An exported const is read-only from code that runs after the declaration that set it, as tsc reports it.
  const late = suggestionOf("namespace N { export const x = 1; }\nnamespace N { x = 2; }\n");
  if (!late.includes("TypeError: Assignment to constant variable 'x'") || !/:2:19\b/.test(late))
    throw new Error(`assigning a namespace's exported const should throw a TypeError at 2:19, as for any const, got: ${late}`);
}

// -- goccia:ast per-call compat isolation (#1526) -------------------------------

console.log("goccia:ast per-call compat isolation...");
{
  const toolSource =
    'import { parse } from "goccia:ast";\n' +
    'const tree = parse("function f() { var x = 1; }\\n", { compat: ["function", "var"] });\n' +
    'console.log(tree.root.children[0].kind);\n';
  const toolRes = runLoaderJson(toolSource, ["--experimental-ast"]);
  if (toolRes.exitCode !== 0)
    throw new Error(`goccia:ast compat widen should succeed, got exit ${toolRes.exitCode}: ${JSON.stringify(toolRes.json.error)}`);
  if (normalizeLineEndings(toolRes.json.output) !== "FunctionDeclaration\n")
    throw new Error(`goccia:ast compat widen unexpected output: ${JSON.stringify(toolRes.json.output)}`);

  const toolWithOwnFunction =
    'import { parse } from "goccia:ast";\n' +
    'parse("function f() {}\\n", { compat: ["function"] });\n' +
    'function own() { return 1; }\n';
  assertSyntaxError(toolWithOwnFunction,
    "calling script still refuses function declarations in the recommended profile",
    ["--experimental-ast"],
    { messageIncludes: "'function' declarations are not supported" });

  const fnIsolationSource =
    'import { parse } from "goccia:ast";\n' +
    'const r = parse("function f() { var x = 1; while (false) {} return 1 == 1; }\\n", { compat: ["function", "var", "while-loops", "loose-equality"] });\n' +
    'let varErr = "";\n' +
    'try { new Function("var x = 1;"); } catch (e) { varErr = e.name; }\n' +
    'let whileErr = "";\n' +
    'try { new Function("while (false) {}"); } catch (e) { whileErr = e.name; }\n' +
    'let eqErr = "";\n' +
    'try { new Function("return 1 == 1;"); } catch (e) { eqErr = e.name; }\n' +
    'let parseErr = "";\n' +
    'try { parse("function f() {}\\n"); } catch (e) { parseErr = e.name; }\n' +
    'console.log([r.root.children[0].kind, varErr, whileErr, eqErr, parseErr].join("|"));\n';
  const fnRes = runLoaderJson(fnIsolationSource, ["--experimental-ast", "--unsafe-function-constructor"]);
  if (fnRes.exitCode !== 0)
    throw new Error(`goccia:ast compat isolation should succeed, got exit ${fnRes.exitCode}: ${JSON.stringify(fnRes.json.error)}`);
  if (normalizeLineEndings(fnRes.json.output) !== "FunctionDeclaration|SyntaxError|SyntaxError|SyntaxError|SyntaxError\n")
    throw new Error(`goccia:ast compat isolation unexpected output: ${JSON.stringify(fnRes.json.output)}`);

  // Dynamic import after a widened parse still obeys the host's recommended profile.
  const dynDir = mkdtemp("goccia-ast-compat-");
  try {
    const depPath = join(dynDir, "uses-fn.js");
    const entryPath = join(dynDir, "entry.js");
    writeFileSync(depPath, "export function f() { return 1; }\n");
    writeFileSync(
      entryPath,
      'import { parse } from "goccia:ast";\n' +
      'const tree = parse("function f() {}\\n", { compat: ["function"] });\n' +
      'let importErr = "";\n' +
      'try {\n' +
      '  await import("./uses-fn.js");\n' +
      '} catch (e) {\n' +
      '  importErr = e.name;\n' +
      '}\n' +
      'console.log(tree.root.children[0].kind + "|" + importErr);\n',
    );
    const dynRes = runLoaderJson("", ["--experimental-ast", entryPath]);
    if (dynRes.exitCode !== 0)
      throw new Error(`goccia:ast dynamic import isolation should succeed, got exit ${dynRes.exitCode}: ${JSON.stringify(dynRes.json.error)}`);
    if (normalizeLineEndings(dynRes.json.output) !== "FunctionDeclaration|SyntaxError\n")
      throw new Error(`goccia:ast dynamic import isolation unexpected output: ${JSON.stringify(dynRes.json.output)}`);
  } finally {
    clean(dynDir);
  }

  // Script-only modes (non-strict-mode, annex-b) narrow to SyntaxError with compat: [] even when host enables them.
  const narrowScriptSource =
    'import { parse } from "goccia:ast";\n' +
    'const withKind = parse("with (o) { x = 1; }\\n", { module: false }).root.children[0].kind;\n' +
    'const annexKind = parse("<!-- hi\\nconst a = 1;\\n", { module: false }).root.children[0].kind;\n' +
    'let withErr = "";\n' +
    'try { parse("with (o) { x = 1; }\\n", { module: false, compat: [] }); } catch (e) { withErr = e.name; }\n' +
    'let annexErr = "";\n' +
    'try { parse("<!-- hi\\nconst a = 1;\\n", { module: false, compat: [] }); } catch (e) { annexErr = e.name; }\n' +
    'console.log([withKind, annexKind, withErr, annexErr].join("|"));\n';
  const narrowRes = runLoaderJson(narrowScriptSource, ["--experimental-ast", "--compat-non-strict-mode", "--compat-annex-b"]);
  if (narrowRes.exitCode !== 0)
    throw new Error(`goccia:ast script-only narrowing should succeed, got exit ${narrowRes.exitCode}: ${JSON.stringify(narrowRes.json.error)}`);
  if (normalizeLineEndings(narrowRes.json.output) !== "WithStatement|VariableDeclaration|SyntaxError|SyntaxError\n")
    throw new Error(`goccia:ast script-only narrowing unexpected output: ${JSON.stringify(narrowRes.json.output)}`);
}

// -- Arrow parameter defaults with type arguments (#2833) --------------------
console.log("Arrow parameter defaults with malformed type arguments...");
{
  const dir = mkdtemp("goccia-arrow-default-type-args-");
  try {
    const preamble = "const a = true, b = 1, c = 4, d = 2, e = 3; const f = (x) => x;\n";
    // Each source is the second line of the file, reported at the column given.
    const cases: [string, string, string, string, number][] = [
      ["ts", "unclosed new type arguments", "((q = new Map<string, number()) => q)();", 'Expected ")" after expression', 33],
      ["ts", "unclosed call type arguments", "((q = f<string, number(1)) => q)();", 'Expected ")" after expression', 28],
      ["ts", "unclosed as type arguments", "((q = b as Map<string, number) => q)();", 'Unexpected ")" in type syntax', 30],
      ["ts", "unclosed return type arguments", "((q = (b): Map<string, number => d) => q)();", 'Expected ")" after expression', 10],
      ["ts", "empty call type arguments", "((q = f<>()) => q)();", "Expected expression", 9],
      ["ts", "empty new type arguments", "((q = new Map<>()) => q)();", "Expected expression", 15],
      ["ts", "empty slot in as type arguments", "((q = b as Map<, string>) => q)();", 'Expected a type before ","', 16],
      ["ts", "trailing comma in implements type arguments", "((q = class C implements I<string,> {}) => q)();", 'Expected a type after ","', 35],
      // What TypeScript refuses after a new expression's type arguments without a call.
      ["ts", "new type arguments before +", "((q = new Map<string, number> + 1) => q)();", 'Expected ")" after expression', 36],
      ["ts", "new type arguments before !", "((q = new Map<string, number>!) => q)();", "Expected expression", 31],
      ["ts", "new type arguments before .", "((q = new Map<string, number>.size) => q)();", "Expected expression", 30],
      // `(q: T` and `(q? =` can only be parameters, so the error is the default's own.
      ["ts", "unclosed type arguments behind an annotation", "(q: T = a as M<a, b) => q;", 'Unexpected ")" in type syntax', 20],
      ["ts", "unclosed type arguments behind an optional parameter", "(q? = a as M<a, b) => q;", 'Unexpected ")" in type syntax', 18],
      ["ts", "unclosed type arguments behind an annotated pattern", "({ q }: T = a as M<a, b) => q;", 'Unexpected ")" in type syntax', 24],
      ["ts", "a second > after extends type arguments", "(q: T = class extends B<a>>) => q;", 'Expected "{" before class body', 27],
      // A .js file has no type arguments on a call, so `c > (d)` is no parameter and the `=>` is reported.
      ["js", "comparisons that look like a call's type arguments", "((q = f < b, c > (d)) => q)();", 'Expected ")" after expression', 23],
    ];
    for (const [extension, desc, source, message, column] of cases) {
      const path = join(dir, `case.${extension}`);
      writeFileSync(path, `${preamble}${source}\n`);
      assertSyntaxError("", `${desc} in an arrow default (.${extension})`, [path], { message, line: 2, column });
    }
  } finally {
    clean(dir);
  }
}

// -- Type argument lists with a form that is not read ----------------------------

console.log("Type argument lists with a form that is not read...");
{
  const dir = mkdtemp("goccia-type-args-not-read-");
  try {
    // Each list is read as an expression, and the error is what stands where none can.
    const cases: [string, string, string, string, number][] = [
      ["ts", "a parameter with a default in a call's list", "f<(q = 1) => void>(1);", "Expected expression", 18],
      ["js", "a parameter with a default in a new expression's list", "new F<(q = 1) => void>(1);", "Expected expression", 22],
      ["ts", "a destructured key of two expressions", "f<({ [a b]: [c] }: T) => void>(1);", 'Expected "]" after computed property key', 9],
      ["ts", "a destructured key that ends a statement", "f<({ [a; b]: [c] }: T) => void>(1);", 'Expected "]" after computed property key', 8],
      ["ts", "a destructured key with an annotation", "f<({ [a: b]: [c] }: T) => void>(1);", 'Expected "]" after computed property key', 8],
      ["ts", "an empty destructured key", "f<({ []: [c] }: T) => void>(1);", "Expected expression", 7],
      ["ts", "a destructured key of two expressions inside another key", "f<({ [f<({ [a b]: c }: T) => void>(1)]: d }: T) => void>(1);", 'Expected "]" after computed property key', 15],
      ["ts", "a destructured key with an unclosed '(' in a template's substitution", "f<({ [`x${ a ( }y`]: c }: T) => void>(1);", "Expected expression", 16],
      ["ts", "a destructured key with a ')' for a '[' in a template's substitution", "f<({ [`x${ [a) }y`]: c }: T) => void>(1);", 'Expected "]" after array elements', 14],
      ["ts", "a destructured key with a ';' in parentheses in an object type after satisfies", "f<({ [a satisfies { x: (1; b) }]: c }: T) => void>(1);", 'Unexpected ";" in type syntax', 26],
      ["js", "a destructured key of two expressions in a new expression's list", "new F<({ [a b]: [c] }: T) => void>(1);", 'Expected "]" after computed property key', 13],
    ];
    for (const [extension, desc, source, message, column] of cases) {
      const path = join(dir, `case.${extension}`);
      writeFileSync(path, `${source}\n`);
      assertSyntaxError("", `${desc} (.${extension})`, [path], { message, line: 1, column });
    }
  } finally {
    clean(dir);
  }
}

// -- Members and type arguments around a template inside new: refusals ----------

console.log("Members and type arguments around a template inside new: refusals...");
{
  const tmp = mkdtemp("goccia-new-tpl-typeargs-");
  try {
    const cases: Array<[string, string, { message: string; line: number; column: number }]> = [
      [
        "new A<T>.b stays a syntax error",
        "class A {}\nnew A<number>.b;\n",
        { message: "Expected expression", line: 2, column: 14 },
      ],
      [
        "optional chaining after a typed template inside new is refused",
        "const A = (s: TemplateStringsArray) => class {};\nnew A<number>`t`?.x;\n",
        {
          message: "Optional chaining is not allowed in an unparenthesized new expression",
          line: 2,
          column: 17,
        },
      ],
      [
        "optional chaining after an untyped template inside new is refused",
        "const A = () => class {};\nnew A`t`?.x;\n",
        {
          message: "Optional chaining is not allowed in an unparenthesized new expression",
          line: 2,
          column: 9,
        },
      ],
    ];
    for (const [index, [desc, source, expected]] of cases.entries()) {
      for (const extension of source.includes("<") ? ["ts"] : ["ts", "js"]) {
        const file = join(tmp, `case-${index}.${extension}`);
        writeFileSync(file, source);
        for (const flags of [[], ["--compat-asi"]]) {
          assertSyntaxError("", `${desc} (.${extension}, ${mode(flags)})`, [...flags, file], expected);
        }
      }
    }
  } finally {
    clean(tmp);
  }
}

// -- A value's type arguments without a call: refusals ----------------------------

console.log("A value's type arguments without a call: refusals...");
{
  const tmp = mkdtemp("goccia-instantiation-refusals-");
  try {
    const preamble = "const tag = (...v) => v.length, f = tag, xs = [1], o = { a: 1 };\n";
    // Each source with its error in a .ts file and in a .js file, where the
    // list is a comparison and the error stays what it was before #3443.
    type Expected = { message: string; line: number; column: number };
    const cases: Array<[string, string, Expected, Expected]> = [
      [
        "an assignment to it",
        "tag<string> = f;",
        { message: "Invalid assignment target", line: 2, column: 1 },
        { message: "Expected expression", line: 2, column: 13 },
      ],
      [
        "a compound assignment to it",
        "tag<string> += 1;",
        { message: "Invalid assignment target", line: 2, column: 1 },
        { message: "Expected expression", line: 2, column: 13 },
      ],
      [
        "an assignment to it in parentheses",
        "(tag<string>) = f;",
        { message: "Invalid assignment target", line: 2, column: 2 },
        { message: "Expected expression", line: 2, column: 13 },
      ],
      [
        "a logical assignment to it",
        "tag<string> &&= f;",
        { message: "Invalid assignment target", line: 2, column: 1 },
        { message: "Expected expression", line: 2, column: 13 },
      ],
      [
        "a postfix increment of it in parentheses",
        "(tag<string>)++;",
        { message: "Invalid target for increment/decrement", line: 2, column: 14 },
        { message: "Expected expression", line: 2, column: 13 },
      ],
      [
        "it as a for-of loop's target",
        "for (tag<string> of xs);",
        { message: 'Expected "of" or "in" after the left-hand side of a for loop', line: 2, column: 9 },
        { message: 'Expected "of" or "in" after the left-hand side of a for loop', line: 2, column: 9 },
      ],
      // A decorator reads type arguments only before its call's '('.
      [
        "a decorator's type arguments without a call",
        "@tag<string> class C {}",
        { message: "Decorators can only be applied to class declarations", line: 2, column: 5 },
        { message: "Decorators can only be applied to class declarations", line: 2, column: 5 },
      ],
      [
        "an increment of it",
        "++tag<string>;",
        { message: "Invalid target for increment/decrement", line: 2, column: 1 },
        { message: "Expected expression", line: 2, column: 14 },
      ],
      [
        "it as an array pattern's element",
        "[tag<string>] = xs;",
        { message: "Invalid destructuring target", line: 2, column: 2 },
        { message: "Expected expression", line: 2, column: 13 },
      ],
      [
        "it as an object pattern's value",
        "({ a: tag<string> } = o);",
        { message: "Invalid destructuring target", line: 2, column: 7 },
        { message: "Expected expression", line: 2, column: 19 },
      ],
      [
        "it as an arrow function's parameter",
        "(tag<string>) => 1;",
        { message: 'Expected ";" between expressions', line: 2, column: 15 },
        { message: "Expected expression", line: 2, column: 13 },
      ],
      // TypeScript reports a member access after the list (TS1477).
      [
        "a member access after it",
        "tag<string>.length;",
        { message: "Expected expression", line: 2, column: 12 },
        { message: "Expected expression", line: 2, column: 12 },
      ],
      [
        "an optional member access after it",
        "tag<string>?.length;",
        { message: "Expected expression", line: 2, column: 12 },
        { message: "Expected expression", line: 2, column: 12 },
      ],
      [
        "a non-null assertion after it",
        "tag<string>!;",
        { message: "Expected expression", line: 2, column: 13 },
        { message: "Expected expression", line: 2, column: 13 },
      ],
    ];
    for (const [index, [desc, source, inTs, inJs]] of cases.entries()) {
      for (const [extension, expected] of [["ts", inTs], ["js", inJs]] as const) {
        const file = join(tmp, `case-${index}.${extension}`);
        writeFileSync(file, `${preamble}${source}\n`);
        for (const flags of [[], ["--compat-asi"]]) {
          assertSyntaxError("", `${desc} (.${extension}, ${mode(flags)})`, [...flags, file], expected);
        }
      }
    }

    // A for-in loop's target, where for-in loops are on.
    for (const [extension, expected] of [
      ["ts", { message: "Invalid destructuring target", line: 2, column: 6 }],
      ["js", { message: 'Expected "of" or "in" after the left-hand side of a for loop', line: 2, column: 9 }],
    ] as const) {
      const file = join(tmp, `for-in.${extension}`);
      writeFileSync(file, `${preamble}for (tag<string> in o);\n`);
      assertSyntaxError("", `it as a for-in loop's target (.${extension})`, ["--compat-for-in-loop", file], expected);
    }
    // In JavaScript files a decorator's call keeps the error it had before #3523.
    {
      const file = join(tmp, "decorator-call.js");
      writeFileSync(file, `${preamble}@tag<string>() class C {}\n`);
      assertSyntaxError("", "a decorator's call with type arguments (.js)", [file], {
        message: "Decorators can only be applied to class declarations",
        line: 2,
        column: 5,
      });
    }
    // A return-typed arrow whose body holds type arguments with a comma takes
    // the ':' of a case label as the conditional's, as TypeScript does and as
    // with one type argument. Before #3475 the comma ended the body there.
    for (const [extension, body, column] of [
      ["ts", "f<string, number>(x)", 70],
      ["tsx", "f<string, number>(x)", 70],
      ["js", "new Map<string, number>(x)", 76],
      ["jsx", "new Map<string, number>(x)", 76],
      ["mjs", "new Map<string, number>(x)", 76],
    ] as const) {
      const file = join(tmp, `case-label-${extension}.${extension}`);
      writeFileSync(file, `${preamble}switch (1) { case c ? (x): T => ${body} : console.log(1); }\n`);
      assertSyntaxError("", `a case label holding such an arrow (.${extension})`, [file], {
        message: 'Expected ":" after case value',
        line: 2,
        column,
      });
    }
    // Before `as` or `satisfies` the list closes in a .ts file, and the word
    // starts an assertion, as in TypeScript; .js and .tsx files compare.
    for (const word of ["as", "satisfies"]) {
      const source = `const ${word} = 1, a = 1, b = 2;\nconst t = a < b > ${word};\nconsole.log(t);\n`;
      const file = join(tmp, `before-${word}.ts`);
      writeFileSync(file, source);
      assertSyntaxError("", `a list before ${word} (.ts)`, [file], {
        message: `Expected type annotation after "${word}"`,
        line: 2,
        column: 19 + word.length,
      });
      for (const extension of ["js", "tsx"]) {
        const other = join(tmp, `before-${word}.${extension}`);
        writeFileSync(other, source);
        const res = spawnSync([RUNNER, other], { stdout: "pipe", stderr: "pipe" });
        const out = normalizeLineEndings(res.stdout.toString() + res.stderr.toString());
        if (res.exitCode !== 0 || !containsLine(out, "false"))
          throw new Error(`a '<' list before ${word} should compare in a .${extension} file, got ${res.exitCode}: ${out}`);
      }
    }
    // Without --compat-asi a list at the end of a line ends the expression
    // and the next line has no ';' before it; under it, two statements run.
    const file = join(tmp, "line-end.ts");
    writeFileSync(file, `${preamble}const t = tag<string>\nconsole.log(t === tag)\n`);
    assertSyntaxError("", "a list at the end of a line (.ts, no flags)", [file], {
      message: 'Expected ";" after variable declaration',
      line: 3,
      column: 1,
    });
    const res = spawnSync([RUNNER, "--compat-asi", file], { stdout: "pipe", stderr: "pipe" });
    const out = normalizeLineEndings(res.stdout.toString() + res.stderr.toString());
    if (res.exitCode !== 0 || !containsLine(out, "true"))
      throw new Error(`a list at the end of a line should end the statement under --compat-asi, got ${res.exitCode}: ${out}`);
  } finally {
    clean(tmp);
  }
}

console.log("Only a name written bare before => is an arrow's one parameter (#3543)...");
{
  // A name in parentheses, or with an assertion, is no parameter: the group
  // covers no ArrowFormalParameters (ES2026 15.3.1) and TypeScript refuses
  // each (TS1005), so the `=>` is refused where it stands, as after any
  // other expression. `([a]) => 1` and `(x) => 1` keep running
  // (tests/language/expressions/arrow-function/).
  const DECL = 'Expected ";" after variable declaration';
  const every: ReadonlyArray<readonly [string, string, string, number]> = [
    ["a name in two parentheses", "const g = ((x)) => 1;\n", DECL, 17],
    ["a name in three parentheses", "const g = (((x))) => 1;\n", DECL, 19],
    ["a parenthesized name as the first parameter", "const g = ((x), y) => 1;\n", DECL, 20],
    ["a parenthesized name as the second parameter", "const g = (x, (y)) => 1;\n", DECL, 20],
    ["an async arrow with a name in two parentheses", "const g = async ((x)) => 1;\n", DECL, 23],
    ["a pattern in two parentheses", "const g = (([a])) => 1;\n", DECL, 19],
    ["a default in two parentheses", "const g = ((x = 1)) => 1;\n", DECL, 21],
    ["a name in two parentheses as an argument", "f(((x)) => 1);\n", 'Expected ")" after arguments', 9],
    ["a name with a non-null assertion in parentheses", "const g = (x!) => 1;\n", DECL, 16],
    ["a name with a non-null assertion", "const g = x! => 1;\n", DECL, 14],
  ];
  const typeScriptOnly: ReadonlyArray<readonly [string, string, string, number]> = [
    ["a name with type arguments in parentheses", "const g = (f<T>) => 1;\n", DECL, 18],
    ["a name asserted with as", "const g = (x as any) => 1;\n", DECL, 22],
    ["an async arrow's name asserted with as", "const g = async (x as any) => 1;\n", DECL, 28],
    ["a name asserted with satisfies", "const g = (x satisfies any) => 1;\n", DECL, 29],
  ];
  const tmp = mkdtemp("goccia-arrow-parameter-");
  try {
    for (const extension of ["js", "jsx", "ts", "tsx"]) {
      const rows = extension.startsWith("ts") ? [...every, ...typeScriptOnly] : every;
      for (const flags of [[], ["--compat-asi"]]) {
        for (const [desc, source, message, column] of rows) {
          const path = join(tmp, `case.${extension}`);
          writeFileSync(path, source);
          assertSyntaxError("", `${desc} (.${extension} ${flags.join(" ")})`, [...flags, path], {
            message,
            line: 1,
            column,
          });
        }
      }
    }
  } finally {
    clean(tmp);
  }
}

// -- Function and class heads in a return-typed arrow's body in a consequent ---
{
  console.log("A return-typed arrow in a consequent finds the end of a function or class head in its body...");
  // An async function expression's '{' on a line of its own after its return
  // type opens its body, a class's superclass in parentheses is read as any
  // expression is, an asserted value divided in it too, and a function or
  // class expression as a superclass is one operand, its body included, and
  // a template's substitution is read as any expression is. Each runs with
  // automatic semicolon insertion off and on, as outside a conditional.
  const cases: ReadonlyArray<readonly [string, string, string, string[]]> = [
    ["an async function expression with its body on the next line", "ts",
      "const f = true ? (p): T => async function(): void\n{} : 1;\nconsole.log(typeof f);\n", ["--compat-function"]],
    ["a generic class dividing an asserted value in its superclass", "ts",
      "const c = true, x = 2;\nconst f = c ? (p): T =>\n  class<A, B> extends (x as Array<number> / 2) {} : 1;\nconsole.log(typeof f);\n", []],
    ["a class dividing a value in its superclass", "js",
      "const c = true, x = 2;\nconst f = c ? (p) =>\n  class extends (x / 2) {} : 1;\nconsole.log(typeof f);\n", []],
    ["a class whose superclass holds such a conditional", "ts",
      "const c = true;\nconst f = c ? (p): T => class extends (c ? (q): T => class {} : 1) {} : 1;\nconsole.log(typeof f);\n", []],
    ["a class whose superclass is a function expression, its body on the next line", "ts",
      "const f = true ? (p): T => class extends function(): void {}\n{} : 1;\nconsole.log(typeof f(0));\n", ["--compat-function"]],
    ["an asserted value divided in a template's substitution", "ts",
      "const c = true, x = 4;\nconst f = c ? (p): T => `${x as Array<number> / 2}` : 1;\nconsole.log(typeof f);\n", []],
    ["a class whose superclass is a class expression, its body on the next line", "ts",
      "const f = true ? (p): T => class extends class { m() { return 1; } }\n{} : 1;\nconsole.log(typeof f(0));\n", []],
  ];
  const tmp = mkdtemp("goccia-consequent-heads-");
  try {
    for (const [desc, extension, source, flags] of cases) {
      for (const asi of [[], ["--compat-asi"]]) {
        const path = join(tmp, `case.${extension}`);
        writeFileSync(path, source);
        const res = runLoaderJson("", [...flags, ...asi, path]);
        if (res.exitCode !== 0 || res.json.ok !== true || normalizeLineEndings(res.json.output) !== "function\n")
          throw new Error(`${desc} (${asi.join(" ")}) should print function, got exit ${res.exitCode} ${JSON.stringify(res.json.error ?? res.json.output)}`);
      }
    }
  } finally {
    clean(tmp);
  }
}

// -- Type syntax TypeScript erases or refuses (#2746, #3644, #3073, #2832, #3640) --

console.log("Type syntax TypeScript erases or refuses (#2746, #3644, #3073, #2832, #3640)...");
{
  // Each row is the same SyntaxError on standard input and as `case.js` and
  // `case.ts`: types as comments read these forms in every extension.
  const rows: [string, string, { message: string; line: number; column: number }][] = [
    // #2746: a getter or setter takes no type parameters (TS1094), in an
    // object literal as in a class, reported at its name.
    ["an object literal's getter", "const o = { get m<T>() { return 1; } };", { message: "An accessor cannot have type parameters", line: 1, column: 17 }],
    ["an object literal's setter", "const o = { set m<T>(v) {} };", { message: "An accessor cannot have type parameters", line: 1, column: 17 }],
    ["an object literal's computed getter", "const k = 'm'; const o = { get [k]<T>() { return 1; } };", { message: "An accessor cannot have type parameters", line: 1, column: 32 }],
    ["an object literal's getter with a name that is not ASCII", "const o = { get größe<T>() { return 1; } };", { message: "An accessor cannot have type parameters", line: 1, column: 17 }],
    ["an object literal's getter with an escaped name", "const o = { get \\u006D<T>() { return 1; } };", { message: "An accessor cannot have type parameters", line: 1, column: 17 }],
    ["a class's getter", "class C { get m<T>() { return 1; } }", { message: "An accessor cannot have type parameters", line: 1, column: 15 }],
    ["a class's static computed setter", "const k = 'm'; class C { static set [k]<T>(v) {} }", { message: "An accessor cannot have type parameters", line: 1, column: 37 }],
    ["a class's getter with a name that is not ASCII", "class C { get größe<T>() { return 1; } }", { message: "An accessor cannot have type parameters", line: 1, column: 15 }],
    ["a class's setter with an escaped name", "class C { set \\u006D<T>(v) {} }", { message: "An accessor cannot have type parameters", line: 1, column: 15 }],
    ["an object literal's method with an empty type parameter list", "const o = { m<>() { return 1; } };", { message: "A type parameter list cannot be empty", line: 1, column: 15 }],
    // #3644: a class's index signature runs no code, so a decorator before it
    // would never run (TS1206); it ends as a field does.
    ["a decorator before an index signature", "const d = (v) => v; class C { @d [k: string]: number; }", { message: "Decorators are not valid here", line: 1, column: 31 }],
    ["a decorator before a static index signature", "const d = (v) => v; class C { @d static [k: string]: number; }", { message: "Decorators are not valid here", line: 1, column: 31 }],
    ["a member on an index signature's line", "class C { [k: string]: number x = 1; }", { message: 'Unexpected "x" after the type "number"', line: 1, column: 31 }],
    ["an index signature that does not close", "class C { [k: string", { message: 'Unclosed "[" in type syntax', line: 1, column: 11 }],
    ["an index signature's parameter named debugger", "class C { [debugger: string]: number; }", { message: 'Unexpected reserved word "debugger"', line: 1, column: 12 }],
    ["an index signature's parameter named an escaped this", "class C { [\\u0074his: string]: number; }", { message: "Keyword must not contain escaped characters", line: 1, column: 12 }],
    // #3073: before the body's `{` or an `implements` on the list's line,
    // TypeScript reads a `<<` after a heritage type as a shift.
    ["a '<<' after an extends type before the body", "class B {}\nclass A extends B<<T>(x: T) => T> {}", { message: 'Expected "{" before class body', line: 2, column: 18 }],
    ["a '<<' after an extends type before implements", "class B {}\nclass A extends B<<T>(x: T) => T> implements I {}", { message: 'Expected "{" before class body', line: 2, column: 18 }],
    ["a '<<' after a class expression's extends type", "class B {}\nconst A = class extends B<<T>(x: T) => T> {};", { message: 'Expected "{" before class body', line: 2, column: 26 }],
    ["a '<<' after a type that is not ASCII", "class Größe {}\nclass A extends Größe<<É>(x: É) => É> {}", { message: 'Expected "{" before class body', line: 2, column: 22 }],
    ["a '<<' after an escaped type name", "class B {}\nclass A extends \\u0042<<T>(x: T) => T> {}", { message: 'Expected "{" before class body', line: 2, column: 23 }],
    ["a '<<' after an implemented type", "class A implements I<<T>(x: T) => T> {}", { message: 'Expected "," or "{" after implemented interface', line: 1, column: 21 }],
    ["a '<<' after an extended interface", "interface J extends I<<T>(x: T) => T> {}", { message: 'Expected "," or "{" after extended interface', line: 1, column: 22 }],
    ["a '<<' after an ambient class's implemented type", "declare class A implements I<<T>(x: T) => T> {}", { message: 'Expected "," or "{" after implemented interface', line: 1, column: 29 }],
    ["a '<<' after an ambient class's extends type", "declare class A extends B<<T>(x: T) => T> {}", { message: 'Expected "{" before class body', line: 1, column: 26 }],
    // #2832: a predicate after `asserts` or `keyof` as a target needs its type.
    ["an asserted function type's predicate with no type", "const f = (v) => v as () => asserts is;", { message: 'Expected a type before ";"', line: 1, column: 39 }],
    ["an asserted function type's predicate on keyof with no type", "const f = (v) => v as () => keyof is;", { message: 'Expected a type before ";"', line: 1, column: 37 }],
    // #3640: a binding name in type syntax is held to the rule outside a type.
    ["a function type's parameter named debugger", "let f: (debugger: number) => void;", { message: 'Unexpected reserved word "debugger"', line: 1, column: 9 }],
    ["a function type's parameter named an escaped debugger", "let f: (\\u0064ebugger: number) => void;", { message: 'Unexpected reserved word "debugger"', line: 1, column: 9 }],
    ["a function type's parameter named an escaped break", "let f: (\\u0062reak: number) => void;", { message: "Keyword must not contain escaped characters", line: 1, column: 9 }],
    ["a tuple element labelled debugger", "let t: [debugger: string];", { message: 'Unexpected reserved word "debugger"', line: 1, column: 9 }],
    ["a tuple element labelled an escaped break", "let t: [\\u0062reak: string];", { message: "Keyword must not contain escaped characters", line: 1, column: 9 }],
    ["an infer name debugger", "type U<T> = T extends Array<infer debugger> ? 1 : 0;", { message: 'Unexpected reserved word "debugger"', line: 1, column: 35 }],
    ["an asserts target debugger", "let f: (x: unknown) => asserts debugger;", { message: 'Unexpected reserved word "debugger"', line: 1, column: 32 }],
    ["a predicate target debugger", "let f: (x: unknown) => debugger is string;", { message: 'Unexpected reserved word "debugger"', line: 1, column: 24 }],
    ["a mapped type's key debugger", "type M = { [debugger in 'a']: 1 };", { message: 'Unexpected reserved word "debugger"', line: 1, column: 13 }],
    ["a type parameter named debugger", "let f: <debugger>(x: number) => void;", { message: 'Unexpected reserved word "debugger"', line: 1, column: 9 }],
    ["a type parameter named an escaped break", "type A<\\u0062reak> = 1;", { message: "Keyword must not contain escaped characters", line: 1, column: 8 }],
    ["a binding pattern's shorthand debugger", "let f: ({ debugger }: object) => void;", { message: 'Unexpected reserved word "debugger"', line: 1, column: 11 }],
    ["an ambient function's parameter named debugger", "declare function f(debugger: number): void;", { message: 'Unexpected reserved word "debugger"', line: 1, column: 20 }],
    ["an ambient constant named debugger", "declare const debugger: number;", { message: 'Unexpected reserved word "debugger"', line: 1, column: 15 }],
    ["an ambient binding pattern's debugger", "declare let { debugger }: object;", { message: 'Unexpected reserved word "debugger"', line: 1, column: 15 }],
    ["an ambient class's computed name debugger", "declare class D { [debugger]: string; }", { message: 'Unexpected reserved word "debugger"', line: 1, column: 20 }],
    ["an ambient class's computed name an escaped break", "declare class D { [\\u0062reak]: string; }", { message: "Keyword must not contain escaped characters", line: 1, column: 20 }],
    ["an ambient initializer read from debugger", "declare const v = debugger.A;", { message: 'Unexpected reserved word "debugger"', line: 1, column: 19 }],
    ["an object type's index parameter named an escaped this", "let o: { [\\u0074his: string]: number };", { message: "Keyword must not contain escaped characters", line: 1, column: 11 }],
    // A reserved word names no index signature's parameter and no mapped
    // type's key; each is the computed name's error outside a type.
    ["an object type's index parameter named true", "let o: { [true: string]: number };", { message: 'Expected "]" after computed property name', line: 1, column: 15 }],
    ["an object type's index parameter named break", "let o: { [break: string]: number };", { message: "Expected expression", line: 1, column: 11 }],
    ["an interface's index parameter named new", "interface I { [new: string]: number }", { message: "Expected expression", line: 1, column: 19 }],
    ["a mapped type's key new", "type M = { [new in 'a']: 1 };", { message: "Expected expression", line: 1, column: 17 }],
    ["a mapped type's key class", "type M = { [class in 'a']: 1 };", { message: "Expected class name", line: 1, column: 19 }],
    ["a mapped type's key super", "type M = { [super in 'a']: 1 };", { message: "'super' keyword unexpected here", line: 1, column: 13 }],
    ["a mapped type's key import", "type M = { [import in 'a']: 1 };", { message: 'Expected "." or "(" after "import" in expression context', line: 1, column: 20 }],
    ["an object type's index parameter named class", "let o: { [class: string]: number };", { message: 'Expected "{" before class body', line: 1, column: 16 }],
    ["an object type's index parameter named super", "let o: { [super: string]: number };", { message: 'Expected "]" after computed property name', line: 1, column: 16 }],
    // The message the parser gives where it reads function expressions.
    ["an object type's index parameter named function", "let o: { [function: string]: number };", { message: 'Expected "(" before function parameters', line: 1, column: 19 }],
    // An optional parameter's `?` ends the name too.
    ["an object type's optional index parameter named new", "let o: { [new?: string]: number };", { message: "Expected expression", line: 1, column: 14 }],
    ["an object type's optional index parameter named true", "let o: { [true?: string]: number };", { message: "Expected expression", line: 1, column: 16 }],
    // A second `static` is the member's name, as in TypeScript (TS1434).
    ["two statics before an index signature", "class Q { static static [k: string]: number; }", { message: 'Expected "(" for method, "=" for property assignment, or ";" for property declaration', line: 1, column: 25 }],
    // #2832: a match pattern that goes on past a predicate's type was a match
    // before the predicate was read; TypeScript's parser refuses it too.
    ["a match pattern after a predicate's type", "const v = 5; v as (x: unknown) => x is 5 and 6;", { message: 'Unexpected "and" after the type "5"', line: 1, column: 42 }],
  ];
  const tmp = mkdtemp("goccia-type-syntax-erased-");
  try {
    for (const [desc, source, expected] of rows) refused(desc, source, [], expected, tmp);
    // A `.tsx` file reads a heritage type's '<<' as a `.ts` file does, after
    // the JSX pass (ADR 0370).
    const tsxPath = join(tmp, "case.tsx");
    for (const [desc, source, expected] of rows.filter(([, source]) => source.includes("<<"))) {
      writeFileSync(tsxPath, `${source}\n`);
      assertSyntaxError("", `${desc} (.tsx)`, [tsxPath], { messageIncludes: expected.message, line: expected.line, column: expected.column });
    }
    // An expression's type arguments hold binding names as an annotation
    // does: a list with `debugger` or an escaped reserved word is no list, and
    // the comparison it is then refuses the word.
    for (const [desc, source, message, column] of [
      ["a call's function type", "f<(debugger: number) => void>(1);", 'Unexpected reserved word "debugger"', 4],
      ["a call's function type with an escaped break", "f<(\\u0062reak: number) => void>(1);", "Keyword must not contain escaped characters", 4],
      ["a call's generic function type after '<<'", "f<<debugger>(x: number) => void>(1);", 'Unexpected reserved word "debugger"', 4],
      ["new's function type", "new Map<string, (debugger: number) => void>();", 'Unexpected reserved word "debugger"', 18],
      // A tuple label that is no name and starts no type, as in an annotation.
      ["a call's tuple labelled debugger", "f<[debugger: string]>(1);", 'Unexpected reserved word "debugger"', 4],
      ["a call's tuple labelled an escaped break", "f<[\\u0062reak: string]>(1);", "Keyword must not contain escaped characters", 4],
      ["new's tuple labelled debugger", "new Map<string, [debugger: string]>();", 'Unexpected reserved word "debugger"', 18],
      ["a call's tuple labelled debugger before a non-ASCII label", "f<[debugger: 1, größe: 2]>(1);", 'Unexpected reserved word "debugger"', 4],
    ] as const) {
      const path = join(tmp, "case.ts");
      writeFileSync(path, `${source}\n`);
      assertSyntaxError("", `${desc} (.ts)`, [path], { messageIncludes: message, line: 1, column });
    }
    // An expression's type arguments take no '<<' before a '{' on their line,
    // as in TypeScript, in `.ts` and `.tsx` alike.
    for (const [desc, source, column] of [
      ["a call", "const id = <F,>(f: F) => f; id<<T>(x: T) => T> {}", 35],
      ["new", "class Box<F> {} new Box<<T>(x: T) => T> {}", 28],
      ["a value", "const id = <F,>(f: F) => f; const g = id<<T>(x: T) => T> {}", 45],
    ] as const)
      for (const extension of ["ts", "tsx"]) {
        const path = join(tmp, `case.${extension}`);
        writeFileSync(path, `${source}\n`);
        assertSyntaxError("", `'<<' after ${desc} before a '{' on its line (.${extension})`, [path],
          { messageIncludes: "An arrow function or yield expression must be parenthesized to be an operand", line: 1, column });
      }

    // In a JavaScript file a type right before the class body's `}` is a
    // SyntaxError, as a field's is; a TypeScript file ends the signature there.
    const closing = "class C { [k: string]: number }\nconsole.log('ran');\n";
    refused("an index signature before the class body's '}' in JavaScript", closing, [], { message: 'Unexpected "}" in type syntax', line: 1, column: 31 });
    const tsPath = join(tmp, "closing.ts");
    writeFileSync(tsPath, closing);
    const ran = runLoaderJson("", [tsPath]);
    if (ran.exitCode !== 0 || normalizeLineEndings(ran.json.output) !== "ran\n")
      throw new Error(`an index signature before the class body's '}' in TypeScript should run, got exit ${ran.exitCode} ${JSON.stringify(ran.json.error ?? ran.json.output)}`);

    // --strict-types checks nothing an index signature says: it is erased.
    const strictPath = join(tmp, "strict.ts");
    writeFileSync(strictPath, 'class C { [k: string]: number; }\nconst c = new C();\nc.x = "s";\nconsole.log(c.x);\n');
    const strict = runLoaderJson("", ["--strict-types", strictPath]);
    if (strict.exitCode !== 0 || normalizeLineEndings(strict.json.output) !== "s\n")
      throw new Error(`a write past an index signature under --strict-types should run, got exit ${strict.exitCode} ${JSON.stringify(strict.json.error ?? strict.json.output)}`);

    // Where TypeScript takes any word, an escaped reserved word is a name:
    // a tuple element's label that starts a type, a rest element's label and
    // a `this` parameter.
    // A rest element's label is any word, as the `...` already starts a type,
    // and so is a mapped type's key after a `+` or `-`.
    for (const source of ["type K = 'a'; let m: { -readonly [debugger in K]: 1 };\nconsole.log('ran');\n", "type K = 'a'; let m: { +readonly [\\u0062reak in K]: 1 };\nconsole.log('ran');\n", "let t: [\\u0074rue: string];\nconsole.log('ran');\n", "let f: (\\u0074his: number) => void;\nconsole.log('ran');\n", "let o: { [größe: string]: number };\nconsole.log('ran');\n", "let t: [...debugger: string[]];\nconsole.log('ran');\n", "type A = [...\\u0062reak?: string[]];\nconsole.log('ran');\n", "let t: [...größe: string[]];\nconsole.log('ran');\n"]) {
      const res = runLoaderJson(source);
      if (res.exitCode !== 0 || normalizeLineEndings(res.json.output) !== "ran\n")
        throw new Error(`${JSON.stringify(source)} should run, got exit ${res.exitCode} ${JSON.stringify(res.json.error ?? res.json.output)}`);
    }

    // Each look these forms add reads a bounded stretch of tokens: whether a
    // class member's `[` opens an index signature, whose look stops at a
    // second `static` or after more modifiers than there are kinds of them,
    // whether an object literal's
    // method has type parameters, whether a `<<` opens a call's or a heritage
    // type's list, and whether a function type's return type is a predicate.
    // A larger size eight times the smaller grows linearly.
    for (const [label, open] of [
      ["class index signatures and the members they look like", "[k: string]: number; [a ? b : c] = 1; [k]() {}\n"],
      ["generic methods in an object literal", "m<T>(x: T) { return x; }, get g() { return 1; },\n"],
      ["calls and heritage types whose type arguments open with '<<'", "id<<T>(x: T) => T>(f), class extends B<<T>(x: T) => T>\n{}, a << b,\n"],
      ["predicates in asserted function types", "v as (x: unknown) => x is number, v as number is 5,\n"],
    ]) {
      const [before, after] = label.startsWith("class") ? ["class C {\n", "}\n"] : label.startsWith("generic") ? ["const o = {\n", "};\n"] : ["const r = [\n", "0];\n"];
      expectGrowsLinearly(label, tmp, {
        ...parseWork({ before, open, inner: "", close: "", after }, { typescript: true, fileName: "t.ts" }),
        unit: "repeats",
      }, 500, { bound: 2.5, timeout: 180_000 });
    }
    // Under ASI a run of `static` lines is a member for each two lines, and
    // each member's look stops at the second `static`, the member's name.
    expectGrowsLinearly("a run of static lines in a class body under ASI", tmp, {
      ...parseWork({ before: "class C {\n", open: "static\n", inner: "", close: "", after: "}\n" },
        { fileName: "t.js", compat: ["asi"] }),
      unit: "lines",
    }, 500, { bound: 2.5, timeout: 180_000 });
  } finally {
    clean(tmp);
  }
}

// -- Type keywords are keywords however written (#3681, #3689, #3686, #3707, #3708) --

console.log("Type keywords are keywords however written (#3681, #3689, #3686, #3707, #3708)...");
{
  const escaped = "Keyword must not contain escaped characters";
  const reservedDebugger = 'Unexpected reserved word "debugger"';
  // Each row is the same SyntaxError on standard input and as `case.js` and
  // `case.ts`. Where the type grammar reads a word as a keyword, TypeScript's
  // scanner reads it as one however it is written, and its parser refuses an
  // escape in it (TS1260); a tuple element, a type argument, an indexed
  // access's index and a conditional type's first branch start only with a
  // word that starts a type (isStartOfType).
  const rows: [string, string, { message: string; line: number; column: number }][] = [
    ["a predefined type written with an escape", "let a: \\u0061ny;", { message: escaped, line: 1, column: 8 }],
    ["a predefined type with a braced escape at its end", "let a: numbe\\u{72};", { message: escaped, line: 1, column: 8 }],
    ["an escaped this type", "let a: \\u0074his;", { message: escaped, line: 1, column: 8 }],
    ["an escaped void type", "let a: \\u0076oid;", { message: escaped, line: 1, column: 8 }],
    ["an escaped typeof", "let a: \\u0074ypeof x;", { message: escaped, line: 1, column: 8 }],
    ["an escaped null type", "let a: \\u006eull;", { message: escaped, line: 1, column: 8 }],
    ["an escaped true type", "let a: \\u0074rue;", { message: escaped, line: 1, column: 8 }],
    ["an escaped import after typeof", "let a: typeof \\u0069mport(\"m\");", { message: escaped, line: 1, column: 15 }],
    ["an escaped keyof", "let a: \\u006beyof T;", { message: escaped, line: 1, column: 8 }],
    ["an escaped unique", "let a: \\u0075nique symbol;", { message: escaped, line: 1, column: 8 }],
    ["an escaped readonly operator", "let a: \\u0072eadonly string[];", { message: escaped, line: 1, column: 8 }],
    ["an escaped infer", "type A<T> = T extends \\u0069nfer U ? U : never;", { message: escaped, line: 1, column: 23 }],
    ["an escaped asserts in a return type", "const f = (x): \\u0061sserts x => {};", { message: escaped, line: 1, column: 16 }],
    ["an escaped is in a return type", "const f = (x): x \\u0069s string => true;", { message: escaped, line: 1, column: 18 }],
    ["an escaped is in a function type", "let a: (x) => x \\u0069s string;", { message: escaped, line: 1, column: 17 }],
    ["an escaped abstract before new", "let a: \\u0061bstract new () => void;", { message: escaped, line: 1, column: 8 }],
    ["an escaped new that starts a constructor type", "let a: \\u006eew () => void;", { message: escaped, line: 1, column: 8 }],
    ["an escaped get", "let a: { \\u0067et x(): number };", { message: escaped, line: 1, column: 10 }],
    ["an escaped set", "let a: { \\u0073et x(v: number) };", { message: escaped, line: 1, column: 10 }],
    ["an escaped readonly member modifier", "let a: { \\u0072eadonly x: number };", { message: escaped, line: 1, column: 10 }],
    ["an escaped public member modifier", "let a: { \\u0070ublic x: number };", { message: escaped, line: 1, column: 10 }],
    ["an escaped readonly mapped type modifier", "type M = { \\u0072eadonly [K in \"a\"]: 1 };", { message: escaped, line: 1, column: 12 }],
    ["an escaped out type parameter modifier", "type A<\\u006fut T> = T;", { message: escaped, line: 1, column: 8 }],
    ["an escaped with in an import type's attributes", "let a: import(\"m\", { \\u0077ith: { a: \"b\" } });", { message: escaped, line: 1, column: 22 }],
    ["an escaped assert in an import type's attributes", "let a: import(\"m\", { \\u0061ssert: { a: \"b\" } });", { message: escaped, line: 1, column: 22 }],
    ["an escaped predefined type in a type that is not ASCII", "let a: größe<\\u0061ny>;", { message: escaped, line: 1, column: 14 }],
    ["an escaped predefined type in an escaped type name", "let a: \\u0047<\\u0061ny>;", { message: escaped, line: 1, column: 15 }],
    ["a tuple element debugger", "let a: [debugger];", { message: reservedDebugger, line: 1, column: 9 }],
    ["a tuple element that is an escaped break", "let a: [string, \\u0062reak];", { message: escaped, line: 1, column: 17 }],
    ["a type argument debugger", "let a: A<debugger>;", { message: reservedDebugger, line: 1, column: 10 }],
    ["an index debugger", "let a: A[debugger];", { message: reservedDebugger, line: 1, column: 10 }],
    ["an index that is an escaped break", "let a: A[\\u0062reak];", { message: escaped, line: 1, column: 10 }],
    ["a conditional type's first branch debugger", "let a: A extends B ? debugger : D;", { message: reservedDebugger, line: 1, column: 22 }],
    // TypeScript reads a constraint that starts with these as an expression.
    ["a constraint class", "type A<T extends class> = T;", { message: 'Expected a type after "extends", found "class"', line: 1, column: 18 }],
    ["a constraint delete", "type A<T extends delete> = T;", { message: 'Expected a type after "extends", found "delete"', line: 1, column: 18 }],
    ["a constraint instanceof", "type A<T extends instanceof> = T;", { message: 'Expected a type after "extends", found "instanceof"', line: 1, column: 18 }],
    ["a constraint super", "type A<T extends super> = T;", { message: 'Expected a type after "extends", found "super"', line: 1, column: 18 }],
    ["a constraint that is an escaped in", "type A<T extends \\u0069n> = T;", { message: escaped, line: 1, column: 18 }],
    // `function` without a '(' is a name alone (parseJSDocFunctionType).
    ["a member of function", "let a: function.A;", { message: 'Unexpected "." after the type "function"', line: 1, column: 16 }],
    ["type arguments after function", "let a: function<A>;", { message: 'Unexpected "<" after the type "function"', line: 1, column: 16 }],
    // A type parameter starts with `in`, `const` or a name (isListElement).
    ["a type parameter after export", "let a: <export T>() => 1;", { message: "Expected a type parameter's name here, found \"export\"", line: 1, column: 9 }],
    ["a member after const", "let a: { const a: 1 };", { message: 'Unexpected "a" after the member "const"', line: 1, column: 16 }],
    // isTypeMemberStart: after the modifier words, one name and then a '(',
    // '<', '?', ':', ',' or the member's end; and a second `static` is a name.
    ["an accessor after a modifier", "let a: { public get a(): 1 };", { message: 'Unexpected "a" after the member "get"', line: 1, column: 21 }],
    ["an accessor after a modifier on the line before", "let a: { public\n get a(): 1 };", { message: 'Unexpected "a" after the member "get"', line: 2, column: 6 }],
    ["a second static", "let a: { static static a: 1 };", { message: 'Unexpected "a" after the member "static"', line: 1, column: 24 }],
    ["a second static before a type parameter", "let a: <static static T>() => 1;", { message: 'Unexpected "T" after the type "static"', line: 1, column: 23 }],
    // nextTokenCanFollowModifier reads past `export` to `default` and `type`.
    ["export before default", "let a: { export default: 1 };", { message: 'Unexpected "default" after the member "export"', line: 1, column: 17 }],
    ["export before type", "let a: { export type: 1 };", { message: 'Unexpected "type" after the member "export"', line: 1, column: 17 }],
    ["an escaped new that starts a construct signature", "let a: { \\u006eew(): 1 };", { message: escaped, line: 1, column: 10 }],
    ["an escaped static before a line break", "let a: { \\u0073tatic\n a: 1 };", { message: escaped, line: 1, column: 10 }],
    ["an escaped in before a type parameter", "let a: <\\u0069n T>() => 1;", { message: escaped, line: 1, column: 9 }],
    ["an escaped intrinsic as an alias's type", "type A = \\u0069ntrinsic;", { message: escaped, line: 1, column: 10 }],
    ["a modifier before a this parameter", "let a: (public this: 1) => 2;", { message: 'A modifier cannot be applied to a "this" parameter, found "public"', line: 1, column: 9 }],
    ["a computed name that is a statement keyword", "let a: { [break]: 1 };", { message: "Expected expression", line: 1, column: 11 }],
    // TypeScript reads a postfix '?' after the constraint, so the branch has
    // to start a type.
    ["a first branch after an infer with a constraint", "type A<U> = U extends infer V extends string ? class : 1;", { message: '"class" is not valid type syntax', line: 1, column: 48 }],
    // A '(' starts a type argument or a tuple element only where a ')', a
    // parameter or a type follows it (isStartOfParenthesizedOrFunctionType).
    ["a parenthesized debugger as a type argument", "let a: Array<(debugger)>;", { message: '"(" is not valid type syntax', line: 1, column: 14 }],
    ["a parenthesized if as a tuple element", "let a: [(if)];", { message: '"(" is not valid type syntax', line: 1, column: 9 }],
    // A bare '(' whose first parameter has a modifier and a `...` is no
    // function type to TypeScript (isUnambiguouslyStartOfFunctionType).
    ["a rest parameter after a modifier first", "let a: (public ...a: 1) => 1;", { message: 'Unexpected "..." after the type "public"', line: 1, column: 16 }],
    ["an escaped new after abstract", "let a: abstract \\u006eew () => 1;", { message: escaped, line: 1, column: 17 }],
    // A value's list that holds a word the grammar refuses is a comparison,
    // and the ';' has no operand before it.
    ["a value's list that holds an escaped predefined type", "const f = (x: any) => x;\nconst g = f<\\u0061ny>;", { message: "Expected expression", line: 2, column: 22 }],
    // #3708: a class expression's head that does not close is still refused
    // where it goes wrong.
    ["an implements list with no name in an arrow's default", "interface I<T> {} const g = (C = class implements I<number>, {}) => C;", { message: 'Expected interface name after ","', line: 1, column: 62 }],
    ["an implements list with no body in an arrow's default", "interface I<T> {} interface J<T> {} const g = (C = class implements I<number>, J<number>) => C;", { message: 'Expected "," or "{" after implemented interface', line: 1, column: 89 }],
  ];
  const tmp = mkdtemp("goccia-type-keywords-");
  try {
    for (const [desc, source, expected] of rows) refused(desc, source, [], expected, tmp);

    // A type parameter and a member of an object type take the modifiers
    // TypeScript's parser takes before them (parseModifiers), in an arrow
    // function's own type parameters too; its checker refuses most of them.
    const modifiers = join(tmp, "modifiers.ts");
    writeFileSync(modifiers, "const f = <abstract T, declare U>(x: T) => x;\nlet o: { public a: 1; static b(): 2 } = { a: 1, b: () => 2 };\nconsole.log(f(1), o.a);\n");
    const ranModifiers = runLoaderJson("", [modifiers]);
    if (ranModifiers.exitCode !== 0 || ranModifiers.json.ok !== true || normalizeLineEndings(ranModifiers.json.output) !== "1 1\n")
      throw new Error(`modifiers before a type parameter and a member should run, got exit ${ranModifiers.exitCode} ${JSON.stringify(ranModifiers.json.error ?? ranModifiers.json.output)}`);

    // In a TypeScript file an arrow's type parameters start with a name or
    // `const` (isParenthesizedArrowFunctionExpression).
    const inArrow = join(tmp, "in-arrow.ts");
    writeFileSync(inArrow, "const f = <in T,>(x: T) => x;\n");
    assertSyntaxError("", "an arrow's type parameters after in", [inArrow], { message: "Expected expression", line: 1, column: 11 });

    // A member's `.` or `?.` is followed by its name, never by an element,
    // in a `.jsx` and a `.tsx` file alike (#3707).
    for (const [desc, source, column] of [
      ["an element after a member's '.'", "const h = (v) => v;\nh.<div />;\n", 3],
      ["an element after '?.'", "const h = (v) => v;\nh?.<div />;\n", 4],
      ["an element after the '.' of a name that is not ASCII", "const größe = (v) => v;\ngröße.<div />;\n", 7],
      ["an optional call's type arguments before a template", "const h = (v) => v;\nh?.<string>`t`;\n", 4],
    ] as const)
      for (const extension of ["jsx", "tsx"]) {
        const path = join(tmp, `case.${extension}`);
        writeFileSync(path, source);
        assertSyntaxError("", `${desc} (.${extension})`, [path], { messageIncludes: 'Expected property name after "."', line: 2, column });
      }

    // An optional call takes type arguments in a TypeScript file only, a
    // `.cts` file being JavaScript here, and a '(' must follow them (#3680).
    for (const [extension, source] of [
      ["js", "const f = (x) => x;\nf?.<string>(1);\n"],
      ["jsx", "const f = (x) => x;\nf?.<string>(1);\n"],
      ["cts", "const f = (x) => x;\nf?.<string>(1);\n"],
      ["ts", "const f = (x: any) => x;\nf?.<string>;\n"],
    ] as const) {
      const path = join(tmp, `optional.${extension}`);
      writeFileSync(path, source);
      assertSyntaxError("", `an optional call's type arguments (.${extension})`, [path], { messageIncludes: 'Expected property name after "."', line: 2, column: 4 });
    }
    const mts = join(tmp, "optional.mts");
    writeFileSync(mts, "const f = (x: any) => x;\nconsole.log(f?.<string>(1));\n");
    const ranMts = runLoaderJson("", [mts]);
    if (ranMts.exitCode !== 0 || ranMts.json.ok !== true || normalizeLineEndings(ranMts.json.output) !== "1\n")
      throw new Error(`an optional call's type arguments should run in a .mts file, got exit ${ranMts.exitCode} ${JSON.stringify(ranMts.json.error ?? ranMts.json.output)}`);
    // In a .tsx file a generic function type in an optional call's list before
    // a template reads as an element: TypeScript's checker refuses the form
    // (TS1358), and JavaScript refuses a template after `?.`.
    const tsxTemplate = join(tmp, "template.tsx");
    writeFileSync(tsxTemplate, "const h = (x: any) => x;\nh?.<string, <T>(x: T) => T>`t`;\n");
    assertSyntaxError("", "an optional call's generic list before a template (.tsx)", [tsxTemplate], { messageIncludes: "JSX: Element <T> has no closing tag </T>", line: 2, column: 13 });
    // A number's '.' is no member's: `1..<div />` is, and refused.
    const numberDot = join(tmp, "number.jsx");
    writeFileSync(numberDot, "const h = 1..<div />;\n");
    assertSyntaxError("", "an element after a number's member '.' (.jsx)", [numberDot], { messageIncludes: 'Expected property name after "."', line: 1, column: 14 });

    // #3686: nested computed names in a type read in time that grows with
    // their depth, as they did before #3668, wherever the parser collects the
    // type: an annotation, a class field's, a parameter's and an assertion's.
    for (const [label, before, after] of [
      ["an annotation", "const a = 'k';\nlet v: ", ";\n"],
      ["a class field's type", "const a = 'k';\nclass C { m: ", "; }\n"],
      ["a parameter's type", "const a = 'k';\nconst g = (p: ", ") => p;\n"],
      ["an assertion's type", "const a = 'k';\nconst w = 1 as ", ";\n"],
    ]) {
      expectGrowsLinearly(`nested computed names asserted in ${label}`, tmp, {
        ...parseWork({ before, open: "{ [a as ", inner: "T", close: "]: 1 }", after }, { typescript: true, fileName: "t.ts" }),
        unit: "levels",
      }, 250, { bound: 2.5, timeout: 180_000 });
    }
    // A generic arrow as the key, whose constraint holds the next key: the
    // probe that asks whether a list starts there built the text of every
    // list inside it. On main one read of 4,000 levels took about 650 ms.
    expectGrowsLinearly("nested computed names that are generic arrows", tmp, {
      ...parseWork({ before: "let v: ", open: "{ [<U extends ", inner: "T", close: ">(x) => x]: 1 }", after: ";\n" }, { typescript: true, fileName: "t.ts" }),
      unit: "levels",
    }, 250, { bound: 2.5, timeout: 180_000 });
    // Modifier words on lines of their own are each a member, and whether
    // one starts a member is read from the end of their run
    // (isTypeMemberStart): each reader reads the run once. Reading it again
    // at each member took 4.5 s for 8,000 lines in a call's list and 0.5 s in
    // an annotation, against under 60 ms on main.
    for (const [label, before, after] of [
      ["an annotation", "let v: { ", "a: 1 };\n"],
      ["a call's type arguments", "const f = (x: any) => x;\nf<{ ", "a: 1 }>(1);\n"],
    ]) {
      expectGrowsLinearly(`modifier words on lines of their own in ${label}`, tmp, {
        ...parseWork({ before, open: "public\n", inner: "", close: "", after }, { typescript: true, fileName: "t.ts", expressions: true }),
        unit: "lines",
      }, 1000, { bound: 2.5, timeout: 180_000 });
    }
  } finally {
    clean(tmp);
  }
}

// -- An unfinished expression in a type's key or default ---------------------------
{
  console.log("A computed key or a default in a type holds one whole expression, wherever the type is read...");
  // #3598: TypeScript's parser reads the expression of a computed key or a
  // parameter's default inside a type, so a missing operand or member name
  // there is its error, `[a.]` TS1003 and `[a +]` TS1109; the type grammar
  // reads it so in each place a type is read. A call's, an optional call's
  // and a value's list that holds such a type is no list, and the source reads
  // on as comparisons, which refuse it in their own words; the optional
  // call's list is refused at its '<'.
  const header = "const f: any = (x: any) => x, a: any = {};\n";
  // Each place: whether the type grammar reads the type or a list's reader
  // does, how far the type starts to the right of where it does in an
  // annotation or in a call's list, and its source.
  const places: ReadonlyArray<readonly [string, "type" | "list" | "optional list", number, (type: string) => string]> = [
    ["an annotation", "type", 0, (type) => `let v: ${type} = null as any;`],
    ["a type alias", "type", 2, (type) => `type T = ${type};`],
    ["an interface", "type", 10, (type) => `interface I { m: ${type} }`],
    ["an 'as' type", "type", 9, (type) => `let v = null as ${type};`],
    ["a 'satisfies' type", "type", 16, (type) => `let v = null satisfies ${type};`],
    ["a call's type arguments", "list", 0, (type) => `f<${type}>(1);`],
    ["an optional call's type arguments", "optional list", 0, (type) => `f?.<${type}>(1);`],
    ["a value's type arguments", "list", 10, (type) => `const g = f<${type}>;`],
  ];
  // Each row: what holds the expression, the expression, and the message and
  // column on line 2 in an annotation and in a call's list, or null when it
  // runs in every place.
  const rows: ReadonlyArray<readonly [string, string, readonly [string, number] | null, (readonly [string, number])?]> = [
    ["key", "a.", ["Expected property name after \".\"", 13], ["Expected property name after \".\"", 8]],
    ["key", "a?.", ["Expected property name after \".\"", 14], ["Expected property name after \".\"", 9]],
    ["key", "a +", ["Expected expression", 14], ["Expected expression", 9]],
    ["key", "a =", ["Expected expression", 14], ["Expected expression", 9]],
    ["key", "!", ["Expected expression", 12], ["Expected expression", 7]],
    ["key", "* a", ["Expected expression", 11], ["Expected expression", 6]],
    ["key", "a b", ["Unexpected \"b\" in expression", 13], ["Expected \"]\" after computed property name", 8]],
    ["key", "()", ["Expected expression", 12], ["Expected expression", 7]],
    ["key", "a[]", ["Expected expression", 13], ["Expected expression", 8]],
    ["key", "a ? b", ["Unexpected \"]\" in expression", 16], ["Expected \":\" in conditional expression", 11]],
    ["key", "`${}`", ["Expected expression", 14], ["Expected expression", 9]],
    ["key", "f(a +)", ["Expected expression", 16], ["Expected expression", 11]],
    ["key", "f(a b)", ["Unexpected \"b\" in expression", 15], ["Expected \")\" after arguments", 10]],
    ["key", "keyof a", ["Unexpected \"a\" in expression", 17], ["Expected \"]\" after computed property name", 12]],
    ["key", "new", ["Expected expression", 14], ["Expected expression", 9]],
    ["key", "a.#b ?. c", null],
    ["default", "a.", ["Expected property name after \".\"", 15], ["Expected property name after \".\"", 10]],
    ["default", "a +", ["Expected expression", 16], ["Expected expression", 11]],
    ["default", "* a", ["Expected expression", 13], ["Expected expression", 8]],
    ["default", "a b", ["Unexpected \"b\" in expression", 15], ["Expected \")\" after parameters", 10]],
    ["default", "()", ["Expected expression", 14], ["Expected expression", 9]],
    ["default", "a[]", ["Expected expression", 15], ["Expected expression", 10]],
    ["default", "a ? b : ", ["Expected expression", 21], ["Expected expression", 16]],
    ["default", "`${}`", ["Expected expression", 16], ["Expected expression", 11]],
    ["default", "f(a,,)", ["Expected expression", 17], ["Expected expression", 12]],
  ];
  const tmp = mkdtemp("goccia-type-expressions-");
  try {
    const path = join(tmp, "case.ts");
    for (const [kind, expression, annotation, call] of rows) {
      const type = kind === "key" ? `{ [${expression}]: 1 }` : `(p = ${expression}) => void`;
      for (const [place, reader, shift, write] of places) {
        writeFileSync(path, `${header}${write(type)}\nconsole.log("ran");\n`);
        const desc = `${kind} ${JSON.stringify(expression)} in ${place}`;
        if (annotation == null) {
          const ran = runLoaderJson("", [path]);
          if (ran.exitCode !== 0 || ran.json.ok !== true || normalizeLineEndings(ran.json.output) !== "ran\n")
            throw new Error(`${desc} should run, got exit ${ran.exitCode} ${JSON.stringify(ran.json.error ?? ran.json.output)}`);
          continue;
        }
        const [message, column]: readonly [string, number] = reader === "optional list" ? ['Expected property name after "."', 4]
          : reader === "type" ? annotation : call!;
        assertSyntaxError("", desc, [path], { message, line: 2, column: column + shift });
      }
    }

    // Every operator, each with its operand missing: after a name, before the
    // key's ']', or where the expression starts. A '/' or a '<' there starts a
    // regular expression or a type assertion, `[a in` a mapped type, and `[a,`
    // and `[in a` an index signature.
    const assignments = ["=", "+=", "-=", "*=", "**=", "/=", "%=", "<<=", ">>=", ">>>=", "&=", "|=", "^=", "&&=", "||=", "??="];
    const binary = ["+", "-", "*", "**", "/", "%", "<<", ">>", ">>>", "&", "|", "^", "&&", "||", "??", "==", "!=", "===", "!==",
      "<", ">", "<=", ">=", "in", "instanceof", ","];
    const prefix = ["+", "-", "!", "~", "++", "--", "typeof", "void", "delete", "new"];
    const startsNothing = [...assignments, ...binary].filter((operator) => !["+", "-", "/", "/=", "<", "<<", "<=", "<<=", "in"].includes(operator));
    for (const [expression, column] of [
      ...[...assignments, ...binary].filter((operator) => operator !== "in" && operator !== ",").map((operator) => [`a ${operator}`, 13 + operator.length] as const),
      ...prefix.map((operator) => [operator, 11 + operator.length] as const),
      ...startsNothing.map((operator) => [`${operator} a`, 11] as const),
    ]) {
      writeFileSync(path, `${header}let v: { [${expression}]: 1 };\nconsole.log("ran");\n`);
      assertSyntaxError("", `the key ${JSON.stringify(expression)}`, [path], { message: "Expected expression", line: 2, column });
    }

    // #3719: an index signature takes no '?' after its ']' (TS1005 in
    // TypeScript): a list that holds one is no list.
    for (const [desc, source, message, column] of [
      ["an index signature with '?' in an annotation", "let v: { [k: string]?: 1 } = null as any;", 'Unexpected "?" after a type', 21],
      ["an index signature with '?' in a type alias", "type T = { [k: string]?: 1 };", 'Unexpected "?" after a type', 23],
      ["an index signature with '?' in a call's list", "f<{ [k: string]?: 1 }>(1);", 'Expected "]" after computed property name', 7],
      ["a readonly index signature with '?' in a call's list", "f<{ readonly [k: string]?: 1 }>(1);", 'Expected "}" after object properties', 14],
      ["an index signature with '?' in an optional call's list", "f?.<{ [k: string]?: 1 }>(1);", 'Expected property name after "."', 4],
      ["an index signature with '?' in a value's list", "const g = f<{ [k: string]?: 1 }>;", 'Expected "]" after computed property name', 17],
      ["a computed key of an interface", "interface I { [a.]: 1 }", 'Expected property name after "."', 18],
      // #3720: a type query's name after '.' is an identifier name (TS1003).
      ["a private name in a type query", "let w: typeof a.#b;", 'Unexpected private name "#b" after "."', 17],
      ["a private name in a type alias's type query", "type T = typeof a.#b;", 'Unexpected private name "#b" after "."', 19],
      // TypeScript keeps the list and reports the name, whether it is declared
      // or not. Read as comparisons, `f<typeof this.#b>(1)` would run.
      ["a private name in a type query in a call's list", "f<typeof a.#b>(1);", 'Unexpected private name "#b" after "."', 12],
      ["a declared private name in a call's list", "class K { #b = 1; m() { return f<typeof this.#b>(1); } }", 'Unexpected private name "#b" after "."', 46],
      ["a declared private name in an optional call's list", "class K { #b = 1; m() { return f?.<typeof this.#b>(1); } }", 'Unexpected private name "#b" after "."', 48],
      ["a declared private name in a value's list", "class K { #b = 1; m() { return f<{ a: typeof this.#b.c }>; } }", 'Unexpected private name "#b" after "."', 51],
      ["a declared private name in a constructor's list", "class K { #b = 1; m() { return new f<typeof this.#b>(1); } }", 'Unexpected private name "#b" after "."', 50],
      ["a private name in a decorator's list", "@f<typeof a.#b>(1) class K {}", 'Unexpected private name "#b" after "."', 13],
      ["a private name in a type query in a key's list", "let v: { [a<typeof b.#c>(a)]: 1 };", 'Unexpected private name "#c" after "."', 22],
      // What TypeScript's parser refuses in other places of an expression:
      // `**` after an await (TS17006), a decorator where an arrow function's
      // body or an object literal's member starts (TS1005, TS1136), and a
      // '>>=' after type arguments, which it reads as one token (TS1005).
      ["'**' after an await", "let v: { [await ** a]: 1 };", 'Unexpected "**" in expression', 17],
      ["a decorated class as an arrow function's body", "let v: { [() => @a class {}]: 1 };", "Expected expression", 17],
      ["a decorated member of an object literal", "let v: { [{ @a b: 1 }]: 1 };", 'Unexpected "@" in expression', 13],
      // A '/' after a type argument list divides, and the second one needs an
      // operand too (TS1109); as a comparison with a regular expression each
      // was erased.
      ["a second '/' after a list with no operand", "let v: { [a<void>/x/]: 1 };", "Expected expression", 21],
      ["a member after a second '/'", "let v: { [a<b>/x/.test(c)]: 1 };", "Expected expression", 18],
      ["a default after a class with type parameters", "let v: (p = class<T> {}, q = a.) => void;", 'Expected property name after "."', 32],
      ["'>>=' after two lists", "let v: { [a<b<c>>=c]: 1 };", 'Unexpected ">>=" in expression', 16],
      // The types inside an expression keep the grammar's rules, as
      // TypeScript's parser does: an escaped keyword (TS1260) and `in` as a
      // tuple element's name (TS1110) are refused in a default as anywhere.
      ["an escaped keyword as a return type in a default", "let i: (x = function (): r\\u0065adonly {}) => void = () => {};", "Keyword must not contain escaped characters", 26],
      ["in as a tuple element's name in a default", "let d: (p = a as [in: 1]) => void;", '"in" is not valid type syntax', 19],
    ] as const) {
      writeFileSync(path, `${header}${source}\nconsole.log("ran");\n`);
      assertSyntaxError("", desc, [path], { message, line: 2, column });
    }
    // An index signature is read in a list wherever TypeScript's parser reads
    // one, also where its checker refuses it (TS1096, TS1018, TS1019, TS1017).
    // As a computed key each of these but the first would be refused.
    for (const source of ["[k: string]", "[a, b]", "[readonly a]", "[public a: string]", "[a?: string]", "[...a: string[]]", "[]", "[a: string,]"]
      .flatMap((signature) => [`f<{ ${signature}: 1 }>(1);`, `f<{ readonly ${signature}: 1 }>(1);`, `f?.<{ ${signature}: 1 }>(1);`, `const g = f<{ ${signature}: 1 }>;`])) {
      writeFileSync(path, `${header}${source}\nconsole.log("ran");\n`);
      const ran = runLoaderJson("", [path]);
      if (ran.exitCode !== 0 || ran.json.ok !== true || normalizeLineEndings(ran.json.output) !== "ran\n")
        throw new Error(`${JSON.stringify(source)} should run, got exit ${ran.exitCode} ${JSON.stringify(ran.json.error ?? ran.json.output)}`);
    }

    // A key that is broken deep inside a nest is refused at every depth. One
    // nested past the depth limit cannot be read, so a list that holds it is
    // refused too; under the limit the list was taken and the key ran.
    const parentheses = (count: number) => "(".repeat(count) + "a" + ")".repeat(count);
    for (const [desc, source, message] of [
      ["a broken key 600 levels deep in a call's list", "f<{ [".repeat(600) + "a." + "]: 1 }>(1)".repeat(600) + ";", 'Expected property name after "."'],
      ["a broken key 600 levels deep in an annotation", "let v: " + "{ [f<".repeat(600) + "{ [a.]: 1 }" + ">(1)]: 1 }".repeat(600) + ";", 'Expected property name after "."'],
      // Each level's asserted type was read by every scan around it, so the
      // time grew exponentially with the depth.
      ["asserted keys 100 levels deep that nothing closes", "let v: " + "{ [a as ".repeat(100) + "a;", 'Unclosed "[" in type syntax'],
      ["asserted keys 100 levels deep around a stray ')'", "let v: " + "{ [(a as ".repeat(100) + "a)" + ")]: 1 }".repeat(100) + ";", 'Unexpected ")" in type syntax'],
      ["a key past the depth limit in a call's list", `f<{ [${parentheses(12_000)} +]: 1 }>(1);`, "Nesting exceeds the supported limit of 1024 levels"],
    ] as const) {
      writeFileSync(path, `${header}${source}\nconsole.log("ran");\n`);
      const refused = runLoaderJson("", [path]);
      if (refused.exitCode === 0 || refused.json.error?.type !== "SyntaxError" || !refused.json.error.message.startsWith(message))
        throw new Error(`${desc} should be a SyntaxError ${JSON.stringify(message)}, got exit ${refused.exitCode} ${JSON.stringify(refused.json.error ?? refused.json.output)}`);
    }

    // Each piece of an expression in a nest is read once: the type grammar
    // keeps where it ended or the error it ended in, the parser keeps a
    // verdict for every key inside the outermost one and the tokens that a
    // failed list read, and a key that cannot hold ends the outermost list.
    // On x86_64 Linux one read of the larger size takes 0.7 to 1.4 times as
    // long as eight of the smaller. With only the errors kept and the tokens
    // dropped, the nests in comparisons and around a stray ')' took 3.1 to 6.3
    // times as long, and before #3598 the destructured parameter that ends in
    // an error 5.7 times; the other rows were linear then too. None was
    // measured on the macOS Intel runner. The nest of templates took 6.4 times
    // as long while a template's scan took a key that cannot hold for an error
    // of its own. The sizes stay under the depths at which the list, the type
    // grammar or the parser of the comparison stops with the nesting limit.
    const growth = (shape: NestedText, refused: boolean) => ({
      source: `import { parse } from "goccia:ast";
const shape = ${JSON.stringify(shape)};
const prepare = (size) => shape.before + shape.open.repeat(size) + shape.inner + shape.close.repeat(size) + shape.after;
const work = (text) => {
  let error = null;
  try { parse(text, { typescript: true, fileName: "t.ts", expressions: true }); } catch (thrown) { error = thrown; }
  if (${refused} ? !(error instanceof SyntaxError) : error !== null) throw error ?? new Error("the nest should be a SyntaxError");
};`,
      unit: "levels",
      run: "read",
      runs: "reads",
      args: ["--experimental-ast"],
    });
    const names = "const f: any = 1, a: any = 1, c: any = 1;\n";
    const inKey = { before: `${names}let v: { [`, after: "]: 1 };\n" };
    for (const [label, size, refused, shape] of [
      ["keys in a call's type arguments", 200, false, { before: names, open: "f<{ [", inner: "1", close: "]: 1 }>(1)", after: ";\n" }],
      ["keys in a destructured parameter", 200, false, { before: `${names}const g = ({ [`, open: "f<{ [", inner: "1", close: "]: 1 }>(1)", after: "]: y }) => 1;\n" }],
      ["keys in the object literals of comparisons", 40, false, { before: `${names}a = `, open: "a < { [", inner: "1", close: "]: 1 }", after: ";\n" }],
      ["keys in comparisons in a key", 100, false, { ...inKey, open: "a<{ [", inner: "1", close: "]: 1 }> c" }],
      ["keys in the comparisons of 'new' in a key", 100, false, { ...inKey, open: "new a<{ [", inner: "1", close: "]: 1 }> c" }],
      ["keys in a call's type arguments that end in an error", 100, true, { before: names, open: "f<{ [", inner: "a.", close: "]: 1 }>(1)", after: ";\n" }],
      ["keys in a call's type arguments around a stray ')'", 100, true, { before: names, open: "f<{ [", inner: "a)", close: "]: 1 }>(1)", after: ";\n" }],
      ["keys in a destructured parameter that end in an error", 40, true, { before: `${names}const g = ({ [`, open: "f<{ [", inner: "a.", close: "]: 1 }>(1)", after: "]: y }) => 1;\n" }],
      ["asserted keys in an annotation that end in an error", 100, true, { before: `${names}let v: `, open: "{ [a as ", inner: "a +", close: "]: 1 }", after: ";\n" }],
      ["defaults in an annotation that end in an error", 100, true, { before: `${names}let v: `, open: "(p = ", inner: "a +", close: ") => 1", after: " = null as any;\n" }],
      ["keys in the return types of conditional expressions in a key", 100, false, { ...inKey, open: "a?(b):f<{[", inner: "c", close: "]:1}> =>c:a" }],
      ["comparisons with keys in a row in a destructured parameter's key", 100, false, { before: `${names}const g = ({ [[`, open: "a < { [c + 1]: 1 }, ", inner: "1", close: "", after: "]]: y }) => 1;\n" }],
      ["type arguments around a private name in a key", 100, true, { before: `${names}let v: { [a<`, open: "T<", inner: "typeof b.#c", close: "> ", after: "> c]: 1 };\n" }],
      ["keys in the lists of templates that nothing closes", 30, true, { ...inKey, open: "`${f<{ [", inner: "a", close: "" }],
      ["defaults in a call's type arguments that end in an error", 100, true, { before: names, open: "f<(p: ", inner: "{ [a.]: 1 }", close: ") => 1>(1)", after: ";\n" }],
    ] as [string, number, boolean, NestedText][])
      expectGrowsLinearly(`nested ${label}`, tmp, growth(shape, refused), size, { bound: 1.8, timeout: 180_000 });
  } finally {
    clean(tmp);
  }
}

// -- Mismatched brackets in erased code that holds type syntax -----------------
{
  console.log("A bracket that does not match is refused in an expression among types, whatever type syntax is around it...");
  // The scan that reads type syntax inside brackets (#3643) counts them without
  // their kinds, and nothing parses the superclass of an ambient class after it.
  const cases: ReadonlyArray<readonly [string, string, string, number]> = [
    ["an asserted type ended by a parenthesis in a bracket", "declare class A extends f((x as Q[)) {}", ")", 35],
    ["an asserted type ended in a brace, then a division", "declare class A extends f((x as Q[{) / k) {}", ")", 36],
    ["a parenthesis closed by a bracket after a division", "declare class A extends f((new Box<number> / 2]) {}", "]", 47],
    ["a bracket closed by a parenthesis after a template", "declare class A extends f([`${new Box<number> / 2}`)) {}", ")", 52],
    ["a function's parameters that close each other's brackets", "declare class A extends f((function ([a), (b]) { return 1; })) {}", ")", 40],
    ["a return type that closes the wrong bracket", "declare class A extends f((function (): (a] [b) 1)) {}", "]", 43],
    ["a computed key in an annotation", "let v: { [(new Box<number> / 2]]: T };", "]", 31],
    ["a parameter's default in a function type", "let v: (p: number = [new Box<number> / 2)) => void;", ")", 41],
    ["a computed key in a type alias", "type A = { [(new Box<number> / 2]: T };", "]", 33],
    ["a computed key in an interface", "interface A { m(p: { [(x as Array<number> / 2]: T }): void }", "]", 46],
    ["a computed key that a parenthesis ends in an interface", "interface A { [new Box<number> / 2): T }", ")", 35],
  ];
  const tmp = mkdtemp("goccia-erased-brackets-");
  try {
    const path = join(tmp, "case.ts");
    for (const [desc, source, token, column] of cases) {
      writeFileSync(path, `${source}\n`);
      assertSyntaxError("", desc, [path], { message: `Unexpected "${token}" in type syntax`, line: 1, column });
    }
  } finally {
    clean(tmp);
  }
}

// -- An error points at the text that is wrong (#2769, #2932, #2949) ----------

console.log("An error points at the text that is wrong: duplicate names, enum members, U+2028 and U+2029...");
{
  // A duplicate parameter or declared name is reported where the name
  // repeats, the later of the two; a class or function declaration that
  // repeats a name at its start (#2769).
  const PARAM = "Duplicate parameter name not allowed";
  const FOR_HEAD = "Duplicate lexical binding in for-loop initializer";
  const declared = (name: string) => `Identifier '${name}' has already been declared`;
  const duplicates: ReadonlyArray<readonly [string, string, string[], string, number, number]> = [
    ["an arrow function's parameters", "const f = (x,\n  y,\n  x) => 1;\n", [], PARAM, 3, 3],
    ["an async arrow function's parameters", "const f = async (x,\n  x) => 1;\n", [], PARAM, 2, 3],
    ["a method's parameters", "const o = { m(a,\n  b,\n  a) {} };\n", [], PARAM, 3, 3],
    ["a strict function's parameters", 'function f(a,\n  b,\n  a) { "use strict"; }\n', ["--compat-function"], PARAM, 3, 3],
    ["a name in a parameter pattern", "const f = ([a,\n  b],\n  {c: a}) => 1;\n", [], PARAM, 3, 7],
    ["a class method's parameters", "class C {\n  m(a,\n    a) {}\n}\n", [], PARAM, 3, 5],
    ["parameters on one line", "const f = (a, b, a) => 1;\n", [], PARAM, 1, 18],
    ["a rest parameter, at its name", "const f = (b, ...\n  b) => 1;\n", [], PARAM, 2, 3],
    ["a rest parameter on one line", "const f = (a, ...a) => 1;\n", [], PARAM, 1, 18],
    ["a for head's let list", "for (let a = 0,\n  b = 1,\n  a = 2; a < 1; a++) {}\n",
      ["--compat-traditional-for-loop"], FOR_HEAD, 3, 3],
    ["a for head's let pattern", "for (let [a,\n  a] = []; ; ) {}\n", ["--compat-traditional-for-loop"], FOR_HEAD, 2, 3],
    ["a let list", "let y = 2,\n  z = 1,\n  y = 3;\n", [], declared("y"), 3, 3],
    ["a let after a const", "const q = 1;\nlet r = 2,\n  q = 3;\n", [], declared("q"), 3, 3],
    ["a var after a let in a function", "function g() {\n  let v;\n  var w,\n    v;\n}\n",
      ["--compat-function", "--compat-var"], declared("v"), 4, 5],
    ["a let of a catch parameter's name", "try {} catch (e) {\n  let d,\n    e;\n}\n", [], declared("e"), 3, 5],
    ["a catch parameter pattern", "try {} catch ([e,\n  e]) {}\n", [], declared("e"), 2, 3],
    ["a for-of head", "for (let [a,\n  a] of []) {}\n", [], declared("a"), 2, 3],
    ["a for-in head", "for (const {a,\n  b: a} in {}) {}\n", ["--compat-for-in-loop"], declared("a"), 2, 6],
    ["a let pattern", "let [a,\n  a] = [];\n", [], declared("a"), 2, 3],
    ["a let of a class's name", "class K {}\nlet x = 1,\n  K = 2;\n", [], declared("K"), 3, 3],
    ["a class after a let, at the class", "let K = 1;\nclass K {}\n", [], declared("K"), 2, 1],
    ["a let in a switch", "switch (1) {\n  case 1: let a;\n  case 2: let a;\n}\n", [], declared("a"), 3, 15],
    ["a const in an arrow function's body", "const f = () => {\n  let a = 1;\n  const b = 2,\n    a = 3;\n};\n", [],
      declared("a"), 4, 5],
    ["a let of a parameter's name", "const f = (a) => {\n  let b,\n    a;\n};\n", [], declared("a"), 3, 5],
    ["a var of a for-of head's name in its body", "for (let a of []) {\n  var b,\n    a;\n}\n", ["--compat-var"],
      declared("a"), 3, 5],
    ["a var of a for head's name in its body", "for (let a = 0; a < 1; a++) {\n  var b, a;\n}\n",
      ["--compat-var", "--compat-traditional-for-loop"], declared("a"), 2, 10],
    ["a var of a catch pattern's name", "try {} catch ([e]) {\n  var e;\n}\n", ["--compat-var"], declared("e"), 2, 7],
    ["a var in an inner block of a let's name", "{\n  let a;\n  {\n    var a;\n  }\n}\n", ["--compat-var"],
      declared("a"), 4, 9],
    ["named imports", 'import { a,\n  b,\n  a } from "./m.js";\n', ["--source-type=module"], declared("a"), 3, 3],
    ["a default and a named import", 'import a, {\n  a } from "./m.js";\n', ["--source-type=module"], declared("a"), 2, 3],
    ["a let of an imported name", 'import { a } from "./m.js";\nlet b,\n  a;\n', ["--source-type=module"],
      declared("a"), 3, 3],
  ];
  for (const [desc, source, args, message, line, column] of duplicates)
    assertSyntaxError(source, `a duplicate name in ${desc}`, args, { message, line, column });

  // An enum member whose value is not allowed is reported at its initializer,
  // still once every initializer has run (#2932).
  const member = (name: string) => `Enum member '${name}' must be a number, string, symbol, or bigint`;
  const members: ReadonlyArray<readonly [string, string, string, number, number]> = [
    ["the first member, on one line", "enum E { A = {}, B = 1, C = 2 }\n", "A", 1, 14],
    ["the first member, across lines", "enum E {\n  A = {},\n  B = 1,\n  C = 2\n}\n", "A", 2, 7],
    ["a middle member, across lines", "enum E {\n  A = 1,\n  B = null,\n  C = 3\n}\n", "B", 3, 7],
    ["a middle member, on one line", "enum E { A = 1, B = [], C = 3 }\n", "B", 1, 21],
    ["the last member, on one line", "enum E { A = 1, B = 2, C = [] }\n", "C", 1, 28],
    ["the last member, across lines", "enum E {\n  A = 1,\n  B = 2,\n  C = undefined\n}\n", "C", 4, 7],
    ["a member in a function", "const f = () => {\n  enum E {\n    A = [],\n    B = 1 + 1\n  }\n};\nf();\n", "A", 3, 9],
    ["a member access across lines, at its start", "enum E {\n  A = 1,\n  B = globalThis\n    .nothing\n}\n", "B", 3, 7],
    ["an operator's operands, at their start", "enum E { A = 0 || {} }\n", "A", 1, 14],
  ];
  for (const [desc, source, name, line, column] of members) {
    const { exitCode, json } = runLoaderJson(source);
    if (exitCode !== 1 || json.error?.type !== "TypeError" || json.error?.message !== member(name) ||
        json.error?.line !== line || json.error?.column !== column)
      throw new Error(`${desc} should be TypeError "${member(name)}" at ${line}:${column}, got exit=${exitCode} ` +
        JSON.stringify(json.error));
  }
  const late = runLoaderJson('enum E {\n  A = {},\n  B = (console.log("B ran"), 1)\n}\n');
  if (normalizeLineEndings(late.json.output) !== "B ran\n" || late.json.error?.line !== 2 || late.json.error?.column !== 7)
    throw new Error(`an enum's members should all run before the check, got ${JSON.stringify(late.json)}`);

  // U+2028 and U+2029 end a line wherever they stand: a lexer error after a
  // string that holds one is on the line a parser error there gets, and the
  // line an error shows is the line its position names (#2949).
  const LS = "\u2028";
  const PS = "\u2029";
  const lexed: ReadonlyArray<readonly [string, string, string, number, number]> = [
    ["a character after a string with U+2028", `let x = "a${LS}b"; #\n`, "Unexpected character", 2, 5],
    ["a character after a string with U+2029", `let x = "a${PS}b"; #\n`, "Unexpected character", 2, 5],
    ["a numeric separator after a string with U+2028", `let x = "a${LS}b"; let n = 1__0;\n`,
      "Numeric separator", 2, 15],
    ["a character two lines after a string with U+2028", `let x = "a${LS}b";\nlet y = 1;\n#\n`,
      "Unexpected character", 4, 1],
    ["a character after a template with U+2028", `let x = \`a${LS}b\`; #\n`, "Unexpected character", 2, 5],
    ["a character after a comment with U+2028", `/* a${LS}b */ #\n`, "Unexpected character", 2, 6],
  ];
  for (const [desc, source, messageIncludes, line, column] of lexed)
    assertSyntaxError(source, desc, [], { messageIncludes, line, column });
  // The display: the line numbered as the position's line is that line of the
  // source, and the caret is under the position's column.
  const shows = (desc: string, source: string, line: number, column: number, text: string) => {
    const { text: out } = runLoaderText(source);
    const lines = out.split("\n");
    const at = lines.findIndex((l) => new RegExp(`^\\s*${line} \\| `).test(l));
    const shown = at < 0 ? undefined : lines[at].replace(/^\s*\d+ \| /, "");
    const caret = at < 0 ? undefined : lines[at + 1];
    const bar = caret?.indexOf("| ") ?? -1;
    if (shown !== text || caret == null || bar < 0 || caret.indexOf("^") - (bar + 2) !== column - 1)
      throw new Error(`${desc} should show line ${line} as ${JSON.stringify(text)} with the caret at column ${column}, ` +
        `got: ${out}`);
  };
  shows("a lexer error after a string with U+2028", `let x = "a${LS}b"; #\n`, 2, 5, 'b"; #');
  shows("a parser error after a string with U+2028", `let x = "a${LS}b";\nlet y = ;\nlet z = 3;\n`, 3, 9, "let y = ;");
  shows("a parser error after a comment with U+2029", `// note${PS}more\nlet y = ;\nlet z = 3;\n`, 3, 9, "let y = ;");
  // A --multifile input is split at the lines a position counts, so a
  // separator between two U+2028 is one, as it is between two LF.
  const multifile = runLoaderJson(`null.y;${LS}---${LS}null.x;\n`, ["--multifile", "--output=compact-json"]);
  const parts = multifile.json.files?.map((file: { error?: { fileName: string; line: number; column: number } }) =>
    file.error && `${file.error.fileName}:${file.error.line}:${file.error.column}`);
  if (JSON.stringify(parts) !== JSON.stringify(["<stdin>[part1]:1:6", "<stdin>[part2]:1:6"]))
    throw new Error(`--multifile should split at a separator between two U+2028, got ${JSON.stringify(multifile.json)}`);
  shows("a run-time error after a string with U+2028", `let x = "a${LS}b";\nthrow new Error("boom");\nlet z = 3;\n`,
    3, 7, 'throw new Error("boom");');
}

// -- Early errors that stop a file before it runs (#3700, #2710, #3122) ---------

{
  console.log("Early errors that stop a file before it runs: cover-initialized names, rest initializers and regular expressions...");
  // A cover-initialized name in the object of an assignment target (#3700):
  // the object literal is followed by a member, so it is never read again as
  // a pattern (ES2026 13.2.5.1). The engine binary's pre-parse has its own
  // checks, in scripts/engine/lazy-early-errors-test.sh.
  const SHORTHAND = "Invalid shorthand property initializer";
  // A rest element or rest property with an initializer (#2710): neither
  // AssignmentRestElement nor AssignmentRestProperty has one (ES2026 13.15.5),
  // whatever its target; reported at the rest element.
  const REST = "Rest element may not have a default initializer";
  // An invalid pattern is an early error whatever words it holds (#3122): the
  // repetition-count limit is told apart by its kind, not by the message,
  // which quotes the pattern.
  const QUANTIFIER = (flags: string) =>
    `Invalid regular expression: /(quantifier bound too large/${flags}: Unterminated capturing group`;
  const cases: ReadonlyArray<readonly [string, string, string, number, number]> = [
    ["a member of a cover-initialized object, assigned in an array", "[{y = 1}.x = 1];\n", SHORTHAND, 1, 3],
    ["the same in an arrow function's body", "const f = () => {\n  [{y = 1}.x = 1];\n};\n", SHORTHAND, 2, 5],
    ["a parenthesized cover-initialized object's member", "const f = () => {\n  ({ y = 1 }).x = 1;\n};\n", SHORTHAND, 2, 6],
    ["a computed member in a parameter's default", "const f = (a = [{ b, y = 1 }[0] = 1]) => a;\n", SHORTHAND, 1, 22],
    ["a member chain nested in arrays in a method", "class C {\n  m() {\n    [[{ y = 1 }.x.z = 1]];\n  }\n}\n", SHORTHAND, 3, 9],
    ["a compound assignment", "const f = () => {\n  [{ y = 1 }.x += 1];\n};\n", SHORTHAND, 2, 6],
    ["a rest element's computed member target", 'let o = {};\n[...o["x"] = 1] = [];\n', REST, 2, 2],
    ["a rest element in a for-of head", "let o = {};\nfor ([...o.x = 1] of [[]]) {}\n", REST, 2, 7],
    ["a rest property whose target is a name", "let r;\n({ ...r = 1 } = {});\n", REST, 2, 4],
    ["a rest element whose target is a name", "let r;\n[...r = 1] = [];\n", REST, 2, 2],
    ["a rest element whose target is a pattern", "let r;\n[...[r] = []] = [];\n", REST, 2, 2],
    ["a rest element in an arrow function's body", "let o = {};\nconst f = () => {\n  [...o.x = 1] = [];\n};\n", REST, 3, 4],
    ["the words in code that is never reached", "if (false) {\n  /(quantifier bound too large/;\n}\n", QUANTIFIER(""), 2, 3],
    ["the words in an arrow function that is never called", "const f = () => /(quantifier bound too large/u;\n", QUANTIFIER("u"), 1, 17],
    ["the words in a try block of a method", "class C {\n  m() {\n    try { /(quantifier bound too large/; } catch (e) {}\n  }\n}\n",
      QUANTIFIER(""), 3, 11],
    // A count past the limit does not hide a syntax error after it.
    ["a count past the limit before a syntax error", "if (false) {\n  /a{99999999}(/;\n}\n",
      "Invalid regular expression: /a{99999999}(/: Unterminated capturing group", 2, 3],
    // A parenthesized assignment is not a rest element's initializer, and no
    // simple target either.
    ["a parenthesized assignment as a rest element's target", "let r;\n[...(r = 1)] = [];\n",
      "Parenthesized destructuring target", 2, 8],
  ];
  for (const [desc, source, message, line, column] of cases)
    assertSyntaxError(source, desc, [], { message, line, column });

  // The neighbours run: a rest element without an initializer, a cover-initialized
  // object read as a pattern, a spread of an assignment in an array or object
  // literal that is no pattern, and a repetition count past the RegExp
  // compiler's limit, which throws only when the literal is evaluated.
  const runs: ReadonlyArray<readonly [string, string, string]> = [
    ["a rest element whose target is a pattern with a default", "let a;\n[...[a = 1]] = [];\nconsole.log(a);\n", "1\n"],
    ["a cover-initialized object read as a pattern", "let y;\n[{ y = 2 }] = [{}];\nconsole.log(y);\n", "2\n"],
    ["a spread of an assignment in literals that are no pattern",
      "let r;\nconst a = [...r = [8]];\nconst b = ({ ...r = { c: 9 } });\nconsole.log(a[0] + b.c);\n", "17\n"],
    ["a repetition count past the limit, never evaluated", "if (false) {\n  /a{99999999}/;\n}\nconsole.log(\"ran\");\n", "ran\n"],
    ["a repetition count past the limit, evaluated",
      "let r;\ntry {\n  /a{99999999}/;\n  r = \"made\";\n} catch (e) {\n  r = e.name;\n}\nconsole.log(r);\n", "SyntaxError\n"],
  ];
  for (const [desc, source, output] of runs) {
    const res = runLoaderJson(source);
    if (res.exitCode !== 0 || res.json.ok !== true || normalizeLineEndings(res.json.output) !== output)
      throw new Error(`${desc} should print ${JSON.stringify(output)}, got exit=${res.exitCode} ${JSON.stringify(res.json)}`);
  }
}

console.log("\nAll test-cli-parser.ts tests passed.");
