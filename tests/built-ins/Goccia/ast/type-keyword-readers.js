/*---
description: The type grammar and a call's type argument look read every TypeScript keyword alike, written plainly or with an escape, in every place a type reads a word
features: [Goccia, experimental-ast]
---*/

import { parse } from "goccia:ast";

// TypeScript 5.9's keywords, from FirstKeyword to LastKeyword.
const KEYWORDS = [
  "abstract", "accessor", "any", "as", "assert", "asserts", "async", "await",
  "bigint", "boolean", "break", "case", "catch", "class", "const",
  "constructor", "continue", "debugger", "declare", "default", "defer",
  "delete", "do", "else", "enum", "export", "extends", "false", "finally",
  "for", "from", "function", "get", "global", "if", "implements", "import",
  "in", "infer", "instanceof", "interface", "intrinsic", "is", "keyof", "let",
  "module", "namespace", "never", "new", "null", "number", "object", "of",
  "out", "override", "package", "private", "protected", "public", "readonly",
  "require", "return", "satisfies", "set", "static", "string", "super",
  "switch", "symbol", "this", "throw", "true", "try", "type", "typeof",
  "undefined", "unique", "unknown", "using", "var", "void", "while", "with",
  "yield",
];

const hex = (letter) => letter.charCodeAt(0).toString(16);

// Each word plainly, and with its first or last letter escaped as \uXXXX and
// as \u{...}.
const forms = (word) => [
  word,
  `\\u${hex(word[0]).padStart(4, "0")}${word.slice(1)}`,
  `${word.slice(0, -1)}\\u${hex(word.at(-1)).padStart(4, "0")}`,
  `\\u{${hex(word[0])}}${word.slice(1)}`,
  `${word.slice(0, -1)}\\u{${hex(word.at(-1))}}`,
];

// The places a type reads a word, a mapped type's key after a bare
// `readonly` among them: where the word is no binding name, the `[` opens a
// computed name that holds an expression, `{ readonly [true in K]: 1 }`,
// which both read as TypeScript's parser reads it.
const PLACES = [
  (w) => w,
  (w) => `${w}[]`,
  (w) => `[string, ${w}]`,
  (w) => `[a: ${w}]`,
  (w) => `[${w}: string]`,
  (w) => `[...${w}]`,
  (w) => `Foo<${w}>`,
  (w) => `string | ${w}`,
  (w) => `string & ${w}`,
  (w) => `keyof ${w}`,
  (w) => `${w} A`,
  (w) => `(a: 1) => ${w} is string`,
  (w) => `(a: 1) => asserts ${w}`,
  (w) => `(a: 1) => a ${w} string`,
  (w) => `(a: 1) => asserts a ${w} string`,
  (w) => `(this: 1) => this ${w} string`,
  (w) => `<${w}>() => 1`,
  (w) => `<${w} T>() => 1`,
  (w) => `<T extends ${w}>() => 1`,
  (w) => `<T = ${w}>() => 1`,
  (w) => `(a: ${w}) => 1`,
  (w) => `() => ${w}`,
  (w) => `{ ${w}: 1 }`,
  (w) => `{ ${w} a: 1 }`,
  (w) => `{ ${w} a(): 1 }`,
  (w) => `{ public ${w} a: 1 }`,
  (w) => `{ ${w} get a(): 1 }`,
  (w) => `{ ${w}(): 1 }`,
  (w) => `{ [${w}]: 1 }`,
  (w) => `{ [${w}.a]: 1 }`,
  (w) => `<const ${w} T>() => 1`,
  (w) => `(${w} a: 1) => 2`,
  (w) => `(public ${w} a: 1) => 2`,
  (w) => `(${w} ...a: 1) => 1`,
  (w) => `(${w})`,
  (w) => `((${w}))`,
  (w) => `{ ${w} #a: 1 }`,
  (w) => `A extends B\n? ${w} : D`,
  (w) => `{ -readonly [${w} in K]: 1 }`,
  (w) => `{ readonly [${w} in K]: 1 }`,
  (w) => `${w}<A>`,
  (w) => `A extends infer V ? ${w} : D`,
  (w) => `{ [K in T]: ${w} }`,
  (w) => `${w}.A`,
  (w) => `A.${w}`,
  (w) => `import("a").${w}`,
  (w) => `import("a", { ${w}: {} })`,
  (w) => `typeof ${w}`,
  (w) => `typeof a.${w}`,
  (w) => `${w} new () => 1`,
  (w) => `A ${w} B ? C : D`,
  (w) => `A extends B ? ${w} : D`,
  (w) => `A extends infer ${w} ? 1 : 0`,
  (w) => `A[${w}]`,
  (w) => `\`a\${${w}}\``,
];

// What the last statement of a TypeScript source reads as: its expression's
// kind, or SyntaxError.
const reads = (source) => {
  try {
    const { root } = parse(source, { fileName: "t.ts", expressions: true });
    const statement = root.children[root.children.length - 1];
    return statement.children[0]?.kind ?? statement.kind;
  } catch (error) {
    if (error instanceof SyntaxError) {
      return "SyntaxError";
    }
    throw error;
  }
};

describe("the type grammar and a call's type arguments read each word alike", () => {
  test("a call takes the list exactly where the annotation's type arguments read", () => {
    const differences = [];
    for (const word of KEYWORDS) {
      for (const form of forms(word)) {
        for (const place of PLACES) {
          const type = place(form);
          const annotation = reads(`let x: Foo<${type}>;`) !== "SyntaxError";
          const call = reads(`f<${type}>(1);`) === "CallExpression";
          if (annotation !== call) {
            differences.push(`${type}: the annotation ${annotation ? "reads" : "refuses"} it, the call ${call ? "takes" : "does not take"} it`);
          }
        }
      }
    }
    expect(differences).toEqual([]);
  });

  // What TypeScript 5.9.3's parser reports for each, apart from the reader
  // test above: each is read alike by the two, and as TypeScript reads it.
  test.each([
    ["any", true],
    ["\\u0061ny", false],
    ["\\u0061ny.A", true],
    ["keyof \\u0069s.B", true],
    ["[debugger]", false],
    ["{ public a: 1 }", true],
    ["{ public get a(): 1 }", false],
    ["{ static static a: 1 }", false],
    ["{ export default: 1 }", false],
    ["{ export type: 1 }", false],
    ["{ default abstract class: 1 }", true],
    ["{ \\u006eew(): 1 }", false],
    ["{ \\u0073tatic a: 1 }", false],
    ["{ [\\u006eumber]: 1 }", true],
    ["{ [break]: 1 }", false],
    ["(public a: 1) => 2", true],
    ["<const export T>() => 1", true],
    ["<\\u0069n T>() => 1", false],
    ["U extends infer V ? class : 1", true],
    ["U extends V ? class : 1", false],
    ["A extends B\n? debugger : D", true],
    ["A extends B\n? \\u0061ny : D", false],
    ["(public ...a: 1) => 1", false],
    ["(z: 1, public ...a: 1) => 1", true],
    ["new (public ...a: 1) => 1", true],
    ["{ public #a: 1 }", true],
    ["{ #a: 1 }", true],
    ["(debugger)", false],
    ["((if))", false],
    ["(const)", true],
    ["abstract \\u006eew () => 1", false],
    ["intrinsic<A>", true],
    ["(this?: 1) => 2", false],
    ["{ -readonly [typeof in K]: 1 }", true],
    ["{ a: 1\n extends: 2 }", true],
    ["A\nextends B ? 1 : 2", false],
    ["(...this: 1) => 1", false],
    ["{ a(static ...this): 1 }", false],
  ])("%s", (type, valid) => {
    expect(reads(`let x: Foo<${type}>;`) !== "SyntaxError").toBe(valid);
    expect(reads(`f<${type}>(1);`) === "CallExpression").toBe(valid);
  });

  // A computed key that holds an expression is read as one by both, as
  // TypeScript reads it, and an unfinished one by neither.
  test.each([
    ["{ [true in K]: 1 }", true],
    ["{ [a + b]: 1 }", true],
    ["{ [(x) => x]: 1 }", true],
    ["{ [a.]: 1 }", false],
    ["{ [a[]]: 1 }", false],
    ["{ [keyof a]: 1 }", false],
    ["{ [a b]: 1 }", false],
    ["{ [async x => 1]: 1 }", false],
    ["{ [k: string]?: 1 }", false],
    ["{ [typeof.a]: 1 }", false],
    ["typeof a.#b", false],
  ])("the computed key or name %s", (type, valid) => {
    expect(reads(`let x: Foo<${type}>;`) !== "SyntaxError").toBe(valid);
    expect(reads(`f<${type}>(1);`) === "CallExpression").toBe(valid);
  });
});
