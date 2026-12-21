/*---
description: goccia:ast with expressions on reports TypeScript assertions and parentheses on for-in loop targets
features: [Goccia, experimental-ast, compat-for-in-loop]
---*/

import { parse } from "goccia:ast";

const parseTypes = (source) =>
  parse(source, { fileName: "types.ts", expressions: true });

const all = (node) => [node, ...node.children.flatMap(all)];

const text = (result, node) => result.source.slice(node.start, node.end);

/** `kind(text)` of a node and everything beneath it, depth first. */
const treeOf = (result, node) =>
  all(node).map((each) => `${each.kind}(${text(result, each)})`);

describe("ast.parse with expressions: assertions on for-in targets", () => {
  test("unparenthesized as on a variable target", () => {
    const result = parseTypes("for (x as any in o) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForInStatement(for (x as any in o) {})",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "Identifier(o)",
      "BlockStatement({})",
    ]);
  });

  test("satisfies on a variable target", () => {
    const result = parseTypes("for (x satisfies string in o) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForInStatement(for (x satisfies string in o) {})",
      "TSSatisfiesExpression(x satisfies string)",
      "Identifier(x)",
      "TSStringKeyword(string)",
      "Identifier(o)",
      "BlockStatement({})",
    ]);
  });

  test("parenthesized as on a variable target", () => {
    const result = parseTypes("for ((x as any) in o) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForInStatement(for ((x as any) in o) {})",
      "ParenthesizedExpression((x as any))",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "Identifier(o)",
      "BlockStatement({})",
    ]);
  });

  test("parentheses without an assertion on a variable target", () => {
    const result = parseTypes("for ((x) in o) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForInStatement(for ((x) in o) {})",
      "ParenthesizedExpression((x))",
      "Identifier(x)",
      "Identifier(o)",
      "BlockStatement({})",
    ]);
  });

  test("chained assertions on a variable target", () => {
    const result = parseTypes("for (x as unknown as string in o) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForInStatement(for (x as unknown as string in o) {})",
      "TSAsExpression(x as unknown as string)",
      "TSAsExpression(x as unknown)",
      "Identifier(x)",
      "TSUnknownKeyword(unknown)",
      "TSStringKeyword(string)",
      "Identifier(o)",
      "BlockStatement({})",
    ]);
  });

  test("as on an array destructuring target", () => {
    const result = parseTypes("for ([x] as [string] in o) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForInStatement(for ([x] as [string] in o) {})",
      "TSAsExpression([x] as [string])",
      "ArrayPattern([x])",
      "Identifier(x)",
      "TSTupleType([string])",
      "TSStringKeyword(string)",
      "Identifier(o)",
      "BlockStatement({})",
    ]);
  });

  test("as on an object destructuring target", () => {
    const result = parseTypes("for ({ a } as { a: string } in o) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForInStatement(for ({ a } as { a: string } in o) {})",
      "TSAsExpression({ a } as { a: string })",
      "ObjectPattern({ a })",
      "Identifier(a)",
      "TSTypeLiteral({ a: string })",
      "TSPropertySignature(a: string)",
      "Identifier(a)",
      "TSTypeAnnotation(: string)",
      "TSStringKeyword(string)",
      "Identifier(o)",
      "BlockStatement({})",
    ]);
  });

  test("member target reports its assertion and parentheses once", () => {
    const result = parseTypes("for ((b.v as string) in o) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForInStatement(for ((b.v as string) in o) {})",
      "ParenthesizedExpression((b.v as string))",
      "TSAsExpression(b.v as string)",
      "MemberExpression(b.v)",
      "Identifier(b)",
      "TSStringKeyword(string)",
      "Identifier(o)",
      "BlockStatement({})",
    ]);
  });
});
