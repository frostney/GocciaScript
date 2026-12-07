/*---
description: goccia:ast with expressions on reports TypeScript assertions and parentheses on targets converted into destructuring patterns
features: [Goccia, experimental-ast]
---*/

import { parse } from "goccia:ast";

const parseTypes = (source) =>
  parse(source, { fileName: "types.ts", expressions: true });

const all = (node) => [node, ...node.children.flatMap(all)];

const text = (result, node) => result.source.slice(node.start, node.end);

/** `kind(text)` of a node and everything beneath it, depth first. */
const treeOf = (result, node) =>
  all(node).map((each) => `${each.kind}(${text(result, each)})`);

describe("ast.parse with expressions: assertions on for-of targets", () => {
  test("parenthesized as on a variable target", () => {
    const result = parseTypes("for ((x as any) of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for ((x as any) of xs) {})",
      "ParenthesizedExpression((x as any))",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("unparenthesized as on a variable target", () => {
    const result = parseTypes("for (x as any of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for (x as any of xs) {})",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("satisfies on a variable target", () => {
    const result = parseTypes("for (x satisfies Item of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for (x satisfies Item of xs) {})",
      "TSSatisfiesExpression(x satisfies Item)",
      "Identifier(x)",
      "TSTypeReference(Item)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("as on a for-await-of variable target", () => {
    const result = parseTypes("for await (x as Item of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForAwaitOfStatement(for await (x as Item of xs) {})",
      "TSAsExpression(x as Item)",
      "Identifier(x)",
      "TSTypeReference(Item)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("parenthesized as on a for-await-of variable target", () => {
    const result = parseTypes("for await ((x as Item) of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForAwaitOfStatement(for await ((x as Item) of xs) {})",
      "ParenthesizedExpression((x as Item))",
      "TSAsExpression(x as Item)",
      "Identifier(x)",
      "TSTypeReference(Item)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("chained as assertions on a loop target", () => {
    const result = parseTypes("for (x as unknown as number of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for (x as unknown as number of xs) {})",
      "TSAsExpression(x as unknown as number)",
      "TSAsExpression(x as unknown)",
      "Identifier(x)",
      "TSUnknownKeyword(unknown)",
      "TSNumberKeyword(number)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("as followed by satisfies on a loop target", () => {
    const result = parseTypes("for (x as unknown satisfies Item of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for (x as unknown satisfies Item of xs) {})",
      "TSSatisfiesExpression(x as unknown satisfies Item)",
      "TSAsExpression(x as unknown)",
      "Identifier(x)",
      "TSUnknownKeyword(unknown)",
      "TSTypeReference(Item)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("as const on a loop target", () => {
    const result = parseTypes("for (x as const of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for (x as const of xs) {})",
      "TSAsExpression(x as const)",
      "Identifier(x)",
      "TSTypeReference(const)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("non-null assertion on a loop target", () => {
    const result = parseTypes("for (x! of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for (x! of xs) {})",
      "TSNonNullExpression(x!)",
      "Identifier(x)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("non-null assertion around a parenthesized assertion on a loop target", () => {
    const result = parseTypes("for ((x as Item)! of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for ((x as Item)! of xs) {})",
      "TSNonNullExpression((x as Item)!)",
      "ParenthesizedExpression((x as Item))",
      "TSAsExpression(x as Item)",
      "Identifier(x)",
      "TSTypeReference(Item)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("parenthesized operand inside an assertion on a loop target", () => {
    const result = parseTypes("for ((x) as any of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for ((x) as any of xs) {})",
      "TSAsExpression((x) as any)",
      "ParenthesizedExpression((x))",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("parentheses without an assertion on a loop target", () => {
    const result = parseTypes("for ((x) of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for ((x) of xs) {})",
      "ParenthesizedExpression((x))",
      "Identifier(x)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("as on an array destructuring loop target", () => {
    const result = parseTypes("for ([x] as [number] of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for ([x] as [number] of xs) {})",
      "TSAsExpression([x] as [number])",
      "ArrayPattern([x])",
      "Identifier(x)",
      "TSTupleType([number])",
      "TSNumberKeyword(number)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("as on an object destructuring loop target", () => {
    const result = parseTypes("for ({ a } as { a: number } of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for ({ a } as { a: number } of xs) {})",
      "TSAsExpression({ a } as { a: number })",
      "ObjectPattern({ a })",
      "Identifier(a)",
      "TSTypeLiteral({ a: number })",
      "TSPropertySignature(a: number)",
      "Identifier(a)",
      "TSTypeAnnotation(: number)",
      "TSNumberKeyword(number)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("assertions on both an array loop target and its element", () => {
    const result = parseTypes("for ([x as any] as [any] of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for ([x as any] as [any] of xs) {})",
      "TSAsExpression([x as any] as [any])",
      "ArrayPattern([x as any])",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "TSTupleType([any])",
      "TSAnyKeyword(any)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });
});

describe("ast.parse with expressions: assertions on destructuring assignment targets", () => {
  test("as on an array destructuring element", () => {
    const result = parseTypes("[x as any] = [1];\n");

    expect(treeOf(result, result.root.children[0].children[0])).toEqual([
      "AssignmentExpression([x as any] = [1])",
      "ArrayPattern([x as any])",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "ArrayExpression([1])",
      "NumericLiteral(1)",
    ]);
  });

  test("parenthesized as on an array destructuring element", () => {
    const result = parseTypes("[(x as any)] = [1];\n");

    expect(treeOf(result, result.root.children[0].children[0])).toEqual([
      "AssignmentExpression([(x as any)] = [1])",
      "ArrayPattern([(x as any)])",
      "ParenthesizedExpression((x as any))",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "ArrayExpression([1])",
      "NumericLiteral(1)",
    ]);
  });

  test("as on an object destructuring property target", () => {
    const result = parseTypes("({ p: x as any } = { p: 1 });\n");
    const assignment = result.root.children[0].children[0].children[0];

    expect(treeOf(result, assignment.children[0])).toEqual([
      "ObjectPattern({ p: x as any })",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
    ]);
  });

  test("parenthesized as on an object destructuring property target", () => {
    const result = parseTypes("({ p: (x as any) } = { p: 1 });\n");
    const assignment = result.root.children[0].children[0].children[0];

    expect(treeOf(result, assignment.children[0])).toEqual([
      "ObjectPattern({ p: (x as any) })",
      "ParenthesizedExpression((x as any))",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
    ]);
  });

  test("assertions on both a computed object key and its destructuring target", () => {
    const result = parseTypes("({ [k as string]: x as any } = { a: 1 });\n");
    const assignment = result.root.children[0].children[0].children[0];

    expect(treeOf(result, assignment.children[0])).toEqual([
      "ObjectPattern({ [k as string]: x as any })",
      "TSAsExpression(k as string)",
      "Identifier(k)",
      "TSStringKeyword(string)",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
    ]);
  });

  test("as on an array destructuring target with a default value", () => {
    const result = parseTypes("[x as any = 1] = [];\n");
    const pattern = result.root.children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ArrayPattern([x as any = 1])",
      "AssignmentPattern(x as any = 1)",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "NumericLiteral(1)",
    ]);
  });

  test("parenthesized as on an array destructuring target with a default value", () => {
    const result = parseTypes("[(x as any) = 1] = [];\n");
    const pattern = result.root.children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ArrayPattern([(x as any) = 1])",
      "AssignmentPattern((x as any) = 1)",
      "ParenthesizedExpression((x as any))",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "NumericLiteral(1)",
    ]);
  });

  test("satisfies on an object destructuring target with a default value", () => {
    const result = parseTypes("({ p: x satisfies number = 1 } = {});\n");
    const pattern = result.root.children[0].children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ObjectPattern({ p: x satisfies number = 1 })",
      "AssignmentPattern(x satisfies number = 1)",
      "TSSatisfiesExpression(x satisfies number)",
      "Identifier(x)",
      "TSNumberKeyword(number)",
      "NumericLiteral(1)",
    ]);
  });

  test("as on an array rest element", () => {
    const result = parseTypes("[...x as any] = [1];\n");
    const pattern = result.root.children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ArrayPattern([...x as any])",
      "RestElement(...x as any)",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
    ]);
  });

  test("parenthesized as on an array rest element covers the closing parenthesis", () => {
    const result = parseTypes("[...(x as any)] = [1];\n");
    const pattern = result.root.children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ArrayPattern([...(x as any)])",
      "RestElement(...(x as any))",
      "ParenthesizedExpression((x as any))",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
    ]);
  });

  test("as on an object rest property", () => {
    const result = parseTypes("({ ...rest as unknown } = obj);\n");
    const pattern = result.root.children[0].children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ObjectPattern({ ...rest as unknown })",
      "RestElement(...rest as unknown)",
      "TSAsExpression(rest as unknown)",
      "Identifier(rest)",
      "TSUnknownKeyword(unknown)",
    ]);
  });

  test("as on the outer array pattern of a destructuring assignment", () => {
    const result = parseTypes("[x] as [number] = [1];\n");
    const assignment = result.root.children[0].children[0];

    expect(treeOf(result, assignment)).toEqual([
      "AssignmentExpression([x] as [number] = [1])",
      "TSAsExpression([x] as [number])",
      "ArrayPattern([x])",
      "Identifier(x)",
      "TSTupleType([number])",
      "TSNumberKeyword(number)",
      "ArrayExpression([1])",
      "NumericLiteral(1)",
    ]);
  });

  test("as on the outer object pattern of a destructuring assignment", () => {
    const result = parseTypes("({ a } as { a: number } = { a: 1 });\n");
    const assignment = result.root.children[0].children[0].children[0];

    expect(treeOf(result, assignment.children[0])).toEqual([
      "TSAsExpression({ a } as { a: number })",
      "ObjectPattern({ a })",
      "Identifier(a)",
      "TSTypeLiteral({ a: number })",
      "TSPropertySignature(a: number)",
      "Identifier(a)",
      "TSTypeAnnotation(: number)",
      "TSNumberKeyword(number)",
    ]);
  });

  test("nested array patterns with inner assertion, outer assertion, and default value", () => {
    const result = parseTypes("[[x as any] as [any] = [1]] = [];\n");
    const pattern = result.root.children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ArrayPattern([[x as any] as [any] = [1]])",
      "AssignmentPattern([x as any] as [any] = [1])",
      "TSAsExpression([x as any] as [any])",
      "ArrayPattern([x as any])",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "TSTupleType([any])",
      "TSAnyKeyword(any)",
      "ArrayExpression([1])",
      "NumericLiteral(1)",
    ]);
  });

  test("nested object patterns with inner as const and outer assertion", () => {
    const result = parseTypes("({ a: { b: x as const } as { b: number } } = obj);\n");
    const pattern = result.root.children[0].children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ObjectPattern({ a: { b: x as const } as { b: number } })",
      "TSAsExpression({ b: x as const } as { b: number })",
      "ObjectPattern({ b: x as const })",
      "TSAsExpression(x as const)",
      "Identifier(x)",
      "TSTypeReference(const)",
      "TSTypeLiteral({ b: number })",
      "TSPropertySignature(b: number)",
      "Identifier(b)",
      "TSTypeAnnotation(: number)",
      "TSNumberKeyword(number)",
    ]);
  });

  test("non-null assertion on an array destructuring element", () => {
    const result = parseTypes("[x!] = [1];\n");
    const pattern = result.root.children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ArrayPattern([x!])",
      "TSNonNullExpression(x!)",
      "Identifier(x)",
    ]);
  });

  test("parentheses without an assertion on an array destructuring element", () => {
    const result = parseTypes("[(x)] = [1];\n");

    expect(treeOf(result, result.root.children[0].children[0])).toEqual([
      "AssignmentExpression([(x)] = [1])",
      "ArrayPattern([(x)])",
      "ParenthesizedExpression((x))",
      "Identifier(x)",
      "ArrayExpression([1])",
      "NumericLiteral(1)",
    ]);
  });

  test("parentheses without an assertion on a destructuring target with a default value", () => {
    const result = parseTypes("[(x) = 1] = [];\n");

    expect(treeOf(result, result.root.children[0].children[0])).toEqual([
      "AssignmentExpression([(x) = 1] = [])",
      "ArrayPattern([(x) = 1])",
      "AssignmentPattern((x) = 1)",
      "ParenthesizedExpression((x))",
      "Identifier(x)",
      "NumericLiteral(1)",
      "ArrayExpression([])",
    ]);
  });

  test("parentheses without an assertion on an array rest element", () => {
    const result = parseTypes("[...(x)] = [1];\n");

    expect(treeOf(result, result.root.children[0].children[0])).toEqual([
      "AssignmentExpression([...(x)] = [1])",
      "ArrayPattern([...(x)])",
      "RestElement(...(x))",
      "ParenthesizedExpression((x))",
      "Identifier(x)",
      "ArrayExpression([1])",
      "NumericLiteral(1)",
    ]);
  });

  test("parentheses without an assertion on an object property target with a default value", () => {
    const result = parseTypes("({ p: (x) = 1 } = {});\n");
    const pattern = result.root.children[0].children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ObjectPattern({ p: (x) = 1 })",
      "AssignmentPattern((x) = 1)",
      "ParenthesizedExpression((x))",
      "Identifier(x)",
      "NumericLiteral(1)",
    ]);
  });

  test("parentheses without an assertion on an object rest property", () => {
    const result = parseTypes("({ ...(x) } = o);\n");
    const pattern = result.root.children[0].children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ObjectPattern({ ...(x) })",
      "RestElement(...(x))",
      "ParenthesizedExpression((x))",
      "Identifier(x)",
    ]);
  });
});

describe("ast.parse with expressions: target assertion guards", () => {
  test("member loop target reports its assertion and parentheses once", () => {
    const result = parseTypes("for ((b.v as number) of xs) {}\n");

    expect(treeOf(result, result.root.children[0])).toEqual([
      "ForOfStatement(for ((b.v as number) of xs) {})",
      "ParenthesizedExpression((b.v as number))",
      "TSAsExpression(b.v as number)",
      "MemberExpression(b.v)",
      "Identifier(b)",
      "TSNumberKeyword(number)",
      "Identifier(xs)",
      "BlockStatement({})",
    ]);
  });

  test("member destructuring target with default reports its assertion once", () => {
    const result = parseTypes("[(b.v as number) = 1] = [];\n");
    const pattern = result.root.children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ArrayPattern([(b.v as number) = 1])",
      "AssignmentPattern((b.v as number) = 1)",
      "ParenthesizedExpression((b.v as number))",
      "TSAsExpression(b.v as number)",
      "MemberExpression(b.v)",
      "Identifier(b)",
      "TSNumberKeyword(number)",
      "NumericLiteral(1)",
    ]);
  });

  test("private member loop target reports its assertion once", () => {
    const result = parseTypes(
      "class C { #x = 0; m() { for (this.#x as number of [1]) {} } }\n",
    );
    const body = result.root.children[0].children[1].children[1];

    expect(treeOf(result, body.children[0])).toEqual([
      "ForOfStatement(for (this.#x as number of [1]) {})",
      "TSAsExpression(this.#x as number)",
      "MemberExpression(this.#x)",
      "ThisExpression(this)",
      "TSNumberKeyword(number)",
      "ArrayExpression([1])",
      "NumericLiteral(1)",
      "BlockStatement({})",
    ]);
  });

  test("private member destructuring target reports its assertion once", () => {
    const result = parseTypes(
      "class C { #x = 0; m() { [this.#x as number] = [1]; } }\n",
    );
    const body = result.root.children[0].children[1].children[1];

    expect(treeOf(result, body.children[0].children[0].children[0])).toEqual([
      "ArrayPattern([this.#x as number])",
      "TSAsExpression(this.#x as number)",
      "MemberExpression(this.#x)",
      "ThisExpression(this)",
      "TSNumberKeyword(number)",
    ]);
  });

  test("private member array destructuring target with default matches public member shape", () => {
    const privateResult = parseTypes(
      "class C { #x = 0; m() { [this.#x = 1] = []; } }\n",
    );
    const publicResult = parseTypes(
      "class C { x = 0; m() { [this.x = 1] = []; } }\n",
    );
    const privatePattern = privateResult.root.children[0].children[1].children[1].children[0].children[0].children[0];
    const publicPattern = publicResult.root.children[0].children[1].children[1].children[0].children[0].children[0];

    expect(treeOf(privateResult, privatePattern)).toEqual([
      "ArrayPattern([this.#x = 1])",
      "AssignmentPattern(this.#x = 1)",
      "MemberExpression(this.#x)",
      "ThisExpression(this)",
      "NumericLiteral(1)",
    ]);
    expect(all(privatePattern).map((node) => node.kind)).toEqual(
      all(publicPattern).map((node) => node.kind),
    );
  });

  test("private member object destructuring target with default matches public member shape", () => {
    const privateResult = parseTypes(
      "class C { #x = 0; m() { ({ a: this.#x = 1 } = {}); } }\n",
    );
    const publicResult = parseTypes(
      "class C { x = 0; m() { ({ a: this.x = 1 } = {}); } }\n",
    );
    const privatePattern = privateResult.root.children[0].children[1].children[1].children[0].children[0].children[0].children[0];
    const publicPattern = publicResult.root.children[0].children[1].children[1].children[0].children[0].children[0].children[0];

    expect(treeOf(privateResult, privatePattern)).toEqual([
      "ObjectPattern({ a: this.#x = 1 })",
      "AssignmentPattern(this.#x = 1)",
      "MemberExpression(this.#x)",
      "ThisExpression(this)",
      "NumericLiteral(1)",
    ]);
    expect(all(privatePattern).map((node) => node.kind)).toEqual(
      all(publicPattern).map((node) => node.kind),
    );
  });

  test("private member for-of destructuring target with default matches public member shape", () => {
    const privateResult = parseTypes(
      "class C { #x = 0; m() { for ([this.#x = 1] of [[]]) {} } }\n",
    );
    const publicResult = parseTypes(
      "class C { x = 0; m() { for ([this.x = 1] of [[]]) {} } }\n",
    );
    const privateLoop = privateResult.root.children[0].children[1].children[1].children[0];
    const publicLoop = publicResult.root.children[0].children[1].children[1].children[0];

    expect(treeOf(privateResult, privateLoop)).toEqual([
      "ForOfStatement(for ([this.#x = 1] of [[]]) {})",
      "ArrayPattern([this.#x = 1])",
      "AssignmentPattern(this.#x = 1)",
      "MemberExpression(this.#x)",
      "ThisExpression(this)",
      "NumericLiteral(1)",
      "ArrayExpression([[]])",
      "ArrayExpression([])",
      "BlockStatement({})",
    ]);
    expect(all(privateLoop).map((node) => node.kind)).toEqual(
      all(publicLoop).map((node) => node.kind),
    );
  });

  test("parenthesized private member destructuring target with default reports its parentheses once", () => {
    const result = parseTypes(
      "class C { #x = 0; m() { [(this.#x) = 1] = []; } }\n",
    );
    const pattern = result.root.children[0].children[1].children[1].children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ArrayPattern([(this.#x) = 1])",
      "AssignmentPattern((this.#x) = 1)",
      "ParenthesizedExpression((this.#x))",
      "MemberExpression(this.#x)",
      "ThisExpression(this)",
      "NumericLiteral(1)",
    ]);
  });

  test("private member destructuring target with non-null assertion and default reports its assertion once", () => {
    const result = parseTypes(
      "class C { #x = 0; m() { [this.#x! = 1] = []; } }\n",
    );
    const pattern = result.root.children[0].children[1].children[1].children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ArrayPattern([this.#x! = 1])",
      "AssignmentPattern(this.#x! = 1)",
      "TSNonNullExpression(this.#x!)",
      "MemberExpression(this.#x)",
      "ThisExpression(this)",
      "NumericLiteral(1)",
    ]);
  });

  test("private member destructuring target with parenthesized as assertion and default reports its assertion once", () => {
    const result = parseTypes(
      "class C { #x = 0; m() { [(this.#x as number) = 1] = []; } }\n",
    );
    const pattern = result.root.children[0].children[1].children[1].children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ArrayPattern([(this.#x as number) = 1])",
      "AssignmentPattern((this.#x as number) = 1)",
      "ParenthesizedExpression((this.#x as number))",
      "TSAsExpression(this.#x as number)",
      "MemberExpression(this.#x)",
      "ThisExpression(this)",
      "TSNumberKeyword(number)",
      "NumericLiteral(1)",
    ]);
  });

  test("private member destructuring target with unparenthesized as assertion and default reports its assertion once", () => {
    const result = parseTypes(
      "class C { #x = 0; m() { [this.#x as number = 1] = []; } }\n",
    );
    const pattern = result.root.children[0].children[1].children[1].children[0].children[0].children[0];

    expect(treeOf(result, pattern)).toEqual([
      "ArrayPattern([this.#x as number = 1])",
      "AssignmentPattern(this.#x as number = 1)",
      "TSAsExpression(this.#x as number)",
      "MemberExpression(this.#x)",
      "ThisExpression(this)",
      "TSNumberKeyword(number)",
      "NumericLiteral(1)",
    ]);
  });

  test("parenthesized private member assignment in destructuring remains a SyntaxError", () => {
    expect(() =>
      parseTypes("class C { #x = 0; m() { [(this.#x = 1)] = []; } }\n"),
    ).toThrow(SyntaxError);
  });

  test("plain parenthesized assignment target keeps its parentheses and assertion", () => {
    const result = parseTypes("(x as any) = 1;\n");

    expect(treeOf(result, result.root.children[0].children[0])).toEqual([
      "AssignmentExpression((x as any) = 1)",
      "ParenthesizedExpression((x as any))",
      "TSAsExpression(x as any)",
      "Identifier(x)",
      "TSAnyKeyword(any)",
      "NumericLiteral(1)",
    ]);
  });

  test("without expressions, pattern target assertions are not reported", () => {
    const result = parse("for ((x as any) of xs) {}\n[x as any] = [1];\n", {
      fileName: "types.ts",
    });

    expect(all(result.root).map((node) => node.kind)).toEqual([
      "Program",
      "ForOfStatement",
      "BlockStatement",
      "ExpressionStatement",
    ]);
  });

  test("parenthesized destructuring loop target with an assertion remains a SyntaxError", () => {
    expect(() => parseTypes("for (([x] as [number]) of xs) {}\n")).toThrow(SyntaxError);
  });

  test("parenthesized destructuring assignment target with an assertion remains a SyntaxError", () => {
    expect(() => parseTypes("([x] as [number]) = [1];\n")).toThrow(SyntaxError);
  });
});
