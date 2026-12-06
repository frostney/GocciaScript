/*---
description: goccia:ast reports SpreadElement and RestElement nodes starting at their `...`, and a shorthand default's strict-mode error at its `=`
features: [Goccia, experimental-ast]
---*/

// Every position here is read before a parse that moves on, and a build may
// evaluate a call's arguments in either order. Keep this file apart from
// parse-expressions.js, which the WebAssembly run skips
// (tests/wasm-known-failures.txt): these tests have to run there.

import { parse } from "goccia:ast";

const parseExpressions = (source, options = {}) =>
  parse(source, { fileName: "t.js", ...options, expressions: true });

const find = (node, kind) => {
  if (node.kind === kind) {
    return node;
  }

  return node.children.reduce(
    (found, child) => found ?? find(child, kind),
    undefined,
  );
};

const findAll = (node, kind) => [
  ...(node.kind === kind ? [node] : []),
  ...node.children.flatMap((child) => findAll(child, kind)),
];

const all = (node) => [node, ...node.children.flatMap(all)];

const text = (result, node) => result.source.slice(node.start, node.end);

const treeOf = (result, node) =>
  all(node).map((each) => `${each.kind}(${text(result, each)})`);

describe("ast.parse with expressions: call argument spread ranges", () => {
  test("plain call argument spread covers its `...`", () => {
    const result = parseExpressions("f(...xs);\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...xs)",
      "Identifier(xs)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 3 });
  });

  test("middle spread argument in a call covers its `...`", () => {
    const result = parseExpressions("f(a, ...xs, b);\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...xs)",
      "Identifier(xs)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 6 });
  });

  test("new expression argument spread covers its `...`", () => {
    const result = parseExpressions("new F(...xs);\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...xs)",
      "Identifier(xs)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 7 });
  });

  test("member call argument spread covers its `...`", () => {
    const result = parseExpressions("o.m(...xs);\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...xs)",
      "Identifier(xs)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 5 });
  });

  test("optional member call argument spread covers its `...`", () => {
    const result = parseExpressions("o?.f(...xs);\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...xs)",
      "Identifier(xs)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 6 });
  });

  test("optional call argument spread covers its `...`", () => {
    const result = parseExpressions("o?.(...xs);\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...xs)",
      "Identifier(xs)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 5 });
  });

  test("optional computed member call argument spread covers its `...`", () => {
    const result = parseExpressions("o?.[k](...xs);\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...xs)",
      "Identifier(xs)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 8 });
  });

  test("super call argument spread covers its `...`", () => {
    const result = parseExpressions(
      "class A extends B { constructor() { super(...xs); } }\n",
    );
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...xs)",
      "Identifier(xs)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 43 });
  });

  test("tagged template call argument spread covers its `...`", () => {
    const result = parseExpressions("tag`a`(...xs);\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...xs)",
      "Identifier(xs)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 8 });
  });

  test("decorator call argument spread covers its `...`", () => {
    const result = parseExpressions("class A { @d(...xs) m() {} }\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...xs)",
      "Identifier(xs)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 14 });
  });

  test("spread with a member chain argument covers its `...` and full argument", () => {
    const result = parseExpressions("f(...a.b.c);\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...a.b.c)",
      "MemberExpression(a.b.c)",
      "MemberExpression(a.b)",
      "Identifier(a)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 3 });
  });

  test("two spreads in one call each cover their own `...`", () => {
    const result = parseExpressions("f(...xs, ...ys);\n");
    const spreads = findAll(result.root, "SpreadElement");

    expect(spreads.map((spread) => treeOf(result, spread))).toEqual([
      ["SpreadElement(...xs)", "Identifier(xs)"],
      ["SpreadElement(...ys)", "Identifier(ys)"],
    ]);
    expect(spreads.map((spread) => spread.loc.start)).toEqual([
      { line: 1, column: 3 },
      { line: 1, column: 10 },
    ]);
  });
});

describe("ast.parse with expressions: binding pattern rest ranges", () => {
  test("array binding pattern rest covers its `...`", () => {
    const result = parseExpressions("const [...rest] = xs;\n");
    const rest = find(result.root, "RestElement");

    expect(treeOf(result, rest)).toEqual([
      "RestElement(...rest)",
      "Identifier(rest)",
    ]);
    expect(rest.loc.start).toEqual({ line: 1, column: 8 });
  });

  test("object binding pattern rest covers its `...`", () => {
    const result = parseExpressions("const { a, ...others } = o;\n");
    const rest = find(result.root, "RestElement");

    expect(treeOf(result, rest)).toEqual([
      "RestElement(...others)",
      "Identifier(others)",
    ]);
    expect(rest.loc.start).toEqual({ line: 1, column: 12 });
  });

  test("array binding pattern rest in a parameter covers its `...`", () => {
    const result = parseExpressions("const h = ([first, ...inner]) => 1;\n");
    const rest = find(result.root, "RestElement");

    expect(treeOf(result, rest)).toEqual([
      "RestElement(...inner)",
      "Identifier(inner)",
    ]);
    expect(rest.loc.start).toEqual({ line: 1, column: 20 });
  });

  test("array binding pattern rest in a for-of head covers its `...`", () => {
    const result = parseExpressions("for (const [...r] of xs) {}\n");
    const rest = find(result.root, "RestElement");

    expect(treeOf(result, rest)).toEqual([
      "RestElement(...r)",
      "Identifier(r)",
    ]);
    expect(rest.loc.start).toEqual({ line: 1, column: 13 });
  });

  test("nested binding pattern after `...` covers its `...` and nested pattern", () => {
    const result = parseExpressions("const [...[a, b]] = xs;\n");
    const rest = find(result.root, "RestElement");

    expect(treeOf(result, rest)).toEqual([
      "RestElement(...[a, b])",
      "ArrayPattern([a, b])",
      "Identifier(a)",
      "Identifier(b)",
    ]);
    expect(rest.loc.start).toEqual({ line: 1, column: 8 });
  });

  test("object binding pattern rest in a parameter covers its `...`", () => {
    const result = parseExpressions("const h = ({ a, ...rest }) => 1;\n");
    const rest = find(result.root, "RestElement");

    expect(treeOf(result, rest)).toEqual([
      "RestElement(...rest)",
      "Identifier(rest)",
    ]);
    expect(rest.loc.start).toEqual({ line: 1, column: 17 });
  });
});

describe("ast.parse with expressions: spread and rest range guards", () => {
  test("object literal spread covers its `...`", () => {
    const result = parseExpressions("({ ...o });\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...o)",
      "Identifier(o)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 4 });
  });

  test("object assignment target rest covers its `...`", () => {
    const result = parseExpressions("({ ...others } = o);\n");
    const rest = find(result.root, "RestElement");

    expect(treeOf(result, rest)).toEqual([
      "RestElement(...others)",
      "Identifier(others)",
    ]);
    expect(rest.loc.start).toEqual({ line: 1, column: 4 });
  });

  test("rest parameter stays a Parameter node covering its `...`", () => {
    const result = parseExpressions("const g = (...args) => 1;\n");
    const parameter = find(result.root, "Parameter");

    expect(parameter.rest).toBe(true);
    expect(text(result, parameter)).toBe("...args");
    expect(parameter.loc.start).toEqual({ line: 1, column: 12 });
    expect(find(result.root, "RestElement")).toBeUndefined();
  });

  test("array literal spread covers its `...`", () => {
    const result = parseExpressions("[...xs];\n");
    const spread = find(result.root, "SpreadElement");

    expect(treeOf(result, spread)).toEqual([
      "SpreadElement(...xs)",
      "Identifier(xs)",
    ]);
    expect(spread.loc.start).toEqual({ line: 1, column: 2 });
  });

  test("array assignment target rest covers its `...`", () => {
    const result = parseExpressions("[...rest] = xs;\n");
    const rest = find(result.root, "RestElement");

    expect(treeOf(result, rest)).toEqual([
      "RestElement(...rest)",
      "Identifier(rest)",
    ]);
    expect(rest.loc.start).toEqual({ line: 1, column: 2 });
  });
});

describe("error position of a shorthand destructuring default", () => {
  test("strict-mode error for the target is reported at the `=`, not at the end of the default", () => {
    let caught;
    try {
      parseExpressions("({ eval = x + y } = o);\n");
    } catch (error) {
      caught = error;
    }
    expect(caught).toBeInstanceOf(SyntaxError);
    expect(caught.message).toBe(
      "Unexpected eval or arguments in strict mode (1:9)",
    );
  });
});
