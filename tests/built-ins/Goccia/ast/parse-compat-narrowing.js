/*---
description: goccia:ast parse() compat option narrows or replaces the host's active compatibility modes for that call only
features: [Goccia, experimental-ast, compat-function]
---*/

import { parse } from "goccia:ast";

const kinds = (node) => node.children.map((child) => child.kind);

describe("ast.parse compat narrowing from a host with compat-function", () => {
  test("omitting compat or passing undefined inherits the host's compat-function mode", () => {
    expect(kinds(parse("function f() {}\n").root)).toEqual(["FunctionDeclaration"]);
    expect(kinds(parse("function f() {}\n", { compat: undefined }).root)).toEqual(["FunctionDeclaration"]);
  });

  test("compat: [] narrows the parse to the recommended profile", () => {
    expect(() => parse("function f() {}\n", { compat: [] })).toThrow(SyntaxError);
    expect(kinds(parse("const f = () => 1;\n", { compat: [] }).root)).toEqual(["VariableDeclaration"]);
  });

  test("an explicit compat list replaces the host's modes rather than adding to them", () => {
    expect(kinds(parse("var x = 1;\n", { compat: ["var"] }).root)).toEqual(["VariableDeclaration"]);
    expect(() => parse("function f() {}\n", { compat: ["var"] })).toThrow(SyntaxError);
    expect(kinds(parse("function f() { var x = 1; }\n", { compat: ["function", "var"] }).root)).toEqual([
      "FunctionDeclaration",
    ]);
  });

  test("narrowing one parse does not change later parses that omit compat", () => {
    expect(() => parse("function f() {}\n", { compat: [] })).toThrow(SyntaxError);
    expect(kinds(parse("function f() {}\n").root)).toEqual(["FunctionDeclaration"]);
  });
});
