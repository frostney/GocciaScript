/*---
description: goccia:ast reports a namespace as NamespaceDeclaration or ExportNamespaceDeclaration, with its body's statements as children and typeOnly true when it holds types alone
features: [Goccia, experimental-ast]
---*/

import { parse } from "goccia:ast";

const describeNode = (source, node) => ({
  kind: node.kind,
  typeOnly: node.typeOnly,
  text: source.slice(node.start, node.end),
  children: node.children.map((child) => describeNode(source, child)),
});

const topLevel = (source, options = {}) =>
  parse(source, { fileName: "namespaces.ts", ...options }).root.children.map(
    (node) => describeNode(source, node),
  );

describe("ast.parse namespaces", () => {
  test("a namespace covers its whole text and its body's statements are its children", () => {
    const source = "namespace A.B { export const x = 1; const y = 2; }\n";
    expect(topLevel(source)).toEqual([
      {
        kind: "NamespaceDeclaration",
        typeOnly: false,
        text: "namespace A.B { export const x = 1; const y = 2; }",
        children: [
          {
            kind: "ExportVariableDeclaration",
            typeOnly: undefined,
            text: "export const x = 1;",
            children: [],
          },
          {
            kind: "VariableDeclaration",
            typeOnly: undefined,
            text: "const y = 2;",
            children: [],
          },
        ],
      },
    ]);
  });

  test("a namespace of types alone is typeOnly, and so is its exported form", () => {
    const lines = [
      "namespace T { type U = 1; interface I {} }",
      "export namespace S { export type V = 2; }",
      "export namespace M { let y = 1; }",
    ];
    const nodes = topLevel(lines.join("\n") + "\n", { sourceType: "module" });
    expect(nodes.map((node) => [node.kind, node.typeOnly, node.text])).toEqual([
      ["NamespaceDeclaration", true, lines[0]],
      ["ExportNamespaceDeclaration", true, lines[1]],
      ["ExportNamespaceDeclaration", false, lines[2]],
    ]);
    expect(nodes[0].children.map((node) => node.kind)).toEqual([
      "TypeAliasDeclaration",
      "InterfaceDeclaration",
    ]);
  });

  test("typeOnly looks into nested namespaces, and a declare statement is code that runs", () => {
    const lines = [
      "namespace Outer { namespace Inner { type T = 1; } }",
      "namespace Ambient { declare const x: number; }",
    ];
    const nodes = topLevel(lines.join("\n") + "\n");
    expect(nodes.map((node) => [node.kind, node.typeOnly, node.text])).toEqual([
      ["NamespaceDeclaration", true, lines[0]],
      ["NamespaceDeclaration", false, lines[1]],
    ]);
    expect(nodes[0].children.map((node) => [node.kind, node.typeOnly])).toEqual([
      ["NamespaceDeclaration", true],
    ]);
  });

  test("a nested exported namespace is an ExportNamespaceDeclaration inside its parent", () => {
    const source = "namespace A { export namespace B { export const z = 3; } }";
    const [outer] = topLevel(source);
    expect(outer.kind).toBe("NamespaceDeclaration");
    expect(outer.children.map((node) => [node.kind, node.text])).toEqual([
      ["ExportNamespaceDeclaration", "export namespace B { export const z = 3; }"],
    ]);
    expect(outer.children[0].children.map((node) => node.kind)).toEqual([
      "ExportVariableDeclaration",
    ]);
  });

  test("the expression view reports the expressions beneath a namespace's statements", () => {
    const source = "namespace N { export const x = 1; }";
    const [node] = parse(source, { expressions: true }).root.children;
    expect(node.kind).toBe("NamespaceDeclaration");
    expect(node.children[0].kind).toBe("ExportVariableDeclaration");
    expect(node.children[0].children.map((child) => child.kind)).toEqual([
      "NumericLiteral",
    ]);
  });

  test("the parser refuses a namespace's export forms and enum merges, and leaves this to the compiler", () => {
    expect(() => parse("namespace N { this; }")).not.toThrow();
    expect(() => parse("namespace N { export default 1; }")).toThrow(SyntaxError);
    expect(() => parse("enum E { A }\nnamespace E { export const x = 1; }")).toThrow(
      SyntaxError,
    );
  });
});
