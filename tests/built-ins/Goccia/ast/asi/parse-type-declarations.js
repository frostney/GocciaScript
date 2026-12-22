/*---
description: goccia:ast reports semicolon-less type-level declarations by kind when the host enables ASI
features: [Goccia, experimental-ast, compat-asi]
---*/

import { parse } from "goccia:ast";

describe("ast.parse type-level declarations under ASI", () => {
  test("each semicolon-less type-level form ends at its line break and keeps its kind", () => {
    const lines = [
      'import type { A } from "./a.ts"',
      "export type { A }",
      'export type { A as B } from "./a.ts"',
      'export type * from "./star.ts"',
      "export type T = string | number",
      "type U = A",
      "const value = 1",
    ];
    const source = lines.join("\n") + "\n";
    const nodes = parse(source).root.children;

    expect(nodes.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
      ["ImportDeclaration", true, lines[0]],
      ["ExportDeclaration", true, lines[1]],
      ["ReExportDeclaration", true, lines[2]],
      ["ReExportDeclaration", true, lines[3]],
      ["ExportTypeAliasDeclaration", true, lines[4]],
      ["TypeAliasDeclaration", true, lines[5]],
      ["VariableDeclaration", undefined, lines[6]],
    ]);
  });

  test("the semicolon-less value forms of import type end at their line break", () => {
    for (const line of [
      'import type from "./a.ts"',
      'import type, { y } from "./a.ts"',
      'import type, * as ns from "./a.ts"',
    ]) {
      const source = line + "\nconst value = 1\n";
      const nodes = parse(source).root.children;

      expect(nodes.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
        ["ImportDeclaration", false, line],
        ["VariableDeclaration", undefined, "const value = 1"],
      ]);
    }
  });

  test("declare global with no body ends at its line break, and a brace on the next line is its body", () => {
    const lines = [
      "let value = 0",
      "declare global",
      "value = 1",
      "export declare global",
      "value = 2",
      "declare global",
      "{ interface Window { app: unknown } }",
      "{ value = 3 }",
    ];
    const source = lines.join("\n") + "\n";
    const nodes = parse(source).root.children;

    expect(nodes.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
      ["VariableDeclaration", undefined, lines[0]],
      ["AmbientDeclaration", true, lines[1]],
      ["ExpressionStatement", undefined, lines[2]],
      ["ExportAmbientDeclaration", true, lines[3]],
      ["ExpressionStatement", undefined, lines[4]],
      ["AmbientDeclaration", true, lines.slice(5, 7).join("\n")],
      ["BlockStatement", undefined, lines[7]],
    ]);
  });

  test("a multi-line union without semicolons stays one declaration", () => {
    const source = "export type GroupId =\n  | 'names'\n  | 'functions'\nconst value = 1\n";
    const [alias, declaration] = parse(source).root.children;

    expect(alias.kind).toBe("ExportTypeAliasDeclaration");
    expect(source.slice(alias.start, alias.end)).toBe(
      "export type GroupId =\n  | 'names'\n  | 'functions'",
    );
    expect(declaration.kind).toBe("VariableDeclaration");
  });

  test("a default-exported interface with its name on the line of interface keeps its kind", () => {
    const declaration = "export default interface I {}";
    const source = `${declaration}\nconst value = 1\n`;

    expect(parse(source).root.children.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
      ["ExportInterfaceDeclaration", true, declaration],
      ["VariableDeclaration", undefined, "const value = 1"],
    ]);
  });

  test("a default-exported interface with its name on the line after interface keeps its kind", () => {
    const declaration = "export default interface\nJ {}";
    const source = `${declaration}\nconst value = 1\n`;

    expect(parse(source).root.children.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
      ["ExportInterfaceDeclaration", true, declaration],
      ["VariableDeclaration", undefined, "const value = 1"],
    ]);
  });

  test("a default-exported interface with a line break after every token keeps its kind", () => {
    const declaration = "export default\ninterface\nK\n{}";
    const source = `${declaration}\nconst value = 1\n`;

    expect(parse(source).root.children.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
      ["ExportInterfaceDeclaration", true, declaration],
      ["VariableDeclaration", undefined, "const value = 1"],
    ]);
  });

  test("a default-exported interface with a comment that holds a line break before its name keeps its kind", () => {
    const declaration = "export default interface /* a comment that\nholds a line break */ L {}";
    const source = `${declaration}\nconst value = 1\n`;

    expect(parse(source).root.children.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
      ["ExportInterfaceDeclaration", true, declaration],
      ["VariableDeclaration", undefined, "const value = 1"],
    ]);
  });

  test("the semicolon-less type-only module forms report their specifiers and module path", () => {
    const lines = [
      'import type { A, B } from "./a.ts"',
      "export type { A }",
      'export type { A as B } from "./a.ts"',
      'export type * from "./star.ts"',
    ];
    const source = lines.join("\n") + "\nconst value = 1\n";
    const nodes = parse(source, { expressions: true }).root.children;
    const shape = (node) =>
      node.children.map((child) => `${child.kind}(${source.slice(child.start, child.end)})`);

    expect(nodes.slice(0, 4).map(shape)).toEqual([
      ["ImportSpecifier(A)", "ImportSpecifier(B)", 'StringLiteral("./a.ts")'],
      ["ExportSpecifier(A)"],
      ["ExportSpecifier(A as B)", 'StringLiteral("./a.ts")'],
      ['StringLiteral("./star.ts")'],
    ]);
    expect(nodes.slice(0, 4).map((node) => source.slice(node.start, node.end))).toEqual(lines);
    expect(nodes[4].kind).toBe("VariableDeclaration");
  });

  test("a type-only specifier list that starts on the line after export type is one type-only export", () => {
    const statement = "export type\n{ A, B as C }";
    const source = statement + "\nconst value = 1\n";
    const nodes = parse(source, { expressions: true }).root.children;

    expect(nodes.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
      ["ExportDeclaration", true, statement],
      ["VariableDeclaration", undefined, "const value = 1"],
    ]);
    expect(nodes[0].children.map((child) => `${child.kind}(${source.slice(child.start, child.end)})`)).toEqual([
      "ExportSpecifier(A)",
      "ExportSpecifier(B as C)",
    ]);
  });

  test("a type-only wildcard that starts on the line after export type is one type-only re-export", () => {
    const statement = 'export type\n* from "./star.ts"';
    const source = statement + "\nconst value = 1\n";
    const nodes = parse(source, { expressions: true }).root.children;

    expect(nodes.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
      ["ReExportDeclaration", true, statement],
      ["VariableDeclaration", undefined, "const value = 1"],
    ]);
    expect(nodes[0].children.map((child) => `${child.kind}(${source.slice(child.start, child.end)})`)).toEqual([
      'StringLiteral("./star.ts")',
    ]);
  });

  test("a type-only specifier list whose from clause is on the next line is one type-only re-export", () => {
    const statement = 'export type { A }\nfrom "./a.ts"';
    const source = statement + "\nconst value = 1\n";
    const nodes = parse(source, { expressions: true }).root.children;

    expect(nodes.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
      ["ReExportDeclaration", true, statement],
      ["VariableDeclaration", undefined, "const value = 1"],
    ]);
    expect(nodes[0].children.map((child) => `${child.kind}(${source.slice(child.start, child.end)})`)).toEqual([
      "ExportSpecifier(A)",
      'StringLiteral("./a.ts")',
    ]);
  });

  test("an interface goes on across line breaks from its name to the end of its body", () => {
    const declaration = "interface Shape\n  extends Base\n{\n  area(): number\n}";
    const source = declaration + "\nconst value = 1\n";
    const nodes = parse(source).root.children;

    expect(nodes.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
      ["InterfaceDeclaration", true, declaration],
      ["VariableDeclaration", undefined, "const value = 1"],
    ]);
  });

  // An interface that never reaches its body used to be a declaration over the
  // lines after it, up to the next block, which was taken for the body.
  const withoutBody = (head) => () => parse(head + "\nconst value = 1\n{ run() }\n");

  test("an interface with no body after its name is a SyntaxError", () => {
    expect(withoutBody("interface Shape")).toThrow(SyntaxError);
    expect(withoutBody("interface Shape")).toThrow('Expected "{" before interface body (2:1)');
  });

  test("an interface with no body after its extends list is a SyntaxError", () => {
    expect(withoutBody("interface Shape extends Base")).toThrow(SyntaxError);
    expect(withoutBody("interface Shape extends Base")).toThrow('Expected "," or "{" after extended interface (2:1)');
  });

  test("an ambient module named by a string with no body ends at its line break", () => {
    const lines = ['declare module "virtual:styles"', "const value = 1", 'declare module "virtual:assets"', "{ const url: string }"];
    const source = lines.join("\n") + "\n";
    const nodes = parse(source).root.children;

    expect(nodes.map((node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)])).toEqual([
      ["AmbientDeclaration", true, lines[0]],
      ["VariableDeclaration", undefined, lines[1]],
      ["AmbientDeclaration", true, lines.slice(2, 4).join("\n")],
    ]);
  });

  // An ambient class, enum or namespace with no body used to be a declaration
  // over the lines after it, up to the next block, which was taken for the
  // body. A line break does not end one.
  test("an ambient class with no body after its extends clause is a SyntaxError", () => {
    expect(withoutBody("declare class Shape extends Base")).toThrow(SyntaxError);
    expect(withoutBody("declare class Shape extends Base")).toThrow('Expected "{" before class body (2:1)');
  });

  test("an ambient enum with no body is a SyntaxError", () => {
    expect(withoutBody("declare enum Color")).toThrow(SyntaxError);
    expect(withoutBody("declare enum Color")).toThrow('Expected "{" after enum name (2:1)');
  });

  test("an ambient namespace with no body is a SyntaxError", () => {
    expect(withoutBody("declare namespace Shapes")).toThrow(SyntaxError);
    expect(withoutBody("declare namespace Shapes")).toThrow('Expected "{" after namespace name (2:1)');
  });
});
