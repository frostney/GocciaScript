/*---
description: goccia:ast reports type-level declarations by what they were written as, not as empty statements
features: [Goccia, experimental-ast]
---*/

import { parse } from "goccia:ast";

const describeNode = (source, node) => ({
  kind: node.kind,
  typeOnly: node.typeOnly,
  text: source.slice(node.start, node.end),
});

const topLevel = (source) => {
  const result = parse(source, { fileName: "types.ts" });
  return result.root.children.map((node) => describeNode(source, node));
};

describe("ast.parse type-level declarations", () => {
  test("each type-level form has its own kind and covers its own text", () => {
    const lines = [
      'import type { A } from "./a.ts";',
      'import type * as NS from "./ns.ts";',
      "export type { A };",
      'export type { A as B } from "./a.ts";',
      'export type * from "./star.ts";',
      'export type * as Star from "./star.ts";',
      "export type T = string | number;",
      "export interface I { x: number }",
      "type U = { a: 1 };",
      "interface J { y: string }",
    ];

    expect(topLevel(lines.join("\n") + "\n")).toEqual([
      { kind: "ImportDeclaration", typeOnly: true, text: lines[0] },
      { kind: "ImportDeclaration", typeOnly: true, text: lines[1] },
      { kind: "ExportDeclaration", typeOnly: true, text: lines[2] },
      { kind: "ReExportDeclaration", typeOnly: true, text: lines[3] },
      { kind: "ReExportDeclaration", typeOnly: true, text: lines[4] },
      { kind: "ReExportDeclaration", typeOnly: true, text: lines[5] },
      { kind: "ExportTypeAliasDeclaration", typeOnly: true, text: lines[6] },
      { kind: "ExportInterfaceDeclaration", typeOnly: true, text: lines[7] },
      { kind: "TypeAliasDeclaration", typeOnly: true, text: lines[8] },
      { kind: "InterfaceDeclaration", typeOnly: true, text: lines[9] },
    ]);
  });

  test("the runtime module forms carry typeOnly false", () => {
    const lines = [
      'import { B } from "./b.ts";',
      'import { type C, D } from "./c.ts";',
      'import { type E } from "./e.ts";',
      "export { D };",
      "export { type C as F };",
      'export { D as G } from "./d.ts";',
      'export * from "./star.ts";',
    ];

    expect(topLevel(lines.join("\n") + "\n")).toEqual([
      { kind: "ImportDeclaration", typeOnly: false, text: lines[0] },
      { kind: "ImportDeclaration", typeOnly: false, text: lines[1] },
      { kind: "ImportDeclaration", typeOnly: false, text: lines[2] },
      { kind: "ExportDeclaration", typeOnly: false, text: lines[3] },
      { kind: "ExportDeclaration", typeOnly: false, text: lines[4] },
      { kind: "ReExportDeclaration", typeOnly: false, text: lines[5] },
      { kind: "ReExportDeclaration", typeOnly: false, text: lines[6] },
    ]);
  });

  test("import type with a default binding named type is a value import, the type-only forms are not", () => {
    // Each value form binds `type`, so each is parsed alone: one program
    // cannot declare it twice.
    const valueLines = [
      'import type from "./a.ts";',
      'import type, { y } from "./a.ts";',
      'import type, * as ns from "./a.ts";',
    ];
    const typeOnlyLines = [
      'import type from from "./a.ts";',
      'import type T from "./a.ts";',
      'import type { T } from "./a.ts";',
      'import type * as T from "./a.ts";',
    ];

    for (const line of valueLines) {
      expect(topLevel(line + "\n")).toEqual([
        { kind: "ImportDeclaration", typeOnly: false, text: line },
      ]);
    }
    expect(topLevel(typeOnlyLines.join("\n") + "\n")).toEqual(
      typeOnlyLines.map((line) => ({ kind: "ImportDeclaration", typeOnly: true, text: line })),
    );
  });

  test("empty lists, import attributes and comments between tokens do not change the kind", () => {
    const lines = [
      "export type {};",
      'export type {} from "./a.ts";',
      'export type { A } from "./a.json" with { type: "json" };',
      'import type { A } from "./a.json" with { type: "json" };',
      'export /* why */ type /* not */ { A } /* here */ from /* x */ "./a.ts";',
      "export type /* alias */ T = A;",
    ];

    expect(topLevel(lines.join("\n") + "\n")).toEqual([
      { kind: "ExportDeclaration", typeOnly: true, text: lines[0] },
      { kind: "ReExportDeclaration", typeOnly: true, text: lines[1] },
      { kind: "ReExportDeclaration", typeOnly: true, text: lines[2] },
      { kind: "ImportDeclaration", typeOnly: true, text: lines[3] },
      { kind: "ReExportDeclaration", typeOnly: true, text: lines[4] },
      { kind: "ExportTypeAliasDeclaration", typeOnly: true, text: lines[5] },
    ]);
  });

  test("an ambient declaration is reported by kind and covers its whole text", () => {
    const source = [
      "declare const env: {",
      "  mode: string;",
      "};",
      'declare module "virtual:a" {',
      "  export const a: number;",
      "}",
      'declare module "side-effect";',
      "declare global {",
      "  interface Window { app: unknown }",
      "}",
      "export declare function helper(name: string): void;",
      "",
    ].join("\n");
    const lines = source.split("\n");

    expect(topLevel(source)).toEqual([
      { kind: "AmbientDeclaration", typeOnly: true, text: lines.slice(0, 3).join("\n") },
      { kind: "AmbientDeclaration", typeOnly: true, text: lines.slice(3, 6).join("\n") },
      { kind: "AmbientDeclaration", typeOnly: true, text: lines[6] },
      { kind: "AmbientDeclaration", typeOnly: true, text: lines.slice(7, 10).join("\n") },
      { kind: "ExportAmbientDeclaration", typeOnly: true, text: lines[10] },
    ]);
  });

  test("declare global with no body ends at its semicolon, before a closing brace or at the end of the text", () => {
    const lines = [
      "declare global;",
      "{ declare global }",
      "declare global",
      "{ interface Window { app: unknown } }",
      "const value = 1;",
      "declare global",
    ];
    const source = lines.join("\n") + "\n";
    const nodes = parse(source, { fileName: "types.ts" }).root.children;
    const shape = (node) => [node.kind, node.typeOnly, source.slice(node.start, node.end)];

    expect(nodes.map(shape)).toEqual([
      ["AmbientDeclaration", true, lines[0]],
      ["BlockStatement", undefined, lines[1]],
      ["AmbientDeclaration", true, lines.slice(2, 4).join("\n")],
      ["VariableDeclaration", undefined, lines[4]],
      ["AmbientDeclaration", true, lines[5]],
    ]);
    expect(nodes[1].children.map(shape)).toEqual([["AmbientDeclaration", true, "declare global"]]);
  });

  test("an overload signature is reported by kind, and the implementation as a function", () => {
    const lines = [
      "function pick(text: string): string;",
      "export function pick(count: number): number;",
      "export function pick(value: string | number) { return value; }",
    ];
    const kinds = topLevel(lines.join("\n") + "\n");

    expect(kinds.slice(0, 2)).toEqual([
      { kind: "OverloadDeclaration", typeOnly: true, text: lines[0] },
      { kind: "ExportOverloadDeclaration", typeOnly: true, text: lines[1] },
    ]);
    expect(kinds[2].kind).toBe("ExportFunctionDeclaration");
    expect(kinds[2].text).toBe(lines[2]);
  });

  test("a lone semicolon is the only empty statement, and it carries no typeOnly", () => {
    const source = "type A = 1;\n;\nconst b = 2;\n";
    const [alias, empty, declaration] = parse(source).root.children;

    expect(alias.kind).toBe("TypeAliasDeclaration");
    expect(empty.kind).toBe("EmptyStatement");
    expect(source.slice(empty.start, empty.end)).toBe(";");
    expect("typeOnly" in empty).toBe(false);
    expect("typeOnly" in declaration).toBe(false);
  });

  test("a type declaration spanning lines keeps the whole declaration", () => {
    const source = [
      "export type GroupId =",
      "  | 'names'",
      "  | 'functions';",
      "interface Shape {",
      "  area(): number;",
      "}",
      "",
    ].join("\n");

    expect(topLevel(source)).toEqual([
      {
        kind: "ExportTypeAliasDeclaration",
        typeOnly: true,
        text: "export type GroupId =\n  | 'names'\n  | 'functions';",
      },
      {
        kind: "InterfaceDeclaration",
        typeOnly: true,
        text: "interface Shape {\n  area(): number;\n}",
      },
    ]);
  });

  test("a default-exported interface is an exported interface over its whole text", () => {
    const declaration = "export default interface I { x: number }";
    const defaultClass = "export default class C {}";

    expect(topLevel(`${declaration}\n${defaultClass}\n`)).toEqual([
      { kind: "ExportInterfaceDeclaration", typeOnly: true, text: declaration },
      { kind: "ExportDefaultDeclaration", typeOnly: undefined, text: defaultClass },
    ]);
  });

  test("a default-exported interface with a comment between every two tokens covers the comments", () => {
    const declaration = "export /* a */ default /* b */ interface /* c */ J /* d */ {}";

    expect(topLevel(`${declaration}\n`)).toEqual([
      { kind: "ExportInterfaceDeclaration", typeOnly: true, text: declaration },
    ]);
  });

  test("a default-exported interface with an empty type parameter list is an exported interface", () => {
    const declaration = "export default interface K<> {}";

    expect(topLevel(`${declaration}\n`)).toEqual([
      { kind: "ExportInterfaceDeclaration", typeOnly: true, text: declaration },
    ]);
  });

  test("a default-exported interface spanning lines keeps the whole declaration", () => {
    const source = [
      "export default interface",
      "Shape",
      "<T>",
      "{",
      "  area(): T;",
      "}",
      "const after = 1;",
      "",
    ].join("\n");

    expect(topLevel(source)).toEqual([
      {
        kind: "ExportInterfaceDeclaration",
        typeOnly: true,
        text: "export default interface\nShape\n<T>\n{\n  area(): T;\n}",
      },
      { kind: "VariableDeclaration", typeOnly: undefined, text: "const after = 1;" },
    ]);
  });

  test("type declarations inside a block, a function body and a switch case keep their kinds", () => {
    const source = [
      "{ type V = 1; interface K {} }",
      "const f = () => {",
      "  type Local = string;",
      "  return 1;",
      "};",
      "switch (x) {",
      "  case 1:",
      "    interface InCase {}",
      "    break;",
      "}",
      "",
    ].join("\n");
    const [block, declaration, statement] = parse(source).root.children;
    const kinds = (node) => node.children.map((child) => child.kind);

    expect(kinds(block)).toEqual(["TypeAliasDeclaration", "InterfaceDeclaration"]);
    expect(kinds(declaration.children[0])).toEqual([
      "TypeAliasDeclaration",
      "ReturnStatement",
    ]);
    expect(kinds(statement.children[0])).toEqual([
      "InterfaceDeclaration",
      "BreakStatement",
    ]);
  });

  test("an interface whose head spans lines covers its text up to the end of its body", () => {
    const lines = [
      "interface Shape",
      "  <T>",
      "  extends Base<{ id: T }>,",
      "    words.class",
      "{",
      "  area(): number;",
      "}",
      "const value = 1;",
    ];

    expect(topLevel(lines.join("\n") + "\n")).toEqual([
      { kind: "InterfaceDeclaration", typeOnly: true, text: lines.slice(0, 7).join("\n") },
      { kind: "VariableDeclaration", typeOnly: undefined, text: lines[7] },
    ]);
  });

  // An interface that never reaches its body used to be a declaration over the
  // statements after it, up to the next block, which was taken for the body.
  const withoutBody = (head, options) => () =>
    parse(head + "\nconst value = 1;\n{ run(); }\n", { fileName: "types.ts", ...options });

  test("an interface with no body after its name is a SyntaxError", () => {
    expect(withoutBody("interface Shape")).toThrow(SyntaxError);
    expect(withoutBody("interface Shape")).toThrow('Expected "{" before interface body (2:1)');
  });

  test("an interface with no body after its extends list is a SyntaxError", () => {
    expect(withoutBody("interface Shape extends Base")).toThrow(SyntaxError);
    expect(withoutBody("interface Shape extends Base")).toThrow('Expected "," or "{" after extended interface (2:1)');
  });

  test("a default-exported interface with no body is the same SyntaxError", () => {
    expect(withoutBody("export default interface Shape")).toThrow(SyntaxError);
    expect(withoutBody("export default interface Shape")).toThrow('Expected "{" before interface body (2:1)');
  });

  test("an ambient class, enum, namespace or module whose body starts on a later line covers its text up to the end of its body", () => {
    const lines = [
      "declare class Box<T>",
      "  extends Base<T[]>",
      "  implements Named, shapes.Sized<T>",
      "{ value: T; }",
      "declare const enum Size",
      "{ Small }",
      "declare namespace Shapes.Solids",
      "{ const sides: number; }",
      'declare module "virtual:assets"',
      "{ const url: string; }",
      "const value = 1;",
    ];
    const source = lines.join("\n") + "\n";
    const expected = [
      { kind: "AmbientDeclaration", typeOnly: true, text: lines.slice(0, 4).join("\n") },
      { kind: "AmbientDeclaration", typeOnly: true, text: lines.slice(4, 6).join("\n") },
      { kind: "AmbientDeclaration", typeOnly: true, text: lines.slice(6, 8).join("\n") },
      { kind: "AmbientDeclaration", typeOnly: true, text: lines.slice(8, 10).join("\n") },
      { kind: "VariableDeclaration", typeOnly: undefined, text: lines[10] },
    ];

    expect(topLevel(source)).toEqual(expected);
    expect(
      parse(source, { fileName: "types.ts", expressions: true }).root.children.map((node) => describeNode(source, node)),
    ).toEqual(expected);
  });

  // An ambient class, enum, namespace or module that never reaches its body
  // used to be a declaration over the statements after it, up to the next
  // block, which was taken for the body. Each is a SyntaxError for both views.

  const ambientWithoutBodyCases = [
    ["an ambient class", "declare class Shape", 'Expected "{" before class body (2:1)'],
    [
      "an ambient class after its implements list",
      "declare class Shape implements Named",
      'Expected "," or "{" after implemented interface (2:1)',
    ],
    ["an ambient const enum", "declare const enum Size", 'Expected "{" after enum name (2:1)'],
    ["an ambient namespace with a dotted name", "declare namespace Shapes.Solids", 'Expected "{" after namespace name (2:1)'],
    ["an ambient module named by an identifier", "declare module Shapes", 'Expected "{" after module name (2:1)'],
    [
      "an ambient module named by a string",
      'declare module "shapes"',
      'Expected "{" or ";" after module name (automatic semicolon insertion is off by default) (2:1)',
    ],
  ];
  const ambientWithoutBodyViews = [
    ["statements", {}],
    ["expressions", { expressions: true }],
  ];

  for (const [form, head, message] of ambientWithoutBodyCases) {
    for (const [view, options] of ambientWithoutBodyViews) {
      test(`${form} with no body before the next line is a SyntaxError (${view} view)`, () => {
        expect(withoutBody(head, options)).toThrow(SyntaxError);
        expect(withoutBody(head, options)).toThrow(message);
      });
    }
  }

  // A declaration's head that names nothing or does not end where it should
  // is a SyntaxError for both views: `debugger` or an escaped reserved word as
  // an interface's, a type alias's, a namespace's or a module's name (#3121,
  // #3114), a string after `namespace`, and a member after the type arguments
  // of an ambient class's `extends` expression (#3115), and a `/` after a
  // class's type parameters (#3113).
  const headCases = [
    ["an interface named if with an escape", "interface \\u0069f {}", "Keyword must not contain escaped characters (1:11)"],
    ["a type alias named debugger", "type debugger = number;", 'Unexpected reserved word "debugger" (1:6)'],
    ["a namespace named debugger", "declare namespace debugger {}", 'Unexpected reserved word "debugger" (1:19)'],
    ["a namespace named by a string", 'declare namespace "m" {}', "Expected namespace name (1:19)"],
    ["an ambient class with a member after its extends type arguments", "declare class C extends A<B>.C {}", 'Expected "{" before class body (1:29)'],
    ["an ambient class with an optional call with type arguments after its extends type arguments", "declare class C extends A<B>?.<C>() {}", 'Expected "{" before class body (1:29)'],
    ["an ambient class with a second type argument list after its extends type arguments", "declare class C extends A<B><D> {}", 'Expected "{" before class body (1:29)'],
    ["a class with a slash after its type parameters", "class C<T> / 2 {}", 'Expected "{" before class body (1:12)'],
  ];

  for (const [form, source, message] of headCases) {
    for (const [view, options] of ambientWithoutBodyViews) {
      test(`${form} is a SyntaxError (${view} view)`, () => {
        const read = () => parse(source + "\nconst value = 1;\n", { fileName: "types.ts", ...options });
        expect(read).toThrow(SyntaxError);
        expect(read).toThrow(message);
      });
    }
  }

  test("a type-level node has no children and withholds its names", () => {
    const [alias] = parse("type Point = { x: number, y: number };\n").root.children;

    expect(alias.children).toEqual([]);
    expect(Object.keys(alias).sort()).toEqual([
      "children",
      "end",
      "kind",
      "loc",
      "start",
      "typeOnly",
    ]);
  });

  test("re-parsing a type-level node's own text gives the same kind over the same text", () => {
    const source = [
      'import type { A } from "./a.ts";',
      'export type { A } from "./a.ts";',
      "export type { A };",
      "export type T = A;",
      "export interface I {}",
      "export default interface D {}",
      "type U = A;",
      "interface J {}",
      "",
    ].join("\n");

    for (const node of parse(source).root.children) {
      const text = source.slice(node.start, node.end);
      const [again] = parse(text).root.children;

      expect([again.kind, again.typeOnly, text.slice(again.start, again.end)]).toEqual([
        node.kind,
        node.typeOnly,
        text,
      ]);
    }
  });
});

describe("ast.parse abstract classes", () => {
  test("an abstract class covers its abstract modifier", () => {
    const lines = [
      "abstract class A {}",
      "export abstract class B {}",
      "export default abstract class C {}",
    ];
    const source = lines.join("\n") + "\n";

    expect(topLevel(source)).toEqual([
      { kind: "ClassDeclaration", typeOnly: undefined, text: lines[0] },
      { kind: "ExportClassDeclaration", typeOnly: undefined, text: lines[1] },
      { kind: "ExportDefaultDeclaration", typeOnly: undefined, text: lines[2] },
    ]);
  });

  test("an abstract member without a body is not a member", () => {
    const source =
      "abstract class A { abstract f(): void; abstract x: number; protected abstract y = 1; g() {} }\n";
    const [declaration] = parse(source, { fileName: "types.ts", expressions: true }).root.children;

    expect(declaration.children.map((node) => [node.kind, source.slice(node.start, node.end)])).toEqual([
      ["PropertyDefinition", "protected abstract y = 1;"],
      ["MethodDefinition", "g() {}"],
    ]);
  });

  test("a class index signature is not a member", () => {
    const source =
      "class C { [k: string]: number; static readonly [s: symbol]: unknown; größe = 1; [\\u006B: number]: string; m() {} }\n";
    const [declaration] = parse(source, { fileName: "types.ts", expressions: true }).root.children;

    expect(declaration.children.map((node) => [node.kind, source.slice(node.start, node.end)])).toEqual([
      ["PropertyDefinition", "größe = 1;"],
      ["MethodDefinition", "m() {}"],
    ]);
  });
});
