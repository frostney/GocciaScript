/*---
description: An ambient class, enum, namespace or module is skipped through its body, which may start on a later line, and the code after it runs
features: [types-as-comments]
---*/

// After the head of an ambient class, the name of an ambient enum, namespace
// or module, comes the `{ ... }` body, on the head's line or a later one, and
// a module named by a string may end where a statement ends instead. Each test
// declares one and then runs a statement and a block after it: were the body
// looked for in the wrong place, the statement or the block would be skipped.
// The forms that are refused, such as `declare class Shape` with no body, are
// in scripts/test-cli-parser.ts, since a test file cannot hold one.

// Namespaces and modules are declared at the top level, where TypeScript
// allows them, and so are the exported forms. Each counter counts the
// statements and blocks that ran after the declarations of one test.
let afterNamespaceName = 0;
let afterDottedNamespaceName = 0;
let afterNamespaceNameAcrossLines = 0;
let afterModuleIdentifier = 0;
let afterModuleString = 0;
let afterExportedNamespaceAndModule = 0;
let afterExportedClass = 0;
let afterExportedEnum = 0;

declare namespace Shapes { const sides: number; }
afterNamespaceName += 1;
{ afterNamespaceName += 1; }

declare namespace Shapes.Solids.Round
{
  const radius: number;
}
afterDottedNamespaceName += 1;

// Each part after a `.` may be a reserved word, as in TypeScript.
declare namespace Words.class.default /* a comment */ { }
afterDottedNamespaceName += 1;

declare namespace Spread
  .Over
  .Lines

{ const lines: number; }
afterNamespaceNameAcrossLines += 1;

declare module Assets { const url: string; }
afterModuleIdentifier += 1;

declare module Assets.Images
{ const width: number; }
afterModuleIdentifier += 1;

declare module "virtual:assets" { const url: string; }
afterModuleString += 1;

declare module "virtual:styles";
{ afterModuleString += 1; }

declare module "virtual:fonts"
{ const family: string; }
afterModuleString += 1;

export declare namespace Exported.Inner { }
afterExportedNamespaceAndModule += 1;
export declare module "virtual:exported";
afterExportedNamespaceAndModule += 1;

export declare class ExportedBox<T> extends Base<T[]> implements Named, shapes.Sized<T> { }
afterExportedClass += 1;
export declare abstract class ExportedShape
{ abstract area(): number; }
afterExportedClass += 1;

export declare enum ExportedColor { Red }
afterExportedEnum += 1;
export declare const enum ExportedSize
{ Small }
afterExportedEnum += 1;
{ afterExportedEnum += 1; }

describe("an ambient namespace or module before its body", () => {
  test("a namespace's body may follow its name", () => {
    expect(afterNamespaceName).toBe(2);
    expect(typeof Shapes).toBe("undefined");
  });

  test("a namespace's body may follow a dotted name, whose parts may be reserved words", () => {
    expect(afterDottedNamespaceName).toBe(2);
  });

  test("a namespace's body may follow a dotted name that runs across lines", () => {
    expect(afterNamespaceNameAcrossLines).toBe(1);
  });

  test("a module's body may follow its identifier or dotted name, on its line or a later one", () => {
    expect(afterModuleIdentifier).toBe(2);
    expect(typeof Assets).toBe("undefined");
  });

  test("a module named by a string takes its body on its line or a later one, or ends at a semicolon", () => {
    expect(afterModuleString).toBe(3);
  });

  test("an exported namespace and an exported module are skipped", () => {
    expect(afterExportedNamespaceAndModule).toBe(2);
  });

  test("an exported class and an exported abstract class are skipped through their bodies", () => {
    expect(afterExportedClass).toBe(2);
  });

  test("an exported enum and an exported const enum are skipped through their bodies", () => {
    expect(afterExportedEnum).toBe(3);
  });
});

describe("an ambient module named by a string with no body", () => {
  test("a closing brace ends it", () => {
    const calls: string[] = [];
    { calls.push("in"); declare module "virtual:in-block" }
    calls.push("after");

    expect(calls).toEqual(["in", "after"]);
  });

  test("a semicolon ends it, and the block after it is a block", () => {
    const calls: string[] = [];
    declare module "virtual:then-block";
    { calls.push("block"); }

    expect(calls).toEqual(["block"]);
  });
});

describe("an ambient class before its body", () => {
  test("the body may follow the name on its line", () => {
    let ran = 0;
    declare class Shape { area(): number; }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
    expect(typeof Shape).toBe("undefined");
  });

  test("the body may start on the line after the name", () => {
    let ran = 0;
    declare class Shape
    {
      area(): number;
    }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("blank lines and a comment may stand between the head and the body", () => {
    let ran = 0;
    declare class Shape implements Named // the body comes later

    /* still the head */ { area(): number; }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("type parameters, an extends clause with type arguments and an implements list come before the body", () => {
    let ran = 0;
    declare class Box<T, U = { id: T }> extends Base<T[]> implements Named, shapes.Sized<T>, J { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("each part of the head may start a line of its own", () => {
    let ran = 0;
    declare class Box
      <T>
      extends Base<T>
      implements
        Named,
        shapes.Sized<T>
    {
      value: T;
    }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an entry of the implements list may be a word strict code reserves, or a reserved word after a dot", () => {
    let ran = 0;
    declare class Shape implements static, let, shapes.class, shapes.default { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause that calls, groups or reads a member comes before the body", () => {
    let ran = 0;
    declare class Called extends mixin(Base, { tag: "x" })<number> { }
    declare class Grouped extends (Base as any) { }
    declare class Member extends shapes.Base<string>
    { }
    declare class Indexed extends registry["shape"] implements Named { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause that is a class expression comes before the body", () => {
    let ran = 0;
    declare class Anonymous extends class implements Named { } { }
    declare class Named2 extends class Inner<T> extends Base implements Named { } implements Sized { }
    declare class Bare extends class { } { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an abstract class's body may start on the line after its head", () => {
    let ran = 0;
    declare abstract class Shape extends Base
    {
      abstract area(): number;
    }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("a class named implements before its body", () => {
    let ran = 0;
    declare class implements { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });
});

describe("an ambient enum before its body", () => {
  test("the body may follow the name on its line", () => {
    let ran = 0;
    declare enum Color { Red, Green }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
    expect(typeof Color).toBe("undefined");
  });

  test("the body may start on the line after the name, after a comment", () => {
    let ran = 0;
    declare enum Color // the body comes later
    {
      Red,
    }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("a const enum's body may start on a later line", () => {
    let ran = 0;
    declare const enum Size

    { Small }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });
});

describe("an ambient declaration with a body in a block or a function body", () => {
  test("a class in a block is skipped through its body", () => {
    const calls: string[] = [];
    {
      declare class Shape implements Named { }
      calls.push("in");
    }
    calls.push("after");

    expect(calls).toEqual(["in", "after"]);
  });

  test("an enum in a block is skipped through its body", () => {
    const calls: string[] = [];
    {
      declare enum Color { Red }
      calls.push("in");
    }
    calls.push("after");

    expect(calls).toEqual(["in", "after"]);
  });

  test("an abstract class in a function body is skipped through its body", () => {
    const f = () => {
      declare abstract class Shape { }
      return "ran";
    };

    expect(f()).toBe("ran");
  });

  test("a const enum in a function body is skipped through its body", () => {
    const f = () => {
      declare const enum Size { Small }
      return "ran";
    };

    expect(f()).toBe("ran");
  });
});
