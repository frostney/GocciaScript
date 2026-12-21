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
// allows them, and so are the exported forms. Each group counts the
// statements and blocks that ran after its declarations.
let afterNamespaces = 0;
let afterModules = 0;
let afterExported = 0;

declare namespace Shapes { const sides: number; }
afterNamespaces += 1;
{ afterNamespaces += 1; }

declare namespace Shapes.Solids.Round
{
  const radius: number;
}
afterNamespaces += 1;

// Each part after a `.` may be a reserved word, as in TypeScript.
declare namespace Words.class.default /* a comment */ { }
afterNamespaces += 1;

declare namespace Spread
  .Over
  .Lines

{ const lines: number; }
afterNamespaces += 1;

declare module Assets { const url: string; }
afterModules += 1;

declare module Assets.Images
{ const width: number; }
afterModules += 1;

declare module "virtual:assets" { const url: string; }
afterModules += 1;

declare module "virtual:styles";
{ afterModules += 1; }

declare module "virtual:fonts"
{ const family: string; }
afterModules += 1;

export declare namespace Exported.Inner { }
afterExported += 1;
export declare module "virtual:exported";
afterExported += 1;
export declare class ExportedBox<T> extends Base<T[]> implements Named, shapes.Sized<T> { }
afterExported += 1;
export declare abstract class ExportedShape
{ abstract area(): number; }
afterExported += 1;
export declare enum ExportedColor { Red }
afterExported += 1;
export declare const enum ExportedSize
{ Small }
afterExported += 1;
{ afterExported += 1; }

describe("an ambient namespace or module before its body", () => {
  test("a namespace's body may follow its name, a dotted name, or a name across lines", () => {
    expect(afterNamespaces).toBe(5);
    expect(typeof Shapes).toBe("undefined");
  });

  test("a module's body may follow its identifier or its string, on its line or a later one", () => {
    expect(afterModules).toBe(5);
    expect(typeof Assets).toBe("undefined");
  });

  test("the exported forms are skipped through their bodies", () => {
    expect(afterExported).toBe(7);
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
  test("a class and an enum in a block are skipped through their bodies", () => {
    const calls: string[] = [];
    {
      declare class Shape implements Named { }
      declare enum Color { Red }
      calls.push("in");
    }
    calls.push("after");

    expect(calls).toEqual(["in", "after"]);
  });

  test("a class and an enum in a function body are skipped through their bodies", () => {
    const f = () => {
      declare abstract class Shape { }
      declare const enum Size { Small }
      return "ran";
    };

    expect(f()).toBe("ran");
  });
});
