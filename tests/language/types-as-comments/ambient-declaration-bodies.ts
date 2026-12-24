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
// statements and blocks that ran after one declaration.
let afterNamespaceName = 0;
let afterDottedNamespaceName = 0;
let afterReservedWordsInDottedName = 0;
let afterNamespaceNameAcrossLines = 0;
let afterNamespaceWithDeclarations = 0;
let afterModuleIdentifier = 0;
let afterModuleDottedName = 0;
let afterModuleStringBody = 0;
let afterModuleStringSemicolon = 0;
let afterModuleStringBodyOnLaterLine = 0;
let afterExportedNamespace = 0;
let afterExportedModuleString = 0;
let afterExportedClass = 0;
let afterExportedAbstractClass = 0;
let afterExportedEnum = 0;
let afterExportedConstEnum = 0;

declare namespace Shapes { const sides: number; }
afterNamespaceName += 1;
{ afterNamespaceName += 1; }

declare namespace Shapes.Solids.Round
{
  const radius: number;
}
afterDottedNamespaceName += 1;
{ afterDottedNamespaceName += 1; }

// Each part after a `.` may be a reserved word, as in TypeScript.
declare namespace Words.class.default /* a comment */ { }
afterReservedWordsInDottedName += 1;
{ afterReservedWordsInDottedName += 1; }

declare namespace Spread
  .Over
  .Lines

{ const lines: number; }
afterNamespaceNameAcrossLines += 1;
{ afterNamespaceNameAcrossLines += 1; }

// The declarations inside the body, with bodies of their own, are skipped
// with it.
declare namespace Library {
  class Widget { size: number; }
  enum Kind { Small }
  namespace Inner { function make(): Widget; }
  function create(): Widget;
}
afterNamespaceWithDeclarations += 1;
{ afterNamespaceWithDeclarations += 1; }

declare module Assets { const url: string; }
afterModuleIdentifier += 1;
{ afterModuleIdentifier += 1; }

declare module Assets.Images
{ const width: number; }
afterModuleDottedName += 1;
{ afterModuleDottedName += 1; }

declare module "virtual:assets" { const url: string; }
afterModuleStringBody += 1;
{ afterModuleStringBody += 1; }

declare module "virtual:styles";
afterModuleStringSemicolon += 1;
{ afterModuleStringSemicolon += 1; }

declare module "virtual:fonts"
{ const family: string; }
afterModuleStringBodyOnLaterLine += 1;
{ afterModuleStringBodyOnLaterLine += 1; }

export declare namespace Exported.Inner { }
afterExportedNamespace += 1;
{ afterExportedNamespace += 1; }

export declare module "virtual:exported";
afterExportedModuleString += 1;
{ afterExportedModuleString += 1; }

export declare class ExportedBox<T> extends Base<T[]> implements Named, shapes.Sized<T> { }
afterExportedClass += 1;
{ afterExportedClass += 1; }

export declare abstract class ExportedShape
{ abstract area(): number; }
afterExportedAbstractClass += 1;
{ afterExportedAbstractClass += 1; }

export declare enum ExportedColor { Red }
afterExportedEnum += 1;
{ afterExportedEnum += 1; }

export declare const enum ExportedSize
{ Small }
afterExportedConstEnum += 1;
{ afterExportedConstEnum += 1; }

describe("an ambient namespace or module before its body", () => {
  test("a namespace's body may follow its name", () => {
    expect(afterNamespaceName).toBe(2);
    expect(typeof Shapes).toBe("undefined");
  });

  test("a namespace's body may follow a dotted name, on a later line", () => {
    expect(afterDottedNamespaceName).toBe(2);
  });

  test("the parts of a dotted name after a dot may be reserved words", () => {
    expect(afterReservedWordsInDottedName).toBe(2);
  });

  test("a namespace's body may follow a dotted name that runs across lines", () => {
    expect(afterNamespaceNameAcrossLines).toBe(2);
  });

  test("a namespace's body may hold declarations with bodies of their own", () => {
    expect(afterNamespaceWithDeclarations).toBe(2);
    expect(typeof Library).toBe("undefined");
  });

  test("a module's body may follow its identifier", () => {
    expect(afterModuleIdentifier).toBe(2);
    expect(typeof Assets).toBe("undefined");
  });

  test("a module's body may follow its dotted name, on a later line", () => {
    expect(afterModuleDottedName).toBe(2);
  });

  test("a module named by a string takes its body on its line", () => {
    expect(afterModuleStringBody).toBe(2);
  });

  test("a module named by a string with no body ends at a semicolon", () => {
    expect(afterModuleStringSemicolon).toBe(2);
  });

  test("a module named by a string takes its body on a later line", () => {
    expect(afterModuleStringBodyOnLaterLine).toBe(2);
  });

  test("an exported namespace is skipped through its body", () => {
    expect(afterExportedNamespace).toBe(2);
  });

  test("an exported module named by a string ends at a semicolon", () => {
    expect(afterExportedModuleString).toBe(2);
  });

  test("an exported class is skipped through its body", () => {
    expect(afterExportedClass).toBe(2);
  });

  test("an exported abstract class is skipped through its body on a later line", () => {
    expect(afterExportedAbstractClass).toBe(2);
  });

  test("an exported enum is skipped through its body", () => {
    expect(afterExportedEnum).toBe(2);
  });

  test("an exported const enum is skipped through its body on a later line", () => {
    expect(afterExportedConstEnum).toBe(2);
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

  test("an entry of the implements list may be a word strict code reserves", () => {
    let ran = 0;
    declare class Shape implements static, let { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an entry of the implements list may end in a reserved word after a dot", () => {
    let ran = 0;
    declare class Shape implements shapes.class, shapes.default { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause that calls with type arguments comes before the body", () => {
    let ran = 0;
    declare class Called extends mixin(Base, { tag: "x" })<number> { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  // Type arguments end an extends expression unless a call or a tagged
  // template follows them (#3115); what follows those goes on as before.
  test("an extends clause that calls a name with type arguments comes before the body", () => {
    let ran = 0;
    declare class Made extends make<number>(1) { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause that reads a member of a call with type arguments comes before the body", () => {
    let ran = 0;
    declare class Chained extends make<number>(1).Base<string> { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause that tags a template with type arguments comes before the body", () => {
    let ran = 0;
    declare class Tagged extends tag<string>`base` { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause in parentheses comes before the body", () => {
    let ran = 0;
    declare class Grouped extends (Base as any) { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause that reads a member comes before the body on a later line", () => {
    let ran = 0;
    declare class Member extends shapes.Base<string>
    { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause that reads an optional member comes before the body", () => {
    let ran = 0;
    declare class Optional extends shapes?.Base { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause that indexes comes before an implements list", () => {
    let ran = 0;
    declare class Indexed extends registry["shape"] implements Named { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause that is an anonymous class expression with an implements list comes before the body", () => {
    let ran = 0;
    declare class Anonymous extends class implements Named { } { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause that is a named class expression with a head of its own comes before an implements list", () => {
    let ran = 0;
    declare class Outer extends class Inner<T> extends Base implements Named { } implements Sized { }
    ran += 1;
    { ran += 1; }

    expect(ran).toBe(2);
  });

  test("an extends clause that is a bare class expression comes before the body", () => {
    let ran = 0;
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
