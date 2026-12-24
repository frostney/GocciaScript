/*---
description: Under ASI an ambient class, enum, namespace or module goes on across line breaks to its body, and a module named by a string ends at a line break
features: [compat-asi, types-as-comments]
---*/

// A line break ends no part of the head of an ambient class, enum, namespace
// or module, or of a module named by a string before its body: the body may
// start on a later line, as in TypeScript. A module named by a string with no
// body ends at the line break, so the line after it runs. Each test declares
// one and then runs a statement and a block after it: were the head ended at a
// line break, the body would run as a block of statements, and were the body
// looked for in the wrong place, the statement or the block would be skipped.
// The forms that are refused are in scripts/test-cli-parser.ts.

// Namespaces and modules are declared at the top level, where TypeScript
// allows them. Each counter counts the statements and blocks that ran after
// one declaration. A module named by a string whose body starts on a later
// line is in ambient-declaration-names.ts.
let afterNamespaceBodyOnLaterLine = 0
let afterNamespaceNameBrokenAfterDot = 0
let afterModuleBodyOnLaterLine = 0
let afterModuleStringAtLineBreak = 0
let afterModuleStringBeforeComment = 0
let afterModuleStringBeforeRegExp = 0

declare namespace Shapes.Solids
{
  const sides: number
}
afterNamespaceBodyOnLaterLine += 1
{ afterNamespaceBodyOnLaterLine += 1 }

declare namespace Spread.
  Over
{ const lines: number }
afterNamespaceNameBrokenAfterDot += 1
{ afterNamespaceNameBrokenAfterDot += 1 }

declare module Assets.Images

{ const width: number }
afterModuleBodyOnLaterLine += 1
{ afterModuleBodyOnLaterLine += 1 }

declare module "virtual:styles"
afterModuleStringAtLineBreak += 1
{ afterModuleStringAtLineBreak += 1 }

declare module "virtual:fonts" // ends at the line break
afterModuleStringBeforeComment += 1
{ afterModuleStringBeforeComment += 1 }

// The line after it starts a statement, so its '/' starts a regular
// expression, not a division.
declare module "virtual:scripts"
/x/.test("x") && (afterModuleStringBeforeRegExp += 1)
{ afterModuleStringBeforeRegExp += 1 }

describe("an ambient namespace or module under ASI", () => {
  test("a namespace's body may start on a later line", () => {
    expect(afterNamespaceBodyOnLaterLine).toBe(2)
  })

  test("a dotted namespace name may break after a dot", () => {
    expect(afterNamespaceNameBrokenAfterDot).toBe(2)
  })

  test("a module's body may start on a later line, after a blank line", () => {
    expect(afterModuleBodyOnLaterLine).toBe(2)
  })

  test("a module named by a string with no body ends at a line break", () => {
    expect(afterModuleStringAtLineBreak).toBe(2)
  })

  test("a module named by a string with no body ends at a line break after a comment", () => {
    expect(afterModuleStringBeforeComment).toBe(2)
  })

  test("a regular expression on the line after a module named by a string is a regular expression", () => {
    expect(afterModuleStringBeforeRegExp).toBe(2)
  })

  test("a module named by a string with no body ends at the closing brace on its line", () => {
    const calls: string[] = []
    { calls.push("in"); declare module "virtual:in-block" }
    calls.push("after")

    expect(calls).toEqual(["in", "after"])
  })
})

describe("an ambient class under ASI", () => {
  test("the body may start on the line after the name", () => {
    let ran = 0
    declare class Shape
    {
      area(): number
    }
    ran += 1
    { ran += 1 }

    expect(ran).toBe(2)
  })

  test("the body may start on the line after the type parameters", () => {
    let ran = 0
    declare class Box<T>
    { value: T }
    ran += 1
    { ran += 1 }

    expect(ran).toBe(2)
  })

  test("the body may start on the line after the extends clause", () => {
    let ran = 0
    declare class Shape extends Base<number>
    { area(): number }
    ran += 1
    { ran += 1 }

    expect(ran).toBe(2)
  })

  test("the implements list may go on after a line break, and the body after it", () => {
    let ran = 0
    declare class Shape implements
      Named,
      shapes.Sized<number>
    {
      area(): number
    }
    ran += 1
    { ran += 1 }

    expect(ran).toBe(2)
  })

  test("each part of an abstract class's head may start a line of its own", () => {
    let ran = 0
    declare abstract class Shape
      <T>
      extends Base<T>
      implements Named
    {
      abstract area(): T
    }
    ran += 1
    { ran += 1 }

    expect(ran).toBe(2)
  })
})

describe("an ambient enum under ASI", () => {
  test("the body may start on the line after the name", () => {
    let ran = 0
    declare enum Color
    {
      Red,
      Green
    }
    ran += 1
    { ran += 1 }

    expect(ran).toBe(2)
  })

  test("a const enum's body may start after a blank line", () => {
    let ran = 0
    declare const enum Size

    { Small }
    ran += 1
    { ran += 1 }

    expect(ran).toBe(2)
  })
})
