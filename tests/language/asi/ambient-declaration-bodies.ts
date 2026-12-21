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
// allows them.
let afterNamespaces = 0
let afterModules = 0

declare namespace Shapes.Solids
{
  const sides: number
}
afterNamespaces += 1
{ afterNamespaces += 1 }

declare namespace Spread.
  Over
{ const lines: number }
afterNamespaces += 1

declare module Assets.Images

{ const width: number }
afterModules += 1

declare module "virtual:assets"
{ const url: string }
afterModules += 1

declare module "virtual:styles"
afterModules += 1
{ afterModules += 1 }

declare module "virtual:fonts" // ends at the line break
afterModules += 1

describe("an ambient namespace or module under ASI", () => {
  test("a namespace's body may start on a later line, and a dotted name may break after a dot", () => {
    expect(afterNamespaces).toBe(3)
  })

  test("a module's body may start on a later line, and a module named by a string ends at a line break", () => {
    expect(afterModules).toBe(5)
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
