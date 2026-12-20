/*---
description: Under ASI an ambient declaration starts where what it declares is on the keyword's line
features: [compat-asi, types-as-comments]
---*/

// Namespaces and modules are declared at the top level, where TypeScript
// allows them.
declare namespace Lib
{
  const version: string
}

const afterNamespace = 1

declare module "virtual:assets"
{
  const url: string
}

const afterModule = 2

declare module Assets
{
  const url: string
}

const afterNamedModule = 3

declare namespace static { const version: string }

const afterNamespaceNamedStatic = 4

describe("ambient declarations under ASI", () => {
  test("an interface's body may start on the line after its name", () => {
    declare interface Shape
    {
      area(): number
    }
    expect(typeof Shape).toBe("undefined")
  })

  test("an interface's extends clause may start on the line after its name", () => {
    declare interface Named { name: string }
    declare interface Shape
      extends Named
    {
      area(): number
    }
    expect(typeof Shape).toBe("undefined")
  })

  test("a type alias's type may start on the line after its =", () => {
    declare type Id =
      string | number
    expect(typeof Id).toBe("undefined")
  })

  test("a namespace's body may start on the line after its name", () => {
    expect(afterNamespace).toBe(1)
  })

  test("a module's body may start on the line after its string name", () => {
    expect(afterModule).toBe(2)
  })

  test("a module's body may start on the line after its identifier name", () => {
    expect(afterNamedModule).toBe(3)
  })

  test("an abstract class's name may be on the line after class", () => {
    declare abstract class
      Shape { area(): number }
    expect(typeof Shape).toBe("undefined")
  })

  test("an abstract class's body may start on the line after its name", () => {
    declare abstract class Shape
    {
      area(): number
    }
    expect(typeof Shape).toBe("undefined")
  })

  test("a comment between the keyword and a name on its line does not end the statement", () => {
    declare type /* named */ Id = string
    expect(typeof Id).toBe("undefined")
  })

  test("a type alias may be named from", () => {
    const from = 1
    declare type from = string
    expect(from).toBe(1)
  })

  test("an interface may be named as", () => {
    const as = 2
    declare interface as { a: number }
    expect(as).toBe(2)
  })

  test("a type alias may be named let", () => {
    declare type let = string
    const after = 3
    expect(after).toBe(3)
  })

  test("a namespace may be named static", () => {
    expect(afterNamespaceNamedStatic).toBe(4)
  })
})
