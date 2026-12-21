/*---
description: Under ASI a type alias is erased whole when its = follows its name or its type parameter list and a type follows the =, and a >= at the end of its line keeps it going only where it leaves a type waiting
features: [compat-asi, types-as-comments]
---*/

// `export` is only valid at module scope, so the exported forms are declared
// here rather than inside their tests.
export type ExportedBox<T>=
  T[]

const afterExportedAliasBrokenAfterItsEquals = 1

export type ExportedRows = Array<number>=
const afterExportedAliasEndedAfterAGreaterEqual = 2

// `import type` takes no type parameters, so a `>=` after its name leaves
// nothing waiting either. TypeScript refuses the statement.
import type Shapes<T>=
const afterTypeOnlyImportEndedAfterAGreaterEqual = 3

describe("a type alias whose = follows its name under ASI", () => {
  test("the alias ends at its line break", () => {
    let ran = 0
    type Id = number
    ran = 1

    expect(ran).toBe(1)
  })
})

describe("a type alias whose = follows its type parameter list under ASI", () => {
  test("the type may be on the line after a >= that closes the list", () => {
    let ran = 0
    type Box<T>=
      T[]
    ran = 1

    expect(ran).toBe(1)
  })

  test("the type may be on the line after a >>= that closes two lists", () => {
    let ran = 0
    type Rows<T extends Array<number>>=
      T
    ran = 1

    expect(ran).toBe(1)
  })

  test("the type may be on the line after a >>>= that closes three lists", () => {
    let ran = 0
    type Grid<T extends Array<Array<number>>>=
      T
    ran = 1

    expect(ran).toBe(1)
  })

  test("an exported alias's type may be on the line after the >= too", () => {
    expect(afterExportedAliasBrokenAfterItsEquals).toBe(1)
  })

  test("a default may be on the line after a >= inside the list", () => {
    let ran = 0
    type WithDefault<T extends Array<number>=
      number[]> = T
    ran = 1

    expect(ran).toBe(1)
  })

  test("a default may be on the line after a >= inside a generic function type's list", () => {
    let ran = 0
    type Make = <T extends Array<number>=
      number[]>() => T
    ran = 1

    expect(ran).toBe(1)
  })
})

// TypeScript refuses each of these aliases (`';' expected`). The type after
// the `=` is not checked, so the token is erased with it, and the statement on
// the next line runs.
describe("a type alias that ends with a >= that leaves nothing open under ASI", () => {
  test("a >= that closes a type argument list ends the alias at its line break", () => {
    let ran = 0
    type Numbers = Array<number>=
    ran = 1

    expect(ran).toBe(1)
  })

  test("a >>= that closes two type argument lists ends the alias at its line break", () => {
    let ran = 0
    type Grid = Array<Array<number>>=
    ran = 1

    expect(ran).toBe(1)
  })

  test("a >>>= that closes three type argument lists ends the alias at its line break", () => {
    let ran = 0
    type Cube = Array<Array<Array<number>>>=
    ran = 1

    expect(ran).toBe(1)
  })

  test("a >= after the type parameter list has closed ends the alias at its line break", () => {
    let ran = 0
    type Rows<T> = Array<T>=
    ran = 1

    expect(ran).toBe(1)
  })

  test("a >= after a list that holds an object type ends the alias at its line break", () => {
    let ran = 0
    type Fields<T extends { a: number }> = Array<T>=
    ran = 1

    expect(ran).toBe(1)
  })

  test("a >= in a conditional type ends the alias at its line break", () => {
    let ran = 0
    type Item<U> = U extends Array<infer X>=
    ran = 1

    expect(ran).toBe(1)
  })

  test("a >= that closes nothing ends the alias at its line break", () => {
    let ran = 0
    type Point = { x: number }>=
    ran = 1

    expect(ran).toBe(1)
  })

  test("a >>= that closes more than is open ends the alias at its line break", () => {
    let ran = 0
    type Numbers = Array<number>>=
    ran = 1

    expect(ran).toBe(1)
  })

  test("a < left open inside an object type's braces leaves none open after them", () => {
    let ran = 0
    type Mixed = { a: Array< } & Array<number>=
    ran = 1

    expect(ran).toBe(1)
  })

  test("an exported alias ends at its line break too", () => {
    expect(afterExportedAliasEndedAfterAGreaterEqual).toBe(2)
  })

  test("a type-only import ends at its line break too", () => {
    expect(afterTypeOnlyImportEndedAfterAGreaterEqual).toBe(3)
  })
})
