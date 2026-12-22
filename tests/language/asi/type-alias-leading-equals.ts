/*---
description: Under ASI a type alias continues at an = that starts the line after its name or its type parameters
features: [compat-asi, types-as-comments]
---*/

// `export`, `declare` and a type-only import of a module are only valid at
// module scope, so those forms are declared here rather than inside their
// tests.
export type ExportedId
  = string | number

const afterExportedAlias = 1

export type ExportedBox<T>
  = T[]

const afterExportedGenericAlias = 2

declare type DeclaredId
  = string

const afterDeclaredAlias = 3

declare type DeclaredBox<T>
  = T[]

const afterDeclaredGenericAlias = 4

export declare type ExportedDeclaredId
  = string

const afterExportedDeclaredAlias = 5

// The module does not exist: the statement is erased whole, so nothing tries
// to load it.
import type Shapes
  = require("./helpers/nonexistent-shapes.js")

const afterTypeOnlyImport = 6

const shapes = { unit: 1 }

describe("a type alias whose = starts the next line under ASI", () => {
  test("the alias continues at the =", () => {
    let ran = 0
    type Id
      = number
    ran = 1

    expect(ran).toBe(1)
  })

  test("the alias continues at the = after its type parameters", () => {
    let ran = 0
    type Box<T>
      = T[]
    ran = 1

    expect(ran).toBe(1)
  })

  test("a default inside the type parameters is not the alias's =", () => {
    let ran = 0
    type Box<T = string>
      = T[]
    ran = 1

    expect(ran).toBe(1)
  })

  test("type parameters may end with the closing of two lists", () => {
    let ran = 0
    type Pair<A, B extends Map<string, A>>
      = [A, B]
    ran = 1

    expect(ran).toBe(1)
  })

  test("type parameters may end with the closing of three lists", () => {
    let ran = 0
    type Deep<A extends Map<string, Set<number>>>
      = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("a list inside the type parameters may close directly before a default's =", () => {
    let ran = 0
    type Bounded<A extends Array<string>= number[]>
      = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("a type argument list in a default may start with a generic function type", () => {
    let ran = 0
    type Maker<A = Array<<U>() => U>>
      = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("a generic function type may be the first of two type arguments", () => {
    let ran = 0
    type Keyed<A = Map<<U>() => U, string>>
      = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("a type argument list in a constraint may start with a generic function type", () => {
    let ran = 0
    type Makers<A extends Array<<U>() => U>>
      = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("an = on the next line follows a list with a > in a computed key", () => {
    let ran = 0
    type Keyed<T extends { [1 > 2]: string }>
      = T
    ran = 1

    expect(ran).toBe(1)
  })

  test("an = on the next line follows a list with a < in a parameter's default", () => {
    let ran = 0
    type Guard<F extends (x = 1 < 2) => void>
      = F
    ran = 1

    expect(ran).toBe(1)
  })

  test("an = on the next line follows a list with a type argument list in a parenthesis", () => {
    let ran = 0
    type Fn<F extends (rows: Array<number>) => void>
      = F
    ran = 1

    expect(ran).toBe(1)
  })

  test("type parameters may hold a function type", () => {
    let ran = 0
    type Listener<T extends () => void>
      = T[]
    ran = 1

    expect(ran).toBe(1)
  })

  test("type parameters may span lines before the =", () => {
    let ran = 0
    type Box<
      T
    >
      = T[]
    ran = 1

    expect(ran).toBe(1)
  })

  test("the type may start on the line after the =", () => {
    let ran = 0
    type Id
      =
      number
    ran = 1

    expect(ran).toBe(1)
  })

  test("a union with leading pipes continues after the =", () => {
    let ran = 0
    type Group
      = "names"
      | "functions"
    ran = 1

    expect(ran).toBe(1)
  })

  test("a qualified name continues after the =", () => {
    let ran = 0
    type Unit
      = typeof shapes
      .unit
    ran = 1

    expect(ran).toBe(1)
  })

  test("the type after the = ends before a parenthesized statement", () => {
    let calls = 0
    type Id
      = number
    (() => { calls += 1 })()

    expect(calls).toBe(1)
  })

  test("the type after the = ends before an array literal", () => {
    const seen = []
    type Id
      = number
    [1, 2].forEach((value) => seen.push(value))

    expect(seen).toEqual([1, 2])
  })

  test("a line comment after the name does not end the alias", () => {
    let ran = 0
    type Id // the name
      = number
    ran = 1

    expect(ran).toBe(1)
  })

  test("a comment that holds the line break does not end the alias", () => {
    let ran = 0
    type Id /* the comment
      holds the line break */ = number
    ran = 1

    expect(ran).toBe(1)
  })

  test("an exported alias continues at the =", () => {
    expect(afterExportedAlias).toBe(1)
  })

  test("an exported alias with type parameters continues at the =", () => {
    expect(afterExportedGenericAlias).toBe(2)
  })

  test("a declared alias continues at the =", () => {
    expect(afterDeclaredAlias).toBe(3)
  })

  test("a declared alias with type parameters continues at the =", () => {
    expect(afterDeclaredGenericAlias).toBe(4)
  })

  test("an exported declared alias continues at the =", () => {
    expect(afterExportedDeclaredAlias).toBe(5)
  })

  test("a type-only import of a module continues at the =", () => {
    expect(afterTypeOnlyImport).toBe(6)
  })
})
