/*---
description: Under ASI a type alias continues at an = that starts the line after its name or its type parameters
features: [compat-asi, types-as-comments]
---*/

// `export`, `declare` and an import alias are only valid at module scope, so
// those forms are declared here rather than inside their tests.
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

const shapes = { unit: 1 }

import type AliasedUnit
  = shapes.unit

const afterImportAlias = 6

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

  test("an import alias continues at the =", () => {
    expect(afterImportAlias).toBe(6)
  })
})
