/*---
description: Under ASI a type alias is erased whole when its = follows its name or its type parameter list and a type follows the =
features: [compat-asi, types-as-comments]
---*/

// `export` is only valid at module scope, so the exported forms are declared
// here rather than inside their tests.
export type ExportedRows<T extends Array<number>>= T

const afterExportedAliasClosedWithItsEquals = 1

export type type = 1

const afterExportedAliasNamedType = 2

describe("a type alias whose = follows its name under ASI", () => {
  test("the alias ends at its line break", () => {
    let ran = 0
    type Id = number
    ran = 1

    expect(ran).toBe(1)
  })

  test("an alias may be named type", () => {
    let ran = 0
    type type = 1
    ran = 1

    expect(ran).toBe(1)
  })

  test("an exported alias may be named type", () => {
    expect(afterExportedAliasNamedType).toBe(2)
  })

  test("the type may be the only token on the line after the =", () => {
    let ran = 0
    type Id =
      number
    ran = 1

    expect(ran).toBe(1)
  })
})

describe("a type alias whose = follows its type parameter list under ASI", () => {
  test("a >>= closes two lists and holds the alias's =", () => {
    let ran = 0
    type Rows<T extends Array<number>>= T
    ran = 1

    expect(ran).toBe(1)
  })

  test("an exported alias's list may close in the token that holds its =", () => {
    expect(afterExportedAliasClosedWithItsEquals).toBe(1)
  })

  test("a list broken after its < and before its > is one list", () => {
    let ran = 0
    type Pair<
      A,
      B
    > = [A, B]
    ran = 1

    expect(ran).toBe(1)
  })

  test("a > in a computed key compares and closes no list", () => {
    let ran = 0
    type Keyed<T extends { [1 > 2]: string }> = T
    ran = 1

    expect(ran).toBe(1)
  })

  test("a > in a parameter's default compares and closes no list", () => {
    let ran = 0
    type Callback<F extends (x?: number, y = 1 > 2) => void> = F
    ran = 1

    expect(ran).toBe(1)
  })
})
