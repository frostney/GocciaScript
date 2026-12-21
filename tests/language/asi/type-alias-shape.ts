/*---
description: Under ASI a type alias is erased whole when its = follows its name or its type parameter list and a type follows the =
features: [compat-asi, types-as-comments]
---*/

// `export` is only valid at module scope, so the exported form is declared
// here rather than inside its test.
export type ExportedBox<T>=
  T[]

const afterExportedAliasBrokenAfterItsEquals = 1

describe("a type alias whose = follows its name under ASI", () => {
  test("the alias ends at its line break", () => {
    let ran = 0
    type Id = number
    ran = 1

    expect(ran).toBe(1)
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
  test("a list broken after its < and before its > is one list", () => {
    let ran = 0
    type Pair<
      A,
      B
    > = [A, B]
    ran = 1

    expect(ran).toBe(1)
  })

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
})
