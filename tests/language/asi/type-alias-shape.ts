/*---
description: Under ASI a type alias is erased whole when its = follows its name or its type parameter list and a type follows the =, and a >= at the end of its line keeps it going where it leaves a type waiting
features: [compat-asi, types-as-comments]
---*/

// `export` is only valid at module scope, so the exported forms are declared
// here rather than inside their tests.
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
