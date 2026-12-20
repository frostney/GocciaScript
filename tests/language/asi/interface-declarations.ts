/*---
description: Under ASI an interface declaration starts where its name is on the keyword's line
features: [compat-asi, types-as-comments]
---*/

// `export` is only valid at module scope, so the exported form is declared
// here rather than inside its test.
export interface Exported {
  a: number
}

const afterExported = 1

describe("interface declarations under ASI", () => {
  test("the name on the keyword's line starts a declaration", () => {
    interface I {
      a: number
    }
    expect(typeof I).toBe("undefined")
  })

  test("the body may start on the line after the name", () => {
    interface I
    {
      a: number
    }
    expect(typeof I).toBe("undefined")
  })

  test("an extends clause may start on the line after the name", () => {
    interface J { b: number }
    interface I
      extends J
    {
      a: number
    }
    expect(typeof I).toBe("undefined")
  })

  test("a comment between the keyword and a name on its line does not end the statement", () => {
    interface /* named */ I { a: number }
    expect(typeof I).toBe("undefined")
  })

  test("type parameters follow the name", () => {
    interface Box<T> { value: T }
    expect(typeof Box).toBe("undefined")
  })

  test("an exported declaration is erased", () => {
    expect(afterExported).toBe(1)
  })
})
