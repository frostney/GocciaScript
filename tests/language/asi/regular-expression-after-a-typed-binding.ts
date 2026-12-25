/*---
description: Under ASI a regular expression on the line after a typed binding with no initializer starts a statement of its own
features: [compat-asi, let, regexp, types-as-comments]
---*/

describe("a regular expression on the line after a typed binding with no initializer", () => {
  test("after a binding with a type", () => {
    let matched = false
    let a: number
    /x/.test("x") && (matched = true)
    expect(matched).toBe(true)
  })

  test("after a binding with a generic type", () => {
    let matched = false
    let a: Array<number>
    /=x/.test("=x") && (matched = true)
    expect(matched).toBe(true)
  })

  test("after a class field with a type", () => {
    class C {
      x: number
      y = /x/.source
    }
    expect(new C().y).toBe("x")
  })
})
