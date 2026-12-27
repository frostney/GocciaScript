/*---
description: Under ASI a line break ends a class index signature, as a semicolon does, and the member on the next line is read as a member
features: [compat-asi, types-as-comments, class]
---*/

describe("a class index signature ended by a line break under ASI", () => {
  test("with and without modifiers, before a field, a method and a static member", () => {
    class C {
      [key: string]: unknown
      static readonly [k: symbol]: number
      [k: number]: string
      größe = 1
      \u0078 = 2
      m() {
        return 3
      }
      private [p: string]: unknown
      static s = 4
    }
    const c = new C()

    expect(Object.keys(c)).toEqual(["größe", "x"])
    expect(c.m()).toBe(3)
    expect(C.s).toBe(4)
  })

  test("a second static is a field's name, and the signature after it is erased", () => {
    class Q {
      static
      static
      [k: string]: number
    }

    expect(Object.hasOwn(Q, "static")).toBe(true)
    expect(Q.static).toBe(undefined)
  })

  // A field's initializer goes on into a '[' on the next line, as in
  // JavaScript, so each signature here follows a member that ends without one.
  test("a computed member on the next line stays a member", () => {
    const k = "late"
    class C {
      [key: string]: unknown
      [k] = 5
    }

    expect(new C().late).toBe(5)
  })
})
