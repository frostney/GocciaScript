/*---
description: Under ASI a statement on the line after a complete type runs, as TypeScript reads it, rather than being erased with the type (#2688)
features: [automatic-semicolon-insertion, types-as-comments]
---*/

class Foo {}

describe("ASI ends a complete type at the line break", () => {
  test("a block after an annotation runs", () => {
    let x = 1
    let a: Foo
    { x++ }

    expect(x).toBe(2)
    expect(a).toBeUndefined()
  })

  test("a block after an asserted type runs", () => {
    let x = 1
    const w = 0 as Foo
    { x++ }

    expect(x).toBe(2)
    expect(w).toBe(0)
  })

  test("an array literal after an annotation is a statement of its own", () => {
    const seen: number[] = []
    let a: Foo
    [1, 2].forEach((x) => seen.push(x))

    expect(seen).toEqual([1, 2])
    expect(a).toBeUndefined()
  })

  test("a static block after a class field's type runs", () => {
    let ran = false
    class A {
      x: Foo
      static { ran = true }
    }

    expect(ran).toBe(true)
    expect(new A().x).toBeUndefined()
  })

  test("a type ending in keyof applied to a type named is ends at the line break", () => {
    type is = { a: number }
    let x = 1
    let v: keyof is
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })
})
