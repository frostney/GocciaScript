/*---
description: Under ASI a statement or a class member on the line after a complete type still runs, as TypeScript reads it, now that the type grammar reads the type (without ASI the same code is refused, #2688)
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

  test("a class member named extends after a typed member is a member of its own", () => {
    class A {
      p: number
      extends = 1
    }
    class B {
      p: Array<Foo>
      extends() { return 2 }
    }

    expect(new A().extends).toBe(1)
    expect(new B().extends()).toBe(2)
  })

  test("a type parameter's constraint may start the next line", () => {
    type A<T
      extends string> = T
    type B<T, U
      extends T> = U
    type C<
      in T
      extends string> = { take: (x: T) => void }
    type D = <T
      extends string>() => T
    let f: <T
      extends string>(x: T) => T = (x) => x
    let g: Array<<T
      extends string>(x: T) => T> = [f]
    let x = 1
    x = 5

    expect(f("a")).toBe("a")
    expect(g[0]("b")).toBe("b")
    expect(x).toBe(5)
  })

  test("a type that still needs its next line takes it", () => {
    let v: <T>
      (x: T) => T = (x) => x
    let w: -
      1n = -1n
    let u = 1 as -
      1
    class C {
      f: <T>
        (a: T) => T = (a) => a
    }

    expect(v(3)).toBe(3)
    expect(w).toBe(-1n)
    expect(u).toBe(1)
    expect(new C().f(4)).toBe(4)
  })

  test("an infer name's constraint may start the next line", () => {
    type First<T> = T extends infer U
      extends string ? U : never
    let v: First<"a"> = "a"

    expect(v).toBe("a")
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
