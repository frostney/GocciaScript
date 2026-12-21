/*---
description: Under ASI a line ends after the type argument list that a generic function type comes first in
features: [compat-asi, types-as-comments]
---*/

describe("a generic function type as the first type argument under ASI", () => {
  test("a statement on the line after the declaration", () => {
    let fns: Array<<T>(x: T) => T> = [(x) => x]
    const size = fns.length

    expect(size).toBe(1)
  })

  test("a declaration without an initializer", () => {
    let fns: Array<<T>(x: T) => T>
    fns = []

    expect(fns.length).toBe(0)
  })

  test("a parenthesized expression on the line after the declaration", () => {
    let fns: Array<<T>(x: T) => T>
    (fns = [(x) => x])

    expect(fns.length).toBe(1)
  })

  test("a class field before a method", () => {
    class Box {
      fns: Array<<T>(x: T) => T> = []
      size() {
        return this.fns.length
      }
    }

    expect(new Box().size()).toBe(0)
  })

  test("a class field without an initializer before another field", () => {
    class Box {
      fns: Array<<T>(x: T) => T>
      size = 2
    }

    expect(new Box().size).toBe(2)
  })

  test("line breaks inside the function type's head", () => {
    let fns: Array<<T>
      (x: T)
      => T> = []

    expect(fns.length).toBe(0)
  })

  test("an arrow function's return type before a body on the next line", () => {
    const make = (): Array<<T>(x: T) => T> =>
      []

    expect(make().length).toBe(0)
  })

  test("a list nested in another, closed by '>>' at the end of the line", () => {
    let byName: Map<string, Array<<T>(x: T) => T>>
    const size = 2

    expect(size).toBe(2)
  })

  test("a template literal type that holds one, and a statement on the next line", () => {
    let label: `${Array<<T>(x: T) => T>}` = "list"
    const size = label.length

    expect(size).toBe(4)
  })
})
