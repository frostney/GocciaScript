/*---
description: A line break inside an expression ends neither the expression nor a conditional around it in a scan ahead of the parse
features: [arrow-function, default-parameters, conditional, optional-chaining, decorators]
---*/

describe("a line break that ends no statement, inside an arrow function's parameter default", () => {
  test("after the dot of a member access in a conditional's branch", () => {
    const q = { b: 3 }
    const f = (a = () => {
      return 1 ? q.
        b : {} / 2
    }) => a
    const g = (a = () => {
      return 1 ? q?.
        b : {} / 2
    }) => a

    expect(f()()).toBe(3)
    expect(g()()).toBe(3)
  })

  test("between an operator and a class", () => {
    const f = (a = void
      class {} / 2) => a
    const g = (a = 1 >
      class {} / 2) => a
    const h = (a = 1 >>
      class {} / 2) => a
    const i = (a = !
      class {} / 2) => a

    expect(f()).toBeNaN()
    expect(g()).toBe(false)
    expect(h()).toBe(1)
    expect(i()).toBe(0)
  })

  test("between a decorator and its class", () => {
    const d = () => {}
    const f = (a = () => {
      return 1 ? @d
        class {} / 2 : {} / 2
    }) => a

    expect(f()()).toBeNaN()
  })

  test("before the word is, used as a name after a comparison", () => {
    const a = 0, b = 1, c = 2, d = 3, is = 0
    const f = (p = () => { let q = a ? (b) : c < d >= is
      return q }) => p()

    expect(f()).toBe(true)
  })
})
