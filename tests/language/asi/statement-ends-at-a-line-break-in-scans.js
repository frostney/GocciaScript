/*---
description: In a scan ahead of the parse a line break that ends a statement ends its declaration and its arrow function's body too, so the next statement's comma, / and await are read as the parse reads them
features: [arrow-function, default-parameters, async-functions]
---*/

describe("a statement ended by a line break, inside an arrow function's parameter default", () => {
  test("a division after a comma expression that follows a declaration", () => {
    const f = (a = () => {
      let c = 8
      return 1, c / 2
    }) => a
    let x = 5, r = 0
    const g = (a = () => {
      let n = x
      r++, n / 2
      return n, n / 2
    }) => a
    expect(f()()).toBe(4)
    expect(g()()).toBe(2.5)
  })

  test("a declaration that follows one whose value is an arrow function", () => {
    const f = (a = () => {
      let c = () => {}
      let d = 8, e = 2
      return 1, d / e
    }) => a
    expect(f()()).toBe(4)
  })

  test("a regular expression after await on the line after an arrow function", async () => {
    const f = (a = async () => {
      const g = (x) => x
      const k = async (y) => 5
      return [await /[)}]/.source, await k()]
    }) => a
    const h = (a = async () => {
      const g = (x) => x
      await /[)}]/.source
      return 5
    }) => a
    expect(await f()()).toEqual(["[)}]", 5])
    expect(await h()()).toBe(5)
  })

  test("a block on the line after a variable named as or satisfies", () => {
    const f = (a = () => {
      let as = 1, satisfies = 2, x
      x = as
      { x = 3 } /[)]/.source
      x = satisfies
      { x += 3 } /[)]/.source
      return x
    }) => a
    expect(f()()).toBe(5)
  })
})
