/*---
description: In non-strict code under ASI a type alias or an interface may be named let or static, on the keyword's line only
features: [compat-non-strict-mode, compat-asi, types-as-comments]
---*/

describe("declarations named let or static in non-strict code under ASI", () => {
  test("a type alias may be named let", () => {
    type let = string
    const after = 1
    expect(after).toBe(1)
  })

  test("a type alias may be named static", () => {
    const static = 2
    type static = string
    expect(static).toBe(2)
  })

  test("an interface may be named let", () => {
    interface let { a: number }
    const after = 3
    expect(after).toBe(3)
  })

  test("an interface may be named static", () => {
    const static = 4
    interface static { a: number }
    expect(static).toBe(4)
  })
})

describe("type or interface before a line break in non-strict code under ASI, then let or static", () => {
  test("static on the line after type is assigned, not taken as an alias's name", () => {
    let type = 1, static = 3
    type
    static = 4
    expect(static).toBe(4)
  })

  test("let on the line after type starts a declaration of its own", () => {
    let type = 1
    type
    let after = 2
    expect(after).toBe(2)
  })

  test("static on the line after interface is assigned, not taken as an interface's name", () => {
    let interface = 1, static = 3
    interface
    static = 4
    expect(static).toBe(4)
  })

  test("let on the line after interface starts a declaration of its own", () => {
    let interface = 1
    interface
    let after = 2
    expect(after).toBe(2)
  })
})

describe("let or static before type parameters in non-strict code under ASI", () => {
  test("a generic type alias may be named static", () => {
    const static = 5
    type static<T> = T[]
    expect(static).toBe(5)
  })

  test("a generic interface may be named let", () => {
    interface let<T> extends Array<T> { a: T }
    const after = 6
    expect(after).toBe(6)
  })

  test("interface as, then a generic function type, asserts a variable named interface", () => {
    let interface = 1
    let calls = 0
    const count = () => { calls += 1 }
    interface as <T>(a: T) => T, count()
    expect(calls).toBe(1)
  })
})
