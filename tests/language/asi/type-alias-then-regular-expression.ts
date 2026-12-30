/*---
description: Under ASI a regular expression on the line after a type alias is a statement of its own
features: [compat-asi, types-as-comments]
---*/

describe("a regular expression on the line after a type alias", () => {
  test("a plain alias", () => {
    let matched = false
    type Plain = number
    /x/.test("x") && (matched = true)
    expect(matched).toBe(true)
  })

  test("a generic alias", () => {
    let matched = false
    type Generic<T> = T
    /x/.test("x") && (matched = true)
    expect(matched).toBe(true)
  })

  test("a generic alias whose list ends in >=", () => {
    let matched = false
    type Compact<T>= T
    /x/.test("x") && (matched = true)
    expect(matched).toBe(true)
  })
})
