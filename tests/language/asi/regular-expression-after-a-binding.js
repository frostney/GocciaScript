/*---
description: Under ASI a regular expression on the line after a binding with no initializer starts a statement of its own
features: [compat-asi, let, regexp]
---*/

describe("a regular expression on the line after a binding with no initializer", () => {
  test("after a let binding", () => {
    let matched = false
    let a
    /x/.test("x") && (matched = true)
    expect(a).toBe(undefined)
    expect(matched).toBe(true)
  })

  test("after the last of several let bindings", () => {
    let matched = false
    let a, b
    /[/]/.test("/") && (matched = true)
    expect(b).toBe(undefined)
    expect(matched).toBe(true)
  })

  test("a regular expression whose body starts with a space", () => {
    let matched = false
    let a
    / x/.test(" x") && (matched = true)
    expect(matched).toBe(true)
  })

  test("a regular expression whose body starts with =", () => {
    let matched = false
    let a
    /=2/.test("=2") && (matched = true)
    expect(matched).toBe(true)
  })
})
