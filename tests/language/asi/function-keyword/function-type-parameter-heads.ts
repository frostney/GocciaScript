/*---
description: Under ASI a regular expression after a function body or overload signature runs
features: [compat-asi, types-as-comments]
---*/

describe("regular expressions after function heads under ASI", () => {
  test("a regular expression on the line after a function body runs", () => {
    let matched = false
    function identity<T>(v: T): T {
      return v
    }
    /x/.test("x") && (matched = true)
    expect(identity(1)).toBe(1)
    expect(matched).toBe(true)
  })

  test("a regular expression on the line after a function overload signature runs", () => {
    let matched = false
    function parse(input: string): string
    /x/.test("x") && (matched = true)
    expect(matched).toBe(true)
  })
})
