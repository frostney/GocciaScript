/*---
description: A line that ends in a value's type arguments under --compat-asi, before each kind of next line
features: [compat-asi, types-as-comments]
---*/

describe("a value's type arguments at the end of a line with ASI", () => {
  const tag = (v?: unknown) => `tag:${v}`
  const eight = 8
  const string = 2

  test("an operand on the next line starts a statement", () => {
    const seen: unknown[] = []
    const t = tag<string>
    seen.push(t)

    expect(seen).toEqual([tag])
  })

  test("a keyword on the next line starts a statement", () => {
    let ran = false
    const t = tag<string>
    if (t) ran = true

    expect(ran).toBe(true)
  })

  test("! and ++ on the next line start a statement", () => {
    let n = 0
    const t = tag<string>
    !n
    const u = tag<string>
    ++n

    expect([t, u, n]).toEqual([tag, tag, 1])
  })

  test("( on the next line calls the value", () => {
    const t = tag<string>
    ("x")

    expect(t).toBe("tag:x")
  })

  test("a template on the next line tags it", () => {
    const t = ((s: TemplateStringsArray) => s[0])<string>
    `raw`

    expect(t).toBe("raw")
  })

  test("[ on the next line indexes it", () => {
    const list = ["zero"]
    const t = list<string>
    [0]

    expect(t).toBe("zero")
  })

  test("?. and a call on the next line call it", () => {
    const t = tag<string>
    ?.("y")

    expect(t).toBe("tag:y")
  })

  test("/ on the next line divides it", () => {
    // prettier-ignore
    const t = eight<string>
    /2/1

    expect(t).toBe(4)
  })

  test("a binary operator on the next line applies to it", () => {
    const t = tag<string>
    || 1
    const u = eight<string>
    * 2

    expect([t, u]).toEqual([tag, 16])
  })

  test("- and + on the next line keep the comparison", () => {
    const one = 1
    // prettier-ignore
    const t = one < string >
    -1
    // prettier-ignore
    const u = one < string >
    +1

    expect([t, u]).toEqual([true, false])
  })
})
