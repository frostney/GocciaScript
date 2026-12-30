/*---
description: Under ASI in a TSX file a type alias reads its type parameter list across line breaks, and a regular expression or an element on the line after the alias is a statement of its own
features: [compat-asi, jsx, types-as-comments]
---*/

const createElement = (tag: unknown, props: unknown, ...children: unknown[]) => ({
  tag,
  props,
  children,
})

describe("a type alias whose type parameter list goes on across a line break in TSX under ASI", () => {
  test("a default's = on the next line", () => {
    let ran = 0
    type T<A
    = number> = A
    ran = 1

    expect(ran).toBe(1)
  })

  test("a >= that closes the list on the next line", () => {
    let ran = 0
    type T<A = Array<number>
    >= A
    ran = 1

    expect(ran).toBe(1)
  })

  test("a regular expression on the line after the alias", () => {
    let matched = false
    type T<A
    = number> = A
    /x/.test("x") && (matched = true)

    expect(matched).toBe(true)
  })

  test("an element on the line after the alias", () => {
    let element: unknown = null
    type T<A
    = number> = A
    element = <span>a</span>

    expect(element).toEqual({ tag: "span", props: null, children: ["a"] })
  })
})
