/*---
description: >
  Under ASI a line break ends the complete return type of a function that
  warning mode skips, as it ends one that is read: an overload signature,
  after which a regular expression starts the next statement, and a body on
  the next line. A line break ends a declaration's type and a type alias's
  too, before a regular expression or a function declaration on the next
  line.
features: [automatic-semicolon-insertion, parser-warnings, unsupported-features, types-as-comments]
---*/

const hasGoccia = typeof Goccia !== "undefined"

describe.runIf(hasGoccia)("under ASI a skipped signature ends at a line break", () => {
  test("an overload signature and a body on the next line", () => {
    function parse(input: string): string
    const matched = /x/.test("x")
    function f(): number
    { return 4 / 2 }
    const after = 8 / 4
    expect(matched).toBe(true)
    expect(after).toBe(2)
  })

  test("a declaration's type before a regular expression on the next line", () => {
    function f(x: string): void {
      let a: number
      /re}/.test(x)
      let m: Map<string, number>
      /re}/.test(x)
      let n: number = 4
        / 2
    }
    const after = 12 / 4
    expect(after).toBe(3)
  })

  test("a type alias, and a declaration after a type that ends in > or void", () => {
    function f(x: string): void {
      type T = number
      /re}/.test(x)
      type U<V> = Array<V>
      /re}/.test(x)
      let a: Array<number>
      function g() {}
      /re}/.test(x)
      let cb: () => void
      function h() {}
      /re}/.test(x)
      function k(a: number): void
      function k(a) {}
      /re}/.test(x)
    }
    const after = 14 / 7
    expect(after).toBe(2)
  })

  test("a function on the line after a non-null ! is a declaration", () => {
    function f(x: any) {
      let a = x!
      function g() {}
      /re}/.test("")
      const b = !function () {} / 2
    }
    const after = 16 / 8
    expect(after).toBe(2)
  })
})
