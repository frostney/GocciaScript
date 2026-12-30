/*---
description: >
  Under ASI a function body that warning mode skips ends a statement where a
  parse ends it: an arrow's expression body at a line break before a token
  that cannot go on with it, a call before a block on the next line, and a
  declaration's last binding, `debugger` or the label of `break` or
  `continue` before a regular expression on the next line. A function after
  a `return` or a property that ends its line is a declaration. The code
  after the body runs.
features: [automatic-semicolon-insertion, parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined"

describe.runIf(hasGoccia)("under ASI a skipped body ends statements where a parse does", () => {
  test("an arrow's expression body ends at a line break", () => {
    async function f() {
      const g = () => 1
      await /}/
    }
    const after = 4 / 2
    expect(after).toBe(2)
  })

  test("a call before a block on the next line is no method", () => {
    async function f() {
      foo(1)
      { await /}/ }
    }
    const after = 6 / 3
    expect(after).toBe(2)
  })

  test("let with no initializer before a regular expression on the next line", () => {
    function f() {
      let a
      /}/.test("x")
    }
    const after = 8 / 4
    expect(after).toBe(2)
  })

  test("a binding, debugger and a label before a regular expression on the next line", () => {
    function f(x) {
      let a = 1, b
      /re}/.test(x)
      let c, d
      /re}/.test(x)
      var e, g
      /re}/.test(x)
      debugger
      /re}/.test(x)
      lbl: for (const y of x) {
        if (y) break lbl
        /re}/.test(x)
        continue lbl
        /re}/.test(x)
      }
      const q = a
        / 2
    }
    const after = 10 / 5
    expect(after).toBe(2)
  })

  test("a function on the line after return is a declaration", () => {
    function f() {
      return
      function g() {}
      /re}/.test("")
    }
    function h() {
      return /* a line break
        inside a comment */ async function g() {}
      /re}/.test("")
    }
    function k() {
      return function g() {}
        / 2 / 1
    }
    const after = 12 / 6
    expect(after).toBe(2)
  })

  test("a function on the line after a property named by a keyword is a declaration", () => {
    function f(o) {
      o.in
      function g() {}
      /re}/.test("")
      o?.typeof
      function h() {}
      /re}/.test("")
      return o.return
      async function k() {}
      /re}/.test("")
    }
    const after = 14 / 7
    expect(after).toBe(2)
  })
})
