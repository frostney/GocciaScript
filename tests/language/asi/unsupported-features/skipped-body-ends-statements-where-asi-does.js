/*---
description: >
  Under ASI a function body that warning mode skips ends a statement where a
  parse ends it: an arrow's expression body at a line break before a token
  that cannot go on with it, a call before a block on the next line, and
  `let a` before a regular expression on the next line. The code after the
  body runs.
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
})
