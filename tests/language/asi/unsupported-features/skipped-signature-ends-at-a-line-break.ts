/*---
description: >
  Under ASI a line break ends the complete return type of a function that
  warning mode skips, as it ends one that is read: an overload signature,
  after which a regular expression starts the next statement, and a body on
  the next line.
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
})
