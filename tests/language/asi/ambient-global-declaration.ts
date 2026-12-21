/*---
description: Under ASI declare global ends at its line break unless its body starts the next line
features: [compat-asi, types-as-comments]
---*/

describe("declare global before a line break under ASI", () => {
  test("an assignment on the next line runs", () => {
    let value = 0
    declare global
    value = 1

    expect(value).toBe(1)
  })

  test("an assignment on the next line runs when its line ends with a semicolon", () => {
    let value = 0;
    declare global
    value = 1;

    expect(value).toBe(1);
  })

  test("a call on the next line runs", () => {
    const calls: string[] = []
    declare global
    calls.push("call")

    expect(calls).toEqual(["call"])
  })

  test("a block that follows the next line's statement runs", () => {
    const calls: string[] = []
    declare global
    calls.push("call")
    { calls.push("block") }
    calls.push("after")

    expect(calls).toEqual(["call", "block", "after"])
  })

  test("an assignment on the next line runs inside a function body", () => {
    const read = () => {
      let value = 0
      declare global
      value = 3
      return value
    }

    expect(read()).toBe(3)
  })

  test("a statement after a blank line runs", () => {
    let value = 0
    declare global

    value = 4

    expect(value).toBe(4)
  })

  test("a comment that holds a line break ends the declaration", () => {
    let value = 0
    declare global /* no
      body */ value = 5

    expect(value).toBe(5)
  })

  test("a line comment after global ends the declaration with its line", () => {
    let value = 0
    declare global // no body
    value = 6

    expect(value).toBe(6)
  })
})

describe("declare global with a body under ASI", () => {
  test("a body on the keyword's line is skipped", () => {
    let value = 0
    declare global { interface Window { app: unknown } }
    value = 1

    expect(value).toBe(1)
    expect(typeof Window).toBe("undefined")
  })

  test("a brace that starts the next line is the body", () => {
    const calls: string[] = []
    declare global
    { interface Window { app: unknown } }
    calls.push("after")

    expect(calls).toEqual(["after"])
    expect(typeof Window).toBe("undefined")
  })

  test("a body after a blank line is skipped", () => {
    let value = 0
    declare global

    {
      interface Window { app: unknown }
    }
    value = 2

    expect(value).toBe(2)
  })

  test("a body after a comment that holds a line break is skipped", () => {
    let value = 0
    declare global /* the
      body */ { interface Window { app: unknown } }
    value = 3

    expect(value).toBe(3)
  })

  test("a statement on the line of the body's closing brace runs", () => {
    let value = 0
    declare global { interface Window { app: unknown } } value = 4

    expect(value).toBe(4)
  })

  test("a block after the body runs", () => {
    const calls: string[] = []
    declare global { interface Window { app: unknown } }
    { calls.push("block") }

    expect(calls).toEqual(["block"])
  })
})

describe("global as a name under ASI", () => {
  test("a variable may be named global", () => {
    const global = 1

    expect(global).toBe(1)
  })

  test("declare on one line and global on the next read two variables", () => {
    const declare = 2
    const global = 3
    declare
    global;

    expect(declare + global).toBe(5)
  })
})
