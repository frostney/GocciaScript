/*---
description: Under ASI declare global with no body ends at its line break or before a closing brace, and a body is skipped as before
features: [compat-asi, types-as-comments]
---*/

describe("declare global before a line break under ASI", () => {
  test("an assignment on the next line runs", () => {
    let value = 0
    declare global
    value = 1

    expect(value).toBe(1)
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

describe("declare global with no body before a closing brace under ASI", () => {
  test("the closing brace of a block ends it", () => {
    const calls: string[] = []
    { calls.push("in"); declare global }
    calls.push("after")

    expect(calls).toEqual(["in", "after"])
  })

  test("a closing brace on the next line ends it", () => {
    const calls: string[] = []
    {
      calls.push("in")
      declare global
    }
    calls.push("after")

    expect(calls).toEqual(["in", "after"])
  })

  test("the closing brace of a function body ends it", () => {
    const calls: string[] = []
    const f = () => { calls.push("in"); declare global }
    f()
    calls.push("after")

    expect(calls).toEqual(["in", "after"])
  })

  test("the closing brace of a static block ends it", () => {
    const calls: string[] = []
    class Holder { static { calls.push("in"); declare global } }
    calls.push("after")

    expect(typeof Holder).toBe("function")
    expect(calls).toEqual(["in", "after"])
  })

  test("the closing brace of a switch ends it", () => {
    const calls: string[] = []
    switch (1) { case 1: calls.push("in"); declare global }
    calls.push("after")

    expect(calls).toEqual(["in", "after"])
  })
})

describe("declare global with no body and a semicolon under ASI, unchanged", () => {
  test("a semicolon still ends it", () => {
    let value = 0
    declare global; value = 1

    expect(value).toBe(1)
  })

  test("a block after the semicolon is still a block, not a body", () => {
    const calls: string[] = []
    declare global;
    { calls.push("block") }

    expect(calls).toEqual(["block"])
  })
})

describe("a line that TypeScript joins onto global is a statement of its own under ASI", () => {
  test("a parenthesis on the next line starts a statement", () => {
    let value = 0
    declare global
    (value = 1)

    expect(value).toBe(1)
  })

  test("a bracket on the next line starts a statement", () => {
    const seen: number[] = []
    declare global
    [1, 2].forEach((n) => seen.push(n))

    expect(seen).toEqual([1, 2])
  })

  test("a template on the next line starts a statement", () => {
    const seen: string[] = []
    declare global
    `text`
    seen.push("after")

    expect(seen).toEqual(["after"])
  })

  test("a regular expression on the next line starts a statement", () => {
    const seen: boolean[] = []
    declare global
    /x/.test("x") && seen.push(true)

    expect(seen).toEqual([true])
  })
})

describe("declare global with a body under ASI, unchanged", () => {
  test("a body on the keyword's line is still skipped", () => {
    let value = 0
    declare global { interface Window { app: unknown } }
    value = 1

    expect(value).toBe(1)
    expect(typeof Window).toBe("undefined")
  })

  test("a brace that starts the next line is still the body", () => {
    const calls: string[] = []
    declare global
    { interface Window { app: unknown } }
    calls.push("after")

    expect(calls).toEqual(["after"])
    expect(typeof Window).toBe("undefined")
  })

  test("statements in the body still do not run", () => {
    const calls: string[] = []
    declare global { calls.push("in body") }
    calls.push("after")

    expect(calls).toEqual(["after"])
  })

  test("a body after a line comment is still skipped", () => {
    let value = 0
    declare global // the body
    { interface Window { app: unknown } }
    value = 5

    expect(value).toBe(5)
  })

  test("a body after a blank line is still skipped", () => {
    let value = 0
    declare global

    {
      interface Window { app: unknown }
    }
    value = 2

    expect(value).toBe(2)
  })

  test("a body after a comment that holds a line break is still skipped", () => {
    let value = 0
    declare global /* the
      body */ { interface Window { app: unknown } }
    value = 3

    expect(value).toBe(3)
  })

  test("a statement on the line of the body's closing brace still runs", () => {
    let value = 0
    declare global { interface Window { app: unknown } } value = 4

    expect(value).toBe(4)
  })

  test("a block after the body still runs", () => {
    const calls: string[] = []
    declare global { interface Window { app: unknown } }
    { calls.push("block") }

    expect(calls).toEqual(["block"])
  })
})

describe("global as a name under ASI, unchanged", () => {
  test("a variable may still be named global", () => {
    const global = 1

    expect(global).toBe(1)
  })

  test("declare on one line and global on the next still read two variables", () => {
    const declare = 2
    const global = 3
    declare
    global;

    expect(declare + global).toBe(5)
  })
})

let afterExport = 0
export declare global
afterExport = 1

describe("export declare global with no body under ASI", () => {
  test("an assignment on the next line runs", () => {
    expect(afterExport).toBe(1)
  })
})
