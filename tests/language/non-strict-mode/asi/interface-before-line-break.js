/*---
description: In non-strict code under ASI, interface before a line break is a variable and the next line is a statement of its own
features: [compat-non-strict-mode, compat-asi, compat-var, types-as-comments]
---*/

describe("interface before a line break in non-strict code under ASI", () => {
  test("the lines after it are statements of their own", () => {
    var interface = 1, I = 0
    var printed = []
    interface
    I = 7
    printed.push("after " + I)
    printed.push("end")
    expect(printed).toEqual(["after 7", "end"])
  })

  test("a call on the next line runs", () => {
    var interface = 1, calls = 0
    var I = () => {
      calls += 1
    }
    interface
    I()
    expect(calls).toBe(1)
  })

  test("an object literal assigned on the next line is a value, not an interface body", () => {
    var interface = 1, I = 0
    interface
    I = { a: 1 }
    expect(I.a).toBe(1)
  })

  test("a member call on the next line runs", () => {
    var interface = 1
    var printed = []
    interface
    printed.push("after")
    expect(printed).toEqual(["after"])
  })

  test("the word is read as a variable", () => {
    var reads = 0
    Object.defineProperty(globalThis, "interface", {
      get() {
        reads += 1
        return 1
      },
      configurable: true,
    })
    interface
    reads += 10
    delete globalThis.interface
    expect(reads).toBe(11)
  })

  test("a line comment after the word does not join the lines", () => {
    var interface = 1, I = 0
    interface // not a declaration
    I = 7
    expect(I).toBe(7)
  })

  test("a block comment after the word does not join the lines", () => {
    var interface = 1, I = 0
    interface /* not a declaration */
    I = 7
    expect(I).toBe(7)
  })

  test("a line break inside a comment ends the statement", () => {
    var interface = 1, I = 0
    interface /* the comment
      holds the line break */ I = 7
    expect(I).toBe(7)
  })

  test("several line breaks end the statement", () => {
    var interface = 1, I = 0
    interface


    I = 7
    expect(I).toBe(7)
  })

  test("the next line may start with a word that is a keyword elsewhere", () => {
    var interface = 1, type = 0
    interface
    type = 7
    expect(type).toBe(7)
  })

  test("in a block", () => {
    var interface = 1, I = 0
    {
      interface
      I = 7
    }
    expect(I).toBe(7)
  })

  test("as the body of an if statement", () => {
    var interface = 1, I = 0
    if (interface)
      interface
    I = 7
    expect(I).toBe(7)
  })

  test("with its name on the same line, interface starts a declaration", () => {
    var interface = 1
    interface I {
      a: number
    }
    expect(typeof I).toBe("undefined")
  })

  test("a declaration's body may start on the line after its name", () => {
    var interface = 1
    interface I
    {
      a: number
    }
    expect(typeof I).toBe("undefined")
  })
})
