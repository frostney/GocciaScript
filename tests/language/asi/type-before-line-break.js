/*---
description: Under ASI, type before a line break is a variable and the next line is a statement of its own
features: [compat-asi, types-as-comments]
---*/

// Runs `body` while a global getter named `type` counts how often the word is
// read as a variable, and returns that count.
const readsOfType = (body) => {
  let reads = 0
  Object.defineProperty(globalThis, "type", {
    get() {
      reads += 1
      return 1
    },
    configurable: true,
  })
  try {
    body()
  } finally {
    delete globalThis.type
  }
  return reads
}

describe("type before a line break under ASI", () => {
  test("the word is read as a variable", () => {
    let T = 0
    const reads = readsOfType(() => {
      type
      T = 7
    })
    expect(reads).toBe(1)
  })

  test("the next line is a statement of its own", () => {
    let T = 0
    readsOfType(() => {
      type
      T = 7
    })
    expect(T).toBe(7)
  })

  test("an undeclared type is a ReferenceError", () => {
    let T = 0
    expect(() => {
      type
      T = 7
    }).toThrow(ReferenceError)
  })

  test("a line comment after the word does not join the lines", () => {
    let T = 0
    const reads = readsOfType(() => {
      type // not an alias
      T = 7
    })
    expect(reads).toBe(1)
  })

  test("a block comment after the word does not join the lines", () => {
    let T = 0
    const reads = readsOfType(() => {
      type /* not an alias */
      T = 7
    })
    expect(reads).toBe(1)
  })

  test("a line break inside a comment ends the statement", () => {
    let T = 0
    const reads = readsOfType(() => {
      type /* the comment
        holds the line break */ T = 7
    })
    expect(reads).toBe(1)
  })

  test("with its name on the same line, type starts an alias", () => {
    const reads = readsOfType(() => {
      type T = number
    })
    expect(reads).toBe(0)
  })

  test("a comment between the word and a name on its line does not end the statement", () => {
    const reads = readsOfType(() => {
      type /* named */ T = number
    })
    expect(reads).toBe(0)
  })
})
