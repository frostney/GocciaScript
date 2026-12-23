/*---
description: Under ASI a line may end after a new expression's type arguments
features: [compat-asi, types-as-comments, new-expression]
---*/

describe("a line break after a new expression's type arguments under ASI", () => {
  class Box<T> {
    value?: T

    valueOf(): number {
      return 10
    }
  }

  test("a declaration on the next line is a statement of its own", () => {
    const box = new Box<number>
    const other = 1

    expect(box).toBeInstanceOf(Box)
    expect(other).toBe(1)
  })

  test("an assignment on the next line is a statement of its own", () => {
    let count = 0
    const box = new Box<number>
    count = 5

    expect(+box).toBe(10)
    expect(count).toBe(5)
  })

  test("a string on the next line is a statement of its own", () => {
    const box = new Box<number>
    "a statement"

    expect(+box).toBe(10)
  })

  test("a block on the next line is a statement of its own", () => {
    let count = 0
    const box = new Box<number>
    {
      count = 1
    }

    expect(+box).toBe(10)
    expect(count).toBe(1)
  })

  test("a binary operator on the next line continues the expression", () => {
    const quotient = new Box<number>
      / 2

    expect(quotient).toBe(5)
  })

  test("an argument list on the next line belongs to the expression", () => {
    const box = new Box<number>
    ()

    expect(box).toBeInstanceOf(Box)
  })
})
