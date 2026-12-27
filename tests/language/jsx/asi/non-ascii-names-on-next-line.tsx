/*---
description: With automatic semicolons, a name with a non-ASCII letter on the line after an expression or a member's name reads as its ASCII spelling does, as a tag name or as a type parameter
features: [jsx, types-as-comments, compat-asi]
---*/

const made: unknown[] = []
const createElement = (tag: unknown) => {
  made.push(tag)
  return tag
}

// prettier-ignore
test("an element whose tag name holds a non-ASCII letter", () => {
  const é = "first"
  const Aé = "later"
  const ui = { é: "member" }
  const x = 1
  <é />
  x
  <Aé></Aé>
  x
  <ui.é />
  expect(made).toEqual(["first", "later", "member"])
})

// prettier-ignore
test("a method's type parameter named with a non-ASCII letter", () => {
  class Methods {
    plain
    <É>(value: É): É {
      return value
    }
    constrained
    <É extends string>(value: É): É {
      return value
    }
  }
  expect([new Methods().plain(1), new Methods().constrained("a")]).toEqual([1, "a"])
})
