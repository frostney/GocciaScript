/*---
description: In a JSX file with automatic semicolons, a type parameter list that starts the line after a declaration's name is read as type parameters, as in the TSX file beside it, which covers every kind of declaration
features: [jsx, types-as-comments, compat-asi]
---*/

const made = []
const createElement = (tag, props) => {
  made.push(props?.id)
  return tag
}

// prettier-ignore
test("a class's, an interface's and a type alias's type parameters on the next line", () => {
  class Box
  <T> {
    kind = "box"
  }
  interface Pair
  <A, B> {
    first: A
    second: B
  }
  type Wrap
  <T> = { inner: T }
  const pair: Pair<number, string> = { first: 1, second: "b" }
  const wrapped: Wrap<number> = { inner: 2 }
  expect(new Box().kind).toBe("box")
  expect([pair.first, pair.second, wrapped.inner]).toEqual([1, "b", 2])
})
