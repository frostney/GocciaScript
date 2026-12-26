/*---
description: With automatic semicolons, a type parameter list that starts the line after a declaration's name is still read as type parameters, and an element after a complete declaration is still an element
features: [jsx, types-as-comments, compat-asi]
---*/

const made: unknown[] = []
const createElement = (tag: unknown, props: { id?: string } | null) => {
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

// prettier-ignore
test("a method's type parameters on the line after its name", () => {
  class Methods {
    plain
    <T>(value: T): T {
      return value
    }
  }
  expect(new Methods().plain("a")).toBe("a")
})

// prettier-ignore
test("an element after a complete declaration or a name like type is still an element", () => {
  made.length = 0
  class Done {}
  <b id="after-class" />
  type Alias = number
  <b id="after-alias" />
  interface Shape { side: number }
  <b id="after-interface" />
  const o = { type: 1, class: 2, interface: 3, function: 4 }
  o.type
  <b id="after-type-member" />
  o.class
  <b id="after-class-member" />
  o.interface
  <b id="after-interface-member" />
  o.function
  <b id="after-function-member" />
  const type = 5
  type
  <b id="after-type-name" />
  expect(made).toEqual([
    "after-class",
    "after-alias",
    "after-interface",
    "after-type-member",
    "after-class-member",
    "after-interface-member",
    "after-function-member",
    "after-type-name",
  ])
})
