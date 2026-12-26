/*---
description: With automatic semicolons, a block after a type alias that a line break ended holds statements, and a `case` whose expression is an arrow function with a return type ends at its own colon, so an element on the line after a `}` in either is an element even where it reads like a type parameter list
features: [jsx, types-as-comments, compat-asi]
---*/

const made: unknown[] = []
const createElement = (tag: unknown) => {
  made.push(tag)
  return tag
}

// prettier-ignore
test("a block after a type alias", () => {
  made.length = 0
  const v = 1
  type Z = void
  {
    if (v) {}
    <a>(v)</a>
  }
  switch (v) {
    case (a: number): number => 1:
      break
    default: {
      if (v) {}
      <b>(v)</b>
    }
  }
  expect(made).toEqual(["a", "b"])
})
