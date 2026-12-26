/*---
description: The block of a label holds statements, also a label on the line after an expression's end, so an element after a `}` in it is an element, also one whose text starts with `(`
features: [jsx, compat-label, compat-asi]
---*/

const made = []
const createElement = (tag) => {
  made.push(tag)
  return tag
}

// prettier-ignore
test("a label after a line that ends an expression", () => {
  made.length = 0
  let v = 1
  v++
  first: {
    if (v) {}
    <a>(v)</a>
  }
  const q = 1
  second: {
    if (q) {} <b />
  }
  const rr = /x/
  third: <c />
  expect(made).toEqual(["a", "b", "c"])
})
