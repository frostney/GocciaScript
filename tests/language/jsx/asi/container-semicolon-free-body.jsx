/*---
description: Under ASI, a function in an expression container may leave out its semicolons, in a child and in an attribute's value
features: [jsx, automatic-semicolon-insertion]
---*/

// This program ran before the container check as well; the tests keep the
// check from refusing what a program may hold.

const createElement = (tag, props, ...children) => ({ tag, props, children })

// prettier-ignore
test("a semicolon-free function body in a child container", () => {
  const list = <p>{[1].map((n) => {
    const q = n + 1
    return <i>{q}</i>
  })}</p>
  expect(list.children[0][0].children).toEqual([2])
})

// prettier-ignore
test("a semicolon-free function body in an attribute's value", () => {
  const button = <button onClick={() => {
    const q = 1
    return q
  }} />
  expect(button.props.onClick()).toBe(1)
})
