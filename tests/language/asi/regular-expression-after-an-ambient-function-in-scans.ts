/*---
description: The line after an ambient function's signature may start with a regular expression, in a scan ahead too
features: [types-as-comments, arrow-function, default-parameters, regexp]
---*/

test("a regular expression on the line after a declare function", () => {
  const f = (a = () => {
    let n = 0
    declare function q(): string
    /[}]/.test("}") && n++
    declare function r(x: number): { a: 1 }
    /[)]/.test(")") && n++
    return n
  }) => a

  expect(f()()).toBe(2)
})
