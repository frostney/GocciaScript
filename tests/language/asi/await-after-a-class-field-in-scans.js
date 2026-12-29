/*---
description: A line break that ends a class field ends its initializer in a scan ahead of the parse, so await after it is an async function's operator again
features: [automatic-semicolon-insertion, async-functions, class-fields-public, computed-property-names, regexp]
---*/

test("a computed name after a class field that a line break ends", async () => {
  const [a, b] = [
    (class {
      x = [1]
      static [await /[)}]/.source] = 2
    }),
    (class {
      x = `${1}`
      y = () => { return 1 }
      static async m() { return await /[)}]/.source }
      z
      static [await /[)}]/.source] = 3
    }),
  ]

  expect([a["[)}]"], b["[)}]"], await b.m()]).toEqual([2, 3, "[)}]"])
})
