/*---
description: Regular expression literals on the line after break or continue inside an arrow parameter default under ASI
features: [compat-asi, arrow-function, default-parameters, regexp]
---*/

describe("regular expressions after break and continue in arrow defaults with ASI", () => {
  test("regular expression on the line after break inside an arrow default", () => {
    const f = (a = () => {
      for (const x of [1]) {
        break
        /[)]/
      }
      return 1
    }) => a()

    expect(f()).toBe(1)
  })

  test("regular expression on the line after continue inside an arrow default", () => {
    const f = (a = () => {
      for (const x of [1]) {
        continue
        /[)]/
      }
      return 2
    }) => a()

    expect(f()).toBe(2)
  })
})
