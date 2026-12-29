/*---
description: A line break that ends a class field ends its initializer in a scan ahead of the parse, so await after it is an async function's operator again
features: [automatic-semicolon-insertion, async-functions, class-fields-public, computed-property-names, arrow-function, default-parameters, regexp]
---*/

describe("a class in an async arrow function in a parameter default", () => {
  test("a computed name after an array, a template literal and an arrow function", async () => {
    const f = (a = async () => class {
      static x = [1]
      static [await /[)}]/.source] = 2
    }, b = async () => class {
      static x = `${1}`
      static y
      static [await /[)}]/.source] = 2
    }, c = async () => class {
      static x = () => { return 1 }
      static [await /[)}]/.source] = 2
    }) => [a(), b(), c()]
    const [a, b, c] = await Promise.all(f())

    expect([a["[)}]"], b["[)}]"], c["[)}]"]]).toEqual([2, 2, 2])
  })

  test("a computed name with no static after an arrow function, a postfix ++ and --", async () => {
    let n = 1
    const f = (a = async () => class {
      x = () => { return 1 }
      [await /[)}]/.source] = 2
    }, b = async () => class {
      x = n++
      [await /[)}]/.source] = 2
    }, c = async () => class {
      x = n--
      [await /[)}]/.source] = 2
    }) => [a(), b(), c()]
    const keys = (await Promise.all(f())).map((C) => Object.keys(new C()).join())

    expect(keys).toEqual(["x,[)}]", "x,[)}]", "x,[)}]"])
  })

  test("an async method after a field named class or function with no initializer", async () => {
    const f = (a = async () => class {
      class
      async m() { return await /[)}]/.source }
      static function
      static async *n() { yield await /[)}]/.source }
    }) => a()
    const C = await f()

    expect(Object.keys(new C()).join()).toBe("class")
    expect(await new C().m()).toBe("[)}]")
    expect((await C.n().next()).value).toBe("[)}]")
  })
})
