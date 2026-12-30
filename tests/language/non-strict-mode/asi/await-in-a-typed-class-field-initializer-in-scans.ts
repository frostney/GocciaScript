/*---
description: Under ASI a scan ahead of the parse finds a typed class field's initializer after a line break, and its end after an asserted type, so await is a name in it and an operator after it
features: [compat-non-strict-mode, automatic-semicolon-insertion, async-functions, arrow-function, default-parameters, class-fields-public, computed-property-names, types-as-comments, regexp]
---*/

test("a typed field whose = starts the next line", async () => {
  const g = () => {
    let await = 8
    return async () => {
      const f = (C = class {
        a: number
          = await / 2
        b: Map<string, number>
          = await / 4
        c: () => void
          = () => await / 8
      }) => new C()
      return f()
    }
  }
  const o = await g()()

  expect([o.a, o.b, o.c()]).toEqual([4, 2, 1])
})

test("a computed name after an initializer that an asserted type ends", async () => {
  const f = (a = async () => class {
    x = 1 as number
    [await /[)}]/.source] = 2
  }, b = async () => class {
    x = [1] satisfies Array<number>
    [await /[)}]/.source] = 2
  }) => [a(), b()]
  const keys = (await Promise.all(f())).map((C) => Object.keys(new C()).join())

  expect(keys).toEqual(["x,[)}]", "x,[)}]"])
})
