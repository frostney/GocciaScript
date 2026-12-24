/*---
description: Under ASI type arguments before a tagged template inside new belong to the tag, including across a line break
features: [compat-asi, types-as-comments, new-expression, tagged-templates]
---*/

describe("type arguments before a tagged template inside new under ASI", () => {
  const makeClass = (strings: TemplateStringsArray) => class {
    x = 5
    label = strings[0]
  }

  test("a typed tag inside new reads as an untyped one under ASI", () => {
    const A = (s: TemplateStringsArray) => class {
      x = 5
    }
    declare class Ambient extends new A<number>`t` {}

    const k = A<number>`t`

    expect(new A`t`().x).toBe(5)
    expect(new A<number>`t`().x).toBe(5)
    expect(new k().x).toBe(5)

    expect(() => {
      class C extends new A<number>`t` {}
      return C
    }).toThrow(TypeError)
  })

  test("a line break between '>' and the template still tags inside new under ASI", () => {
    // Matches TypeScript 5.9.3: ASI does not split `new A<number>\n`t``
    // prettier-ignore
    const value = new makeClass<number>
      `across-line`
    const next = 1

    expect(value.label).toBe("across-line")
    expect(value.x).toBe(5)
    expect(next).toBe(1)

    // prettier-ignore
    const prop = new makeClass<number>
      `with-prop`().label
    expect(prop).toBe("with-prop")
  })

  test("chained templates, extends with heritage type arguments, and statement contexts under ASI", async () => {
    const chain = (a: TemplateStringsArray) => (b: TemplateStringsArray) => class {
      text = `${a[0]}-${b[0]}`
    }
    expect(new chain<number>`left`<string>`right`().text).toBe("left-right")

    const makeBaseFactory = (s: TemplateStringsArray) => class {
      constructor() {
        return class {
          tag = s[0]
        }
      }
    }
    class Derived<T> extends new makeBaseFactory<number>`base`<string> {
      extra = 2
    }
    expect(new Derived<number>().tag).toBe("base")

    const awaited = await (async () => await new makeClass<number>`await`().label)()
    expect(awaited).toBe("await")

    const genObj = {
      *gen() {
        yield new makeClass<number>`yield`().label
      },
    }
    expect(genObj.gen().next().value).toBe("yield")

    let caught = ""
    try {
      throw new makeClass<number>`throw`
    } catch (e) {
      caught = (e as { label: string }).label
    }
    expect(caught).toBe("throw")

    const returned = (() => {
      return new makeClass<number>`return`().label
    })()
    expect(returned).toBe("return")

    const arrow = () => new makeClass<number>`arrow`().label
    expect(arrow()).toBe("arrow")

    const seen: string[] = []
    const dec = (r: { label: string }) => (_v: unknown, ctx: { name: string }) => {
      seen.push(`${r.label}:${ctx.name}`)
    }
    @dec(new makeClass<number>`dec`)
    class D {}
    expect(new D()).toBeInstanceOf(D)
    expect(seen).toEqual(["dec:D"])
  })

  test("a bare new with type arguments still ends at a line break before a non-template statement", () => {
    class Box<T> {
      value = 10
    }
    const box = new Box<number>
    const other = 3

    expect(box.value).toBe(10)
    expect(other).toBe(3)
  })
})
