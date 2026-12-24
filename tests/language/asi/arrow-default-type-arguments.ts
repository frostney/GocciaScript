/*---
description: Multi-argument type syntax in arrow parameter defaults under --compat-asi
features: [compat-asi, types-as-comments, arrow-function, default-parameters]
---*/

describe("multi-argument type syntax in arrow parameter defaults with ASI", () => {
  const a = true
  const b = 1
  const c = 4
  const d = 2
  const e = 3
  const f = (x: unknown) => x

  test("issue #2833 forms without semicolons", async () => {
    expect(((q = new Map<string, number>()) => q)() instanceof Map).toBe(true)
    expect(((q = f<string, number>(1)) => q)()).toBe(1)
    expect(((q = b as Map<string, number>) => q)()).toBe(1)
    expect(((q = b satisfies Record<string, number>) => q)()).toBe(1)
    expect(((q = (b): Map<string, number> => d) => q)()(0)).toBe(2)
    expect(((q = a ? (b, c): Map<string, number> => d : e) => q)()(0, 1)).toBe(2)
    expect(((q = (b): Promise<Map<string, number>> => d) => q)()(0)).toBe(2)
    expect(((q = (b): Record<string, number> | null => d) => q)()(0)).toBe(2)
    expect(((q = (b): Map<string, number> => d, z = 1) => q)()(0)).toBe(2)
    expect(((p, q = a ? (b): Map<string, number> => d : e) => q)(0)(0)).toBe(2)
    expect((await (async (q = (b): Map<string, number> => d) => q)())(0)).toBe(2)
  })

  test("issue #2833 control forms without semicolons", async () => {
    expect(((q = a ? (b): Array<number> => d : e) => q)()(0)).toBe(2)
    expect(((q = a ? (b): [string, number] => d : e) => q)()(0)).toBe(2)
    expect(((q = a ? (b): { x: string, y: number } => d : e) => q)()(0)).toBe(2)
    expect(((q = a ? (b): (x: string, y: number) => void => d : e) => q)()(0)).toBe(2)
    expect(((q = a ? (b: Map<string, number>) => d : e) => q)()(0)).toBe(2)
    expect(((q: Map<string, number> = b) => q)()).toBe(1)
    expect(((q = ((b): Map<string, number> => d)) => q)()(0)).toBe(2)
    expect(((q = [(b): Map<string, number> => d]) => q)()[0](0)).toBe(2)
    expect((({ q = a ? (b): Map<string, number> => d : e }) => q)({})(0)).toBe(2)
    const [q = a ? (b): Map<string, number> => d : e] = []
    expect(q(0)).toBe(2)
    const r = a ? (b): Map<string, number> => d : e
    expect(r(0)).toBe(2)
    class C {
      m(q = (b): Map<string, number> => d) {
        return q
      }
    }
    expect(new C().m()(0)).toBe(2)
    const o = {
      m(q = (b): Map<string, number> => d) {
        return q
      },
    }
    expect(o.m()(0)).toBe(2)
    const fn = ((q = async (b): Promise<[string, number]> => d) => q)()
    expect(await fn(0)).toBe(2)
  })

  test("line breaks after type argument lists and in conditional arrow bodies", () => {
    const r1 = ((q = new Map<string, number>
    ) => q)()
    const r2 = ((q = b as Map<string, number>
    ) => q)()
    const r3 = a
      ? (x: number): Map<string, number> => new Map<string, number>()
      : null
    const r4 = ((q = a < b, z = c > d) => [q, z])()

    expect(r1 instanceof Map).toBe(true)
    expect(r2).toBe(1)
    expect(r3(1) instanceof Map).toBe(true)
    expect(r4).toEqual([false, true])
  })
})
