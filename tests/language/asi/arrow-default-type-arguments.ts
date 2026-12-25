/*---
description: Multi-argument type syntax in arrow parameter defaults under --compat-asi
features: [compat-asi, types-as-comments, arrow-function, default-parameters]
---*/

describe("multi-argument type syntax in arrow parameter defaults with ASI", () => {
  const a = true
  const b = 1
  const c = 4
  const d = 2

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
