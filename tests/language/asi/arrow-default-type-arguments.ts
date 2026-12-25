/*---
description: Multi-argument type syntax in arrow parameter defaults under --compat-asi
features: [compat-asi, types-as-comments, arrow-function, default-parameters]
---*/

describe("multi-argument type syntax in arrow parameter defaults with ASI", () => {
  const b = 1

  test("a line break after a type argument list ends no default", () => {
    const r1 = ((q = new Map<string, number>
    ) => q)()
    const r2 = ((q = b as Map<string, number>
    ) => q)()

    expect(r1 instanceof Map).toBe(true)
    expect(r2).toBe(1)
  })
})
