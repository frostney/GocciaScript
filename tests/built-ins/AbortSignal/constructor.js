/*---
description: AbortSignal's interface object has no public constructor
features: [AbortSignal]
---*/

describe("AbortSignal constructor", () => {
  test("an instance of a script class that extends AbortSignal cannot be made", () => {
    expect(() => new (class S extends AbortSignal {})()).toThrow(TypeError);
  });
});
