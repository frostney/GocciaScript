/*---
description: A list pattern over a value whose @@iterator is not callable throws the engine's not-iterable TypeError
features: [pattern-matching]
---*/

// A list pattern reads the matched value's @@iterator; one that is not callable is the same TypeError every other
// iteration of such a value gives.

describe("a list pattern over a value whose @@iterator is not callable", () => {
  test.each([[5], ["iterator"], [{}]])("@@iterator %s", (method) => {
    const value = { [Symbol.iterator]: method };
    expect(() => value is [1]).toThrow(new TypeError("'object' is not iterable"));
  });
});
