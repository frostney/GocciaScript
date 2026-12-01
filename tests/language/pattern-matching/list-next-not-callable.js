/*---
description: A list pattern over an iterable whose iterator's next is not callable throws the engine's TypeError
features: [pattern-matching]
---*/

// A list pattern steps the matched value's iterator; a next that is not callable is the same TypeError every other
// step of a user iterator gives.

describe("a list pattern over an iterator whose next is not callable", () => {
  test.each([[5], ["next"], [{}]])("next %p", (next) => {
    const value = { [Symbol.iterator]: () => ({ next }) };
    expect(() => value is [1]).toThrow(new TypeError("iterator.next is not a function"));
  });
});
