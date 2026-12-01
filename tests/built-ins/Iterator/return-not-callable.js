/*---
description: Closing a user iterator whose return is not callable reports the engine's catalogue text, whichever syntax or built-in closes it
features: [Symbol.iterator, set-methods, iterator-helpers, destructuring-binding]
---*/

// ES2026 §7.4.11 IteratorClose reads the iterator's return with GetMethod, which throws a TypeError when it is present
// and not callable. for...of, array destructuring, a Set method's early answer and an iterator helper's return each
// close a user iterator, and each says the catalogue's "Iterator return property must be callable".

const messageOf = (f) => {
  try {
    f();
  } catch (e) {
    return `${e.constructor.name}: ${e.message}`;
  }
  return "no error";
};

describe("an iterator whose return is not callable", () => {
  const RETURN = "TypeError: Iterator return property must be callable";
  const withReturn = (value) => ({
    [Symbol.iterator]() {
      return { next: () => ({ value: 9, done: false }), return: value };
    },
  });

  test("closing it after a break, a destructuring or a Set method's early answer says so", () => {
    expect(messageOf(() => {
      for (const _ of withReturn(4)) break;
    })).toBe(RETURN);
    expect(messageOf(() => {
      const [_] = withReturn("r");
    })).toBe(RETURN);
    const like = { size: 1, has: () => false, keys: () => withReturn(4)[Symbol.iterator]() };
    expect(messageOf(() => new Set([1]).isSupersetOf(like))).toBe(RETURN);
  });

  test("an iterator helper's return says so", () => {
    const helper = Iterator.prototype.map.call(withReturn(4)[Symbol.iterator](), (x) => x);
    helper.next();
    expect(messageOf(() => helper.return())).toBe(RETURN);
  });
});
