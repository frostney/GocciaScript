/*---
description: A user iterator's return that is not callable reports the engine's catalogue text, whichever syntax or built-in calls it
features: [Symbol.iterator, Symbol.asyncIterator, set-methods, iterator-helpers, destructuring-binding, async-iteration, generators, async-generators]
---*/

// ES2026 §7.4.11 IteratorClose and AsyncIteratorClose read the iterator's return with GetMethod, which throws a TypeError
// when it is present and not callable, as yield* does when it passes a return on and the async-from-sync iterator does
// for a sync iterator's return. for...of, for await, array destructuring, a Set method's early answer, an iterator
// helper's return and yield* each call a user iterator's return, and each says the catalogue's "Iterator return property
// must be callable".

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

  const messageOfAsync = async (f) => {
    try {
      await f();
    } catch (e) {
      return `${e.constructor.name}: ${e.message}`;
    }
    return "no error";
  };
  const withAsyncReturn = (value) => ({
    [Symbol.asyncIterator]() {
      return { next: () => ({ value: 9, done: false }), return: value };
    },
  });

  test("a for await break over an async or a sync iterator says so", async () => {
    expect(await messageOfAsync(async () => {
      for await (const _ of withAsyncReturn(4)) break;
    })).toBe(RETURN);
    expect(await messageOfAsync(async () => {
      for await (const _ of withReturn(4)) break;
    })).toBe(RETURN);
  });

  test("yield* passing a return on says so", async () => {
    const sync = ({ *g() { yield* withReturn(4); } }).g();
    sync.next();
    expect(messageOf(() => sync.return(0))).toBe(RETURN);
    const fromAsync = ({ async *g() { yield* withAsyncReturn(4); } }).g();
    await fromAsync.next();
    expect(await messageOfAsync(() => fromAsync.return(0))).toBe(RETURN);
  });
});
