/*---
description: A user iterator's return that is not callable reports the engine's catalogue text, whichever syntax or built-in calls it
features: [Symbol.iterator, Symbol.asyncIterator, set-methods, iterator-helpers, destructuring-binding, async-iteration, generators, async-generators, explicit-resource-management]
---*/

// ES2026 §7.4.11 IteratorClose and AsyncIteratorClose read the iterator's return with GetMethod, which throws a TypeError
// when it is present and not callable, as yield* does when it passes a return on and the async-from-sync iterator does
// for a sync iterator's return, and %AsyncIteratorPrototype%[@@asyncDispose]. for...of, for await, array destructuring, a
// Set method's early answer, an iterator helper's return, yield* and an async iterator's disposal each call a user
// iterator's return, and each says the catalogue's "Iterator return property must be callable".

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

  test("a for await break over an async iterator says so", async () => {
    expect(await messageOfAsync(async () => {
      for await (const _ of withAsyncReturn(4)) break;
    })).toBe(RETURN);
  });

  test("a for await break over a sync iterator says so", async () => {
    expect(await messageOfAsync(async () => {
      for await (const _ of withReturn(4)) break;
    })).toBe(RETURN);
  });

  test("a generator's yield* passing a return on says so", () => {
    const g = ({ *g() { yield* withReturn(4); } }).g();
    g.next();
    expect(messageOf(() => g.return(0))).toBe(RETURN);
  });

  test("an async generator's yield* passing a return on says so", async () => {
    const g = ({ async *g() { yield* withAsyncReturn(4); } }).g();
    await g.next();
    expect(await messageOfAsync(() => g.return(0))).toBe(RETURN);
  });

  test("an async iterator's Symbol.asyncDispose says so", async () => {
    const iterator = withAsyncReturn(4)[Symbol.asyncIterator]();
    const asyncGeneratorPrototype = Object.getPrototypeOf(({ async *g() {} }).g.prototype);
    const asyncDispose = Object.getPrototypeOf(asyncGeneratorPrototype)[Symbol.asyncDispose];
    expect(await messageOfAsync(() => asyncDispose.call(iterator))).toBe(RETURN);
  });
});
