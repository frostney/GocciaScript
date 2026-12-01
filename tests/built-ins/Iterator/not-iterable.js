/*---
description: A value that is not iterable gets the engine's catalogue text, whichever syntax or built-in meets it
features: [Symbol.iterator, Map, Set, WeakMap, WeakSet, Map.groupBy, Object.groupBy, Object.fromEntries, Array.from, Array.fromAsync, TypedArray, Iterator.from, Iterator.concat, Iterator.zip, AggregateError, Promise.all, generators]
---*/

// ES2026 §7.4.2 GetIterator and §7.3.11 GetMethod throw a TypeError when a value has no callable @@iterator. Syntax
// and the built-ins without a text of their own say "'<type>' is not iterable", naming null as null and a Map or a
// Set by its class; the constructors and statics that take an iterable say their own text.

const messageOf = (f) => {
  try {
    f();
  } catch (e) {
    return `${e.constructor.name}: ${e.message}`;
  }
  return "no error";
};

const withIterator = (target, value) => {
  target[Symbol.iterator] = value;
  return target;
};

describe("a value that is not iterable", () => {
  // [name, f, a null @@iterator is not iterable either (Array.from and the typed arrays read an array-like then)]
  test.each([
    ["spread", (v) => [...v], true],
    ["for...of", (v) => {
      for (const _ of v);
    }, true],
    ["array destructuring", (v) => {
      const [_] = v;
    }, true],
    ["yield*", (v) => ({ *g() { yield* v; } }).g().next(), true],
    ["Array.from", (v) => Array.from(v), false],
    ["a typed array's constructor", (v) => new Uint8Array(v), false],
    ["%TypedArray%.from", (v) => Uint8Array.from(v), false],
    ["the AggregateError constructor", (v) => new AggregateError(v), true],
    ["Iterator.concat", (v) => Iterator.concat(v), true],
  ])("%s names its type", (_name, f, nullIsNotIterable) => {
    expect(messageOf(() => f(withIterator({}, 4)))).toBe("TypeError: 'object' is not iterable");
    if (nullIsNotIterable) expect(messageOf(() => f(withIterator({}, null)))).toBe("TypeError: 'object' is not iterable");
  });

  test.each([
    ["spread", (v) => [...v]],
    ["for...of", (v) => {
      for (const _ of v);
    }],
    ["yield*", (v) => ({ *g() { yield* v; } }).g().next()],
  ])("%s names a primitive's type and null as null", (_name, f) => {
    expect(messageOf(() => f(5))).toBe("TypeError: 'number' is not iterable");
    expect(messageOf(() => f(true))).toBe("TypeError: 'boolean' is not iterable");
    expect(messageOf(() => f(undefined))).toBe("TypeError: 'undefined' is not iterable");
    expect(messageOf(() => f(null))).toBe("TypeError: 'null' is not iterable");
  });

  test("a Map or a Set is named by its class", () => {
    expect(messageOf(() => [...withIterator(new Map(), 4)])).toBe("TypeError: 'Map' is not iterable");
    expect(messageOf(() => [...withIterator(new Set(), null)])).toBe("TypeError: 'Set' is not iterable");
  });

  test.each([
    ["Map", (v) => new Map(v), "Map constructor requires an iterable"],
    ["Set", (v) => new Set(v), "Set constructor requires an iterable"],
    ["WeakMap", (v) => new WeakMap(v), "WeakMap constructor requires an iterable"],
    ["WeakSet", (v) => new WeakSet(v), "WeakSet constructor requires an iterable"],
    ["Map.groupBy", (v) => Map.groupBy(v, (x) => x), "Map.groupBy requires an iterable as first argument"],
    ["Object.groupBy", (v) => Object.groupBy(v, (x) => x), "Object.groupBy requires an iterable as first argument"],
    ["Object.fromEntries", (v) => Object.fromEntries(v), "Object.fromEntries requires an iterable of key-value pairs"],
    ["Iterator.from", (v) => Iterator.from(v), "Iterator.from requires an iterable or iterator-like object"],
  ])("%s says its own text", (_name, f, text) => {
    expect(messageOf(() => f(withIterator({}, 4)))).toBe(`TypeError: ${text}`);
    expect(messageOf(() => f(5))).toBe(`TypeError: ${text}`);
  });

  test("Map.groupBy, Object.groupBy and Object.fromEntries say it for null and undefined too", () => {
    for (const v of [null, undefined]) {
      expect(messageOf(() => Map.groupBy(v, (x) => x))).toBe(
        "TypeError: Map.groupBy requires an iterable as first argument"
      );
      expect(messageOf(() => Object.groupBy(v, (x) => x))).toBe(
        "TypeError: Object.groupBy requires an iterable as first argument"
      );
      expect(messageOf(() => Object.fromEntries(v))).toBe(
        "TypeError: Object.fromEntries requires an iterable of key-value pairs"
      );
    }
  });

  test.each([["all"], ["allSettled"], ["any"], ["race"]])("Promise.%s rejects with it", async (name) => {
    let message = "fulfilled";
    await Promise[name](5).catch((e) => {
      message = `${e.constructor.name}: ${e.message}`;
    });
    expect(message).toBe("TypeError: 'number' is not iterable");
  });

  test("Array.fromAsync rejects with it for an @@asyncIterator or @@iterator that is not callable", async () => {
    for (const key of [Symbol.asyncIterator, Symbol.iterator]) {
      let message = "fulfilled";
      await Array.fromAsync({ [key]: 4 }).catch((e) => {
        message = `${e.constructor.name}: ${e.message}`;
      });
      expect(message).toBe("TypeError: 'object' is not iterable");
    }
  });
});

describe("an entry that is not an object", () => {
  test.each([
    ["the Map constructor", (v) => new Map(v)],
    ["the WeakMap constructor", (v) => new WeakMap(v)],
    ["Object.fromEntries", (v) => Object.fromEntries(v)],
  ])("%s names it", (_name, f) => {
    expect(messageOf(() => f([1]))).toBe("TypeError: Iterator value 1 is not an entry object");
    expect(messageOf(() => f(["ab"]))).toBe("TypeError: Iterator value ab is not an entry object");
  });
});
