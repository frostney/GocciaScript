/*---
description: A value that is not iterable gets the engine's catalogue text, whichever syntax or built-in meets it
features: [Symbol.iterator, Symbol.asyncIterator, Map, Set, WeakMap, WeakSet, Map.groupBy, Object.groupBy, Object.fromEntries, Array.from, Array.fromAsync, TypedArray, Iterator.from, Iterator.concat, Iterator.zip, Iterator.zipKeyed, iterator-helpers, AggregateError, Promise.all, generators, async-iteration, Intl.ListFormat, Math.sumPrecise, set-methods]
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
  ])("%s names its type", (_name, f, nullIsNotIterable) => {
    expect(messageOf(() => f(withIterator({}, 4)))).toBe("TypeError: 'object' is not iterable");
    if (nullIsNotIterable) expect(messageOf(() => f(withIterator({}, null)))).toBe("TypeError: 'object' is not iterable");
  });

  test.each([
    ["spread", (v) => [...v]],
    ["for...of", (v) => {
      for (const _ of v);
    }],
    ["array destructuring", (v) => {
      const [_] = v;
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
    // (a null @@iterator leaves Iterator.from's object as the iterator itself: GetIteratorFlattenable)
    ["Iterator.from", (v) => Iterator.from(v), "Iterator.from requires an iterable or iterator-like object", false],
  ])("%s says its own text", (_name, f, text, nullIsNotIterable = true) => {
    expect(messageOf(() => f(withIterator({}, 4)))).toBe(`TypeError: ${text}`);
    if (nullIsNotIterable) expect(messageOf(() => f(withIterator({}, null)))).toBe(`TypeError: ${text}`);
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

  test("Array.from and %TypedArray%.from name null and undefined", () => {
    expect(messageOf(() => Array.from(null))).toBe("TypeError: 'null' is not iterable");
    expect(messageOf(() => Array.from(undefined))).toBe("TypeError: 'undefined' is not iterable");
    expect(messageOf(() => Uint8Array.from(null))).toBe("TypeError: 'null' is not iterable");
  });

  test("Iterator.concat, Iterator.zip and Iterator.zipKeyed say their own texts", () => {
    const concat = "TypeError: Iterator.concat requires all arguments to be iterable";
    expect(messageOf(() => Iterator.concat(withIterator({}, 4)))).toBe(concat);
    expect(messageOf(() => Iterator.concat(withIterator({}, null)))).toBe(concat);
    expect(messageOf(() => Iterator.zip(withIterator({}, 4)))).toBe(
      "TypeError: Iterator.zip: first argument must be iterable"
    );
    expect(messageOf(() => Iterator.zip([withIterator({}, 4)]))).toBe(
      "TypeError: Iterator.zip: all items in iterables must be iterable"
    );
    expect(messageOf(() => Iterator.zip([[1]], { mode: "longest", padding: withIterator({}, 4) }))).toBe(
      "TypeError: Iterator.zip: padding must be iterable"
    );
    expect(messageOf(() => Iterator.zipKeyed({ a: withIterator({}, 4) }))).toBe(
      'TypeError: Iterator.zipKeyed: property "a" value must be iterable'
    );
  });

  test("Intl.ListFormat's format and formatToParts name it", () => {
    const lf = new Intl.ListFormat("en");
    for (const f of [(v) => lf.format(v), (v) => lf.formatToParts(v)]) {
      expect(messageOf(() => f(5))).toBe("TypeError: 'number' is not iterable");
      expect(messageOf(() => f(null))).toBe("TypeError: 'null' is not iterable");
      expect(messageOf(() => f(withIterator({}, 4)))).toBe("TypeError: 'object' is not iterable");
    }
  });

  test("Math.sumPrecise says its own text, and reads @@iterator once", () => {
    const text = "TypeError: Math.sumPrecise: argument is not iterable";
    expect(messageOf(() => Math.sumPrecise(5))).toBe(text);
    expect(messageOf(() => Math.sumPrecise(null))).toBe(text);
    expect(messageOf(() => Math.sumPrecise(withIterator({}, 4)))).toBe(text);
    let reads = 0;
    const counted = {
      get [Symbol.iterator]() {
        reads++;
        return () => [1, 2].values();
      },
    };
    expect(Math.sumPrecise(counted)).toBe(3);
    expect(reads).toBe(1);
  });

  test("the engine's built-ins written in JavaScript name a Map or a Set by its class too", async () => {
    const map = withIterator(new Map(), 4);
    const set = withIterator(new Set(), 4);
    expect(messageOf(() => [1].values().flatMap(() => map).next())).toBe("TypeError: 'Map' is not iterable");
    expect(messageOf(() => new Intl.ListFormat("en").format(set))).toBe("TypeError: 'Set' is not iterable");
    let message = "fulfilled";
    await Array.fromAsync(set).catch((e) => {
      message = `${e.constructor.name}: ${e.message}`;
    });
    expect(message).toBe("TypeError: 'Set' is not iterable");
  });

  test("flatMap, zip and zipKeyed reject a primitive with their own text, a string included", () => {
    const primitive = "TypeError: not an iterable or iterator object";
    expect(messageOf(() => [1].values().flatMap(() => "ab").next())).toBe(primitive);
    expect(messageOf(() => Iterator.zip(["ab"]))).toBe(primitive);
    expect(messageOf(() => Iterator.zipKeyed({ a: 5 }))).toBe(primitive);
    expect(messageOf(() => [1].values().flatMap(() => withIterator({}, 4)).next())).toBe(
      "TypeError: 'object' is not iterable"
    );
  });

  test.each([["all"], ["allSettled"], ["any"], ["race"]])("Promise.%s rejects with it", async (name) => {
    let message = "fulfilled";
    await Promise[name](5).catch((e) => {
      message = `${e.constructor.name}: ${e.message}`;
    });
    expect(message).toBe("TypeError: 'number' is not iterable");
  });

  test("Array.fromAsync rejects with it for an @@asyncIterator or @@iterator that is not callable, and for null", async () => {
    for (const [items, text] of [
      [{ [Symbol.asyncIterator]: 4 }, "'object' is not iterable"],
      [{ [Symbol.iterator]: 4 }, "'object' is not iterable"],
      [null, "'null' is not iterable"],
    ]) {
      let message = "fulfilled";
      await Array.fromAsync(items).catch((e) => {
        message = `${e.constructor.name}: ${e.message}`;
      });
      expect(message).toBe(`TypeError: ${text}`);
    }
  });

  test("for await and an async generator's yield* reject with it", async () => {
    const forAwait = async (v) => {
      for await (const _ of v);
    };
    const asyncYieldStar = (v) => ({ async *g() { yield* v; } }).g().next();
    for (const f of [forAwait, asyncYieldStar])
      for (const [v, text] of [
        [null, "'null' is not iterable"],
        [undefined, "'undefined' is not iterable"],
        [5, "'number' is not iterable"],
        [{ [Symbol.asyncIterator]: 4 }, "'object' is not iterable"],
        [withIterator({}, 4), "'object' is not iterable"],
      ]) {
        let message = "fulfilled";
        await f(v).catch((e) => {
          message = `${e.constructor.name}: ${e.message}`;
        });
        expect(message).toBe(`TypeError: ${text}`);
      }
  });
});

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
