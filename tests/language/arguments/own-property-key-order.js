/*---
description: An arguments object lists its own keys in the order its creation gives them, the indices, then length, then callee, mapped or not, before and after a write makes it ordinary
features: [arguments-object, compat-non-strict-mode, function-declarations, Goccia.gc, Reflect, Symbol]
---*/

// ECMA-262 10.4.4.6 CreateUnmappedArgumentsObject and 10.4.4.7 CreateMappedArgumentsObject create length before
// @@iterator and callee, and 10.1.11.1 OrdinaryOwnPropertyKeys lists the string and the symbol keys in the order they
// were created. A write to length, a define, or a new index past the length must not move length behind callee.

const unmapped = (...values) =>
  (function () {
    "use strict";
    return arguments;
  })(...values);

const mapped = (...values) =>
  (function (first, second) {
    return arguments;
  })(...values);

const names = (object) => Object.getOwnPropertyNames(object);

const symbolNames = (object) => Object.getOwnPropertySymbols(object).map((symbol) => symbol.description);

describe("an arguments object's own key order", () => {
  test("an untouched unmapped arguments object lists the indices, length, then callee", () => {
    expect(names(unmapped(1, 2))).toEqual(["0", "1", "length", "callee"]);
  });

  test("an untouched mapped arguments object lists the indices, length, then callee", () => {
    expect(names(mapped(1, 2))).toEqual(["0", "1", "length", "callee"]);
  });

  test("assigning length keeps it ahead of callee in an unmapped arguments object", () => {
    const args = unmapped(1, 2);
    args.length = 7;
    expect(names(args)).toEqual(["0", "1", "length", "callee"]);
  });

  test("assigning length keeps it ahead of callee in a mapped arguments object", () => {
    const args = mapped(1, 2);
    args.length = 7;
    expect(names(args)).toEqual(["0", "1", "length", "callee"]);
  });

  test("defining length keeps it ahead of callee", () => {
    const args = unmapped(1, 2);
    Object.defineProperty(args, "length", { value: 9 });
    expect(Reflect.ownKeys(args).slice(0, 4)).toEqual(["0", "1", "length", "callee"]);
  });

  test("defining an existing index keeps length ahead of callee", () => {
    const args = unmapped(1, 2);
    Object.defineProperty(args, "0", { value: 7 });
    expect(names(args)).toEqual(["0", "1", "length", "callee"]);
  });

  test("an index added past the length goes with the indices, ahead of length and callee", () => {
    const args = unmapped(1, 2);
    args[5] = "x";
    expect(names(args)).toEqual(["0", "1", "5", "length", "callee"]);
  });

  test("an index added after a deleted one keeps length ahead of callee", () => {
    const args = unmapped(1, 2);
    delete args[1];
    args[3] = "x";
    expect(names(args)).toEqual(["0", "3", "length", "callee"]);
  });

  test("an index added through Object.assign keeps length ahead of callee", () => {
    const args = unmapped(1, 2);
    Object.assign(args, { 4: "x" });
    expect(names(args)).toEqual(["0", "1", "4", "length", "callee"]);
  });

  test("freezing keeps length ahead of callee", () => {
    const args = unmapped(1, 2);
    Object.freeze(args);
    expect(names(args)).toEqual(["0", "1", "length", "callee"]);
  });

  test("defining length on a non-extensible arguments object keeps it ahead of callee", () => {
    const args = unmapped(1, 2);
    Object.preventExtensions(args);
    Object.defineProperty(args, "length", { value: 1 });
    expect(names(args)).toEqual(["0", "1", "length", "callee"]);
  });

  test("a non-extensible arguments object made ordinary takes no property an assignment adds to similar objects", () => {
    // the same assignment site for every object: in non-strict code it fails silently, in strict code it throws
    const addX = (object) => {
      try {
        object.x = 1;
      } catch {}
    };
    for (const _round of Array.from({ length: 50 })) {
      const similar = unmapped(1, 2);
      similar.length = 2;
      addX(similar);
    }
    const args = unmapped(1, 2);
    Object.preventExtensions(args);
    args.length = 2;
    addX(args);
    expect(Object.hasOwn(args, "x")).toBe(false);
  });

  test("a key the script added before length was written stays after length and callee", () => {
    const args = unmapped(1, 2);
    args.foo = 1;
    args.length = 3;
    expect(names(args)).toEqual(["0", "1", "length", "callee", "foo"]);
  });

  test("keys the script added to a wide arguments object stay after length and callee", () => {
    const args = unmapped(1, 2);
    const added = Array.from({ length: 70 }, (_, k) => `p${k}`);
    for (const key of added) args[key] = key;
    args.length = 1;
    expect(names(args)).toEqual(["0", "1", "length", "callee", ...added]);
  });

  test("Object.keys lists an enumerable length ahead of a key the script added first", () => {
    const args = unmapped(1, 2);
    args.foo = 1;
    Object.defineProperty(args, "length", { enumerable: true });
    expect(Object.keys(args)).toEqual(["0", "1", "length", "foo"]);
  });

  test("JSON.stringify writes an enumerable length ahead of a key the script added first", () => {
    const args = unmapped(1, 2);
    args.foo = 1;
    Object.defineProperty(args, "length", { enumerable: true });
    expect(JSON.stringify(args)).toBe('{"0":1,"1":2,"length":2,"foo":1}');
  });

  test("Object.getOwnPropertyDescriptors keeps length ahead of callee", () => {
    const args = mapped(1, 2);
    args.length = 4;
    expect(Object.keys(Object.getOwnPropertyDescriptors(args))).toEqual(["0", "1", "length", "callee"]);
  });

  test("Symbol.iterator stays ahead of a symbol the script added", () => {
    const args = unmapped(1, 2);
    args[Symbol("added")] = 1;
    args[9] = 1;
    expect(symbolNames(args)).toEqual(["Symbol.iterator", "added"]);
  });

  test("a deleted and re-added length is a new key and comes after callee", () => {
    const args = unmapped(1, 2);
    delete args.length;
    args.length = 3;
    expect(names(args)).toEqual(["0", "1", "callee", "length"]);
  });

  test("a deleted and re-added callee of a mapped arguments object comes after a key the script added", () => {
    const args = mapped(1, 2);
    args.bar = 1;
    delete args.callee;
    args.callee = 2;
    args.length = 0;
    expect(names(args)).toEqual(["0", "1", "length", "bar", "callee"]);
  });

  test("a deleted and re-added Symbol.iterator comes after a symbol the script added", () => {
    const args = unmapped(1, 2);
    args[Symbol("added")] = 1;
    delete args[Symbol.iterator];
    args[Symbol.iterator] = [][Symbol.iterator];
    args.length = 0;
    expect(symbolNames(args)).toEqual(["added", "Symbol.iterator"]);
  });

  test("an empty arguments object lists length ahead of callee after length is written", () => {
    const args = unmapped();
    args.length = 1;
    expect(names(args)).toEqual(["length", "callee"]);
  });

  test("an empty arguments object keeps its own values when length is written", () => {
    const args = unmapped();
    args.foo = "kept";
    args.length = 1;
    expect([
      names(args),
      args.foo,
      args[Symbol.iterator] === [][Symbol.iterator],
      typeof Object.getOwnPropertyDescriptor(args, "callee").get,
    ]).toEqual([["length", "callee", "foo"], "kept", true, "function"]);
  });

  test("a key the script added keeps its object value through a collection after length is written", () => {
    const args = unmapped();
    args.foo = { kept: true };
    args.length = 1;
    Goccia.gc();
    // new objects take the room the collection freed, so a value the collection lost no longer reads as it was
    const filler = Array.from({ length: 20000 }, (_, k) => ({ filler: k }));
    Goccia.gc();
    expect([args.foo, filler.length]).toEqual([{ kept: true }, 20000]);
  });

  test("a large arguments object keeps its values and attributes when length is written", () => {
    const values = Array.from({ length: 300 }, (_, k) => k * 2);
    const args = unmapped(...values);
    args.extra = "kept";
    args.length = 5;
    expect([
      Array.from({ length: 300 }, (_, k) => args[k]),
      Object.getOwnPropertyDescriptor(args, "length"),
      args.extra,
      names(args).slice(298),
    ]).toEqual([values, { value: 5, writable: true, enumerable: false, configurable: true }, "kept", [
      "298",
      "299",
      "length",
      "callee",
      "extra",
    ]]);
  });

  test("a mapped arguments object still aliases its parameters after length is written", () => {
    function capture(first) {
      arguments.length = 3;
      first = "changed";
      return [arguments[0], names(arguments)];
    }
    expect(capture("original")).toEqual(["changed", ["0", "length", "callee"]]);
  });
});
