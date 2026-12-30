/*---
description: A snapshot names an object by its constructor and prints lists, properties and matcher samples as Vitest's pretty-format does
features: [Goccia]
---*/

import { printedWith } from "./helpers/printed-with.js";

// The texts are Vitest 4.1.10's, except in the last describe.

const ONE_LINE = { min: true, indent: "", spacingInner: " ", spacingOuter: "" };
const withConstructor = (value, constructor) =>
  Object.defineProperty(value, "constructor", { value: constructor, configurable: true });

class Bytes extends Uint8Array {}
class Longs extends BigInt64Array {}
class Chunk extends ArrayBuffer {}
class View extends DataView {}
class Items extends Array {}
class Point {
  x = 1;
}
class TaggedPoint extends Point {
  get [Symbol.toStringTag]() {
    return "Tag";
  }
}
class TaggedMap extends Map {
  get [Symbol.toStringTag]() {
    return "Tag";
  }
}
class TaggedSet extends Set {
  get [Symbol.toStringTag]() {
    return "Tag";
  }
}
class NoConstructor {
  a = 1;
}
Object.defineProperty(NoConstructor.prototype, "constructor", {
  get() {
    throw new Error("constructor was read");
  },
});
const lists = [
  Int8Array, Uint8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array, Float32Array, Float64Array,
];

describe("the name a snapshot prints", () => {
  test.each([
    ["a Uint8Array", new Uint8Array([1]), "Uint8Array [\n  1,\n]"],
    ["a subclass of Uint8Array", new Bytes([1]), "Bytes [\n  1,\n]"],
    ["an empty subclass of Uint8Array", new Bytes(0), "Bytes []"],
    ["a subclass of BigInt64Array", new Longs([1n]), 'Longs {\n  "0": 1n,\n}'],
    ["a subclass of ArrayBuffer", new Chunk(1), "Chunk [\n  0,\n]"],
    ["a subclass of DataView", new View(new ArrayBuffer(1)), "View [\n  0,\n]"],
    ["a subclass of Array", Items.from([1]), "Items [\n  1,\n]"],
    ["a subclass of Map", new (class M extends Map {})([[1, 2]]), "Map {\n  1 => 2,\n}"],
    ["a subclass of Set", new (class S extends Set {})([1]), "Set {\n  1,\n}"],
    ["an instance of a class", new Point(), 'Point {\n  "x": 1,\n}'],
    ["an instance of a class with a tag", new TaggedPoint(), 'TaggedPoint {\n  "x": 1,\n}'],
    ["a class's prototype", Object.create(Point.prototype), "Point {}"],
    ["an object made from an instance", Object.create(new Point()), "Point {}"],
    ["an instance of a class without a name", new (class { static name = ""; })(), "{}"],
    ["an object without a prototype", Object.create(null), "{}"],
    ["an array iterator", [1][Symbol.iterator](), "Iterator {}"],
    ["a boxed number", Object(1), "Number {}"],
    ["a promise", Promise.resolve(1), "Promise {}"],
    ["Math", Math, "{}"],
    ["a number format", new Intl.NumberFormat("en"), "NumberFormat {}"],
  ])("of %s is its constructor's", (_what, value, text) => {
    expect(printedWith({}, value)).toBe(text);
  });

  test.each(lists.map((type) => [type.name, type]))("of a subclass of %s is its own", (_type, type) => {
    expect(printedWith({}, new (class Row extends type {})([1]))).toBe("Row [\n  1,\n]");
  });

  test("of an object whose own constructor is a function is that function's", () => {
    expect(printedWith({}, { constructor: Point })).toBe('Point {\n  "constructor": [Function],\n}');
  });

  test.each([[null], [undefined], [0], [false]])("of an instance of a class whose name is %s is left out", (name) => {
    class Unnamed {
      static name = name;
      a = 1;
    }
    expect(printedWith({}, new Unnamed())).toBe('{\n  "a": 1,\n}');
  });

  test.each([
    ["a list", new Bytes([1]), "[1]"],
    ["an object", new Point(), '{"x": 1}'],
  ])("of %s is left out under min", (_what, value, text) => {
    expect(printedWith(ONE_LINE, value)).toBe(text);
  });

  test("throws what a constructor getter throws", () => {
    expect(() => printedWith({}, new NoConstructor())).toThrow("constructor was read");
  });

  test("of an object whose constructor is not a function is Object", () => {
    const value = Object.create({ constructor: { name: "Point" } });
    expect(printedWith({ printBasicPrototype: true }, value)).toBe("Object {}");
  });

  test("of a typed array whose constructor has no name is undefined", () => {
    expect(printedWith({}, withConstructor(new Uint8Array([1]), {}))).toBe("undefined [\n  1,\n]");
  });

  test.each([
    ["Map", new TaggedMap([[1, 2]]), "TaggedMap {}"],
    ["Set", new TaggedSet([1]), "TaggedSet {}"],
  ])("of a %s with a tag of its own is its class's, without the entries", (_type, value, text) => {
    expect(printedWith({}, value)).toBe(text);
  });

  test.each([
    ["a subclass of Uint8Array", new Bytes([1]), "[Bytes]"],
    ["a subclass of ArrayBuffer", new Chunk(1), "[Chunk]"],
    ["an array", [1], "[Array]"],
    ["a subclass of Map", new (class M extends Map {})([[1, 2]]), "[Map]"],
    ["an instance of a class", new Point(), "[Point]"],
    ["an object without a prototype", Object.create(null), "[Object]"],
  ])("of %s stands in brackets past maxDepth", (_what, value, text) => {
    expect(printedWith({ maxDepth: 0 }, value)).toBe(text);
  });
});

describe("what a snapshot prints of a value", () => {
  test("a typed array without its prototype prints its properties, sorted as strings", () => {
    const bytes = Object.setPrototypeOf(new Uint8Array(11), null);
    expect(printedWith(ONE_LINE, bytes)).toBe(
      '{"0": 0, "1": 0, "10": 0, "2": 0, "3": 0, "4": 0, "5": 0, "6": 0, "7": 0, "8": 0, "9": 0}'
    );
  });

  test.each([
    ["BigInt64Array", new BigInt64Array(11), "0n"],
    ["BigUint64Array", new BigUint64Array(11), "0n"],
    ["Float16Array", new Float16Array(11), "0"],
  ])("a %s prints its properties sorted as strings", (_type, value, zero) => {
    const keys = ["0", "1", "10", "2", "3", "4", "5", "6", "7", "8", "9"];
    expect(printedWith(ONE_LINE, value)).toBe(`{${keys.map((key) => `"${key}": ${zero}`).join(", ")}}`);
  });

  test.each([
    ["the keys of an object", { key: 1 }, "{<key>: 1}"],
    ["the bytes of a buffer", new Uint8Array([255]).buffer, "[<-1>]"],
  ])("a serializer sees %s", (_what, value, expected) => {
    const box = { value };
    let text;
    let inside = false;
    expect.addSnapshotSerializer({
      test: (v) => inside && (v === "key" || v === -1),
      serialize: (v) => `<${v}>`,
    });
    expect.addSnapshotSerializer({
      test: (v) => v === box,
      serialize(v, config, indentation, depth, refs, printer) {
        inside = true;
        text = printer(v.value, { ...config, ...ONE_LINE }, indentation, depth, refs);
        inside = false;
        return "printed";
      },
    });
    expect(box).toMatchInlineSnapshot(`printed`);
    expect(text).toBe(expected);
  });
});

describe("a matcher's sample in a snapshot", () => {
  test.each([
    ["arrayContaining", expect.arrayContaining([1]), "ArrayContaining [\n  1,\n]"],
    ["objectContaining", expect.objectContaining({ a: [1] }), 'ObjectContaining {\n  "a": [\n    1,\n  ],\n}'],
  ])("prints the items of %s right after its name", (_what, value, text) => {
    expect(printedWith({}, value)).toBe(text);
  });

  test("prints no Array or Object before its items under printBasicPrototype", () => {
    const value = [expect.arrayContaining([[1]]), expect.objectContaining({ a: {} })];
    expect(printedWith({ ...ONE_LINE, min: false, printBasicPrototype: true }, value)).toBe(
      'Array [ArrayContaining [Array [1,],], ObjectContaining {"a": Object {},},]'
    );
  });

  test.each([
    [1, "ArrayContaining [[Array]]"],
    [0, "[ArrayContaining]"],
  ])("stops under a maxDepth of %i where an array in the matcher's place would", (maxDepth, text) => {
    expect(printedWith({ ...ONE_LINE, maxDepth }, expect.arrayContaining([[1]]))).toBe(text);
  });
});

describe("where pretty-format throws or does not end", () => {
  test.each([
    ["a typed array", "null", withConstructor(new Uint8Array([1]), null), "Uint8Array [\n  1,\n]"],
    ["a typed array", "undefined", withConstructor(new Uint8Array([1]), undefined), "Uint8Array [\n  1,\n]"],
    ["a buffer", "null", withConstructor(new ArrayBuffer(1), null), "ArrayBuffer [\n  0,\n]"],
    ["an array", "null", withConstructor([1], null), "[\n  1,\n]"],
  ])("%s whose constructor is %s prints with its type's name", (_what, _constructor, value, text) => {
    expect(printedWith({}, value)).toBe(text);
  });

  test.each([
    ["ArrayBuffer", Object.create(ArrayBuffer.prototype), "ArrayBuffer []"],
    ["DataView", Object.create(DataView.prototype), "DataView []"],
    ["Map", Object.create(Map.prototype), "Map {}"],
    ["Set", Object.create(Set.prototype), "Set {}"],
  ])("an object that only inherits from %s.prototype prints as empty", (_type, value, text) => {
    expect(printedWith({}, value)).toBe(text);
  });

  test("an object whose constructor getter throws prints under min, where no name stands", () => {
    expect(printedWith(ONE_LINE, new NoConstructor())).toBe('{"a": 1}');
  });

  test("a matcher whose sample holds it prints [Circular] there", () => {
    const sample = { a: 1 };
    sample.self = expect.objectContaining(sample);
    expect(printedWith(ONE_LINE, sample.self)).toBe('ObjectContaining {"a": 1, "self": [Circular]}');
  });
});
