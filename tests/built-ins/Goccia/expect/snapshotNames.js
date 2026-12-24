/*---
description: A snapshot names an object by its constructor and prints lists, properties and matcher samples as Vitest's pretty-format does
features: [Goccia]
---*/

// The texts are Vitest 4.1.10's, except in the last describe.

// what value prints as in a snapshot, with settings over the serializer's own
const printedWith = (settings, value) => {
  const box = { value };
  let text;
  expect.addSnapshotSerializer({
    test: (v) => v === box,
    serialize(v, config, indentation, depth, refs, printer) {
      text = printer(v.value, { ...config, ...settings }, indentation, depth, refs);
      return "printed";
    },
  });
  expect(box).toMatchInlineSnapshot(`printed`);
  return text;
};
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

  test("of a subclass is left out under min", () => {
    expect(printedWith(ONE_LINE, [new Bytes([1]), new Point()])).toBe('[[1], {"x": 1}]');
  });

  test("of an object whose own constructor is not a function is Object", () => {
    expect(printedWith({ printBasicPrototype: true }, { constructor: 1 })).toBe('Object {\n  "constructor": 1,\n}');
  });

  test("of a typed array whose constructor has no name is undefined", () => {
    expect(printedWith({}, withConstructor(new Uint8Array([1]), {}))).toBe("undefined [\n  1,\n]");
  });

  test("of a Map with a tag of its own is its class's, without the entries", () => {
    expect(printedWith({}, new TaggedMap([[1, 2]]))).toBe("TaggedMap {}");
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

  test("a serializer sees the keys of an object and the bytes of a buffer", () => {
    const box = { value: [{ key: 1 }, new Uint8Array([255]).buffer] };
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
    expect(text).toBe("[{<key>: 1}, [<-1>]]");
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
  ])("is one level deep under a maxDepth of %i, as an array in the matcher's place", (maxDepth, text) => {
    expect(printedWith({ ...ONE_LINE, maxDepth }, expect.arrayContaining([[1]]))).toBe(text);
  });
});

describe("where pretty-format throws or does not end", () => {
  test.each([
    ["a typed array", "null", withConstructor(new Uint8Array([1]), null), "Uint8Array [\n  1,\n]"],
    ["a typed array", "undefined", withConstructor(new Uint8Array([1]), undefined), "Uint8Array [\n  1,\n]"],
    ["a buffer", "null", withConstructor(new ArrayBuffer(1), null), "ArrayBuffer [\n  0,\n]"],
  ])("%s whose constructor is %s prints with its type's name", (_what, _constructor, value, text) => {
    expect(printedWith({}, value)).toBe(text);
  });

  test.each([
    ["ArrayBuffer", Object.create(ArrayBuffer.prototype)],
    ["DataView", Object.create(DataView.prototype)],
  ])("an object that only inherits from %s.prototype prints as an empty list", (type, value) => {
    expect(printedWith({}, value)).toBe(`${type} []`);
  });

  test("a matcher whose sample holds it prints [Circular] there", () => {
    const sample = { a: 1 };
    sample.self = expect.objectContaining(sample);
    expect(printedWith(ONE_LINE, sample.self)).toBe('ObjectContaining {"a": 1, "self": [Circular]}');
  });
});
