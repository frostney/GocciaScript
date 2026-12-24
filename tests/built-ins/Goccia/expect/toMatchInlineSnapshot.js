describe("toMatchInlineSnapshot", () => {
  test("round-trips lone high and low surrogates at start, middle and end", () => {
    expect("\uD800ab").toMatchInlineSnapshot(`"\uD800ab"`);
    expect("a\uD800b").toMatchInlineSnapshot(`"a\uD800b"`);
    expect("ab\uDBFF").toMatchInlineSnapshot(`"ab\uDBFF"`);
    expect("\uDC00ab").toMatchInlineSnapshot(`"\uDC00ab"`);
    expect("a\uDC00b").toMatchInlineSnapshot(`"a\uDC00b"`);
    expect("ab\uDFFF").toMatchInlineSnapshot(`"ab\uDFFF"`);
  });

  test("round-trips lone surrogates in object keys, values and nested structures", () => {
    expect({ k: "x\uD800", ["k\uDC00"]: 1 }).toMatchInlineSnapshot(`
      {
        "k": "x\uD800",
        "k\uDC00": 1,
      }
    `);
    expect({
      arr: ["\uD800"],
      map: new Map([["m\uDC00", "v\uD800"]]),
      set: new Set(["s\uDC00"]),
      err: new Error("e\uD800"),
      sym: Symbol("y\uDC00"),
    }).toMatchInlineSnapshot(`
      {
        "arr": [
          "\uD800",
        ],
        "err": [Error: e\uD800],
        "map": Map {
          "m\uDC00" => "v\uD800",
        },
        "set": Set {
          "s\uDC00",
        },
        "sym": Symbol(y\uDC00),
      }
    `);
  });

  test("round-trips valid surrogate pairs, reversed pairs and literal escape text", () => {
    expect("a😀b").toMatchInlineSnapshot(`"a😀b"`);
    expect("\uDC00\uD800|\uD800😀|😀\uDC00|\\\uD800").toMatchInlineSnapshot(
      `"\uDC00\uD800|\uD800😀|😀\uDC00|\\\uD800"`
    );
    expect("a\\uD800b").toMatchInlineSnapshot(`"a\\uD800b"`);
  });

  // Intentionally mismatches inline snapshots to assert failure behavior; do not run with -u / --update-snapshots.
  test("fails when a lone surrogate is dropped, swapped or compared to literal text", () => {
    expect(() => expect("\uD800ab").toMatchInlineSnapshot(`"ab"`)).toThrow(
      'Received: "\\uD800ab"'
    );
    expect(() => expect("a\uD800b").toMatchInlineSnapshot(`"ab"`)).toThrow(
      'Expected: "ab"'
    );
    expect(() => expect("ab\uDBFF").toMatchInlineSnapshot(`"ab"`)).toThrow(
      'Received: "ab\\uDBFF"'
    );
    expect(() => expect("\uDC00ab").toMatchInlineSnapshot(`"ab"`)).toThrow(
      'Received: "\\uDC00ab"'
    );
    expect(() => expect("a\uDC00b").toMatchInlineSnapshot(`"ab"`)).toThrow(
      'Received: "a\\uDC00b"'
    );
    expect(() => expect("ab\uDFFF").toMatchInlineSnapshot(`"ab"`)).toThrow(
      'Received: "ab\\uDFFF"'
    );
    expect(() => expect("a\uD800b").toMatchInlineSnapshot(`"a\uDC00b"`)).toThrow(
      'Received: "a\\uD800b"'
    );
    expect(() => expect({ k: "x\uD800" }).toMatchInlineSnapshot(`
      {
        "k": "x",
      }
    `)).toThrow('Received: {\n  "k": "x\\uD800",\n}');
    expect(() => expect({ ["k\uD800"]: 1 }).toMatchInlineSnapshot(`
      {
        "k": 1,
      }
    `)).toThrow('"k\\uD800": 1,');
    expect(() => expect("a\\uD800b").toMatchInlineSnapshot(`"a\uD800b"`)).toThrow(
      /Expected: "a\\uD800b"\r?\nReceived: "a\\\\uD800b"/
    );
  });
});

// The texts are Vitest 4.1.10's.
describe("the printer a snapshot serializer gets", () => {
  // what value prints as when a serializer calls its printer with settings over its config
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
  const called = mock();
  called(1);

  test.each([
    ["an array", [1, 2], "[1, 2]"],
    ["a typed array", new Uint8Array([1, 2]), "[1, 2]"],
    ["an empty typed array", new Uint8Array([]), "[]"],
    ["a BigInt64Array", new BigInt64Array([1n]), '{"0": 1n}'],
    ["an empty BigInt64Array", new BigInt64Array([]), "{}"],
    ["a Float16Array", new Float16Array([1]), '{"0": 1}'],
    ["an ArrayBuffer", new Uint8Array([1, 255]).buffer, "[1, -1]"],
    ["an empty ArrayBuffer", new ArrayBuffer(0), "[]"],
    ["a DataView", new DataView(new Uint8Array([1, 2]).buffer), "[1, 2]"],
    ["an object", { a: 1, b: 2 }, '{"a": 1, "b": 2}'],
    ["an instance of a class", new (class Point { x = 1; })(), '{"x": 1}'],
    ["a Map", new Map([[1, 2], [3, 4]]), "Map {1 => 2, 3 => 4}"],
    ["a Set", new Set([1, 2]), "Set {1, 2}"],
    ["a called mock", called, '[MockFunction] {"calls": [[1]], "results": [{"type": "return", "value": undefined}]}'],
  ])("prints %s in one line with min and Vitest's spacing for it", (_name, value, text) => {
    expect(printedWith({ min: true, indent: "", spacingInner: " ", spacingOuter: "" }, value)).toBe(text);
  });

  test("leaves out names and last commas with min alone", () => {
    expect(printedWith({ min: true }, { a: new Uint8Array([1, 2]) })).toBe(
      '{\n  "a": [\n    1,\n    2\n  ]\n}'
    );
  });

  test("keeps names and last commas without min", () => {
    expect(printedWith({}, { a: new Uint8Array([1]) })).toBe(
      '{\n  "a": Uint8Array [\n    1,\n  ],\n}'
    );
  });

  test("puts spacingInner between the entries of an object and spacingOuter after the last", () => {
    expect(printedWith({ indent: "", spacingInner: "|", spacingOuter: "~" }, { a: 1, b: 2 })).toBe(
      '{~"a": 1,|"b": 2,~}'
    );
  });

  test.each([
    ["an array", [1, 2, 3], "[1, …]"],
    ["a Map", new Map([[1, 2], [3, 4]]), "Map {1 => 2, …}"],
    ["a Set", new Set([1, 2]), "Set {1, …}"],
    ["a typed array", new Uint8Array([1, 2]), "[1, …]"],
  ])("cuts %s at maxWidth", (_name, value, text) => {
    const settings = { min: true, indent: "", spacingInner: " ", spacingOuter: "", maxWidth: 1 };
    expect(printedWith(settings, value)).toBe(text);
  });

  test("ends a list cut at maxWidth with … and spacingOuter without min", () => {
    expect(printedWith({ maxWidth: 1 }, [1, 2, 3])).toBe("[\n  1,\n  …\n]");
  });

  test.each([
    ["an object's properties", { a: 1, b: 2 }, '{"a": 1, "b": 2}'],
    ["a BigInt64Array", new BigInt64Array([1n, 2n]), '{"0": 1n, "1": 2n}'],
  ])("does not cut %s at maxWidth", (_name, value, text) => {
    const settings = { min: true, indent: "", spacingInner: " ", spacingOuter: "", maxWidth: 1 };
    expect(printedWith(settings, value)).toBe(text);
  });
});

// Vitest is the oracle: its snapshot client checks a property shape with
// equals(received, shape, [iterableEquality, subsetEquality]), as toMatchObject
// does, so a key is found on the received object or a prototype other than
// Object.prototype, and a shape without keys matches any value under a key.
describe("toMatchInlineSnapshot with a property shape", () => {
  test("a serializer's printer prints a function's name when its config asks", () => {
    expect.addSnapshotSerializer({
      test(value) {
        return value !== null && typeof value === "object" && value.kind === "wrapped-function";
      },
      serialize(value, config, indentation, depth, refs, printer) {
        const named = printer(value.fn, { ...config, printFunctionName: true }, indentation, depth, refs);
        return `W(${named}, ${printer(value.fn, config, indentation, depth, refs)})`;
      },
    });
    const named = ({ named() {} }).named;
    expect({ kind: "wrapped-function", fn: named }).toMatchInlineSnapshot(`W([Function named], [Function])`);
  });

  test("does not find a key inherited from Object.prototype", () => {
    const mismatch = () => expect({}).toMatchInlineSnapshot({ toString: Object.prototype.toString }, `ignored`);
    expect(mismatch).toThrow(Error);
    expect(mismatch).toThrow("Snapshot properties mismatched");
  });

  test("does not find a key inherited from Object.prototype one level down", () => {
    const shape = { a: { hasOwnProperty: Object.prototype.hasOwnProperty } };
    const mismatch = () => expect({ a: {} }).toMatchInlineSnapshot(shape, `ignored`);
    expect(mismatch).toThrow(Error);
    expect(mismatch).toThrow("Snapshot properties mismatched");
  });

  test("finds a getter a class defines", () => {
    class Box {
      get size() {
        return 3;
      }
    }
    expect(new Box()).toMatchInlineSnapshot({ size: 3 }, `
      {
        "size": 3,
      }
    `);
  });

  test("matches a value that is not an object under a shape without keys and stores the value", () => {
    expect({ n: 0, z: null }).toMatchInlineSnapshot({ n: {}, z: {} }, `
      {
        "n": 0,
        "z": null,
      }
    `);
  });

  test("stores a received array under an object shape as the array", () => {
    expect({ a: [5] }).toMatchInlineSnapshot({ a: { 0: expect.any(Number) } }, `
      {
        "a": [
          5,
        ],
      }
    `);
  });

  test("stores a received array at the top under an object shape as the array", () => {
    expect([5]).toMatchInlineSnapshot({ 0: expect.any(Number) }, `
      [
        5,
      ]
    `);
  });
});
