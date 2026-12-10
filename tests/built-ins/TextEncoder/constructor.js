describe("TextEncoder constructor", () => {
  test("creates an instance with no arguments", () => {
    const enc = new TextEncoder();
    expect(enc instanceof TextEncoder).toBe(true);
  });

  test("encoding property is utf-8", () => {
    const enc = new TextEncoder();
    expect(enc.encoding).toBe("utf-8");
  });

  test("has encode method", () => {
    const enc = new TextEncoder();
    expect(typeof enc.encode).toBe("function");
  });

  test("has encodeInto method", () => {
    const enc = new TextEncoder();
    expect(typeof enc.encodeInto).toBe("function");
  });

  test("prototype has correct toStringTag", () => {
    const enc = new TextEncoder();
    expect(Object.prototype.toString.call(enc)).toBe("[object TextEncoder]");
  });
});

describe("TextEncoder's operations, as Web IDL defines them", () => {
  test("Object.keys lists the prototype's members in the order they are defined", () => {
    expect(Object.keys(TextEncoder.prototype)).toEqual(["encoding", "encode", "encodeInto"]);
  });

  test("Object.keys lists the static operations in the order they are defined", () => {
    expect(Object.keys(TextEncoder)).toEqual([]);
  });

  test("constructor and its symbol-keyed members stay not enumerable", () => {
    expect(TextEncoder.prototype.propertyIsEnumerable("constructor")).toBe(false);
    expect(TextEncoder.prototype.propertyIsEnumerable(Symbol.toStringTag)).toBe(false);
  });
});
