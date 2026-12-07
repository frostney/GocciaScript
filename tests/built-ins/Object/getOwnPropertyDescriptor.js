test("Object.getOwnPropertyDescriptor with value", () => {
  const obj = {};
  Object.defineProperty(obj, "foo", {
    value: 42,
    writable: true,
    enumerable: true,
    configurable: true,
  });
  expect(Object.getOwnPropertyDescriptor(obj, "foo")).toEqual({
    value: 42,
    writable: true,
    enumerable: true,
    configurable: true,
  });
});

test("Object.getOwnPropertyDescriptor returns an ordinary object", () => {
  const desc = Object.getOwnPropertyDescriptor({ property: 100 }, "property");
  expect(desc instanceof Object).toBe(true);
});

test("Object.getOwnPropertyDescriptor with getter and setter", () => {
  const obj = {};
  let value = 42;
  const getter = () => value;
  const setter = (newValue) => {
    value = newValue;
  };
  Object.defineProperty(obj, "foo", {
    get: getter,
    set: setter,
  });
  const desc = Object.getOwnPropertyDescriptor(obj, "foo");
  expect(desc.get).toBe(getter);
  expect(desc.set).toBe(setter);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(false);
});

test("Object.getOwnPropertyDescriptor with getter only", () => {
  const obj = {};
  const getter = () => 42;
  Object.defineProperty(obj, "foo", {
    get: getter,
  });
  const desc = Object.getOwnPropertyDescriptor(obj, "foo");
  expect(desc.get).toBe(getter);
  expect(desc.set).toBeUndefined();
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(false);
});

test("Object.getOwnPropertyDescriptor with setter only", () => {
  const obj = {};
  let value = 42;
  const setter = (newValue) => {
    value = newValue;
  };
  Object.defineProperty(obj, "foo", {
    set: setter,
  });
  const desc = Object.getOwnPropertyDescriptor(obj, "foo");
  expect(desc.get).toBeUndefined();
  expect(desc.set).toBe(setter);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(false);
});

test("Object.getOwnPropertyDescriptor with number returns undefined", () => {
  expect(Object.getOwnPropertyDescriptor(42, "foo")).toBeUndefined();
});

test("Object.getOwnPropertyDescriptor with string returns character descriptor", () => {
  const desc = Object.getOwnPropertyDescriptor("str", "0");
  expect(desc).toBeDefined();
  expect(desc.value).toBe("s");
  expect(desc.enumerable).toBe(true);
  expect(desc.writable).toBe(false);
  expect(desc.configurable).toBe(false);
});

test("Object.getOwnPropertyDescriptor with string returns length descriptor", () => {
  const desc = Object.getOwnPropertyDescriptor("str", "length");
  expect(desc).toBeDefined();
  expect(desc.value).toBe(3);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(false);
});

test("Object.getOwnPropertyDescriptor with non-canonical string index returns undefined", () => {
  // "01" and "-0" are not canonical string indices per ES2026 §10.4.3
  expect(Object.getOwnPropertyDescriptor("str", "01")).toBeUndefined();
  expect(Object.getOwnPropertyDescriptor("str", "-0")).toBeUndefined();
});

test("Object.getOwnPropertyDescriptor throws for null", () => {
  expect(() => Object.getOwnPropertyDescriptor(null, "foo")).toThrow(TypeError);
});

test("Object.getOwnPropertyDescriptor throws for undefined", () => {
  expect(() => Object.getOwnPropertyDescriptor(undefined, "foo")).toThrow(TypeError);
});

// Keeps the recommended-profile JS suite exercising a proxy trap that collects
// and overwrites the proxy's old nursery slot with a fresh string. Each 32-unit
// (64-byte) block forges a 64-bit little-endian packed TObj inside TStr.Chars:
// unit 2 (byte 4) = 6 (TCellHeader.Kind = ckObject), units 20..23 (bytes 40..47)
// = 0xFFFB000000000001 (pointer-tagged TObj.Aux1 pointing at address 1), and
// unit 29 (byte 58) = 22 (TObj.OKind = okArgumentsOrd). This assumes today's
// 64-bit TObj/TStr layouts, kind numbers, NaN-box pointer tag, and bump nursery
// allocation: on a 64-bit build with the defect, dereferencing the forged Aux1
// ends the runner with an access violation instead of failing an assertion.
// On a 32-bit target (or after a layout change) this test still passes on a
// correct build; scripts/engine/proxy-get-own-property-collection-test.pas and
// scripts/engine/regress/array-define-length-value-moves.js guard the same fix
// with a real mapped arguments object and no forged layout.
test("Object.getOwnPropertyDescriptor on a proxy survives a collection in the trap", () => {
  let pattern = "";
  for (const w of Array.from({ length: 32 }, (_, k) => k)) {
    if (w === 2) pattern += "\u0006";
    else if (w === 20) pattern += "\u0001";
    else if (w === 23) pattern += "\ufffb";
    else if (w === 29) pattern += "\u0016";
    else pattern += "\u0000";
  }
  const template = pattern + pattern + pattern + pattern;
  const target = { 0: "ok" };
  let keep = "";
  let sink = null;
  const handler = {
    getOwnPropertyDescriptor() {
      Goccia.gc();
      keep = template + "\u0000";
      return { value: "ok", writable: true, enumerable: true, configurable: true };
    },
  };
  for (const pad of Array.from({ length: 10 }, (_, k) => k)) {
    Goccia.gc();
    sink = pad === 0 ? null : "a".repeat(pad * 4) + "b";
    const proxy = new Proxy(target, handler);
    const desc = Object.getOwnPropertyDescriptor(proxy, "0");
    expect(desc.value).toBe("ok");
  }
  if (sink === keep) throw new Error("unreachable");
});
