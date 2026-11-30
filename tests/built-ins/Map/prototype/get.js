/*---
description: Map.prototype.get returns the value for a given key
features: [Map.prototype.get]
---*/

test("get returns value for existing key", () => {
  const map = new Map([["key", "value"]]);
  expect(map.get("key")).toBe("value");
});

test("get returns undefined for non-existing key", () => {
  const map = new Map([["key", "value"]]);
  expect(map.get("missing")).toBeUndefined();
});

test("get with numeric keys", () => {
  const map = new Map([[1, "one"], [2, "two"]]);
  expect(map.get(1)).toBe("one");
  expect(map.get(2)).toBe("two");
  expect(map.get("1")).toBeUndefined();
});

test("get with NaN key", () => {
  const map = new Map([[NaN, "nan-value"]]);
  expect(map.get(NaN)).toBe("nan-value");
});

test("get with null and undefined keys", () => {
  const map = new Map([[null, "null-val"], [undefined, "undef-val"]]);
  expect(map.get(null)).toBe("null-val");
  expect(map.get(undefined)).toBe("undef-val");
});

test("get with object key uses reference equality", () => {
  const key = { id: 1 };
  const map = new Map([[key, "found"]]);
  expect(map.get(key)).toBe("found");
  expect(map.get({ id: 1 })).toBeUndefined();
});

test("get on empty Map", () => {
  const map = new Map();
  expect(map.get("anything")).toBeUndefined();
});

test("get property descriptor on Map.prototype", () => {
  const desc = Object.getOwnPropertyDescriptor(Map.prototype, "get");
  expect(desc.writable).toBe(true);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(true);
});

test("throws TypeError when called on non-Map", () => {
  const get = Map.prototype.get;
  expect(() => get.call(Map.prototype, "key")).toThrow(TypeError);
  expect(() => get.call({}, "key")).toThrow(TypeError);
  expect(() => get.call(new Set(), "key")).toThrow(TypeError);
});

test("finds a BigInt key by its value", () => {
  const map = new Map();
  map.set(10n, "ten");
  map.set(2n ** 64n + 1n, "big");
  map.set(-(2n ** 64n) - 1n, "negative big");
  map.set(5n - 5n, "zero");
  expect(map.get(5n * 2n)).toBe("ten");
  expect(map.get(BigInt("18446744073709551617"))).toBe("big");
  expect(map.get(-(2n ** 64n + 1n))).toBe("negative big");
  expect(map.get(0n)).toBe("zero");
  expect(map.get(2n ** 64n - 1n)).toBe(undefined);
  expect(map.get(1n)).toBe(undefined);
  expect(map.get(10)).toBe(undefined);
});

test("keeps thousands of BigInt keys apart", () => {
  const map = new Map();
  for (const i of Array.from({ length: 5000 }, (_, i) => i)) map.set(BigInt(i) << 64n, i);
  expect(map.size).toBe(5000);
  expect(map.get(4999n << 64n)).toBe(4999);
  expect(map.get(4999n)).toBe(undefined);
  expect(map.delete(2500n << 64n)).toBe(true);
  expect(map.has(2500n << 64n)).toBe(false);
  expect(map.get(2501n << 64n)).toBe(2501);
});
