/*---
description: Set.prototype.has checks if a value exists in the Set
features: [Set.prototype.has]
---*/

test("has returns true for existing values", () => {
  const set = new Set([1, 2, 3]);
  expect(set.has(1)).toBe(true);
  expect(set.has(2)).toBe(true);
  expect(set.has(3)).toBe(true);
});

test("has returns false for non-existing values", () => {
  const set = new Set([1, 2, 3]);
  expect(set.has(4)).toBe(false);
  expect(set.has(0)).toBe(false);
  expect(set.has("1")).toBe(false);
});

test("has with NaN", () => {
  const set = new Set([NaN]);
  expect(set.has(NaN)).toBe(true);
});

test("has with null and undefined", () => {
  const set = new Set([null]);
  expect(set.has(null)).toBe(true);
  expect(set.has(undefined)).toBe(false);
});

test("has with object identity", () => {
  const obj = { key: "value" };
  const set = new Set([obj]);
  expect(set.has(obj)).toBe(true);
  expect(set.has({ key: "value" })).toBe(false);
});

test("has on empty Set", () => {
  const set = new Set();
  expect(set.has(1)).toBe(false);
  expect(set.has(undefined)).toBe(false);
});

test("has property descriptor on Set.prototype", () => {
  const desc = Object.getOwnPropertyDescriptor(Set.prototype, "has");
  expect(desc.writable).toBe(true);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(true);
});

test("throws TypeError when called on non-Set", () => {
  const has = Set.prototype.has;
  expect(() => has.call(Set.prototype, 1)).toThrow(TypeError);
  expect(() => has.call({}, 1)).toThrow(TypeError);
  expect(() => has.call(new Map(), 1)).toThrow(TypeError);
});

test("finds a BigInt by its value", () => {
  const set = new Set([3n, 2n ** 96n, -7n]);
  expect(set.has(1n + 2n)).toBe(true);
  expect(set.has(BigInt("79228162514264337593543950336"))).toBe(true);
  expect(set.has(-(3n + 4n))).toBe(true);
  expect(set.has(7n)).toBe(false);
  expect(set.has(3)).toBe(false);
});

test("keeps thousands of BigInts apart", () => {
  const set = new Set(Array.from({ length: 5000 }, (_, i) => BigInt(i) * 1000003n));
  expect(set.size).toBe(5000);
  expect(set.has(4999n * 1000003n)).toBe(true);
  expect(set.has(4999n * 1000003n + 1n)).toBe(false);
  set.add(0n);
  expect(set.size).toBe(5000);
});

test("keeps BigInts apart that differ by whole 32-bit limbs or by sign", () => {
  const powers = Array.from({ length: 512 }, (_, i) => 1n << BigInt(i));
  const set = new Set(powers);
  expect(set.size).toBe(512);
  expect(powers.every((k) => set.has(k))).toBe(true);
  expect(set.has(3n << 64n)).toBe(false);
  const signed = new Set([-2n, 3n, -4n, 5n]);
  expect(signed.size).toBe(4);
  expect(signed.has(2n)).toBe(false);
  expect(signed.has(-3n)).toBe(false);
});
