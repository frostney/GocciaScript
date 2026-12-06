/*---
description: Spread syntax edge cases, property ordering, and error conditions
features: [object-spread, array-spread, spread-overrides]
---*/

test("object spread with property ordering", () => {
  const obj1 = { a: 1, b: 2 };
  const obj2 = { c: 3, d: 4 };

  const combined = { ...obj1, ...obj2, b: 5, e: 6 };
  expect(combined).toEqual({ a: 1, b: 5, c: 3, d: 4, e: 6 });

  // Property order should be preserved
  const keys = Object.keys(combined);
  expect(keys).toEqual(["a", "b", "c", "d", "e"]);
});

test("object spread with property overrides", () => {
  const base = { name: "John", age: 30, active: true };

  // Later properties override earlier ones
  const updated = {
    ...base,
    age: 31,
    active: false,
    email: "john@example.com",
  };
  expect(updated).toEqual({
    name: "John",
    age: 31,
    active: false,
    email: "john@example.com",
  });

  // Multiple spreads with overrides
  const obj1 = { a: 1, b: 2 };
  const obj2 = { b: 3, c: 4 };
  const obj3 = { c: 5, d: 6 };

  const result = { ...obj1, ...obj2, ...obj3, a: 7 };
  expect(result).toEqual({ a: 7, b: 3, c: 5, d: 6 });
});

test("nested spread operations", () => {
  const level1 = { a: 1, b: 2 };
  const level2 = { ...level1, c: 3 };
  const level3 = { ...level2, d: 4 };

  expect(level3).toEqual({ a: 1, b: 2, c: 3, d: 4 });
});

// #1326: these names once matched the engine's private storage keys.
test("object spread copies names that look like private storage keys", () => {
  const source = { "#slot:a": 1, "#brand:b": 2 };
  const copy = { ...source };
  expect(Object.keys(copy)).toEqual(["#slot:a", "#brand:b"]);
  expect(copy["#slot:a"]).toBe(1);
});

test("object spread after async shorthand property", () => {
  const async = 2;
  const o = { a: 1 };
  const result = ({ async, ...o });
  expect(result).toEqual({ async: 2, a: 1 });
  expect(Object.keys(result)).toEqual(["async", "a"]);
});

test("object spread after async data property", () => {
  const o = { a: 1 };
  const result = ({ async: 1, ...o });
  expect(result).toEqual({ async: 1, a: 1 });
  expect(Object.keys(result)).toEqual(["async", "a"]);
});

test("object spread after method named async", () => {
  const o = { a: 1 };
  const result = ({ async() { return 3; }, ...o });
  expect(result.async()).toBe(3);
  expect(result.a).toBe(1);
});

test("object spread after async generator method", async () => {
  const o = { a: 1 };
  const result = ({ async *g() { yield 4; }, ...o });
  const step = await result.g().next();
  expect(step).toEqual({ value: 4, done: false });
  expect(result.a).toBe(1);
});

test("object spread after generator method", () => {
  const o = { a: 1 };
  const result = ({ *g() { yield 5; }, ...o });
  expect(result.g().next()).toEqual({ value: 5, done: false });
  expect(result.a).toBe(1);
});

test("async method with computed property name", async () => {
  const k = "run";
  const result = ({ async [k]() { return 6; } });
  expect(await result.run()).toBe(6);
});

test("generator method with computed property name", () => {
  const k = "gen";
  const result = ({ *[k]() { yield 7; } });
  expect(result.gen().next()).toEqual({ value: 7, done: false });
});

test("async generator method with computed property name", async () => {
  const k = "agen";
  const result = ({ async *[k]() { yield 8; } });
  const step = await result.agen().next();
  expect(step).toEqual({ value: 8, done: false });
});
