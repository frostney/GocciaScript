/*---
description: >
  Deleting a property costs memory in proportion to what it removes. Shapes
  live outside the heap and count against the memory limit, and a delete that
  made a shape for every key after the deleted one, kept for as long as the
  object's prototype lives, had the cache and Object.prototype passes below
  refused under a 32 MiB limit.
features: [Goccia.gc]
---*/

const names = (prefix, n) => Array.from({ length: n }, (_, i) => `${prefix}${i}`);

describe("deletes under the memory limit", () => {
  test("deleting every property of a wide object, pass after pass", () => {
    const keys = names("wide", 1400);
    const o = {};
    for (const _ of Array.from({ length: 5 })) {
      for (const k of keys) o[k] = 1;
      for (const k of keys) delete o[k];
    }
    expect(Object.keys(o)).toEqual([]);
  });

  test("deleting every property of a wide object in reverse order", () => {
    const keys = names("rev", 1400);
    const o = {};
    for (const k of keys) o[k] = 1;
    for (const k of keys.toReversed()) delete o[k];
    expect(Object.keys(o)).toEqual([]);
  });

  test("a small object used as a cache: add a fresh key, delete the oldest", () => {
    const o = {};
    const order = [];
    for (const i of Array.from({ length: 40000 }, (_, j) => j)) {
      const k = `cache${i}`;
      o[k] = i;
      order.push(k);
      if (order.length > 48) delete o[order.shift()];
    }
    expect(Object.keys(o)).toEqual(order);
    expect(o[order[0]]).toBe(40000 - 48);
  });

  test("an object of eight keys used as a cache: add a fresh key, delete the oldest", () => {
    const o = {};
    const order = [];
    for (const i of Array.from({ length: 200000 }, (_, j) => j)) {
      const k = `small${i}`;
      o[k] = i;
      order.push(k);
      if (order.length > 8) delete o[order.shift()];
    }
    expect(Object.keys(o)).toEqual(order);
  });

  test("trapping and removing names on Object.prototype", () => {
    const keys = names("trap", 1400);
    for (const _ of Array.from({ length: 5 })) {
      for (const k of keys) Object.defineProperty(Object.prototype, k, { get() { return 1; }, configurable: true });
      for (const k of keys) delete Object.prototype[k];
    }
    expect(keys.some((k) => k in {})).toBe(false);
  });
});
