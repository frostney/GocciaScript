/*---
description: Set.prototype.delete removes a value from the Set
features: [Set.prototype.delete]
---*/

test("delete returns true when value existed", () => {
  const set = new Set([1, 2, 3]);
  expect(set.delete(2)).toBe(true);
  expect(set.size).toBe(2);
  expect(set.has(2)).toBe(false);
});

test("delete returns false when value did not exist", () => {
  const set = new Set([1, 2, 3]);
  expect(set.delete(4)).toBe(false);
  expect(set.size).toBe(3);
});

test("delete with NaN", () => {
  const set = new Set([NaN, 1, 2]);
  expect(set.delete(NaN)).toBe(true);
  expect(set.size).toBe(2);
  expect(set.has(NaN)).toBe(false);
});

test("delete does not affect other values", () => {
  const set = new Set([1, 2, 3, 4, 5]);
  set.delete(3);
  expect(set.has(1)).toBe(true);
  expect(set.has(2)).toBe(true);
  expect(set.has(3)).toBe(false);
  expect(set.has(4)).toBe(true);
  expect(set.has(5)).toBe(true);
});

test("delete on empty Set", () => {
  const set = new Set();
  expect(set.delete(1)).toBe(false);
});

test("throws TypeError when called on non-Set", () => {
  const del = Set.prototype.delete;
  expect(() => del.call(Set.prototype, 1)).toThrow(TypeError);
  expect(() => del.call({}, 1)).toThrow(TypeError);
  expect(() => del.call(new Map(), 1)).toThrow(TypeError);
});

test("a for...of left with break does not hold the deleted values, and an iterator left part-way goes on where it was", () => {
  const range = (from, to) => Array.from({ length: to - from }, (_, k) => from + k);
  const set = new Set([-2, -1]);
  const held = set.entries();
  expect(held.next().value).toEqual([-2, -2]);
  // a cache evicting its oldest value: each for...of is left part-way, and the list compacts under all of them
  for (const i of range(0, 5000)) {
    set.add(i);
    if (set.size > 100) {
      for (const first of set) {
        set.delete(first);
        break;
      }
    }
  }
  expect(set.size).toBe(100);
  expect([...held]).toEqual(range(4900, 5000).map((v) => [v, v]));
  expect([...set]).toEqual(range(4900, 5000));
});

test("an iterator keeps its place while the list grows and compacts", () => {
  const range = (from, to) => Array.from({ length: to - from }, (_, k) => from + k);
  const set = new Set(["a", "b", "c"]);
  const it = set.values();
  expect(it.next().value).toBe("a");
  for (const i of range(0, 1000)) set.add(i);
  expect(it.next().value).toBe("b");
  set.delete("c");
  for (const i of range(0, 990)) set.delete(i);
  set.add("late");
  expect([...it]).toEqual([...range(990, 1000), "late"]);
});
