/*---
description: Array.prototype.keys returns an iterator over array indices
features: [Array.prototype.keys, Iterator]
---*/

test("returns an iterator over array indices", () => {
  const arr = ["a", "b", "c"];
  const iter = arr.keys();
  expect(iter.next().value).toBe(0);
  expect(iter.next().value).toBe(1);
  expect(iter.next().value).toBe(2);
  expect(iter.next().done).toBe(true);
});

test("works with spread operator", () => {
  expect([...["a", "b", "c"].keys()]).toEqual([0, 1, 2]);
});

test("empty array keys", () => {
  expect([...[].keys()]).toEqual([]);
});

test("generic receiver iterates array-like indices", () => {
  const obj = { 0: 'a', 1: 'b', length: 2 };
  const iter = Array.prototype.keys.call(obj);
  expect(iter.next().value).toBe(0);
  expect(iter.next().value).toBe(1);
  expect(iter.next().done).toBe(true);
});

test("a step taken inside the length getter does not move the step that read the length", () => {
  const log = [];
  let stepped = false;
  const it = Array.prototype.keys.call({
    get length() {
      if (!stepped) {
        stepped = true;
        log.push(["inside the getter", it.next().value]);
      }
      return 2;
    },
  });
  log.push(["first step", it.next().value]);
  log.push(["second step", it.next().value]);
  expect(log).toEqual([
    ["inside the getter", 0],
    ["first step", 0],
    ["second step", 1],
  ]);
  expect(it.next().done).toBe(true);
});
