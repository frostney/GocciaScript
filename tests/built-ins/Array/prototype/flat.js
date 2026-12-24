/*---
description: Array.prototype.flat
features: [Array.prototype.flat]
---*/

test("Array.prototype.flat", () => {
  const arr = [1, 2, [3, 4]];
  expect(arr.flat()).toEqual([1, 2, 3, 4]);
});

test("Array.prototype.flat with depth", () => {
  const arr = [1, 2, [3, [4, 5]]];
  expect(arr.flat(2)).toEqual([1, 2, 3, 4, 5]);
});

test("Array.prototype.flat with depth 0", () => {
  const arr = [1, 2, [3, [4, 5]]];
  expect(arr.flat(0)).toEqual([1, 2, [3, [4, 5]]]);
});

test("Array.prototype.flat on sparse arrays", () => {
  const arr = [1, 2, , 4, 5];
  expect(arr.flat()).toEqual([1, 2, 4, 5]);

  const arr2 = [1, , 3, ["a", , "c"]];
  expect(arr2.flat()).toEqual([1, 3, "a", "c"]);
});

test("flat with default depth of 1", () => {
  const arr = [1, [2, [3]]];
  expect(arr.flat()).toEqual([1, 2, [3]]);
});

test("flat with Infinity depth", () => {
  const arr = [1, [2, [3, [4, [5]]]]];
  expect(arr.flat(Infinity)).toEqual([1, 2, 3, 4, 5]);
});

test('flat with negative Infinity depth returns a cloned array', () => {
  const arr = [1, [2, [3, [4, [5]]]]];
  const result = arr.flat(-Infinity);
  expect(result).not.toBe(arr);
  expect(result).toEqual([1, [2, [3, [4, [5]]]]]);
});

test("flat returns a new array", () => {
  const arr = [1, 2, 3];
  const result = arr.flat();
  expect(result).not.toBe(arr);
  expect(result).toEqual([1, 2, 3]);
});

test("flat on empty array", () => {
  expect([].flat()).toEqual([]);
});

test("flat on already flat array", () => {
  expect([1, 2, 3].flat()).toEqual([1, 2, 3]);
});

test("generic receiver flattens array-like with array elements", () => {
  const obj = { 0: [1, 2], 1: [3], length: 2 };
  const result = Array.prototype.flat.call(obj);
  expect(result).toEqual([1, 2, 3]);
});

test("reads length, indices, and holes in spec order through nested Proxies", () => {
  const log = [];
  const track = (name, target) => new Proxy(target, {
    get(t, key, receiver) {
      log.push(`${name}:get:${String(key)}`);
      return Reflect.get(t, key, receiver);
    },
    has(t, key) {
      log.push(`${name}:has:${String(key)}`);
      return Reflect.has(t, key);
    },
  });

  const inner = track("inner", ["a", , "c"]);
  const outer = track("outer", [1, , inner, 2]);
  expect(Array.prototype.flat.call(outer, 2)).toEqual([1, "a", "c", 2]);
  expect(log).toEqual([
    "outer:get:length",
    "outer:get:constructor",
    "outer:has:0",
    "outer:get:0",
    "outer:has:1",
    "outer:has:2",
    "outer:get:2",
    "inner:get:length",
    "inner:has:0",
    "inner:get:0",
    "inner:has:1",
    "inner:has:2",
    "inner:get:2",
    "outer:has:3",
    "outer:get:3",
  ]);
});

test("flattens nested arrays whose depth fits on the native stack", () => {
  const nested = Array(500).fill(0).reduce((c) => [c], 42);
  expect(nested.flat(Infinity)).toEqual([42]);
});

test("keeps values rooted when Proxy traps allocate and throw mid-recursion", () => {
  const churn = () => {
    let total = 0;
    for (const i of [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]) {
      const scratch = { a: i * 3.5, b: [i, i + 1], c: "x" + i };
      total += scratch.a + scratch.b[0];
    }
    return total;
  };
  let seen = 0;
  const makeThrowing = (depth) => {
    const inner = depth === 0 ? ["leaf"] : [makeThrowing(depth - 1)];
    return new Proxy(inner, {
      get(target, key, receiver) {
        churn();
        if (depth === 0 && key === "0") {
          seen += 1;
          throw new Error("stop-flat");
        }
        return Reflect.get(target, key, receiver);
      },
    });
  };
  expect(() => makeThrowing(20).flat(Infinity)).toThrow("stop-flat");
  expect(seen).toBe(1);
  expect([[1, [2]], [3]].flat(Infinity)).toEqual([1, 2, 3]);
});

test("cyclic array with Infinity depth throws catchable RangeError and engine recovers", () => {
  const cyclic = [];
  cyclic.push(cyclic);
  let caught = null;
  try {
    cyclic.flat(Infinity);
  } catch (e) {
    caught = e;
  }
  expect(caught instanceof RangeError).toBe(true);
  expect(caught.message).toBe("Maximum call stack size exceeded");

  // Engine stays healthy: a second flat, a collection, and a large allocation all succeed.
  expect([1, [2, [3, [4]]]].flat(Infinity)).toEqual([1, 2, 3, 4]);
  if (typeof Goccia !== "undefined" && typeof Goccia.gc === "function") {
    Goccia.gc();
  }
  const bigLen = (typeof Goccia !== "undefined" && Goccia.build.gcStress) ? 1000 : 10000;
  const big = Array.from({ length: bigLen }, (_, i) => i);
  expect(big.length).toBe(bigLen);
  expect(big[bigLen - 1]).toBe(bigLen - 1);
});

const is64Bit = typeof Goccia !== "undefined" &&
  ["x86_64", "aarch64", "powerpc64"].includes(Goccia.build.arch);
const deepNestRuns = is64Bit && !(typeof Goccia !== "undefined" && Goccia.build.gcStress);

test.runIf(deepNestRuns)("deeply nested array exceeding the native stack throws catchable RangeError and recovers", () => {
  // Exceeds the 64 MiB worker thread stack (issue #2788).
  const deep = Array(600000).fill(0).reduce((c) => [c], 0);
  let caught = null;
  try {
    deep.flat(Infinity);
  } catch (e) {
    caught = e;
  }
  expect(caught instanceof RangeError).toBe(true);
  expect(caught.message).toBe("Maximum call stack size exceeded");

  expect([1, [2, [3]]].flat(Infinity)).toEqual([1, 2, 3]);
  if (typeof Goccia !== "undefined" && typeof Goccia.gc === "function") {
    Goccia.gc();
  }
  const bigLen = (typeof Goccia !== "undefined" && Goccia.build.gcStress) ? 1000 : 10000;
  const big = Array.from({ length: bigLen }, (_, i) => i);
  expect(big.length).toBe(bigLen);
  expect(big[bigLen - 1]).toBe(bigLen - 1);
});
