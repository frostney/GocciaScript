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

test("reads length, indices and holes of nested Proxies in the standard's order", () => {
  const log = [];
  const track = (name, target) => new Proxy(target, {
    get(object, key, receiver) {
      log.push(`${name}:get:${String(key)}`);
      return Reflect.get(object, key, receiver);
    },
    has(object, key) {
      log.push(`${name}:has:${String(key)}`);
      return Reflect.has(object, key);
    },
  });

  const outer = track("outer", [1, , track("inner", ["a", , "c"]), 2]);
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

const gcStress = typeof Goccia !== "undefined" && Goccia.build.gcStress;
const nest = (depth, value) => Array(depth).fill(0).reduce((inner) => [inner], value);

test("flattens an array nested 500 deep", () => {
  expect(nest(500, 42).flat(Infinity)).toEqual([42]);
});

test("an error from a nested array's getter leaves flat usable", () => {
  const churn = () => Array.from({ length: 10 }, (_, i) => ({ a: i * 1.5, b: [i], c: `k${i}` })).length;
  const throwing = (depth) => new Proxy(depth === 0 ? ["leaf"] : [throwing(depth - 1)], {
    get(target, key, receiver) {
      churn();
      if (depth === 0 && key === "0") throw new Error("stop-flat");
      return Reflect.get(target, key, receiver);
    },
  });
  expect(() => throwing(20).flat(Infinity)).toThrow(new Error("stop-flat"));
  expect([[1, [2]], [3]].flat(Infinity)).toEqual([1, 2, 3]);
});

// A 32-bit process has no memory to spare for hundreds of thousands of nested arrays, and GC stress no time.
const is64Bit = typeof Goccia !== "undefined" &&
  ["x86_64", "aarch64", "powerpc64"].includes(Goccia.build.arch);

// The guard sees 8 MiB of a file thread's 64 MiB on Linux and 16 MiB on Windows (#3461).
test.runIf(is64Bit && !gcStress)("flat flattens an array nested 50,000 deep", () => {
  expect(nest(50000, 7).flat(Infinity)).toEqual([7]);
});

describe("an array nested deeper than the native stack", () => {
  const cyclic = [];
  cyclic.push(cyclic);

  test("flat of an array that contains itself throws RangeError", () => {
    expect(() => cyclic.flat(Infinity)).toThrow(new RangeError("Maximum call stack size exceeded"));
  });

  // 1,200,000 levels end a 64 MiB stack.
  test.runIf(is64Bit && !gcStress)("flat of an array nested 1,200,000 deep throws RangeError", () => {
    expect(() => nest(1200000, 0).flat(Infinity)).toThrow(RangeError);
  });

  test("flat and the collector still work after the RangeError", () => {
    expect(() => cyclic.flat(Infinity)).toThrow(RangeError);
    if (typeof Goccia !== "undefined") Goccia.gc();
    expect([1, [2, [3, [4]]]].flat(Infinity)).toEqual([1, 2, 3, 4]);
  });
});
