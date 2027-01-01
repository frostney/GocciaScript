/*---
description: Object.defineProperty and its relatives grow an array at and past its next index
features: [Object.defineProperty, Reflect.defineProperty]
---*/

const range = (n) => Array.from({ length: n }, (_, i) => i);
const data = (value) => ({ value, writable: true, enumerable: true, configurable: true });
const ways = [
  ["Object.defineProperty", (a, i, d) => Object.defineProperty(a, i, d)],
  ["Object.defineProperties", (a, i, d) => Object.defineProperties(a, { [i]: d })],
  ["Reflect.defineProperty", (a, i, d) => { expect(Reflect.defineProperty(a, i, d)).toBe(true); }],
];

describe.each(ways)("%s", (_, define) => {
  test("each next index of an array", () => {
    const a = [];
    range(300).forEach((i) => define(a, i, data({ i })));
    expect(a.length).toBe(300);
    expect(a.map((o) => o.i)).toEqual(range(300));
  });

  test("an index past the end leaves holes before it", () => {
    const a = [1, 2];
    define(a, 40, data("far"));
    expect(a.length).toBe(41);
    expect(a[40]).toBe("far");
    expect(2 in a).toBe(false);
    expect(39 in a).toBe(false);
    a.push("next");
    expect(a[41]).toBe("next");
  });

  test("an accessor or a read-only element at the next index, where the elements are full", () => {
    const full = () => [1, 2, 3, 4, 5, 6, 7, 8];
    const got = full();
    define(got, 8, { get: () => "from the getter", enumerable: true, configurable: true });
    expect(got.length).toBe(9);
    expect(got[8]).toBe("from the getter");
    expect(got.slice(0, 8)).toEqual(full());
    const fixed = full();
    define(fixed, 8, { value: "fixed" });
    expect(fixed.length).toBe(9);
    expect(Object.getOwnPropertyDescriptor(fixed, 8))
      .toEqual({ value: "fixed", writable: false, enumerable: false, configurable: false });
    expect(() => { fixed[8] = 0; }).toThrow(TypeError);
    fixed.push(10);
    expect(fixed[9]).toBe(10);
  });

  test("a subclassed array grows the same way", () => {
    class List extends Array {}
    const a = new List();
    range(50).forEach((i) => define(a, i, data(i)));
    expect(a.length).toBe(50);
    expect(a instanceof List).toBe(true);
    expect([...a]).toEqual(range(50));
  });

  test("the defined values survive collections", () => {
    const a = [];
    range(400).forEach((i) => {
      define(a, i, data({ i }));
      if (i % 80 === 0) Goccia.gc();
    });
    Goccia.gc();
    expect(a.map((o) => o.i)).toEqual(range(400));
  });
});

test("a sealed, frozen or non-extensible array refuses a new index and keeps its elements", () => {
  for (const close of [Object.seal, Object.freeze, Object.preventExtensions]) {
    const a = close(range(8));
    expect(() => Object.defineProperty(a, 8, data(1))).toThrow(TypeError);
    expect(() => Object.defineProperties(a, { 20: data(1) })).toThrow(TypeError);
    expect(Reflect.defineProperty(a, 8, data(1))).toBe(false);
    expect(a.length).toBe(8);
    expect(8 in a).toBe(false);
    expect([...a]).toEqual(range(8));
  }
});

test("an array whose length is read-only refuses an index at or past it", () => {
  const a = range(8);
  Object.defineProperty(a, "length", { writable: false });
  expect(() => Object.defineProperty(a, 8, data(1))).toThrow(TypeError);
  expect(Reflect.defineProperty(a, 100, data(1))).toBe(false);
  expect(a.length).toBe(8);
  Object.defineProperty(a, 3, data("changed"));
  expect(a[3]).toBe("changed");
});
