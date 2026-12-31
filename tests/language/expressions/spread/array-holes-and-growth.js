/*---
description: A spread copies every element of an array of any length, holes read through the prototype chain
features: [spread]
---*/

const range = (n) => Array.from({ length: n }, (_, i) => i);

test.each([0, 1, 4, 5, 8, 9, 1023, 1024, 1025, 2048, 5000])("a spread of %d elements", (n) => {
  const a = range(n);
  const b = [...a];
  expect(b.length).toBe(n);
  expect(b).toEqual(a);
  expect([...a, "x", ...a]).toEqual(a.concat(["x"], a));
  b.push("after");
  expect(b[n]).toBe("after");
  expect(a.length).toBe(n);
});

test("spreads and elements mix in one literal", () => {
  const a = [1, 2, 3];
  const e = [];
  expect([0, ...a, ...e, ...a, 4, ...[5], ...e]).toEqual([0, 1, 2, 3, 1, 2, 3, 4, 5]);
});

test("a hole becomes an own undefined element", () => {
  const holes = [, 1, , 2, ,];
  const copy = [...holes];
  expect(copy.length).toBe(5);
  expect(Object.keys(copy)).toEqual(["0", "1", "2", "3", "4"]);
  expect(copy).toEqual([undefined, 1, undefined, 2, undefined]);
  const long = new Array(3000);
  long[1500] = "middle";
  const all = [...long];
  expect(all.length).toBe(3000);
  expect(1499 in all).toBe(true);
  expect(all[1500]).toBe("middle");
});

test("a hole reads a value the prototype gives", () => {
  Object.defineProperty(Array.prototype, 1, { get() { return "inherited"; }, configurable: true });
  try {
    expect([...[0, , 2]]).toEqual([0, "inherited", 2]);
  } finally {
    delete Array.prototype[1];
  }
});

test("a getter read for a hole can shorten or lengthen the array being spread", () => {
  const during = (change) => {
    const a = [0, 1, , 3, 4];
    Object.defineProperty(Array.prototype, 2, {
      get() { change(a); return "hole"; },
      configurable: true,
    });
    try {
      return [...a];
    } finally {
      delete Array.prototype[2];
    }
  };
  expect(during((a) => { a.length = 3; })).toEqual([0, 1, "hole"]);
  expect(during((a) => { a.push(...range(2000)); })).toEqual([0, 1, "hole", 3, 4, ...range(2000)]);
  expect(during((a) => { a[4] = "changed"; })).toEqual([0, 1, "hole", 3, "changed"]);
  // an index so far past the end leaves the array sparse: its values past the elements are read too
  expect(during((a) => { a[5000000] = "far"; a.length = 7; }))
    .toEqual([0, 1, "hole", 3, 4, undefined, undefined]);
  expect(during((a) => { a[5000000] = "far"; a.length = 6; a[5] = "near"; }))
    .toEqual([0, 1, "hole", 3, 4, "near"]);
  expect(() => during(() => { throw new RangeError("from the getter"); })).toThrow(RangeError);
});

test("the copied values survive collections of the literal", () => {
  const kept = [];
  const parts = range(1200).map((i) => ({ i }));
  for (const round of range(6)) {
    kept.push([...parts, { round }, ...parts.map((p) => ({ i: p.i + round }))]);
    Goccia.gc();
  }
  kept.forEach((k, round) => {
    expect(k.length).toBe(2401);
    expect(k[1200].round).toBe(round);
    expect(k[1199]).toBe(parts[1199]);
    expect(k[2400].i).toBe(1199 + round);
  });
});
