/*---
description: A non-null assertion in the callee of new leaves the type arguments to new, also where a scan reads ahead
features: [types-as-comments, new-expression]
---*/

test("type arguments after an asserted callee belong to new", () => {
  class Box<T> {
    value: T | undefined;
    constructor(value?: T) { this.value = value; }
    valueOf(): number { return 6; }
  }
  const ns: { Box: typeof Box } | null = { Box };

  expect(new ns!.Box<number>(4).value).toBe(4);
  expect(new ns!.Box!<number>(5).value).toBe(5);
  expect(new (ns!)!.Box<number>(6).value).toBe(6);
  expect(new ns!.Box<number> / 2).toBe(3);
  expect(new ns!["Box"]!<number> / 2).toBe(3);
});

test("a parameter default reads them ahead", () => {
  class Box<T> {
    value: T | undefined;
    constructor(value?: T) { this.value = value; }
    valueOf(): number { return 6; }
  }
  const ns: { Box: typeof Box } | null = { Box };

  // prettier-ignore
  const read = (a = new ns!.Box<number> / 2, b = new ns!.Box<string>("b").value, c = new ns!.Box!<number> / 3) => [a, b, c];
  expect(read()).toEqual([3, "b", 2]);
});
