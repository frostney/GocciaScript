/*---
description: Type arguments after a non-null assertion in the callee of new work in TSX alongside JSX elements
features: [jsx, types-as-comments, new-expression]
---*/

const createElement = (tag: unknown, props: unknown, ...children: unknown[]) => ({
  tag,
  props,
  children,
});

test("type arguments after an asserted callee open no element", () => {
  class Box<T> {
    value: T | undefined;
    constructor(value?: T) { this.value = value; }
    valueOf(): number { return 6; }
  }
  const ns: { Box: typeof Box } | null = { Box };

  // prettier-ignore
  const el = <p v={new ns!.Box!<number> / 2}>{new ns!.Box<string>("t").value}{new ns!["Box"]!<number> / 3}</p>;
  expect(el.props).toEqual({ v: 3 });
  expect(el.children).toEqual(["t", 2]);

  const read = (a = new ns!.Box<number> / 2, b = <b>{new Box!<number>(1).value}</b>) => [a, b.children];
  expect(read()).toEqual([3, [1]]);
});
