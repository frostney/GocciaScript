/*---
description: new with an element constructs the element's value, not the JSX factory
features: [jsx]
---*/

class Point {
  static Inner = class Inner {};
  constructor(x) {
    this.x = x;
  }
}
const createElement = (tag) => tag;
const Fragment = Point;

test("new with an element and arguments", () => {
  // prettier-ignore
  const point = new <Point />(1);
  expect(point instanceof Point).toBe(true);
  expect(point.x).toBe(1);
});

test("new with an element and no arguments", () => {
  // prettier-ignore
  const point = new <Point />;
  expect(point instanceof Point).toBe(true);
});

test("new with an element that has attributes and children", () => {
  // prettier-ignore
  const point = new <Point a={1}>text <b /></Point>(2);
  expect(point.x).toBe(2);
});

test("new with a fragment", () => {
  // prettier-ignore
  const point = new <>text</>(3);
  expect(point.x).toBe(3);
});

test("new with a member of an element's value", () => {
  // prettier-ignore
  const inner = new <Point />.Inner();
  expect(inner instanceof Point.Inner).toBe(true);
});

test("new with an element on the next line", () => {
  // prettier-ignore
  const point = new
    <Point />(4);
  expect(point.x).toBe(4);
});

test("new with an element after a block comment", () => {
  // prettier-ignore
  const point = new /* c */ <Point />(7);
  expect(point.x).toBe(7);
});

test("new with an element after a line comment", () => {
  // prettier-ignore
  const point = new // c
    <Point />(8);
  expect(point.x).toBe(8);
});

test("new with an element inside an element's attribute and child", () => {
  const seen = [];
  const createElement = (tag, props, child) => {
    if (props) seen.push(props.p.x, child.x);
    return tag;
  };
  // prettier-ignore
  const el = <Point p={new <Point />(5)}>{new <Point />(6)}</Point>;
  expect(el).toBe(Point);
  expect(seen).toEqual([5, 6]);
});
