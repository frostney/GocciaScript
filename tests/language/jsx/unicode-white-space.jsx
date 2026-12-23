/*---
description: White space outside ASCII and line separators are read as white space around JSX
features: [jsx, dynamic-import]
---*/

// The white space this file is about is invisible: each test names the
// character that its source holds.
const createElement = (tag, props, ...children) => ({ tag, props, children });
const Fragment = Symbol("Fragment");

test("a no-break space before an element", () => {
  // prettier-ignore
  const list = [ <b />, <i />];
  expect(list.map((element) => element.tag)).toEqual(["b", "i"]);
});

test("a line separator before an element", () => {
  // prettier-ignore
  const list = [ <b />];
  expect(list[0].tag).toBe("b");
});

test("a zero width no-break space before an element", () => {
  // prettier-ignore
  const list = [﻿<b />];
  expect(list[0].tag).toBe("b");
});

test("a no-break space between return and an element", () => {
  // prettier-ignore
  const render = () => { return <b />; };
  expect(render().tag).toBe("b");
});

test("a no-break space before a regular expression that reads like a tag", () => {
  // prettier-ignore
  const pattern = /<b>/;
  expect(pattern.source).toBe("<b>");
});

test("a no-break space inside a tag", () => {
  // prettier-ignore
  const element = <b a="1" c = "2" />;
  expect(element.tag).toBe("b");
  expect(element.props).toEqual({ a: "1", c: "2" });
});

test("a no-break space around a container's comment", () => {
  // prettier-ignore
  const element = <b>x{ /* nothing */ }y</b>;
  expect(element.children).toEqual(["x", "y"]);
});

test("a no-break space inside JSX text is part of the text", () => {
  // prettier-ignore
  const element = <b> x </b>;
  expect(element.children).toEqual(["\u00a0x\u00a0"]);
});

test("a no-break space before a division", () => {
  const n = 12;
  // prettier-ignore
  const result = [n / 2, <b />, n / 3];
  expect(result[0]).toBe(6);
  expect(result[1].tag).toBe("b");
  expect(result[2]).toBe(4);
});

test("a no-break space between an operand and a comparison", () => {
  const n = 1;
  const b = 2;
  const c = 0;
  // prettier-ignore
  const result = n <b >c;
  expect(result).toBe(true);
});

test("a form feed before a division", () => {
  const n = 12;
  // prettier-ignore
  const result = [n/ 2, <b />, n / 3];
  expect(result[0]).toBe(6);
  expect(result[1].tag).toBe("b");
  expect(result[2]).toBe(4);
});

test("a vertical tab before a division", () => {
  const n = 12;
  // prettier-ignore
  const result = [n/ 2, <b />, n / 3];
  expect(result[0]).toBe(6);
  expect(result[1].tag).toBe("b");
  expect(result[2]).toBe(4);
});

test("a paragraph separator before an element", () => {
  // prettier-ignore
  const list = [ <b />];
  expect(list[0].tag).toBe("b");
});

test("a paragraph separator ends a line comment", () => {
  // prettier-ignore
  const element = // <i> <b />;
  expect(element.tag).toBe("b");
});

test("a line separator ends a line comment", () => {
  // prettier-ignore
  const element = // <i> <b />;
  expect(element.tag).toBe("b");
});

test("a line separator ends a line comment inside a tag", () => {
  // prettier-ignore
  const element = <b // a comment a="1" />;
  expect(element.props.a).toBe("1");
});

test("a no-break space between export default and an element", async () => {
  const { default: element } = await import("./helpers/default-element-after-no-break-space.jsx");
  expect(element).toBe("b");
});

test("letters outside ASCII are still part of a name", () => {
  const größe = 12;
  const π = 3;
  // prettier-ignore
  const result = [größe / 2, π / 3, <b />];
  expect(result.slice(0, 2)).toEqual([6, 1]);
});
