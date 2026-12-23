/*---
description: Division after a type that ends in type arguments is division, next to an element
features: [jsx, types-as-comments]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

test("division after an as assertion in a child container", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as Array<number>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after an as assertion in an attribute", () => {
  const n = 10;
  // prettier-ignore
  const el = <p v={n as Array<number>/5} id="next" />;
  expect(el.props).toEqual({ v: 2, id: "next" });
});

test("division after a satisfies assertion before an element on the same line", () => {
  const n = 10;
  // prettier-ignore
  const q = n satisfies Array<number> / 5, el = <p>{q}</p>;
  expect(el.children).toEqual([2]);
});

test("division after nested type arguments that close with >>", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as Array<Array<number>>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after three lists that close with >>>", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as Array<Array<Array<number>>>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after a union that ends in a list", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as string | Map<"a>", { b: Array<number> }>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after a function type's return type", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as (a: number) => Array<number>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after a conditional type", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as string extends "?" ? number : Array</* > */ string>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after the second of two assertions", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as Array<number> as Set<number>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division on the line after an assertion", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as Array<number>
    / 5}</p>;
  expect(el.children).toEqual([2]);
});

test("a regular expression after a comparison stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a > /<b>/.exec("x")}{a as number > /<b>/.exec("x")}{(a as number) < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([true, true, false]);
});

test("a name spelled as leaves a regular expression after its comparison", () => {
  const as = 1;
  const b = 0;
  const o = { as };
  // prettier-ignore
  const el = <p>{as < b > /<b>/.exec("x")}{o.as < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false, false]);
});

test("a comparison after a type that takes no arguments keeps its regular expression", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a as number < b > /<b>/.exec("x")}{a as 1 < b > /<b>/.exec("x")}{a as const < b > /<b>/.exec("x")}{a as Set<number> < b > /<b>/.exec("x")}{a as number[] < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false, false, false, false, false]);
});

test("division after an import type's arguments", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as import("m").Box<number>/5}{n as import("m")<number>/5}</p>;
  expect(el.children).toEqual([2, 2]);
});

test("a shift after a typeof query is not a list", () => {
  const n = 1;
  // prettier-ignore
  const el = <p>{n as typeof n << 2 > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([true]);
});
