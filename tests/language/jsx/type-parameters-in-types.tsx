/*---
description: Type parameters of a function or constructor type are not read as an element
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

test("after an assertion's new", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as new <T extends string>(x: T) => Array<T>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("after an annotation's new", () => {
  const make: new <T extends string>(x: T) => object = Object;
  const el = <p>{typeof make}</p>;
  expect(el.children).toEqual(["function"]);
});

test("in an asserted object type", () => {
  const n = 10;
  const el = <p>{n as { m: <T>(x: T) => T }}</p>;
  expect(el.children).toEqual([10]);
});

test("in the type arguments of a new that is spread", () => {
  const el = <p>{[...new Set<new <T extends string>(x: T) => T>([1, 2])]}</p>;
  expect(el.children).toEqual([[1, 2]]);
});

describe("an element stays one after", () => {
  test("the word new in an element's text", () => {
    // prettier-ignore
    const el = <p>something new <b>x</b></p>;
    expect(el.children).toEqual(["something new ", <b>x</b>]);
  });

  test("the word new in a comment", () => {
    // prettier-ignore
    const el = <p>{/* new */ <b>x</b>}</p>;
    expect(el.children).toEqual([<b>x</b>]);
  });

  test("the word new in a template", () => {
    // prettier-ignore
    const el = <p>{`new ${(<b>x</b>).tag}`}</p>;
    expect(el.children).toEqual(["new b"]);
  });

  test("the word new in a string", () => {
    // prettier-ignore
    const el = <p>{["new", <b>x</b>]}</p>;
    expect(el.children).toEqual([["new", <b>x</b>]]);
  });

  test("a member named new", () => {
    const o = { new: true };
    // prettier-ignore
    const el = <p>{o.new
      ? <b>y</b> : null}</p>;
    expect(el.children).toEqual([<b>y</b>]);
  });
});
