/*---
description: Comparisons in two attributes or children of an element stay apart
features: [jsx]
---*/

// `i < n` in one container and `i > (0)` in the next must not be read as one
// call with type arguments, as `i < n, i > (0)` is.
const createElement = (tag, props, ...children) => ({ tag, props, children });
const Fragment = Symbol("fragment");
const i = 2;
const n = 3;

test("comparisons in two attributes", () => {
  // prettier-ignore
  const row = <li first={i < n} last={i > (n - 2)} />;
  expect(row.props).toEqual({ first: true, last: true });
});

test("comparisons in two children", () => {
  // prettier-ignore
  expect((<b>{i < n}{i > (n)}</b>).children).toEqual([true, false]);
  // prettier-ignore
  expect((<>{i < n}{i > (n)}</>).children).toEqual([true, false]);
});

test("a function before the first comparison is not called", () => {
  const called = [];
  const f = (value) => called.push(value);
  // prettier-ignore
  expect((<b>{f < n}{i > (1)}</b>).children).toEqual([false, true]);
  expect(called).toEqual([]);
});

test("comparisons with a child, an attribute or text between them", () => {
  // prettier-ignore
  const row = <b a={i < n} title="t" c={"c"} last={i > (1)}>{i < n}<i>{i > (1)}</i>{n}{i > (1)} text {i > (3)}</b>;
  expect(row.props).toEqual({ a: true, title: "t", c: "c", last: true });
  expect(row.children).toEqual([
    true,
    { tag: "i", props: null, children: [true] },
    3,
    true,
    " text ",
    false,
  ]);
});

test("comparisons in spread attributes", () => {
  const called = [];
  const f = (value) => called.push(value);
  // prettier-ignore
  const row = <b {...f < n} {...i > (1)} c={3} />;
  expect(row.props).toEqual({ c: 3 });
  expect(called).toEqual([]);
});

test("a comparison before a spread child", () => {
  const items = [1, 2];
  // prettier-ignore
  expect((<b>{i < n}{...items}{/* c */ ...items}{i > (1)}</b>).children).toEqual([true, 1, 2, 1, 2, true]);
});

test("a comparison at the end of a spread child", () => {
  const items = [1, 2];
  // prettier-ignore
  expect((<b>{...n ? items : i < n}{i > (1)}</b>).children).toEqual([1, 2, true]);
  // prettier-ignore
  expect((<b>{// c
    ...n ? items : i < n}{i > (1)}</b>).children).toEqual([1, 2, true]);
});

test("a comparison after new", () => {
  class Foo {
    valueOf() {
      return 1;
    }
  }
  // prettier-ignore
  expect((<b>{new Foo < n}{i > (1)}</b>).children).toEqual([true, true]);
});

test("a comment at the end of a container", () => {
  // prettier-ignore
  const row = <b a={i < n // c
  } c={i > (1)}>{i < n // c
  }{i > (1)}</b>;
  expect(row.props).toEqual({ a: true, c: true });
  expect(row.children).toEqual([true, true]);
});

test("a generic arrow function in an attribute keeps its name", () => {
  // prettier-ignore
  const row = <b onClick={<T,>(value: T) => value} />;
  expect(row.props.onClick.name).toBe("onClick");
});
