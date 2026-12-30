/*---
description: A `*` in a conditional's first branch after an earlier function is a multiplication or a `yield*`, not a generator's, so the conditional's `:` pairs with its `?` and the element after it is an element
features: [jsx]
---*/

const createElement = (tag, props, ...children) => [tag, ...children];
const round = (v) => v;

// prettier-ignore
test("a product before the conditional's colon after an earlier function", () => {
  function App({ off, n }) {
    return <p>{off ? 2 * (n + 1) : <b>{n}</b>}</p>;
  }
  function g() {}
  const t = (off, n) => off ? 2 * round(n) : <b className="t">Total {n}</b>;
  expect([App({ off: false, n: 5 }), t(false, 1), g()]).toEqual([["p", ["b", 5]], ["b", "Total ", 1], undefined]);
});

// prettier-ignore
test("a yield* before the conditional's colon in a generator", () => {
  function* gen(off, y) {
    return off ? yield* (y) : <b>{y}</b>;
  }
  expect(gen(false, 2).next().value).toEqual(["b", 2]);
});
