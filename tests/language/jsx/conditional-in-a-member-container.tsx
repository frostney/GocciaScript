/*---
description: A conditional's `?` inside an expression container, a template substitution or square brackets in an object literal or a class body is a conditional's, not an optional member's, so the elements and regular expressions in its branches stay what they are
features: [jsx, types-as-comments]
---*/

const createElement = (tag: unknown, props: unknown, ...children: unknown[]) => [tag, ...children];
const c = true;
const a = 0;

// prettier-ignore
test("in an expression container in an object literal and a class field", () => {
  const o = { render: () => <p>{c ? <a /> : null}</p> };
  class V { x = <p>{c ? <a /> : <b />}</p>; }
  expect(o.render()).toEqual(["p", ["a"]]);
  expect(new V().x).toEqual(["p", ["a"]]);
});

// prettier-ignore
test("in a template substitution and square brackets in an object literal", () => {
  const t = { k: `${c ? <a /> : <b />}` };
  const s = { k: [a, c ? <a /> : <b />] };
  const r = { k: [a, c ? /<q>/ : 1] };
  expect(t.k).toBe("a");
  expect(s.k).toEqual([0, ["a"]]);
  expect((r.k[1] as RegExp).test("<q>")).toBe(true);
});
