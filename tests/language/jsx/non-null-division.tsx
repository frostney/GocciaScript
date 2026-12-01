/*---
description: Division after a TypeScript non-null assertion is division, in a JSX attribute and in a child container
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

test("division after a non-null assertion in an attribute", () => {
  const w: number | undefined = 4;
  const el = <div half={w! / 2} id="next" />;
  expect(el.props).toEqual({ half: 2, id: "next" });
});

test("division after a non-null assertion in a child container", () => {
  const w: number | undefined = 4;
  const el = <p>{w! / 2}</p>;
  expect(el.children).toEqual([2]);
});
