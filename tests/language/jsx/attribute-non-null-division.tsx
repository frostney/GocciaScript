/*---
description: Division after a TypeScript non-null assertion inside a JSX attribute is division
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

test("division after a non-null assertion in an attribute", () => {
  const w: number | undefined = 4;
  const el = <div half={w! / 2} id="next" />;
  expect(el.props).toEqual({ half: 2, id: "next" });
});
