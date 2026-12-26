/*---
description: An element that spans lines in an expression container can be followed by an `as` or a `satisfies` on its last line, as TypeScript reads it
features: [jsx, types-as-comments]
---*/

// This program ran before the container check as well; the tests keep the
// check from refusing what a program may hold.

const createElement = (tag: string, props: unknown, ...children: unknown[]) => ({ tag, children });

// prettier-ignore
test("as and satisfies after an element that spans lines", () => {
  const asserted = <p>{<b>
  </b> as unknown}</p>;
  const checked = <p>{<i>
  </i> satisfies unknown}</p>;
  expect(asserted.children[0].tag).toBe("b");
  expect(checked.children[0].tag).toBe("i");
});
