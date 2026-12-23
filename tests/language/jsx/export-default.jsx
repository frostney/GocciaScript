/*---
description: An element, a fragment or a regular expression can follow export default
features: [jsx, modules, default-exports]
---*/

import elementAfterComments from "./helpers/default-element-after-comments.jsx";
import elementWithoutSpace from "./helpers/default-element-without-space.jsx";
import element from "./helpers/default-element.jsx";
import fragment from "./helpers/default-fragment.jsx";
import wrap from "./helpers/default-generic-arrow.tsx";
import pattern, { element as elementBesidePattern } from "./helpers/default-regex.jsx";

test("export default with an element", () => {
  expect(element).toEqual({ tag: "b", children: ["text"] });
});

test("export default with a fragment", () => {
  expect(fragment.tag).toBe("fragment");
  expect(fragment.children[0].tag).toBe("i");
});

test("export default with comments around default", () => {
  expect(elementAfterComments.tag).toBe("b");
});

test("export default with no space before the element", () => {
  expect(elementWithoutSpace.tag).toBe("b");
});

test("export default with a regular expression that reads like a tag", () => {
  expect(pattern.source).toBe("<b>");
  expect(elementBesidePattern.tag).toBe("b");
});

test("export default with a generic arrow function", () => {
  expect(wrap("a").children).toEqual(["a"]);
});

test("export default with a bare type parameter reads it as an element", async () => {
  await expect(import("./helpers/default-bare-type-parameter.tsx")).rejects.toThrow(SyntaxError);
});
