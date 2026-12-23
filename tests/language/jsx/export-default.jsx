/*---
description: An element, a fragment or a regular expression can follow export default
features: [jsx, modules, default-exports]
---*/

import element from "./helpers/default-element.jsx";
import fragment from "./helpers/default-fragment.jsx";
import pattern, { element as elementBesidePattern } from "./helpers/default-regex.jsx";
import wrap from "./helpers/default-generic-arrow.tsx";

test("export default with an element", () => {
  expect(element).toEqual({ tag: "b", children: ["text"] });
});

test("export default with a fragment and comments around default", () => {
  expect(fragment.tag).toBe("fragment");
  expect(fragment.children[0].tag).toBe("i");
});

test("export default with a regular expression that reads like a tag", () => {
  expect(pattern.source).toBe("<b>");
  expect(elementBesidePattern.tag).toBe("b");
});

test("export default with a generic arrow function", () => {
  expect(wrap("a").children).toEqual(["a"]);
});
