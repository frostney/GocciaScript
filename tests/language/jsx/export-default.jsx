/*---
description: An element, a fragment or a regular expression can follow export default
features: [jsx, modules, default-exports, dynamic-import]
---*/

test("export default with an element", async () => {
  const { default: element } = await import("./helpers/default-element.jsx");
  expect(element).toEqual({ tag: "b", children: ["text"] });
});

test("export default with a fragment", async () => {
  const { default: fragment } = await import("./helpers/default-fragment.jsx");
  expect(fragment.tag).toBe("fragment");
  expect(fragment.children[0].tag).toBe("i");
});

test("export default with comments around default", async () => {
  const { default: element } = await import("./helpers/default-element-after-comments.jsx");
  expect(element.tag).toBe("b");
});

test("export default with no space before the element", async () => {
  const { default: element } = await import("./helpers/default-element-without-space.jsx");
  expect(element.tag).toBe("b");
});

test("export default with a regular expression that reads like a tag", async () => {
  const { default: pattern, element } = await import("./helpers/default-regex.jsx");
  expect(pattern.source).toBe("<b>");
  expect(element.tag).toBe("b");
});

test("export default with a generic arrow function", async () => {
  const { default: wrap } = await import("./helpers/default-generic-arrow.tsx");
  expect(wrap("a").children).toEqual(["a"]);
});

test("export default with a bare type parameter reads it as an element", async () => {
  await expect(import("./helpers/default-bare-type-parameter.tsx")).rejects.toThrow(SyntaxError);
});
