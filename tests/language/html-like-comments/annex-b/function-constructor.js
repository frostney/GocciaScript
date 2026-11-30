/*---
description: >
  Under compat-annex-b the Function constructor reads HTML-like comments
  (ES2026 B.1.1) in its parameters and its body: they are Script code
  (sec-createdynamicfunction parses them with the Script goal's lexical
  grammar).
features: [compat-annex-b, Function, unsafe-function-constructor]
---*/

describe("HTML-like comments in Function code under compat-annex-b", () => {
  test("<!-- in a body starts a single-line comment", () => {
    expect(Function("b", "return 2 <!--b\n")(1)).toBe(2);
  });

  test("--> at the start of a body line starts a single-line comment", () => {
    expect(Function("return 3\n--> a close comment\n")()).toBe(3);
  });

  test("<!-- in the parameters starts a single-line comment", () => {
    expect(Function("a <!-- the rest is a comment", "return a")(7)).toBe(7);
  });

  test("--> after the parameters' line terminator starts a single-line comment", () => {
    expect(Function("a\n--> a close comment", "return a")(8)).toBe(8);
  });
});
