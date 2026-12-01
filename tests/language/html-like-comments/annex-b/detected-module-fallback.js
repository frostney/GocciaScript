/*---
description: >
  Under compat-annex-b detection reads an entry as Script code first, where
  <!-- starts a comment (ES2026 B.1.1). Here that reading fails: the comment
  swallows the if statement's closing parenthesis. A Module, which this
  entry's export makes it, has no HTML-like comments, so detection reads it
  again as a Module and runs that (ADR 0227): `2 <!--y` is `2 < !(--y)`.
features: [modules, compat-annex-b]
---*/

let y = 1;
let taken = false;
if (2 <!--y) taken = true;
const topLevelThis = this;

export {};

describe("a detected entry whose Script reading fails on <!--", () => {
  test("runs as a Module", () => {
    expect(topLevelThis).toBeUndefined();
  });

  test("reads <!-- as the operators <, ! and --", () => {
    expect(y).toBe(0);
    expect(taken).toBe(false);
  });
});
