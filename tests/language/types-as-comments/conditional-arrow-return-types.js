/*---
description: In a JavaScript file a case label that only looks like a return-typed arrow in a conditional keeps its reading
features: [types-as-comments]
---*/

describe("a case label that looks like a return-typed arrow in a conditional", () => {
  test("new.target constructs nothing, so a '<' after it is a comparison", () => {
    const seen = [];
    const c = false, x = 1, a = 0, b = 2;
    class K {
      constructor() {
        switch (true) {
          case c ? (x): T => new.target < a, b > (x) : seen.push("body");
        }
      }
    }

    new K();

    expect(seen).toEqual(["body"]);
  });
});
