/*---
description: Traditional for-loop initializers starting with await before division in detected scripts and regular expressions in async functions
features: [traditional-for-loop, async-await]
---*/

let await = 10;
let topLevelDivSideEffect = 0;
for (await / (topLevelDivSideEffect = 2); false; ) {}

describe("for-loop initializers starting with await", () => {
  test("parses top-level for (await / ...) as division in a detected Script", () => {
    expect(topLevelDivSideEffect).toBe(2);
  });

  test("parses for (await / ...) as division inside a synchronous function", () => {
    const run = () => {
      let await = 10;
      let sideEffect = 0;
      for (await / (sideEffect = 3); false; ) {}
      return sideEffect;
    };

    expect(run()).toBe(3);
  });

  test("parses for (await /= ...) as division assignment inside a synchronous function", () => {
    const run = () => {
      let await = 10;
      for (await /= 2; false; ) {}
      return await;
    };

    expect(run()).toBe(5);
  });

  test("still parses for (await /regex/ ...) as a regular expression inside an async function", async () => {
    const run = async () => {
      let tested = "";
      for (await /x/.test((tested = "x")); false; ) {}
      return tested;
    };

    expect(await run()).toBe("x");
  });
});
