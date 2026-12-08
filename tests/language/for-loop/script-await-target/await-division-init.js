/*---
description: Explicit Script traditional for-loop initializers starting with await before division
features: [traditional-for-loop, async-await]
---*/

let await = 10;
let divSideEffect = 0;
for (await / (divSideEffect = 2); false; ) {}

for (await /= 2; false; ) {}
const afterDivAssign = await;

describe("explicit Script for-loop initializers with await division", () => {
  test("parses for (await / ...) as division", () => {
    expect(divSideEffect).toBe(2);
  });

  test("parses for (await /= ...) as division assignment", () => {
    expect(afterDivAssign).toBe(5);
  });
});
