/*---
description: async as an identifier before division in statement and expression positions
features: [async-await]
---*/

describe("async as an identifier before division", () => {
  test("evaluates division after a statement-leading async identifier", () => {
    let async = 10;
    let sideEffect = 0;
    async / (sideEffect = 2);

    expect(sideEffect).toBe(2);
  });

  test("applies division assignment to a statement-leading async identifier", () => {
    let async = 10;
    async /= 2;

    expect(async).toBe(5);
  });

  test("divides an async identifier in expression position", () => {
    let async = 10;
    const quotient = async / 2;

    expect(quotient).toBe(5);
  });

  test("parses chained division after a statement-leading async identifier", () => {
    let async = 10;
    let sideEffect = 0;
    async / (sideEffect = 5) / 2;

    expect(sideEffect).toBe(5);
  });

  test("still parses parenthesized async arrow functions", async () => {
    const addOne = async (x) => x + 1;

    expect(await addOne(4)).toBe(5);
  });

  test("still parses single-parameter async arrow functions", async () => {
    const addTwo = async x => x + 2;

    expect(await addTwo(4)).toBe(6);
  });
});
