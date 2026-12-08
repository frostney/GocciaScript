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

  test("divides an async identifier inside a parenthesized expression", () => {
    let async = 10;
    const quotient = (async / 2);

    expect(quotient).toBe(5);
  });

  test("divides after async as the body of an if statement", () => {
    let async = 10;
    let reached = 0;
    if (true) async / (reached = 1);

    expect(reached).toBe(1);
  });

  test("parses chained division after a statement-leading async identifier", () => {
    let async = 10;
    let sideEffect = 0;
    async / (sideEffect = 5) / 2;

    expect(sideEffect).toBe(5);
  });

  test("reads /x/g on the line after a statement-leading async identifier as two divisions", () => {
    let async = 20;
    let x = 2;
    let calls = 0;
    const g = {
      valueOf() {
        calls += 1;
        return 5;
      },
    };
    async
    /x/g;

    expect(calls).toBe(1);
  });
});
