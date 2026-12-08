/*---
description: await as an identifier before division in statement and expression positions outside async code
features: [async-await, explicit-resource-management]
---*/

describe("await as an identifier before division", () => {
  test("evaluates the right-hand side of a statement-leading await division", () => {
    const run = () => {
      let await = 10;
      let sideEffect = 0;
      await / (sideEffect = 2);
      return sideEffect;
    };

    expect(run()).toBe(2);
  });

  test("applies division assignment to a statement-leading await identifier", () => {
    const run = () => {
      let await = 10;
      await /= 2;
      return await;
    };

    expect(run()).toBe(5);
  });

  test("divides after await as the body of an if statement", () => {
    const run = () => {
      let await = 10;
      let reached = 0;
      if (true) await / (reached = 1);
      return reached;
    };

    expect(run()).toBe(1);
  });

  test("parses chained division after statement-leading await rather than a regular expression", () => {
    const run = () => {
      let await = 10;
      let sideEffect = 0;
      await / (sideEffect = 5) / 2;
      return sideEffect;
    };

    expect(run()).toBe(5);
  });

  test("parses await /x/g at statement start as two divisions", () => {
    const run = () => {
      let await = 20;
      let x = 2;
      let calls = 0;
      const g = {
        valueOf() {
          calls += 1;
          return 5;
        },
      };
      await /x/g;
      return calls;
    };

    expect(run()).toBe(1);
  });

  test("reads /x/g on the line after a statement-leading await identifier as two divisions", () => {
    const run = () => {
      let await = 20;
      let x = 2;
      let calls = 0;
      const g = {
        valueOf() {
          calls += 1;
          return 5;
        },
      };
      await
      /x/g;
      return calls;
    };

    expect(run()).toBe(1);
  });

  test("parses await /x/g in expression position as two divisions", () => {
    const run = () => {
      let await = 20;
      let x = 2;
      let g = 5;
      return await /x/g;
    };

    expect(run()).toBe(2);
  });

  test("divides after await across a line break", () => {
    const run = () => {
      let await = 10;
      let sideEffect = 0;
      await
      / (sideEffect = 4);
      return sideEffect;
    };

    expect(run()).toBe(4);
  });

  test("multiplies after a statement-leading await identifier", () => {
    const run = () => {
      let await = 10;
      let sideEffect = 0;
      await * (sideEffect = 3);
      return sideEffect;
    };

    expect(run()).toBe(3);
  });
});

describe("await as an operator before regular expressions", () => {
  test("reads a regular expression literal at statement start inside an async function", async () => {
    const run = async (input) => {
      let tested = "";
      await /x/.test((tested = input));
      return tested;
    };

    expect(await run("x")).toBe("x");
  });

  test("reads a regular expression literal after await in expression position inside an async function", async () => {
    const run = async (input) => await /x/.test(input);

    expect(await run("x")).toBe(true);
  });

  test("reads a regular expression literal after await across a line break inside an async function", async () => {
    const run = async (input) => {
      let tested = "";
      await
      /x/.test((tested = input));
      return tested;
    };

    expect(await run("x")).toBe("x");
  });
});

describe("await as an operator before a using identifier", () => {
  test("awaits a division of a using identifier when no binding follows", async () => {
    const run = async () => {
      const using = 10;
      let sideEffect = 0;
      await using / (sideEffect = 5);
      return sideEffect;
    };

    expect(await run()).toBe(5);
  });
});
