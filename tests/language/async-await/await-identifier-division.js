/*---
description: await as an identifier before division in statement and expression positions outside async code
features: [async-await, explicit-resource-management]
---*/

describe("await as an identifier before division", () => {
  test("divides a parameter named await at the start of a function block", () => {
    const f = (await) => {
      await / 2;
      return await;
    };

    expect(f(6)).toBe(6);
  });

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
      let g = 5;
      await /x/g;
      return [await, await /x/g];
    };

    expect(run()).toEqual([20, 2]);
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

  test("divides an await using expression when no binding follows using in an async function", async () => {
    const run = async () => {
      const using = 10;
      let sideEffect = 0;
      await using / (sideEffect = 5);
      return sideEffect;
    };

    expect(await run()).toBe(5);
  });
});

describe("await as an operator before regular expressions and declarations", () => {
  test("reads a regular expression literal at statement start inside an async function", async () => {
    const run = async (input) => {
      let tested = "";
      await /x/.test((tested = input));
      return [tested, await /x/.test(input)];
    };

    expect(await run("x")).toEqual(["x", true]);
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

  test("still parses await using declarations inside an async function", async () => {
    let disposed = false;
    const run = async () => {
      await using resource = {
        [Symbol.asyncDispose]() {
          disposed = true;
        },
      };
      return typeof resource[Symbol.asyncDispose];
    };

    expect(await run()).toBe("function");
    expect(disposed).toBe(true);
  });
});
