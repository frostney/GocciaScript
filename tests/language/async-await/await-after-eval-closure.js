/*---
description: An async function resumes after an await when a closure in it calls eval directly
features: [async-await]
---*/

// The closures are never called: that a closure with a direct eval is made is
// enough, because it captures every variable the evaluated code could name.
describe("await in a function whose closure calls eval directly", () => {
  test("an arrow function resumes and resolves", async () => {
    const steps = [];
    const run = async () => {
      const unused = () => eval("1");
      steps.push("before");
      await 1;
      steps.push("after");
      return typeof unused;
    };

    expect(await run()).toBe("function");
    expect(steps).toEqual(["before", "after"]);
  });

  test("a method resumes each time and keeps its variables", async () => {
    const counter = {
      step: 2,
      async count(start) {
        let total = start;
        const unused = () => eval("total");
        for (const value of [1, 2, 3]) total += await value * this.step;
        return [total, typeof unused];
      },
    };

    expect(await counter.count(10)).toEqual([22, "function"]);
  });

  test("a rejected await runs the catch and finally blocks", async () => {
    const steps = [];
    const run = async () => {
      const unused = () => eval("1");
      try {
        await Promise.reject(new Error("refused"));
      } catch (error) {
        steps.push(error.message);
      } finally {
        steps.push("finally");
      }
      throw new Error("at the end");
    };

    await expect(run()).rejects.toThrow("at the end");
    expect(steps).toEqual(["refused", "finally"]);
  });

  test("an await in a loop whose iterations each make the closure", async () => {
    const run = async (values) => {
      const seen = [];
      for (const value of values) {
        const unused = () => () => eval("value");
        seen.push(await Promise.resolve(value));
      }
      return seen;
    };

    expect(await run(["a", "b"])).toEqual(["a", "b"]);
  });
});
