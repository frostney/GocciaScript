/*---
description: await takes an operand named with a contextual keyword that lexes as its own token
features: [async-await]
---*/

describe("await of an operand named with a contextual keyword", () => {
  test("awaits a call of a function named as", async () => {
    const as = (value) => Promise.resolve(value * 2);

    expect(await as(21)).toBe(42);
  });

  test("awaits a binding named as", async () => {
    const as = Promise.resolve(7);

    expect(await as).toBe(7);
  });

  test("awaits a call of a function named from", async () => {
    const from = (value) => Promise.resolve(value + 1);

    expect(await from(41)).toBe(42);
  });

  test("awaits a binding named from", async () => {
    const from = Promise.resolve(8);

    expect(await from).toBe(8);
  });

  test("awaits a call named as after a negated await in the same expression", async () => {
    const as = (value) => Promise.resolve(value);
    const ae = () => Promise.resolve(false);
    const order = [];

    const run = async (flag) => {
      return (flag || !await ae()) && (await as(order.push("as")));
    };

    expect(await run(false)).toBe(1);
    expect(order).toEqual(["as"]);
  });

  test("awaits a call named as inside a comma expression", async () => {
    const as = (value) => Promise.resolve(value);
    const g = Promise.resolve("g");

    const run = async () => {
      return (1, await g, await as("last"));
    };

    expect(await run()).toBe("last");
  });
});
