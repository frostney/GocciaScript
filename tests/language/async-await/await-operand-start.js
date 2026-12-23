/*---
description: await takes an operand that starts with a token of its own, such as a contextual keyword's name or a decorator
features: [async-await, decorators]
---*/

describe("await of an operand that starts with a token of its own", () => {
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

  test("awaits a decorated class expression", async () => {
    const keep = (value) => value;

    const C = await @keep class {
      static tag = "c";
    };

    expect(C.tag).toBe("c");
  });

  test("awaits an arrow function in parentheses", async () => {
    const plain = await ((x) => x + 1);

    expect(plain(1)).toBe(2);
  });

  test("awaits an arrow function without parameters in parentheses", async () => {
    const one = await (() => 1);

    expect(one()).toBe(1);
  });

  test("awaits an async arrow function in parentheses", async () => {
    const plain = await (async (x) => x);

    expect(await plain(2)).toBe(2);
  });

  test("awaits an async arrow function with a bare parameter in parentheses", async () => {
    // prettier-ignore
    const bare = await (async x => x);

    expect(await bare(3)).toBe(3);
  });

  test("awaits a generic arrow function in parentheses", async () => {
    const generic = await (<T,>(x: T): T => x);

    expect(generic(3)).toBe(3);
  });

  test("awaits a generic async arrow function in parentheses", async () => {
    const asyncGeneric = await (async <T,>(x: T) => x);

    expect(await asyncGeneric(4)).toBe(4);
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
