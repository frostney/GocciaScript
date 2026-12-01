/*---
description: Generator.prototype.next, return and throw refuse a receiver that is not a sync generator, an async generator among them
features: [generators, async-iteration]
---*/

// ES2026 §27.5.3.2 GeneratorValidate checks the receiver's [[GeneratorBrand]]: an async generator, whose brand is
// another, is an incompatible receiver, and is left as it was.

const o = {
  *sync() {
    yield 1;
  },
  async *async() {
    yield 1;
    yield 2;
  },
};
const proto = Object.getPrototypeOf(o.sync());

const messageOf = (f) => {
  try {
    f();
  } catch (e) {
    return `${e.constructor.name}: ${e.message}`;
  }
  return "no error";
};

describe("a sync generator method on another receiver", () => {
  test.each([["next"], ["return"], ["throw"]])("%s refuses an async generator and leaves it as it was", async (name) => {
    const target = o.async();
    expect(messageOf(() => proto[name].call(target, 7))).toBe(
      "TypeError: next method called on incompatible receiver"
    );
    expect(await target.next()).toEqual({ value: 1, done: false });
    expect(await target.next()).toEqual({ value: 2, done: false });
  });

  test.each([["next"], ["return"], ["throw"]])("%s refuses a value that is no generator", (name) => {
    for (const receiver of [undefined, 5, {}, [].values()])
      expect(messageOf(() => proto[name].call(receiver, 7))).toBe(
        "TypeError: next method called on incompatible receiver"
      );
  });

  test("a sync generator still steps, returns and throws", () => {
    const g = o.sync();
    expect(proto.next.call(g)).toEqual({ value: 1, done: false });
    expect(proto.return.call(g, 3)).toEqual({ value: 3, done: true });
    const h = o.sync();
    h.next();
    expect(messageOf(() => proto.throw.call(h, new RangeError("r")))).toBe("RangeError: r");
  });
});
