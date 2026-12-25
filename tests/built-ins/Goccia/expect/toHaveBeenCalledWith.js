import { arrayHolding } from "./helpers/self-holding.js";

describe("toHaveBeenCalledWith", () => {
  test("matches a call by its arguments", () => {
    const fn = mock();
    fn(1, 2);

    expect(fn).toHaveBeenCalledWith(1, 2);
    expect(fn).not.toHaveBeenCalledWith(2, 1);
  });

  test("compares arguments deeply", () => {
    const fn = mock();
    fn({ a: [1, { b: 2 }] });

    expect(fn).toHaveBeenCalledWith({ a: [1, { b: 2 }] });
    expect(fn).not.toHaveBeenCalledWith({ a: [1, { b: 3 }] });
  });

  test("counts arguments, unlike array equality", () => {
    // toEqual ignores undefined items past the shorter length, but a call
    // still has to be made with the same number of arguments.
    const passedUndefined = mock();
    passedUndefined(undefined);
    expect(passedUndefined).not.toHaveBeenCalledWith();

    const passedNothing = mock();
    passedNothing();
    expect(passedNothing).not.toHaveBeenCalledWith(undefined);

    const passedTwo = mock();
    passedTwo(1, 2);
    expect(passedTwo).not.toHaveBeenCalledWith(1);
  });

  test("ignores undefined keys inside an argument", () => {
    const fn = mock();
    fn({ x: 1, y: undefined });

    expect(fn).toHaveBeenCalledWith({ x: 1 });
  });

  test("compares error arguments by identity", () => {
    const fn = mock();
    fn(new Error("boom"));

    expect(fn).toHaveBeenCalledWith(new Error("boom"));
    expect(fn).not.toHaveBeenCalledWith(new Error("other"));
    expect(fn).not.toHaveBeenCalledWith(new TypeError("boom"));
    expect(fn).not.toHaveBeenCalledWith({});
  });

  test("compares a cyclic argument or return value as toEqual does", () => {
    const one = () => {
      const a = { v: 1 };
      a.self = a;
      return a;
    };
    const two = () => {
      const b = { v: 1 };
      b.self = { v: 1, self: b };
      return b;
    };
    const fn = mock();
    fn(one());

    expect(fn).toHaveBeenCalledWith(one());
    expect(fn).not.toHaveBeenCalledWith(two());
    const returns = mock(one);
    returns();
    expect(returns).toHaveReturnedWith(one());
    expect(returns).not.toHaveReturnedWith(two());
  });

  test("matches any recorded call", () => {
    const fn = mock();
    fn("first");
    fn("second");

    expect(fn).toHaveBeenCalledWith("first");
    expect(fn).toHaveBeenCalledWith("second");
    expect(fn).not.toHaveBeenCalledWith("third");
  });
});

describe("toHaveBeenCalledWith with a Set or Map argument", () => {
  const recording = (seen, value) =>
    expect.toSatisfy((x) => {
      seen.push(x);
      return x !== null && typeof x === "object" && x.v === value;
    });

  test("a Set argument's member is compared with every expected member", () => {
    const fn = mock();
    const first = [], second = [];
    const a = { v: 1 }, b = { v: 2 };
    fn(new Set([a, b]));
    expect(fn).toHaveBeenCalledWith(new Set([recording(first, 1), recording(second, 2)]));
    expect(first).toEqual([a, b]);
    expect(second).toEqual([a, b]);
  });

  test("a Map argument's entry is compared with every expected key", () => {
    const fn = mock();
    const first = [], second = [];
    const a = { v: 1 }, b = { v: 2 };
    fn(new Map([[a, 1], [b, 2]]));
    expect(fn).toHaveBeenCalledWith(new Map([[recording(first, 1), 1], [recording(second, 2), 2]]));
    expect(first).toEqual([a, b]);
    expect(second).toEqual([a, b]);
  });

  test("the recorded calls are still searched only up to the first that matches", () => {
    const fn = mock();
    const seen = [];
    const a = { v: 1 }, b = { v: 1 };
    fn(a);
    fn(b);
    expect(fn).toHaveBeenCalledWith(recording(seen, 1));
    expect(seen).toEqual([a]);
  });
});

// Vitest's toHaveReturnedWith passes no testers, so it takes any two Sets as equal there; the first test pins Goccia's
// own rule for it
describe("toHaveReturnedWith with a Set", () => {
  const recording = (seen, value) =>
    expect.toSatisfy((x) => {
      seen.push(x);
      return x !== null && typeof x === "object" && x.v === value;
    });

  test("a returned Set's member is compared with every expected member", () => {
    const first = [], second = [];
    const a = { v: 1 }, b = { v: 2 };
    const fn = mock(() => new Set([a, b]));
    fn();
    expect(fn).toHaveReturnedWith(new Set([recording(first, 1), recording(second, 2)]));
    expect(first).toEqual([a, b]);
    expect(second).toEqual([a, b]);
  });

  test("the recorded results are still searched only up to the first that matches", () => {
    const seen = [];
    const a = { v: 1 }, b = { v: 1 };
    const results = [a, b];
    const fn = mock(() => results.shift());
    fn();
    fn();
    expect(fn).toHaveReturnedWith(recording(seen, 1));
    expect(seen).toEqual([a]);
  });
});

describe("toHaveBeenCalledWith compares arguments with toEqual's key step", () => {
  class Boom extends Error {}

  test("an argument's key holding undefined is not matched by an expected matcher that accepts undefined", () => {
    const fn = mock();
    fn({ a: undefined });
    expect(fn).not.toHaveBeenCalledWith({ a: expect.toBeOneOf([undefined, 1]) });
    expect(fn).toHaveBeenCalledWith({});
  });

  test("an expected argument's getter whose key the received argument lacks runs", () => {
    const fn = mock();
    fn({ k: 1 });
    const expected = Object.defineProperty({}, "v", {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
    expect(() => expect(fn).not.toHaveBeenCalledWith(expected)).toThrow(Boom);
  });

  // Vitest's toHaveReturnedWith compares the expected value with each result, equals(value, result), so the expected
  // value's last key is compared first
  test("toHaveReturnedWith compares from the expected value's last key", () => {
    const boom = () => ({
      get v() {
        throw new Boom("read");
      },
    });
    const fn = mock(() => ({ a: 1, o: { v: 1 } }));
    fn();
    expect(fn).not.toHaveReturnedWith({ o: boom(), a: 2 });
    expect(() => expect(fn).not.toHaveReturnedWith({ a: 2, o: boom() })).toThrow(Boom);
  });

  // so the returned error's cause counts, and the expected one's does not
  test("toHaveReturnedWith counts the returned error's cause and not the expected one's", () => {
    const returnsCause = mock(() => new Error("m", { cause: "c" }));
    returnsCause();
    expect(returnsCause).not.toHaveReturnedWith(new Error("m"));
    const returnsPlain = mock(() => new Error("m"));
    returnsPlain();
    expect(returnsPlain).toHaveReturnedWith(new Error("m", { cause: "c" }));
  });
});

describe("toHaveBeenCalledWith and matchers whose samples hold themselves", () => {
  test("a call with one is matched by another", () => {
    const fn = mock();
    fn(arrayHolding(), { k: arrayHolding() });
    expect(fn).toHaveBeenCalledWith(arrayHolding(), { k: arrayHolding() });
  });

  test("a call with one is not matched by one of different polarity", () => {
    const fn = mock();
    fn(arrayHolding());
    expect(fn).not.toHaveBeenCalledWith(arrayHolding(expect.not));
  });

  test("toHaveReturnedWith compares them too", () => {
    const fn = mock(() => arrayHolding());
    fn();
    expect(fn).toHaveReturnedWith(arrayHolding());
    expect(fn).not.toHaveReturnedWith(arrayHolding(expect.not));
  });
});

describe("toHaveBeenCalledWith and toHaveReturnedWith compare symbol keys as toEqual does", () => {
  const s = Symbol("s");

  test("an argument's symbol key counts", () => {
    const fn = mock();
    fn({ [s]: 1 });
    expect(fn).toHaveBeenCalledWith({ [s]: 1 });
    expect(fn).not.toHaveBeenCalledWith({ [s]: 2 });
    expect(fn).not.toHaveBeenLastCalledWith({});
  });

  test("a returned value's symbol key counts", () => {
    const fn = mock(() => ({ [s]: 1 }));
    fn();
    expect(fn).toHaveReturnedWith({ [s]: 1 });
    expect(fn).not.toHaveReturnedWith({ [s]: 2 });
    expect(fn).not.toHaveLastReturnedWith({});
  });
});

// Vitest's return-value matchers compare through equals with no testers, its call matchers with iterableEquality
describe("the return-value matchers compare without iterableEquality", () => {
  const text = (extra) => Object.assign(new String("a"), extra);

  test("a returned String object compares by its value, not its own keys", () => {
    const fn = mock(() => text({ x: 1 }));
    fn();
    expect(fn).toHaveReturnedWith(text({ x: 2 }));
    expect(fn).toHaveLastReturnedWith(text({ x: 2 }));
    expect(fn).toHaveNthReturnedWith(1, text({ x: 2 }));
  });

  test("toHaveBeenCalledWith still compares what an iterable yields", () => {
    const iterable = (xs) => Object.create({ *[Symbol.iterator]() { yield* xs; } });
    const fn = mock();
    fn(iterable([1]));
    expect(fn).not.toHaveBeenCalledWith(iterable([2]));
  });
});
