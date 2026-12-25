/*---
description: A matcher added with expect.extend is an assertion and, on expect and expect.not, an asymmetric matcher, as in Vitest
features: [Goccia]
---*/

import { outcome, Forged } from "./helpers/promise-species.js";

const mockFn = typeof vi === "object" ? vi.fn : mock;
const received = [];
let lastContext;

expect.extend({
  toBeDivisibleBy(actual, divisor) {
    return { pass: actual % divisor === 0, message: () => `expected ${actual} to be divisible by ${divisor}` };
  },
  toTakeSample(actual, ...sample) {
    received[received.length] = [actual, ...sample];
    return { pass: true, message: () => "took" };
  },
  toKeepContext() {
    lastContext = this;
    return { pass: true, message: () => "kept" };
  },
  toThrowInside() {
    throw new RangeError("inside the matcher");
  },
  toReturnNoPass() {
    return { message: () => "no pass" };
  },
  async toBeAsync(actual) {
    return { pass: actual === 1, message: () => "async" };
  },
  toPassOne() {
    return { pass: 1, message: () => "one" };
  },
});
// a matcher of an earlier expect.extend call, which the next call replaces under the same name
const fromFirstCall = expect.toTakeSample(1);
expect.extend({
  toTakeSample(actual, ...sample) {
    received[received.length] = [actual, ...sample];
    return { pass: true, message: () => "took" };
  },
});

describe("expect.extend", () => {
  describe("the asymmetric form under toEqual", () => {
    test("matches a value the matcher passes for", () => {
      expect({ n: 4 }).toEqual({ n: expect.toBeDivisibleBy(2) });
    });

    test("does not match a value the matcher fails for", () => {
      expect({ n: 3 }).not.toEqual({ n: expect.toBeDivisibleBy(2) });
    });

    test("expect.not's form matches a value the matcher fails for", () => {
      expect({ n: 3 }).toEqual({ n: expect.not.toBeDivisibleBy(2) });
    });

    test("expect.not's form does not match a value the matcher passes for", () => {
      expect({ n: 4 }).not.toEqual({ n: expect.not.toBeDivisibleBy(2) });
    });

    test("matches as the whole expected value", () => {
      expect(4).toEqual(expect.toBeDivisibleBy(2));
    });

    test("the assertion form still works", () => {
      expect(4).toBeDivisibleBy(2);
    });

    test("the assertion form still works under .not", () => {
      expect(3).not.toBeDivisibleBy(2);
    });
  });

  describe("the asymmetric form in the other matchers", () => {
    test("toStrictEqual", () => {
      expect({ n: 4 }).toStrictEqual({ n: expect.toBeDivisibleBy(2) });
      expect({ n: 3 }).not.toStrictEqual({ n: expect.toBeDivisibleBy(2) });
    });

    test("toMatchObject", () => {
      expect({ n: 4, m: 1 }).toMatchObject({ n: expect.toBeDivisibleBy(2) });
      expect({ n: 4, m: 1 }).not.toMatchObject({ n: expect.not.toBeDivisibleBy(2) });
    });

    test("toHaveBeenCalledWith", () => {
      const fn = mockFn();
      fn(4, 3);
      expect(fn).toHaveBeenCalledWith(expect.toBeDivisibleBy(2), expect.not.toBeDivisibleBy(2));
      expect(fn).not.toHaveBeenCalledWith(expect.not.toBeDivisibleBy(2), expect.toBeDivisibleBy(2));
    });

    test("toHaveReturnedWith", () => {
      const fn = mockFn(() => 6);
      fn();
      expect(fn).toHaveReturnedWith(expect.toBeDivisibleBy(3));
      expect(fn).not.toHaveReturnedWith(expect.not.toBeDivisibleBy(3));
    });

    test("toThrow matches the thrown value", () => {
      expect(() => { throw 4; }).toThrow(expect.toBeDivisibleBy(2));
      expect(() => { throw 3; }).not.toThrow(expect.toBeDivisibleBy(2));
    });

    test("inside objectContaining", () => {
      expect({ n: 4, m: 1 }).toEqual(expect.objectContaining({ n: expect.toBeDivisibleBy(2) }));
      expect({ n: 3 }).not.toEqual(expect.objectContaining({ n: expect.toBeDivisibleBy(2) }));
    });

    test("inside arrayContaining", () => {
      expect([1, 4]).toEqual(expect.arrayContaining([expect.toBeDivisibleBy(2)]));
      expect([1, 3]).not.toEqual(expect.arrayContaining([expect.toBeDivisibleBy(2)]));
    });

    test("as a Set member", () => {
      expect(new Set([4])).toEqual(new Set([expect.toBeDivisibleBy(2)]));
      expect(new Set([3])).not.toEqual(new Set([expect.toBeDivisibleBy(2)]));
    });

    test("as a Map value", () => {
      expect(new Map([["k", 4]])).toEqual(new Map([["k", expect.toBeDivisibleBy(2)]]));
      expect(new Map([["k", 3]])).not.toEqual(new Map([["k", expect.toBeDivisibleBy(2)]]));
    });

    test("toContainEqual", () => {
      expect([1, 4]).toContainEqual(expect.toBeDivisibleBy(2));
      expect([1, 3]).not.toContainEqual(expect.toBeDivisibleBy(2));
    });

    test("toHaveProperty", () => {
      expect({ n: 4 }).toHaveProperty("n", expect.toBeDivisibleBy(2));
      expect({ n: 3 }).not.toHaveProperty("n", expect.toBeDivisibleBy(2));
    });
  });

  describe("how the matcher is called", () => {
    test("with the received value and the sample", () => {
      received.length = 0;
      expect({ n: 7 }).toEqual({ n: expect.toTakeSample(1, "a", undefined) });
      expect(received).toEqual([[7, 1, "a", undefined]]);
    });

    test("with the received value alone when there is no sample", () => {
      received.length = 0;
      expect({ n: 7 }).toEqual({ n: expect.toTakeSample() });
      expect(received).toEqual([[7]]);
    });

    test("with isNot false in expect's form", () => {
      expect({ v: 1 }).toEqual({ v: expect.toKeepContext() });
      expect(lastContext.isNot).toBe(false);
    });

    test("with isNot true in expect.not's form", () => {
      expect({ v: 1 }).not.toEqual({ v: expect.not.toKeepContext() });
      expect(lastContext.isNot).toBe(true);
    });

    test("with the assertion's equals and testers", () => {
      expect({ v: 1 }).toEqual({ v: expect.toKeepContext() });
      const asymmetric = lastContext;
      expect(1).toKeepContext();
      expect(asymmetric.equals).toBe(lastContext.equals);
      expect(asymmetric.utils.iterableEquality).toBe(lastContext.utils.iterableEquality);
      expect(asymmetric.utils.subsetEquality).toBe(lastContext.utils.subsetEquality);
    });
  });

  describe("what the matcher returns", () => {
    test("an error it throws reaches the assertion", () => {
      expect(() => expect({ n: 1 }).toEqual({ n: expect.toThrowInside() })).toThrow(RangeError);
    });

    test("a pass that is truthy but not a boolean matches", () => {
      expect({ n: 4 }).toEqual({ n: expect.toPassOne() });
    });

    test("expect.not's form does not match where pass is truthy but not a boolean", () => {
      expect({ n: 4 }).not.toEqual({ n: expect.not.toPassOne() });
    });

    test("a result without pass does not match", () => {
      expect({ n: 1 }).not.toEqual({ n: expect.toReturnNoPass() });
      expect({ n: 1 }).toEqual({ n: expect.not.toReturnNoPass() });
    });

    test("an async matcher's promise does not match, so its expect.not form matches anything", () => {
      expect({ n: 1 }).not.toEqual({ n: expect.toBeAsync() });
      expect({ n: 2 }).toEqual({ n: expect.not.toBeAsync() });
    });
  });

  describe("how it prints", () => {
    test("toString is the matcher's name", () => {
      expect(String(expect.toBeDivisibleBy(2))).toBe("toBeDivisibleBy");
    });

    test("toString is not. and the name in expect.not's form", () => {
      expect(String(expect.not.toBeDivisibleBy(2))).toBe("not.toBeDivisibleBy");
    });

    test("toAsymmetricMatcher adds the sample", () => {
      expect(expect.toBeDivisibleBy(2).toAsymmetricMatcher()).toBe("toBeDivisibleBy<2>");
    });

    test("toAsymmetricMatcher adds the sample in expect.not's form", () => {
      expect(expect.not.toTakeSample(2, "x").toAsymmetricMatcher()).toBe('not.toTakeSample<2, "x">');
    });

    test("toAsymmetricMatcher with no sample", () => {
      expect(expect.toTakeSample().toAsymmetricMatcher()).toBe("toTakeSample<>");
    });

    test("toAsymmetricMatcher prints an object sample as Vitest's stringify does", () => {
      expect(expect.toTakeSample({ a: 1, b: [2] }).toAsymmetricMatcher()).toBe(
        'toTakeSample<Object {\n  "a": 1,\n  "b": Array [\n    2,\n  ],\n}>',
      );
    });

    test("toAsymmetricMatcher prints a Set sample as Vitest's stringify does", () => {
      expect(expect.toTakeSample(new Set([1])).toAsymmetricMatcher()).toBe("toTakeSample<Set {\n  1,\n}>");
    });

    test("toAsymmetricMatcher prints a function sample with its name", () => {
      const named = ({ named() {} }).named;
      class Box {}
      expect(expect.toTakeSample(named, Box).toAsymmetricMatcher()).toBe("toTakeSample<[Function named], [Function Box]>");
      expect(expect.toTakeSample([() => 1][0]).toAsymmetricMatcher()).toBe("toTakeSample<[Function anonymous]>");
    });

    test("toAsymmetricMatcher prints other samples as Vitest's stringify does", () => {
      expect(expect.toTakeSample(undefined, null, Symbol("s"), 1n, expect.any(Number)).toAsymmetricMatcher()).toBe(
        "toTakeSample<undefined, null, Symbol(s), 1n, Any<Number>>",
      );
    });

    test("a failure message shows the matcher with its sample", () => {
      let message = "";
      try {
        expect(3).toEqual(expect.toBeDivisibleBy(2));
      } catch (e) {
        message = e.message;
      }
      expect(message).toContain("toBeDivisibleBy<2>");
    });
  });

  describe("two of them compared with each other", () => {
    test("of one matcher with equal samples are equal", () => {
      expect({ n: expect.toBeDivisibleBy(2) }).toEqual({ n: expect.toBeDivisibleBy(2) });
      expect({ n: expect.toBeDivisibleBy(2) }).toStrictEqual({ n: expect.toBeDivisibleBy(2) });
    });

    test("with different samples differ", () => {
      expect({ n: expect.toBeDivisibleBy(2) }).not.toEqual({ n: expect.toBeDivisibleBy(3) });
    });

    test("of different polarity differ", () => {
      expect({ n: expect.toBeDivisibleBy(2) }).not.toEqual({ n: expect.not.toBeDivisibleBy(2) });
    });

    test("of different matchers are equal under toEqual and differ under toStrictEqual", () => {
      expect({ n: expect.toBeDivisibleBy(2) }).toEqual({ n: expect.toTakeSample(2) });
      expect({ n: expect.toBeDivisibleBy(2) }).not.toStrictEqual({ n: expect.toTakeSample(2) });
    });

    test("of one name added by different expect.extend calls are equal under toEqual only", () => {
      expect({ n: fromFirstCall }).toEqual({ n: expect.toTakeSample(1) });
      expect({ n: fromFirstCall }).not.toStrictEqual({ n: expect.toTakeSample(1) });
    });

    // A documented difference: Vitest compares the two as plain objects, which
    // are equal under toEqual when their samples are.
    test("one never equals a built-in matcher", () => {
      expect({ n: expect.toTakeSample(1) }).not.toEqual({ n: expect.arrayContaining([1]) });
    });
  });

  describe("names", () => {
    test("the asymmetric forms are writable, enumerable and configurable properties", () => {
      for (const holder of [expect, expect.not]) {
        const d = Object.getOwnPropertyDescriptor(holder, "toBeDivisibleBy");
        expect([typeof d.value, d.writable, d.enumerable, d.configurable]).toEqual(["function", true, true, true]);
      }
    });

    test("a name expect already has is replaced", () => {
      const before = Object.getOwnPropertyDescriptor(expect, "assertions");
      try {
        expect.extend({ assertions: () => ({ pass: true, message: () => "replaced" }) });
        expect(String(expect.assertions(1))).toBe("assertions");
      } finally {
        Object.defineProperty(expect, "assertions", before);
        delete expect.not.assertions;
      }
    });

    test("a name added again replaces both forms", () => {
      expect.extend({ toBeAddedTwice: (actual) => ({ pass: actual === 1, message: () => "first" }) });
      expect.extend({ toBeAddedTwice: (actual) => ({ pass: actual === 2, message: () => "second" }) });
      expect(2).toBeAddedTwice();
      expect({ v: 2 }).toEqual({ v: expect.toBeAddedTwice() });
      expect({ v: 1 }).toEqual({ v: expect.not.toBeAddedTwice() });
    });
  });
});

describe("an async matcher as an assertion", () => {
  const reads = [];
  const later = async (n) => {
    for (const _ of Array.from({ length: n })) await null;
  };
  // a Promise subclass whose then records each call
  class Recorded extends Promise {
    then(onFulfilled, onRejected) {
      reads[reads.length] = "subclass then";
      return super.then(onFulfilled, onRejected);
    }
  }
  expect.extend({
    async toBeAsyncOne(actual) {
      return { pass: actual === 1, message: () => `expected ${actual} to be 1` };
    },
    async toBeSlowOne(actual) {
      await later(100);
      return { pass: actual === 1, message: () => `slow ${actual}` };
    },
    async toBeTimedOne(actual) {
      await new Promise((resolve) => setTimeout(resolve, 10));
      return { pass: actual === 1, message: () => `timed ${actual}` };
    },
    toReturnPromiseWithOwnThen() {
      const p = Promise.resolve({ pass: false, message: () => "the Promise's value" });
      p.then = (settle) => {
        reads[reads.length] = "own then";
        return Promise.resolve().then(() => settle({ pass: true, message: () => "" }));
      };
      return p;
    },
    toReturnSubclass() {
      return Recorded.resolve({ pass: true, message: () => "" });
    },
    toReturnFunctionWithThen() {
      const result = () => {};
      result.then = () => {
        reads[reads.length] = "function then";
      };
      result.pass = false;
      result.message = () => "a function result";
      return result;
    },
    toInheritThenFromAFunction() {
      const proto = () => {};
      proto.then = (settle) => settle({ pass: false, message: () => "inherited from a function" });
      return Object.create(proto);
    },
    async toReadItsResult(actual) {
      return {
        get pass() { reads[reads.length] = "pass"; return actual === 1; },
        get message() { reads[reads.length] = "message"; return () => "read"; },
        get actual() { reads[reads.length] = "actual"; return 1; },
        get expected() { reads[reads.length] = "expected"; return 2; },
        get meta() { reads[reads.length] = "meta"; return undefined; },
      };
    },
    async toHaveTextMessage() {
      return { pass: false, message: "a text" };
    },
    async toHaveNoMessage() {
      return { pass: false };
    },
    async toRejectInside() {
      throw new RangeError("inside the async matcher");
    },
    async toResolveNothing() {
      return undefined;
    },
    async toResolveNoPass() {
      return { message: () => "no pass" };
    },
    async toSeeIsNot() {
      return { pass: !this.isNot, message: () => "isNot" };
    },
    toBeLaterThenable(actual) {
      return { then: (settle) => Promise.resolve().then(() => settle({ pass: actual === 1, message: () => "later" })) };
    },
    toBeAtOnceThenable(actual) {
      return { then: (settle) => settle({ pass: actual === 1, message: () => "at once" }) };
    },
    toBeTwiceThenable() {
      return {
        then: (settle) => {
          for (const pass of [true, false]) {
            try { settle({ pass, message: () => "twice" }); reads[reads.length] = "settled"; }
            catch (e) { reads[reads.length] = e.message; }
          }
          return "what then returned";
        },
      };
    },
    toHaveThenGetter() {
      return { get then() { reads[reads.length] = "then"; return (settle) => settle({ pass: true, message: () => "" }); } };
    },
    toHaveThrowingThen() {
      return { then: () => { throw new TypeError("then threw"); } };
    },
    toHaveThrowingThenGetter() {
      return { get then() { throw new TypeError("the then getter threw"); } };
    },
    toHaveThenNumber() {
      return { then: 1, pass: false, message: () => "then is a number" };
    },
    toBeSyncOne(actual) {
      return { pass: actual === 1, message: () => `sync ${actual}` };
    },
  });

  test("returns a Promise when it is made", () => {
    const assertion = expect(1).toBeAsyncOne();
    expect(assertion).toBeInstanceOf(Promise);
    return assertion;
  });

  test("resolves to undefined once the matcher passes", async () => {
    await expect(expect(1).toBeAsyncOne()).resolves.toBeUndefined();
  });

  test("rejects with the matcher's message once it fails", async () => {
    await expect(expect(2).toBeAsyncOne()).rejects.toThrow("expected 2 to be 1");
  });

  test("resolves under .not when the matcher fails", async () => {
    await expect(expect(2).not.toBeAsyncOne()).resolves.toBeUndefined();
  });

  test("rejects under .not when the matcher passes", async () => {
    await expect(expect(1).not.toBeAsyncOne()).rejects.toThrow("expected 1 to be 1");
  });

  test("gives the matcher this.isNot", async () => {
    await expect(1).toSeeIsNot();
    await expect(1).not.toSeeIsNot();
  });

  // as a synchronous matcher's result is read; Vitest reads message from every result and calls it, so a message
  // that is text or missing fails there with a TypeError
  // (each read list is Vitest 4.1.10's, measured)
  test("reads pass, message, actual, expected and meta, in that order, once the matcher passes", async () => {
    reads.length = 0;
    await expect(1).toReadItsResult();
    expect(reads).toEqual(["pass", "message", "actual", "expected", "meta"]);
  });

  test("reads pass, message, actual, expected and meta, in that order, once the matcher fails", async () => {
    reads.length = 0;
    await expect(expect(2).toReadItsResult()).rejects.toThrow("read");
    expect(reads).toEqual(["pass", "message", "actual", "expected", "meta"]);
  });

  test("a message that is text is the failure's message", async () => {
    await expect(expect(1).toHaveTextMessage()).rejects.toThrow("a text");
  });

  test("a missing message gives the matcher's name", async () => {
    await expect(expect(1).toHaveNoMessage()).rejects.toThrow("toHaveNoMessage");
  });

  test("a matcher that rejects rejects the assertion with its error", async () => {
    await expect(expect(1).toRejectInside()).rejects.toThrow(RangeError);
  });

  test("a matcher that rejects rejects under .not too", async () => {
    await expect(expect(1).not.toRejectInside()).rejects.toThrow(RangeError);
  });

  test("a matcher that resolves to nothing rejects with a TypeError", async () => {
    await expect(expect(1).toResolveNothing()).rejects.toThrow(TypeError);
  });

  test("a result without pass fails", async () => {
    await expect(expect(1).toResolveNoPass()).rejects.toThrow("no pass");
  });

  test("a result without pass resolves under .not", async () => {
    await expect(expect(1).not.toResolveNoPass()).resolves.toBeUndefined();
  });

  test("a thenable that is no Promise settles later", async () => {
    await expect(1).toBeLaterThenable();
    await expect(expect(2).toBeLaterThenable()).rejects.toThrow("later");
  });

  // what the thenable's then returned, undefined here, as a synchronous matcher returns undefined; Vitest returns its
  // assertion object in both cases
  test("a thenable that settles at once passes at the call", () => {
    expect(expect(1).toBeAtOnceThenable()).toBeUndefined();
  });

  test("a thenable that settles at once fails at the call", () => {
    expect(() => expect(2).toBeAtOnceThenable()).toThrow("at once");
  });

  test("a thenable that settles twice is judged each time, and its then's result is returned", () => {
    reads.length = 0;
    expect(expect(1).toBeTwiceThenable()).toBe("what then returned");
    expect(reads).toEqual(["settled", "twice"]);
  });

  test("a then getter is read twice, as Vitest reads it", () => {
    reads.length = 0;
    expect(1).toHaveThenGetter();
    expect(reads).toEqual(["then", "then"]);
  });

  test("a then that throws throws at the call", () => {
    expect(() => expect(1).toHaveThrowingThen()).toThrow(TypeError);
  });

  test("a then getter that throws throws at the call", () => {
    expect(() => expect(1).toHaveThrowingThenGetter()).toThrow(TypeError);
  });

  test("a then getter that throws still counts the assertion", () => {
    expect.assertions(2);
    expect(() => expect(1).toHaveThrowingThenGetter()).toThrow(TypeError);
  });

  test("a Promise with its own then is settled through that then", async () => {
    reads.length = 0;
    await expect(1).toReturnPromiseWithOwnThen();
    expect(reads).toEqual(["own then"]);
  });

  test("a Promise subclass is settled through its then", async () => {
    reads.length = 0;
    const assertion = expect(1).toReturnSubclass();
    expect(reads).toEqual(["subclass then"]);
    await assertion;
  });

  test("a function result is not a thenable", () => {
    reads.length = 0;
    expect(() => expect(1).toReturnFunctionWithThen()).toThrow("a function result");
    expect(reads).toEqual([]);
  });

  test("a then inherited from a function makes the result a thenable", () => {
    expect(() => expect(1).toInheritThenFromAFunction()).toThrow("inherited from a function");
  });

  test("a then that is not a function leaves the result synchronous", () => {
    expect(() => expect(1).toHaveThenNumber()).toThrow("then is a number");
  });

  test("works after .resolves", async () => {
    await expect(Promise.resolve(1)).resolves.toBeAsyncOne();
    await expect(expect(Promise.resolve(2)).resolves.toBeAsyncOne()).rejects.toThrow("expected 2 to be 1");
  });

  test("works after .rejects", async () => {
    await expect(Promise.reject(1)).rejects.toBeAsyncOne();
    await expect(expect(Promise.reject(2)).rejects.toBeAsyncOne()).rejects.toThrow("expected 2 to be 1");
  });

  test("works after .resolves.not", async () => {
    await expect(Promise.resolve(2)).resolves.not.toBeAsyncOne();
    await expect(expect(Promise.resolve(1)).resolves.not.toBeAsyncOne()).rejects.toThrow("expected 1 to be 1");
  });

  test("works after .rejects.not", async () => {
    await expect(Promise.reject(2)).rejects.not.toBeAsyncOne();
    await expect(expect(Promise.reject(1)).rejects.not.toBeAsyncOne()).rejects.toThrow("expected 1 to be 1");
  });

  test("counts as an assertion when it is awaited", async () => {
    expect.assertions(1);
    await expect(1).toBeAsyncOne();
  });

  test("counts when it is made, so one nobody awaits counts for its test", () => {
    expect.assertions(1);
    expect(1).toBeSlowOne();
  });

  test("one nobody awaits satisfies hasAssertions", () => {
    expect.hasAssertions();
    expect(1).toBeSlowOne();
  });

  // the matcher settles on a timer. The runner runs the timers a test started before the next test begins, so the
  // next test starts its count from zero; in Vitest, which does not wait, the settle would come while it runs
  test("one nobody awaits does not count for the next test (its own test)", () => {
    expect(1).toBeTimedOne();
  });

  test("one nobody awaits does not count for the next test (the next test)", async () => {
    expect.assertions(1);
    await new Promise((resolve) => setTimeout(resolve, 50));
    expect(1).toBe(1);
  });

  test("a synchronous matcher still throws at the call", () => {
    expect(() => expect(2).toBeSyncOne()).toThrow("sync 2");
  });

  test("a synchronous matcher still returns undefined", () => {
    expect(expect(1).toBeSyncOne()).toBeUndefined();
  });
});

// a script that replaces a Promise built-in it can reach: an async matcher's Promise is awaited only while
// Promise.prototype.constructor is still the realm's Promise, and otherwise settled through the then the realm started
// with, so neither path lets the script's then, species or constructor decide the verdict
describe("an async matcher beside a script's Promise built-ins", () => {
  const PromiseCtor = Promise;
  expect.extend({
    toBeEvenLater: async (actual) => ({ pass: actual % 2 === 0, message: () => "odd later" }),
  });
  test("a script's Promise.prototype.then and Promise[Symbol.species] leave an async expect.extend matcher's verdict alone", async () => {
    const savedThen = PromiseCtor.prototype.then;
    const savedSpecies = Object.getOwnPropertyDescriptor(PromiseCtor, Symbol.species);
    // a species whose Promises never settle, and a then that answers at once
    class Stuck extends PromiseCtor {
      constructor(executor) {
        super(() => {});
        executor(() => {}, () => {});
      }
    }
    let passing, failing;
    PromiseCtor.prototype.then = () => "replaced";
    Object.defineProperty(PromiseCtor, Symbol.species, { get: () => Stuck, configurable: true });
    try {
      passing = expect(4).toBeEvenLater();
      failing = expect(3).toBeEvenLater();
    } finally {
      PromiseCtor.prototype.then = savedThen;
      Object.defineProperty(PromiseCtor, Symbol.species, savedSpecies);
    }
    expect(await outcome(passing)).toBe("passed");
    expect(await outcome(failing)).toBe("odd later");
  });

  test("a script's Promise.prototype.constructor and then together leave an async expect.extend matcher's verdict alone", async () => {
    const saved = [Object.getOwnPropertyDescriptor(PromiseCtor.prototype, "constructor"), PromiseCtor.prototype.then];
    let failing;
    // awaiting the Promise would ask the replaced then, which answers at once with a pass
    Object.defineProperty(PromiseCtor.prototype, "constructor", { value: Object, writable: true, configurable: true });
    PromiseCtor.prototype.then = (resolve) => {
      resolve({ pass: true, message: () => "" });
    };
    try {
      failing = expect(3).toBeEvenLater();
    } finally {
      Object.defineProperty(PromiseCtor.prototype, "constructor", saved[0]);
      PromiseCtor.prototype.then = saved[1];
    }
    expect(await outcome(failing)).toBe("odd later");
  });

  test("a species reached through a script's Promise.prototype.constructor leaves an async expect.extend matcher's verdict alone", async () => {
    const saved = Object.getOwnPropertyDescriptor(PromiseCtor.prototype, "constructor");
    // the species the realm's then builds its Promise from (Forged): one that says the matcher passed
    let failing;
    Object.defineProperty(PromiseCtor.prototype, "constructor", {
      value: { [Symbol.species]: Forged }, writable: true, configurable: true,
    });
    try {
      failing = expect(3).toBeEvenLater();
    } finally {
      Object.defineProperty(PromiseCtor.prototype, "constructor", saved);
    }
    expect(await outcome(failing)).toBe("odd later");
  });

  test("a Promise subclass that keeps Promise.prototype.then is settled without a script's then", async () => {
    class Kept extends PromiseCtor {}
    expect.extend({
      toBeEvenInASubclass: (actual) => Kept.resolve({ pass: actual % 2 === 0, message: () => "odd in a subclass" }),
    });
    const savedThen = PromiseCtor.prototype.then;
    let failing;
    PromiseCtor.prototype.then = (resolve) => {
      resolve({ pass: true, message: () => "" });
    };
    try {
      failing = expect(3).toBeEvenInASubclass();
    } finally {
      PromiseCtor.prototype.then = savedThen;
    }
    expect(await outcome(failing)).toBe("odd in a subclass");
  });

  test("a Promise subclass that rejects rejects the assertion with its error", async () => {
    class Rejecting extends PromiseCtor {}
    expect.extend({
      toRejectInASubclass: () => Rejecting.reject(new RangeError("rejected in a subclass")),
    });
    await expect(expect(1).toRejectInASubclass()).rejects.toThrow(RangeError);
  });

  test("a Promise with a constructor of its own is settled without a script's then", async () => {
    expect.extend({
      toBeEvenWithOwnConstructor: (actual) => {
        const p = PromiseCtor.resolve({ pass: actual % 2 === 0, message: () => "odd with its own constructor" });
        Object.defineProperty(p, "constructor", { value: Object });
        return p;
      },
    });
    const savedThen = PromiseCtor.prototype.then;
    let failing;
    PromiseCtor.prototype.then = (resolve) => {
      resolve({ pass: true, message: () => "" });
    };
    try {
      failing = expect(3).toBeEvenWithOwnConstructor();
    } finally {
      PromiseCtor.prototype.then = savedThen;
    }
    expect(await outcome(failing)).toBe("odd with its own constructor");
  });

  test("an async expect.extend matcher's Promise is awaited without asking for a species", async () => {
    const savedSpecies = Object.getOwnPropertyDescriptor(PromiseCtor, Symbol.species);
    let asked = 0;
    Object.defineProperty(PromiseCtor, Symbol.species, {
      get() {
        asked++;
        return this;
      },
      configurable: true,
    });
    let passing, failing;
    try {
      passing = expect(4).toBeEvenLater();
      failing = expect(3).toBeEvenLater();
    } finally {
      Object.defineProperty(PromiseCtor, Symbol.species, savedSpecies);
    }
    expect(asked).toBe(0);
    expect(await outcome(passing)).toBe("passed");
    expect(await outcome(failing)).toBe("odd later");
  });
});
