/*---
description: A matcher added with expect.extend is an assertion and, on expect and expect.not, an asymmetric matcher, as in Vitest
features: [Goccia]
---*/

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
