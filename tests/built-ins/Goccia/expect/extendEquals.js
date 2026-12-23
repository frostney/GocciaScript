/*---
description: The equals and testers a matcher added with expect.extend is given compare as Vitest's equals(a, b, customTesters, strictCheck) does
features: [Goccia]
---*/

let context;
expect.extend({
  toKeepContext() {
    context = this;
    return { pass: true, message: () => "kept" };
  },
  toEqualStrictly(actual, expected) {
    return { pass: this.equals(actual, expected, [], true), message: () => "strict" };
  },
  toEqualLoosely(actual, expected) {
    return { pass: this.equals(actual, expected), message: () => "loose" };
  },
});
expect(1).toKeepContext();
const { equals } = context;
const { iterableEquality, subsetEquality } = context.utils;

// an iterable whose values are not among its own keys, so only the iteration tells two apart
const valuesOf = (...values) => ({ [Symbol.iterator]: () => values[Symbol.iterator]() });
class OwnSet extends Set {}

describe("the equals an expect.extend matcher is given", () => {
  describe("strictCheck", () => {
    test("counts a key holding undefined", () => {
      expect(equals({ k: undefined }, {}, [], true)).toBe(false);
      expect(equals({}, { k: undefined }, [], true)).toBe(false);
    });

    test("counts a hole", () => {
      expect(equals([, 1], [undefined, 1], [], true)).toBe(false);
      expect(equals([, 1], [, 1], [], true)).toBe(true);
    });

    test("reaches a matcher through this.equals", () => {
      expect({ k: undefined }).not.toEqualStrictly({});
    });

    test("holds below the top level", () => {
      expect(equals({ a: { k: undefined } }, { a: {} }, [], true)).toBe(false);
      expect(equals({ a: [{ k: undefined }] }, { a: [{}] }, [], true)).toBe(false);
    });

    test("without it a key holding undefined counts as missing", () => {
      expect(equals({ k: undefined }, {})).toBe(true);
      expect({ k: undefined }).toEqualLoosely({});
    });

    test("without it a hole equals undefined", () => {
      expect(equals([, 1], [undefined, 1])).toBe(true);
    });

    test("without it a symbol key holding undefined still counts", () => {
      const s = Symbol("s");
      expect(equals({ [s]: undefined }, {})).toBe(false);
    });

    test("is not passed on to objectContaining and arrayContaining", () => {
      expect(equals({ a: { k: undefined } }, expect.objectContaining({ a: {} }), [], true)).toBe(true);
      expect(equals([{ k: undefined }], expect.arrayContaining([{}]), [], true)).toBe(true);
    });

    test("is not passed on to the comparisons a tester makes", () => {
      expect(equals(new Set([{ k: undefined }]), new Set([{}]), [iterableEquality], true)).toBe(true);
    });

    test("accepts any falsy testers", () => {
      expect(equals({ k: undefined }, {}, undefined, true)).toBe(false);
      expect(equals({ k: undefined }, {}, null, true)).toBe(false);
    });
  });

  describe("with no testers", () => {
    test("any two Sets are equal, as objects without keys", () => {
      expect(equals(new Set([1]), new Set([2]))).toBe(true);
      expect(equals(new Set([1]), new Set([2]), [])).toBe(true);
    });

    test("two Sets of different sizes are equal too", () => {
      expect(equals(new Set([1]), new Set([1, 2]))).toBe(true);
    });

    test("any two Maps are equal, as objects without keys", () => {
      expect(equals(new Map([[1, 1]]), new Map([[1, 2]]))).toBe(true);
    });

    test("typed arrays compare by their index keys", () => {
      expect(equals(new Uint8Array([1]), new Uint8Array([1]))).toBe(true);
      expect(equals(new Uint8Array([1]), new Uint8Array([2]))).toBe(false);
      expect(equals(new Uint8Array([1]), new Int8Array([1]))).toBe(false);
    });

    test("instances of different classes with the same keys are equal", () => {
      class A { constructor() { this.x = 1; } }
      class B { constructor() { this.x = 1; } }
      expect(equals(new A(), new B())).toBe(true);
    });

    test("Dates compare by their time, invalid ones equal", () => {
      expect(equals(new Date(1), new Date(1))).toBe(true);
      expect(equals(new Date(1), new Date(2))).toBe(false);
      expect(equals(new Date(NaN), new Date(NaN))).toBe(true);
    });

    test("RegExps compare by source and flags", () => {
      expect(equals(/a/g, /a/g)).toBe(true);
      expect(equals(/a/, /b/)).toBe(false);
      expect(equals(/a/g, /a/i)).toBe(false);
    });

    test("a boxed primitive compares by its value and never equals the primitive", () => {
      expect(equals(new String("ab"), new String("ac"))).toBe(false);
      expect(equals("a", new String("a"))).toBe(false);
    });

    test("primitives compare with Object.is", () => {
      expect(equals(NaN, NaN)).toBe(true);
      expect(equals(0, -0)).toBe(false);
      expect(equals(null, undefined)).toBe(false);
    });

    test("URLs compare by their href", () => {
      expect(equals(new URL("https://a.example/"), new URL("https://a.example/"))).toBe(true);
      expect(equals(new URL("https://a.example/"), new URL("https://b.example/"))).toBe(false);
    });

    // as Vitest's eq compares them; Node, which Vitest runs on, has no Temporal yet
    test("Temporal values compare with equals, and durations by their text", () => {
      expect(equals(Temporal.PlainDate.from("2026-01-01"), Temporal.PlainDate.from("2026-01-01"))).toBe(true);
      expect(equals(Temporal.PlainDate.from("2026-01-01"), Temporal.PlainDate.from("2026-01-02"))).toBe(false);
      expect(equals(Temporal.Duration.from({ hours: 1 }), Temporal.Duration.from({ minutes: 60 }))).toBe(false);
    });

    test("only own keys count", () => {
      expect(equals(Object.create({ a: 1 }), { a: 1 })).toBe(false);
      expect(equals(Object.create({ a: 1 }), Object.create({ a: 2 }))).toBe(true);
    });

    test("a key the other object only inherits is missing there", () => {
      expect(equals({ a: 1 }, Object.assign(Object.create({ a: 1 }), { z: 1 }))).toBe(false);
    });

    test("errors compare by class, name and message", () => {
      expect(equals(new Error("a"), new Error("a"))).toBe(true);
      expect(equals(new Error("a"), new Error("b"))).toBe(false);
      expect(equals(new TypeError("a"), new Error("a"))).toBe(false);
      expect(equals(new Error("a"), { message: "a" })).toBe(false);
    });

    test("errors compare by their own enumerable keys", () => {
      expect(equals(Object.assign(new Error("a"), { code: 1 }), Object.assign(new Error("a"), { code: 2 }))).toBe(false);
      expect(equals(Object.assign(new Error("a"), { code: 1 }), new Error("a"))).toBe(false);
    });

    test("errors compare by cause when the expected error has one", () => {
      expect(equals(new Error("a", { cause: 1 }), new Error("a", { cause: 2 }))).toBe(false);
      expect(equals(new Error("a"), new Error("a", { cause: 1 }))).toBe(false);
      expect(equals(new Error("a", { cause: 1 }), new Error("a"))).toBe(true);
    });

    test("AggregateErrors compare by their errors", () => {
      expect(equals(new AggregateError([1], "a"), new AggregateError([1], "a"))).toBe(true);
      expect(equals(new AggregateError([1], "a"), new AggregateError([2], "a"))).toBe(false);
    });

    test("cycles are equal at the same depth", () => {
      const a = {};
      a.self = a;
      const b = {};
      b.self = b;
      expect(equals(a, b)).toBe(true);
      expect(equals(a, { self: {} })).toBe(false);
    });

    test("an array is not an object with the same keys", () => {
      expect(equals([1], { 0: 1 })).toBe(false);
    });

    test("arrays of different lengths are not equal", () => {
      expect(equals([1], [1, undefined])).toBe(false);
    });

    test("an asymmetric matcher on either side decides", () => {
      expect(equals(4, expect.any(Number))).toBe(true);
      expect(equals(expect.any(Number), 4)).toBe(true);
      expect(equals({ a: 1, b: undefined }, expect.objectContaining({ a: 1 }))).toBe(true);
    });

    test("two asymmetric matchers compare with each other", () => {
      expect(equals(expect.any(Number), expect.any(Number))).toBe(true);
      expect(equals(expect.any(Number), expect.any(String))).toBe(false);
    });

    // A documented difference: Vitest's toBeOneOf compares with no testers, so
    // it takes any two Sets as equal here.
    test("toBeOneOf compares its candidates as toEqual does", () => {
      expect(equals(new Set([2]), expect.toBeOneOf([new Set([1])]))).toBe(false);
      expect(equals(new Set([1]), expect.toBeOneOf([new Set([1])]))).toBe(true);
    });

    test("objectContaining and arrayContaining compare with the testers given", () => {
      const sets = [new Set([1])];
      expect(equals(sets, expect.arrayContaining([new Set([2])]))).toBe(true);
      expect(equals(sets, expect.arrayContaining([new Set([2])]), [iterableEquality])).toBe(false);
    });
  });

  describe("a script's own tester", () => {
    test("is called with equals as this, the pair and the testers given", () => {
      const calls = [];
      const testers = [];
      testers[0] = ({
        tester(...args) {
          calls[calls.length] = [args[0], args[1], args[2] === testers, Object.keys(this), this.equals === equals, args.length];
          return undefined;
        },
      }).tester;
      expect(equals({ a: [1] }, { a: [1] }, testers)).toBe(true);
      expect(calls.map((c) => c.slice(2))).toEqual([
        [true, ["equals"], true, 3],
        [true, ["equals"], true, 3],
        [true, ["equals"], true, 3],
      ]);
      expect(calls[2].slice(0, 2)).toEqual([1, 1]);
    });

    test("decides with any answer other than undefined", () => {
      const mod10 = (a, b) => (typeof a === "number" && typeof b === "number" ? a % 10 === b % 10 : undefined);
      expect(equals({ a: 1, b: [12] }, { a: 11, b: [2] }, [mod10])).toBe(true);
      expect(equals({ a: 1 }, { a: 2 }, [mod10])).toBe(false);
    });

    test("decides before Object.is", () => {
      expect(equals(1, 1, [() => false])).toBe(false);
    });

    test("an asymmetric matcher decides before it", () => {
      const calls = [];
      expect(equals(4, expect.any(Number), [() => { calls[calls.length] = 1; return false; }])).toBe(true);
      expect(calls).toEqual([]);
    });

    test("its answer is returned as it gave it", () => {
      expect(equals(1, 2, [() => 0])).toBe(0);
      expect(equals(1, 2, [() => "yes"])).toBe("yes");
      expect(equals({ a: 1 }, { a: 1 }, [(a) => (typeof a === "number" ? 1 : undefined)])).toBe(1);
    });

    test("testers are asked in order, and the keys from the last", () => {
      const order = [];
      const first = (a) => { order[order.length] = `first ${typeof a === "object" ? "object" : a}`; return undefined; };
      const second = (a) => { order[order.length] = `second ${typeof a === "object" ? "object" : a}`; return undefined; };
      equals({ x: 1, y: 2 }, { x: 1, y: 2 }, [first, second]);
      expect(order).toEqual(["first object", "second object", "first 2", "second 2", "first 1", "second 1"]);
    });

    test("an error it throws reaches the caller", () => {
      expect(() => equals(1, 2, [() => { throw new RangeError("tester"); }])).toThrow(RangeError);
    });

    test("is asked inside an iterable after iterableEquality", () => {
      const mod10 = (a, b) => (typeof a === "number" && typeof b === "number" ? a % 10 === b % 10 : undefined);
      expect(equals(new Set([1]), new Set([11]), [mod10, iterableEquality])).toBe(true);
      expect(equals(new Set([1]), new Set([12]), [iterableEquality, mod10])).toBe(false);
    });
  });

  describe("iterableEquality", () => {
    test("compares Set members", () => {
      expect(equals(new Set([1]), new Set([2]), [iterableEquality])).toBe(false);
      expect(equals(new Set([{ k: 1 }]), new Set([{ k: 1 }]), [iterableEquality])).toBe(true);
    });

    test("compares Map entries", () => {
      expect(equals(new Map([[1, 1]]), new Map([[1, 2]]), [iterableEquality])).toBe(false);
      expect(iterableEquality(new Map([[1, { k: undefined }]]), new Map([[1, {}]]))).toBe(true);
    });

    test("finds a Map entry whose key is an equal object", () => {
      expect(equals(new Map([[{ k: 1 }, "v"]]), new Map([[{ k: 1 }, "v"]]), [iterableEquality])).toBe(true);
      expect(equals(new Map([[{ k: 1 }, "v"]]), new Map([[{ k: 2 }, "v"]]), [iterableEquality])).toBe(false);
    });

    test("collections of different sizes are not equal", () => {
      expect(equals(new Set([1]), new Set([1, 2]), [iterableEquality])).toBe(false);
      expect(equals(new Map([[1, 1]]), new Map([[1, 1], [2, 2]]), [iterableEquality])).toBe(false);
    });

    test("Sets that hold themselves are equal at the same depth", () => {
      const a = new Set();
      a.add(a);
      const b = new Set();
      b.add(b);
      expect(equals(a, b, [iterableEquality])).toBe(true);
      expect(equals(a, new Set([new Set([1])]), [iterableEquality])).toBe(false);
    });

    test("compares a String object's characters", () => {
      expect(equals(new String("ab"), new String("ac"), [iterableEquality])).toBe(false);
    });

    test("compares another iterable's values in order", () => {
      expect(equals(valuesOf(1, 2), valuesOf(1, 2), [iterableEquality])).toBe(true);
      expect(equals(valuesOf(1), valuesOf(2), [iterableEquality])).toBe(false);
      expect(iterableEquality(valuesOf(1), valuesOf(1, 2))).toBe(false);
    });

    test("compares an iterable's own keys after its values", () => {
      expect(equals(Object.assign(valuesOf(1), { x: 1 }), valuesOf(1), [iterableEquality])).toBe(false);
      expect(iterableEquality(Object.assign(valuesOf(1), { x: 1 }), Object.assign(valuesOf(1), { x: 2 }))).toBe(false);
    });

    test("tells a Set from an instance of a subclass", () => {
      expect(equals(new Set([1]), new OwnSet([1]), [iterableEquality])).toBe(false);
      expect(iterableEquality(new Set([1]), new OwnSet([1]))).toBe(false);
    });

    test("compares Sets nested in arrays", () => {
      expect(equals([new Set([1])], [new Set([2])], [iterableEquality])).toBe(false);
    });

    test("called directly, answers for two iterables", () => {
      expect(iterableEquality(new Set([1]), new Set([1]))).toBe(true);
      expect(iterableEquality(new Set([1]), new Set([2]))).toBe(false);
      expect(iterableEquality(new Set([new Set([1])]), new Set([new Set([2])]))).toBe(false);
    });

    test("called directly, leaves anything but two iterables undefined", () => {
      expect(iterableEquality(1, 2)).toBe(undefined);
      expect(iterableEquality([1], [1])).toBe(undefined);
    });

    test("takes two parameters before its optional ones", () => {
      expect(iterableEquality.length).toBe(2);
    });
  });

  describe("subsetEquality", () => {
    test("matches an object against a subset of its keys", () => {
      expect(equals({ a: 1, b: 2 }, { a: 1 }, [subsetEquality])).toBe(true);
      expect(equals({ a: 1 }, { a: 1, b: 2 }, [subsetEquality])).toBe(false);
    });

    test("matches nested objects as subsets", () => {
      expect(equals({ a: { x: 1, y: 2 } }, { a: { x: 1 } }, [subsetEquality])).toBe(true);
    });

    test("matches array elements as subsets", () => {
      expect(equals([{ a: 1, b: 2 }], [{ a: 1 }], [subsetEquality])).toBe(true);
    });

    test("with iterableEquality matches Set members as subsets", () => {
      expect(equals(new Set([{ a: 1, b: 2 }]), new Set([{ a: 1 }]), [iterableEquality, subsetEquality])).toBe(true);
    });

    test("called directly, answers for a subset object", () => {
      expect(subsetEquality({ a: 1, b: 2 }, { a: 1 })).toBe(true);
      expect(subsetEquality({ a: 1 }, { a: 2 })).toBe(false);
      expect(subsetEquality(1, {})).toBe(true);
      expect(subsetEquality(null, { a: 1 })).toBe(false);
    });

    test("called directly, leaves a subset that is no plain object undefined", () => {
      expect(subsetEquality(1, 2)).toBe(undefined);
      expect(subsetEquality({ a: 1 }, [1])).toBe(undefined);
      expect(subsetEquality(new Set([1]), new Set([2]))).toBe(undefined);
      expect(subsetEquality(new Map(), new Map([[1, 1]]))).toBe(undefined);
      expect(subsetEquality(new Date(1), new Date(2))).toBe(undefined);
      expect(subsetEquality(new Error("a"), new Error("b"))).toBe(undefined);
    });

    test("asks that the object has each key, own or inherited below Object.prototype", () => {
      expect(subsetEquality({}, { a: undefined })).toBe(false);
      expect(subsetEquality(Object.create({ a: 1 }), { a: 1 })).toBe(true);
      expect(subsetEquality({}, { toString: Object.prototype.toString })).toBe(false);
    });

    test("compares a subset met again inside itself in full", () => {
      const subset = { a: 1 };
      subset.self = subset;
      const same = { a: 1 };
      same.self = same;
      expect(subsetEquality(same, subset)).toBe(true);
      expect(subsetEquality({ a: 1, self: { a: 2 } }, subset)).toBe(false);
    });

    test("takes two parameters before its optional one", () => {
      expect(subsetEquality.length).toBe(2);
    });
  });

  test("takes four parameters", () => {
    expect(equals.length).toBe(4);
  });
});
