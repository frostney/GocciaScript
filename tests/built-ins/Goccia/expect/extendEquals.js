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
      expect({ k: undefined }).not.toEqualStrictly({});
      expect({}).not.toEqualStrictly({ k: undefined });
    });

    test("counts a hole", () => {
      expect([, 1]).not.toEqualStrictly([undefined, 1]);
      expect([, 1]).toEqualStrictly([, 1]);
    });

    test("holds below the top level", () => {
      expect(equals({ a: { k: undefined } }, { a: {} }, [], true)).toBe(false);
      expect(equals({ a: [{ k: undefined }] }, { a: [{}] }, [], true)).toBe(false);
    });

    test("without it a key holding undefined counts as missing", () => {
      expect({ k: undefined }).toEqualLoosely({});
      expect(equals([, 1], [undefined, 1])).toBe(true);
    });

    test("without it a symbol key holding undefined still counts", () => {
      const s = Symbol("s");
      expect(equals({ [s]: undefined }, {})).toBe(false);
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

    test("values of a class compare by what they hold", () => {
      expect(equals(new Date(1), new Date(1))).toBe(true);
      expect(equals(new Date(1), new Date(2))).toBe(false);
      expect(equals(/a/g, /a/i)).toBe(false);
      expect(equals(new String("ab"), new String("ac"))).toBe(false);
      expect(equals("a", new String("a"))).toBe(false);
      expect(equals(NaN, NaN)).toBe(true);
      expect(equals(0, -0)).toBe(false);
      expect(equals(null, undefined)).toBe(false);
    });

    test("errors compare by class, name, message and own keys", () => {
      expect(equals(new Error("a"), new Error("a"))).toBe(true);
      expect(equals(new Error("a"), new Error("b"))).toBe(false);
      expect(equals(new TypeError("a"), new Error("a"))).toBe(false);
      expect(equals(new Error("a"), { message: "a" })).toBe(false);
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
      expect(equals([1], [1, undefined])).toBe(false);
    });

    test("an asymmetric matcher on either side decides", () => {
      expect(equals(4, expect.any(Number))).toBe(true);
      expect(equals(expect.any(Number), 4)).toBe(true);
      expect(equals({ a: 1, b: undefined }, expect.objectContaining({ a: 1 }))).toBe(true);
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

    test("called directly, answers for two iterables and leaves anything else undefined", () => {
      expect(iterableEquality(new Set([1]), new Set([1]))).toBe(true);
      expect(iterableEquality(new Set([1]), new Set([2]))).toBe(false);
      expect(iterableEquality(new Set([new Set([1])]), new Set([new Set([2])]))).toBe(false);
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

    test("matches nested objects and array elements as subsets", () => {
      expect(equals({ a: { x: 1, y: 2 } }, { a: { x: 1 } }, [subsetEquality])).toBe(true);
      expect(equals([{ a: 1, b: 2 }], [{ a: 1 }], [subsetEquality])).toBe(true);
    });

    test("with iterableEquality matches Set members as subsets", () => {
      expect(equals(new Set([{ a: 1, b: 2 }]), new Set([{ a: 1 }]), [iterableEquality, subsetEquality])).toBe(true);
    });

    test("called directly, answers for a subset object and leaves anything else undefined", () => {
      expect(subsetEquality({ a: 1, b: 2 }, { a: 1 })).toBe(true);
      expect(subsetEquality({ a: 1 }, { a: 2 })).toBe(false);
      expect(subsetEquality(1, {})).toBe(true);
      expect(subsetEquality(null, { a: 1 })).toBe(false);
      expect(subsetEquality(1, 2)).toBe(undefined);
      expect(subsetEquality({ a: 1 }, [1])).toBe(undefined);
    });

    test("asks that the object has each key, own or inherited", () => {
      expect(subsetEquality({}, { a: undefined })).toBe(false);
      expect(subsetEquality(Object.create({ a: 1 }), { a: 1 })).toBe(true);
    });

    test("takes two parameters before its optional one", () => {
      expect(subsetEquality.length).toBe(2);
    });
  });

  test("takes four parameters", () => {
    expect(equals.length).toBe(4);
  });
});
