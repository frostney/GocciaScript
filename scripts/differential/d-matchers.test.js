// Differential suite D — matcher semantics. Vitest is the ground truth here:
// goccia's expect targets it as an exact drop-in, and a 223-probe audit found bun
// disagreeing with vitest on 30 of 178 matcher probes, so bun is advisory for
// this differential suite and never decides what an assertion below should say.

describe("deep equality semantics", () => {
  test("toEqual ignores explicit-undefined properties", () => {
    expect({ a: 1, b: undefined }).toEqual({ a: 1 });
  });

  test("toStrictEqual distinguishes explicit-undefined properties", () => {
    expect({ a: 1, b: undefined }).not.toStrictEqual({ a: 1 });
  });

  test("toEqual on Map and Set contents", () => {
    expect(new Map([["k", [1, 2]]])).toEqual(new Map([["k", [1, 2]]]));
    expect(new Set([1, 2])).toEqual(new Set([2, 1]));
  });

  test("toStrictEqual reads an accessor-backed constructor", () => {
    // The strict type check compares `actual.constructor` against
    // `expected.constructor` as ordinary property reads, so a prototype
    // accessor runs inside the matcher. Pinned here because the alternative
    // (a type identity resolved without reading the property) is a
    // plausible-looking change that would silently diverge from vitest.
    class Fresh {
      constructor(x) {
        this.x = x;
      }
    }
    Object.defineProperty(Fresh.prototype, "constructor", {
      get() {
        return { fresh: true };
      },
      configurable: true,
    });
    expect(new Fresh(1)).not.toStrictEqual(new Fresh(1));
    expect(new Fresh(1)).toEqual({ x: 1 });

    class Stable {
      constructor(x) {
        this.x = x;
      }
    }
    Object.defineProperty(Stable.prototype, "constructor", {
      get() {
        return Stable;
      },
      configurable: true,
    });
    expect(new Stable(1)).toStrictEqual(new Stable(1));
    expect(new Stable(1)).not.toStrictEqual({ x: 1 });
  });

  test("toEqual distinguishes Map from plain object", () => {
    expect(new Map([["a", 1]])).not.toEqual({ a: 1 });
  });

  test("toEqual distinguishes -0 from 0", () => {
    expect([-0]).not.toEqual([0]);
  });

  test("toEqual on NaN", () => {
    expect({ v: NaN }).toEqual({ v: NaN });
  });

  test("toEqual across class instances vs literals", () => {
    class P {
      constructor(x) {
        this.x = x;
      }
    }
    expect(new P(1)).toEqual({ x: 1 });
    expect(new P(1)).not.toStrictEqual({ x: 1 });
  });

  test("sparse vs dense arrays under toStrictEqual", () => {
    // eslint-disable-next-line no-sparse-arrays
    expect([1, , 3]).not.toStrictEqual([1, undefined, 3]);
  });
});

describe("error equality", () => {
  test("errors compare on name and message", () => {
    expect(new Error("a")).toEqual(new Error("a"));
    expect(new Error("a")).not.toEqual(new Error("b"));
    expect(new TypeError("m")).not.toEqual(new Error("m"));
  });

  test("errors compare on own enumerable properties", () => {
    const withCode = new Error("m");
    withCode.code = 1;
    const sameCode = new Error("m");
    sameCode.code = 1;
    const otherCode = new Error("m");
    otherCode.code = 2;

    expect(withCode).toEqual(sameCode);
    expect(withCode).not.toEqual(otherCode);
    expect(withCode).not.toEqual(new Error("m"));
  });

  test("an error never equals a plain object", () => {
    expect(new Error("a")).not.toEqual({});
    expect(new Error("a")).not.toEqual({ message: "a" });
    expect(new Error("a")).not.toEqual({ name: "Error", message: "a" });
    expect({}).not.toEqual(new Error("a"));
  });

  test("error subclasses key on name, not on the class", () => {
    class CustomError extends Error {}
    class NamedError extends Error {
      constructor(message) {
        super(message);
        this.name = "NamedError";
      }
    }

    // Under .toEqual() an error is keyed on `name`, so a subclass that leaves
    // `name` alone is indistinguishable from a plain Error. .toStrictEqual()
    // makes no exception for errors: its constructor check applies to them too.
    expect(new CustomError("m")).toEqual(new Error("m"));
    expect(new CustomError("m")).not.toStrictEqual(new Error("m"));
    expect(new NamedError("m")).not.toEqual(new Error("m"));
    expect(new TypeError("m")).not.toStrictEqual(new Error("m"));
  });

  test("cause participates in equality, asymmetrically", () => {
    expect(new Error("m", { cause: "c" })).toEqual(new Error("m", { cause: "c" }));
    expect(new Error("m", { cause: "c" })).not.toEqual(new Error("m", { cause: "d" }));
    // `cause` is only compared when the *expected* error has one, so an
    // actual-only cause is ignored and the same pair reversed is not equal.
    expect(new Error("m", { cause: "c" })).toEqual(new Error("m"));
    expect(new Error("m")).not.toEqual(new Error("m", { cause: "c" }));
    expect(new Error("m", { cause: { a: 1 } })).toEqual(
      new Error("m", { cause: { a: 1 } }),
    );
  });

  test("a cyclic cause chain terminates", () => {
    const left = new Error("m");
    left.cause = left;
    const right = new Error("m");
    right.cause = right;

    expect(left).toEqual(right);
  });

  test("errors nested in containers", () => {
    expect([new Error("x")]).toEqual([new Error("x")]);
    expect([new Error("x")]).not.toEqual([new Error("y")]);
    expect(new Set([new Error("x")])).toEqual(new Set([new Error("x")]));
    expect(new Map([["k", new Error("x")]])).toEqual(
      new Map([["k", new Error("x")]]),
    );
    expect([new Error("x")]).toContainEqual(new Error("x"));
  });

  test("error-ness comes from the error slot, not the prototype chain", () => {
    expect(Object.create(Error.prototype)).toEqual({});
    expect(Object.setPrototypeOf({}, Error.prototype)).toEqual({});
    expect(Object.create(Error.prototype)).not.toEqual(new Error(""));
  });

  test("a present-but-undefined cause reads as absent to both matchers", () => {
    expect(new Error("m", { cause: undefined })).toEqual(new Error("m"));
    expect(new Error("m")).toEqual(new Error("m", { cause: undefined }));
    // An expected cause of `undefined` is not a defined cause, so the
    // asymmetric check skips it under .toStrictEqual() as well.
    expect(new Error("m", { cause: undefined })).toStrictEqual(new Error("m"));
  });

  test("name is compared by value, never stringified", () => {
    const undefinedName = new Error("m");
    Object.setPrototypeOf(
      undefinedName,
      Object.create(Error.prototype, { name: { value: undefined } }),
    );
    const emptyName = new Error("m");
    Object.setPrototypeOf(
      emptyName,
      Object.create(Error.prototype, { name: { value: "" } }),
    );
    expect(undefinedName).not.toEqual(emptyName);

    let calls = 0;
    const shared = Object.create(Error.prototype, {
      name: {
        value: {
          toString: () => {
            calls = calls + 1;
            throw new RangeError("boom");
          },
        },
      },
    });
    const left = new Error("m");
    Object.setPrototypeOf(left, shared);
    const right = new Error("m");
    Object.setPrototypeOf(right, shared);
    expect(left).toEqual(right);
    expect(calls).toBe(0);
  });

  test("an AggregateError nested inside a cause", () => {
    // `errors` participates whenever both sides are AggregateErrors, and a
    // cause is compared with the same rule as a top-level error.
    expect(
      new Error("m", { cause: new AggregateError([new Error("x")], "agg") }),
    ).not.toEqual(
      new Error("m", { cause: new AggregateError([new Error("y")], "agg") }),
    );
    expect(
      new Error("m", { cause: new AggregateError([new Error("x")], "agg") }),
    ).toEqual(
      new Error("m", { cause: new AggregateError([new Error("x")], "agg") }),
    );
  });

  test("toMatchObject subsets the container, not the errors inside it", () => {
    // An empty expected object constrains nothing, but two errors are compared
    // by the error rule rather than by subset.
    expect({ e: new Error("x") }).not.toMatchObject({ e: new Error("y") });
    expect({ e: new Error("x") }).toMatchObject({ e: {} });
    expect({ e: new Error("x") }).toMatchObject({ e: new Error("x") });
  });

  test("a DOMException is not equal to an Error with the same name and message", () => {
    // DOMException's name, message and code are prototype getters, not own
    // properties: the kind of error (Object.prototype.toString) tells them apart.
    expect(new DOMException("m")).not.toEqual(new Error("m"));
  });

  test("an Error is not equal to a DOMException with the same name and message", () => {
    expect(new Error("m")).not.toEqual(new DOMException("m"));
  });

  test("two DOMExceptions with different names are not equal", () => {
    expect(new DOMException("m", "AbortError")).not.toEqual(new DOMException("m", "TimeoutError"));
  });

  test("two DOMExceptions with the same name and message are equal", () => {
    expect(new DOMException("m", "AbortError")).toEqual(new DOMException("m", "AbortError"));
  });

  test("toMatchObject reads a getter a class defines on its prototype", () => {
    class Box {
      get size() {
        return 3;
      }
    }
    expect(new Box()).toMatchObject({ size: 3 });
  });

  test("toMatchObject reads a DOMException's name, message and code", () => {
    expect(new DOMException("m", "AbortError")).toMatchObject({ name: "AbortError", message: "m", code: 20 });
  });

  test("toMatchObject rejects a DOMException's code that differs", () => {
    expect(new DOMException("m", "AbortError")).not.toMatchObject({ code: 8 });
  });

  test("toMatchObject does not read Object.prototype", () => {
    expect({}).not.toMatchObject({ toString: Object.prototype.toString });
  });

  test("toMatchObject does not read through a function in the prototype chain", () => {
    const f = () => {};
    f.x = 1;
    expect(Object.create(f)).not.toMatchObject({ x: 1 });
  });

  test("toMatchObject does not read a key a received function inherits", () => {
    const f = () => {};
    Object.setPrototypeOf(f, { x: 1 });
    expect(f).not.toMatchObject({ x: 1 });
  });

  test("toMatchObject reads a key inherited from a null-prototype object", () => {
    const base = Object.assign(Object.create(null), { x: 1 });
    expect(Object.create(base)).toMatchObject({ x: 1 });
  });

  test("toMatchObject reads an own key of a null-prototype object", () => {
    expect(Object.assign(Object.create(null), { x: 1 })).toMatchObject({ x: 1 });
  });

  test("toMatchObject does not read through a function in the chain of a nested value", () => {
    const f = () => {};
    f.x = 1;
    expect({ v: Object.create(f) }).not.toMatchObject({ v: { x: 1 } });
  });

  test("toMatchObject does not read a property of a string a shape describes", () => {
    expect({ s: "abc" }).not.toMatchObject({ s: { length: 3 } });
  });
});

// vitest's subsetEquality requires every key of an expected object with
// every(), which holds for no keys whatever the received value is; arrays,
// Sets, Maps, Dates and errors are not such shapes, and its loose comparison
// counts an undefined array element, or a String object's own entry holding
// undefined, as a missing key.
describe("toMatchObject with a shape without keys and a value that is not an object", () => {
  class Empty {}

  test("a number matches {} at the top", () => {
    expect(0).toMatchObject({});
  });

  test("null matches {} at the top", () => {
    expect(null).toMatchObject({});
  });

  test("undefined matches {} at the top", () => {
    expect(undefined).toMatchObject({});
  });

  test("the negated form fails for a primitive", () => {
    expect(() => expect("x").not.toMatchObject({})).toThrow(Error);
  });

  test("a string matches {} under a key", () => {
    expect({ a: "x" }).toMatchObject({ a: {} });
  });

  test("null matches {} under a key", () => {
    expect({ a: null }).toMatchObject({ a: {} });
  });

  test("undefined held by a key matches {}", () => {
    expect({ a: undefined }).toMatchObject({ a: {} });
  });

  test("a number matches {} as an array element", () => {
    expect([1]).toMatchObject([{}]);
  });

  test("a number matches {} as a Set member", () => {
    expect(new Set([1])).toMatchObject(new Set([{}]));
  });

  test("a number matches {} as a Map value", () => {
    expect(new Map([["k", 1]])).toMatchObject(new Map([["k", {}]]));
  });

  test("undefined matches {} as a Set member", () => {
    expect(new Set([undefined])).toMatchObject(new Set([{}]));
  });

  test("null matches {} as a Map value", () => {
    expect(new Map([["k", null]])).toMatchObject(new Map([["k", {}]]));
  });

  test("a primitive Map key matches {}", () => {
    expect(new Map([[1, "v"]])).toMatchObject(new Map([[{}, "v"]]));
  });

  test("a class instance without own keys matches a bigint", () => {
    expect(1n).toMatchObject(new Empty());
  });

  test("an object with only symbol keys matches a boolean", () => {
    expect(true).toMatchObject({ [Symbol("s")]: 1 });
  });

  test("a null-prototype object without keys matches a string", () => {
    expect("x").toMatchObject(Object.create(null));
  });

  test("a RegExp matches a number under a key", () => {
    expect({ a: 0 }).toMatchObject({ a: /x/ });
  });

  test("an asymmetric matcher given as the expected value matches a primitive", () => {
    expect(5).toMatchObject(expect.any(Number));
  });

  test("the negated form fails for an asymmetric matcher that matches the primitive", () => {
    expect(() => expect("x").not.toMatchObject(expect.any(String))).toThrow(Error);
  });

  test("an empty array does not match a primitive", () => {
    expect(0).not.toMatchObject([]);
  });

  test("an empty Set does not match a primitive", () => {
    expect({ a: 0 }).not.toMatchObject({ a: new Set() });
  });

  test("an empty Map does not match a primitive", () => {
    expect({ a: 0 }).not.toMatchObject({ a: new Map() });
  });

  test("an expected Date does not match a primitive", () => {
    expect({ a: 0 }).not.toMatchObject({ a: new Date(0) });
  });

  test("an expected error does not match a primitive", () => {
    expect({ a: 0 }).not.toMatchObject({ a: new Error("x") });
  });

  test("a key the shape names is not looked up on a string at the top", () => {
    expect("x").not.toMatchObject({ length: 1 });
  });

  test("a key the shape names is not looked up on a string under a key", () => {
    expect({ a: "x" }).not.toMatchObject({ a: { length: 1 } });
  });

  test("an undefined array element does not match {}", () => {
    expect([undefined]).not.toMatchObject([{}]);
  });

  test("an array hole does not match {}", () => {
    expect([, 1]).not.toMatchObject([{}, 1]);
  });

  test("an undefined array element does not match an asymmetric matcher that accepts undefined", () => {
    expect([undefined]).not.toMatchObject([expect.toBeOneOf([undefined, 1])]);
  });

  test("an undefined array element matches an undefined one", () => {
    expect([undefined, 1]).toMatchObject([undefined, 1]);
  });

  test("a String object's own key holding undefined does not match {}", () => {
    const received = new String("a");
    received.k = undefined;
    const expected = new String("a");
    expected.k = {};
    expect(received).not.toMatchObject(expected);
  });
});

// vitest's loose comparison counts a String object's own entry holding
// undefined as a missing key, as it does an undefined array element; its
// strict comparison counts the entry.
describe("toEqual and toStrictEqual with a String object's own key holding undefined", () => {
  test("toEqual does not match it with a matcher that accepts undefined", () => {
    const str = (v) => Object.assign(new String("a"), { x: v });
    expect(str(undefined)).not.toEqual(str(expect.toBeOneOf([undefined, 1])));
  });

  test("toStrictEqual matches it with a matcher that accepts undefined", () => {
    const str = (v) => Object.assign(new String("a"), { x: v });
    expect(str(undefined)).toStrictEqual(str(expect.toBeOneOf([undefined, 1])));
  });
});

// vitest's eq counts keys(a, hasKey) and keys(b, hasKey) before it compares a
// value, and then compares each of a's keys from the last one down. toEqual's
// hasDefinedKey reads every own enumerable value of both sides to count them
// and leaves out a key holding undefined, an undefined element and a hole, so a
// getter on either side runs whatever the other side's keys are, and an expected
// matcher that accepts undefined never meets such a key. iterableEquality
// compares Set members and Map keys and values with that loose check under
// toStrictEqual too (#3251, #3221, #3187).
describe("the key step of deep equality", () => {
  class Boom extends Error {}
  const throwing = (o, k) =>
    Object.defineProperty(o, k, {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
  const boom = () => throwing({}, "v");
  const undefinedOrOne = () => expect.toBeOneOf([undefined, 1]);

  test("toEqual reads an expected getter whose key the received object lacks", () => {
    expect(() => expect({ k: 1 }).not.toEqual(boom())).toThrow(Boom);
  });

  test("toEqual reads an expected getter when the received object has more keys", () => {
    expect(() => expect({ k: 1, x: 1 }).not.toEqual(boom())).toThrow(Boom);
  });

  test("an expected Set member's getter runs under toEqual and toStrictEqual", () => {
    expect(() => expect(new Set([{ k: 1 }])).not.toEqual(new Set([boom()]))).toThrow(Boom);
    expect(() => expect(new Set([{ k: 1 }])).not.toStrictEqual(new Set([boom()]))).toThrow(Boom);
  });

  test("an expected Map key's getter runs against a key without it", () => {
    expect(() =>
      expect(new Map([[{ k: 1 }, 1], [{ k: 2 }, 2]])).not.toEqual(new Map([[{ k: 1 }, 1], [boom(), 3]])),
    ).toThrow(Boom);
  });

  test("toStrictEqual outside a Set reads no value of a key the received object lacks", () => {
    expect({ k: 1 }).not.toStrictEqual(boom());
  });

  test("toEqual reads an expected getter after an earlier key already differs", () => {
    expect(() => expect({ a: 1, v: 1 }).not.toEqual(throwing({ a: 2 }, "v"))).toThrow(Boom);
  });

  test("the last key is compared first under both matchers", () => {
    expect(() => expect({ a: 1, o: { v: 1 } }).not.toEqual({ a: 2, o: boom() })).toThrow(Boom);
    expect({ o: { v: 1 }, a: 1 }).not.toEqual({ o: boom(), a: 2 });
    expect(() => expect({ a: 1, v: 1 }).not.toStrictEqual(throwing({ a: 2 }, "v"))).toThrow(Boom);
    expect(Object.assign(throwing({}, "v"), { a: 1 })).not.toStrictEqual({ v: 1, a: 2 });
  });

  test("both matchers read a String object's and a typed array's own entries before comparing one", () => {
    const middle = (o) => Object.assign(throwing(Object.assign(o, { x: 1 }), "g"), { z: 1 });
    const other = (o) => Object.assign(o, { x: 2, g: 1, z: 2 });
    expect(() => expect(middle(new String("a"))).not.toEqual(other(new String("a")))).toThrow(Boom);
    expect(() => expect(middle(new String("a"))).not.toStrictEqual(other(new String("a")))).toThrow(Boom);
    expect(() => expect(middle(new Uint8Array([1]))).not.toEqual(other(new Uint8Array([1])))).toThrow(Boom);
    expect(() => expect(middle(new Uint8Array([1]))).not.toStrictEqual(other(new Uint8Array([1])))).toThrow(Boom);
  });

  test("a String object's entries are compared from the last one down", () => {
    const str = (o) => Object.assign(new String("a"), o);
    expect(() => expect(str({ x: 1, o: { v: 1 } })).not.toEqual(str({ x: 2, o: boom() }))).toThrow(Boom);
    expect(str({ o: { v: 1 }, x: 1 })).not.toEqual(str({ o: boom(), x: 2 }));
  });

  test("toStrictEqual reads an error's own values before it counts its keys", () => {
    expect(() => expect(new Error("a")).not.toStrictEqual(throwing(new Error("a"), "x"))).toThrow(Boom);
  });

  test("toEqual reads the received values, then the expected ones, then compares each key from the last", () => {
    const log = [];
    const logged = (side) => {
      const o = {};
      for (const [k, v] of [["a", 1], ["b", 2]])
        Object.defineProperty(o, k, {
          get() {
            log.push(`${side}.${k}`);
            return v;
          },
          enumerable: true,
        });
      return o;
    };
    expect(logged("r")).toEqual(logged("e"));
    expect(log).toEqual(["r.a", "r.b", "e.a", "e.b", "e.b", "r.b", "e.b", "e.a", "r.a", "e.a"]);
  });

  test("toEqual does not match a key holding undefined with a matcher that accepts undefined", () => {
    expect({ a: undefined }).not.toEqual({ a: undefinedOrOne() });
    expect({ a: undefined }).not.toEqual({ a: expect.not.stringContaining("x") });
    expect({ a: undefined }).not.toEqual({ a: expect.toSatisfy((v) => v === undefined) });
    expect({ a: undefinedOrOne() }).not.toEqual({ a: undefined });
    expect({ a: undefinedOrOne() }).not.toEqual({ a: undefined, b: 1 });
  });

  test("toEqual does not match an undefined element or a hole with a matcher that accepts undefined", () => {
    const holed = [];
    holed[1] = 1;
    expect([undefined]).not.toEqual([undefinedOrOne()]);
    expect(holed).not.toEqual([undefinedOrOne(), 1]);
    expect([undefinedOrOne()]).not.toEqual([undefined]);
  });

  test("the rule holds below an object, an array, a Set, a Map and a matcher", () => {
    expect({ o: { a: undefined } }).not.toEqual({ o: { a: undefinedOrOne() } });
    expect([{ a: undefined }]).not.toEqual([{ a: undefinedOrOne() }]);
    expect(new Set([{ a: undefined }])).not.toEqual(new Set([{ a: undefinedOrOne() }]));
    expect(new Map([[1, { a: undefined }]])).not.toEqual(new Map([[1, { a: undefinedOrOne() }]]));
    expect({ o: { a: undefined } }).not.toEqual(expect.objectContaining({ o: { a: undefinedOrOne() } }));
    expect([{ a: undefined }]).not.toEqual(expect.arrayContaining([{ a: undefinedOrOne() }]));
    expect(new Set([{ a: undefined }])).not.toStrictEqual(new Set([{ a: undefinedOrOne() }]));
  });

  test("a key holding undefined still matches a missing key, and toStrictEqual asks the matcher", () => {
    expect({ a: undefined, k: 1 }).toEqual({ k: 1 });
    expect({}).not.toEqual({ a: undefinedOrOne() });
    expect({ a: undefined }).toStrictEqual({ a: undefinedOrOne() });
  });

  test("toStrictEqual compares Set members and Map keys and values without the strict key check", () => {
    expect(new Set([{ k: undefined }])).toStrictEqual(new Set([{}]));
    expect(new Map([["a", { k: undefined }]])).toStrictEqual(new Map([["a", {}]]));
    expect(new Map([[{ k: undefined }, 1]])).toStrictEqual(new Map([[{}, 1]]));
    expect([new Map([["a", { k: undefined }]])]).toStrictEqual([new Map([["a", {}]])]);
    expect([{ k: undefined }]).not.toStrictEqual([{}]);
  });

  test("toStrictEqual keeps its type and sparse-array checks for Set members", () => {
    class Point {
      constructor(x) {
        this.x = x;
      }
    }
    expect(new Set([new Point(1)])).not.toStrictEqual(new Set([{ x: 1 }]));
    expect(new Set([[, 1]])).not.toStrictEqual(new Set([[undefined, 1]]));
  });

  test("toMatchObject reads every element of two arrays before it compares them", () => {
    const at1 = (list) =>
      Object.defineProperty(list, "1", {
        get() {
          throw new Boom("read");
        },
      });
    expect(() => expect({ l: at1([0, 0]) }).not.toMatchObject({ l: [9, 2] })).toThrow(Boom);
    expect(() => expect({ l: [9, 2] }).not.toMatchObject({ l: at1([0, 0]) })).toThrow(Boom);
  });

  test("toMatchObject asks a shape's matcher about a key holding undefined, not about an array element", () => {
    expect({ a: undefined }).toMatchObject({ a: undefinedOrOne() });
    expect({ l: [undefined] }).not.toMatchObject({ l: [undefinedOrOne()] });
  });

  test("toMatchObject does not match an undefined element with a matcher where a cycle of the shape closes", () => {
    const shape = {};
    shape.self = shape;
    shape.l = [expect.not.stringContaining("z")];
    const inner2 = { l: [undefined] };
    inner2.self = inner2;
    const inner = { self: inner2, l: ["a"] };
    expect({ self: inner, l: ["a"] }).not.toMatchObject(shape);
  });

  test("a String object's or typed array's own getter does not run when its values differ", () => {
    expect(new String("a")).not.toEqual(throwing(new String("b"), "g"));
    expect(new Uint8Array([1])).not.toEqual(throwing(new Uint8Array([2]), "g"));
    expect(new Uint8Array([1])).not.toStrictEqual(throwing(new Uint8Array([1, 2]), "g"));
  });

  test("a String object's and a typed array's own getters are read once on each side", () => {
    const log = [];
    const counted = (o, side) => Object.defineProperty(o, "x", { get: () => (log.push(side), 1), enumerable: true });
    expect(counted(new String("a"), "r")).toEqual(counted(new String("a"), "e"));
    expect(counted(new Uint8Array([1]), "r")).toStrictEqual(counted(new Uint8Array([1]), "e"));
    expect(log).toEqual(["r", "e", "r", "e"]);
  });

  test("a typed array's own key holding undefined does not match a missing key under toEqual", () => {
    const tagged = (x) => Object.assign(new Uint8Array([1]), { x });
    expect(tagged(undefined)).not.toEqual(new Uint8Array([1]));
    expect(new Uint8Array([1])).not.toEqual(tagged(undefined));
    expect({ v: tagged(undefined) }).not.toEqual({ v: new Uint8Array([1]) });
    expect(tagged(undefined)).toEqual(tagged(undefined));
    expect(tagged(undefined)).not.toEqual(tagged(undefinedOrOne()));
  });

  test("an iterable's own entries are all read before their numbers are compared, and an extra one is compared with nothing", () => {
    const asked = () =>
      expect.toSatisfy(() => {
        throw new Boom("asked");
      });
    const more = Object.assign(new Uint8Array([1]), { x: 1, y: 2 });
    expect(() => expect(more).not.toEqual(throwing(new Uint8Array([1]), "g"))).toThrow(Boom);
    expect(Object.assign(new Uint8Array([1]), { x: asked() })).not.toStrictEqual(new Uint8Array([1]));
    expect(Object.assign(new String("a"), { x: asked() })).not.toStrictEqual(new String("a"));
  });

  test("toHaveProperty compares from the expected value's last key", () => {
    expect(() => expect({ p: { o: { v: 1 }, a: 1 } }).not.toHaveProperty("p", { a: 2, o: boom() })).toThrow(Boom);
  });

  test("toHaveProperty counts the received error's cause, as it compares the expected value first", () => {
    expect({ e: new Error("m", { cause: "c" }) }).not.toHaveProperty("e", new Error("m"));
    expect({ e: new Error("m") }).toHaveProperty("e", new Error("m", { cause: "c" }));
  });

  test("a key a getter deleted before its turn does not count", () => {
    // p comes before q, so p's getter deletes q before q's turn
    const deleting = (o) =>
      Object.assign(
        Object.defineProperty(o, "p", {
          get() {
            delete o.q;
            return 1;
          },
          enumerable: true,
        }),
        { q: 2 },
      );
    expect(deleting(Object.create({ q: 3 }))).not.toEqual({ p: 1, q: 3 });
    expect(deleting(new Uint8Array([1]))).toEqual(Object.assign(new Uint8Array([1]), { p: 1 }));
    expect(deleting(new Error("m"))).toStrictEqual(Object.assign(new Error("m"), { p: 1 }));
  });

  test("a received array's length is taken before its getters run", () => {
    const expected = [1, 2];
    const received = Object.defineProperty([1], "1", {
      get() {
        received.push(3);
        expected.push(3);
        return 2;
      },
      enumerable: true,
    });
    expect(received).not.toEqual(expected);
  });

  test("a typed array's elements are read again after a getter among its own keys ran", () => {
    const expected = Object.assign(new Uint8Array([1]), { x: 1 });
    const received = Object.defineProperty(new Uint8Array([1]), "x", {
      get() {
        expected[0] = 9;
        return 1;
      },
      enumerable: true,
    });
    expect(received).not.toStrictEqual(expected);
  });

  test("a typed array's own keys are compared in order", () => {
    expect(Object.assign(new Uint8Array([1]), { x: 1, y: 2 })).not.toEqual(
      Object.assign(new Uint8Array([1]), { y: 2, x: 1 }),
    );
  });

  test("a received matcher that accepts undefined does not match an expected hole", () => {
    const holed = [];
    holed[1] = 1;
    expect([undefinedOrOne(), 1]).not.toEqual(holed);
  });
});

// vitest's ObjectContaining and ArrayContaining compare through
// equals(sample, other, customTesters): toStrictEqual's typeEquality,
// sparseArrayEquality and arrayBufferEquality stay, its strict key check does
// not, so a key holding undefined counts as missing there. An array met there
// still compares strictly while sparseArrayEquality is among the testers, and
// toBeOneOf, an expect.extend matcher, takes none of them.
describe("toStrictEqual inside an asymmetric matcher", () => {
  class P {
    constructor() {
      this.x = 1;
    }
  }

  test("objectContaining counts a key holding undefined as missing", () => {
    expect({ o: { k: undefined } }).toStrictEqual(expect.objectContaining({ o: {} }));
  });

  test("arrayContaining counts a key holding undefined as missing", () => {
    expect([{ k: undefined }]).toStrictEqual(expect.arrayContaining([{}]));
  });

  test("toBeOneOf counts a key holding undefined as missing", () => {
    expect({ k: undefined }).toStrictEqual(expect.toBeOneOf([{}]));
  });

  test("a matcher nested in a matcher counts a key holding undefined as missing", () => {
    expect({ v: { w: { k: undefined } } }).toStrictEqual(
      expect.objectContaining({ v: expect.objectContaining({ w: {} }) }),
    );
  });

  test("a matcher inside a plain object inside a matcher counts a key holding undefined as missing", () => {
    expect({ v: { w: { u: { k: undefined } } } }).toStrictEqual(
      expect.objectContaining({ v: { w: expect.objectContaining({ u: {} }) } }),
    );
  });

  test("the class check stays", () => {
    expect({ p: new P() }).not.toStrictEqual(expect.objectContaining({ p: { x: 1 } }));
  });

  test("the sparse-array check stays", () => {
    expect({ a: [, 1] }).not.toStrictEqual(expect.objectContaining({ a: [undefined, 1] }));
  });

  test("the ArrayBuffer byte comparison stays", () => {
    const buf = (n) => new Uint8Array([n]).buffer;
    expect({ b: buf(1) }).not.toStrictEqual(expect.objectContaining({ b: buf(2) }));
  });

  test("an array inside the matcher compares with the strict key check", () => {
    expect({ a: [{ k: undefined }] }).not.toStrictEqual(expect.objectContaining({ a: [{}] }));
  });

  test("a matcher below that array counts a key holding undefined as missing again", () => {
    expect({ v: [{ w: { k: undefined } }] }).toStrictEqual(
      expect.objectContaining({ v: [expect.objectContaining({ w: {} })] }),
    );
  });

  test("toBeOneOf drops the class check", () => {
    expect(new P()).toStrictEqual(expect.toBeOneOf([{ x: 1 }]));
  });

  test("a typed array below an iterable and an array keeps the strict key check", () => {
    const tagged = (o) => Object.assign(new Uint8Array(1), { o });
    expect(new Set([[{ t: tagged({ k: undefined }) }]])).not.toStrictEqual(
      new Set([[expect.objectContaining({ t: tagged({}) })]]),
    );
  });

  test("two matchers inside a matcher compare their samples loosely", () => {
    expect({ v: expect.objectContaining({ a: undefined }) }).toStrictEqual(
      expect.objectContaining({ v: expect.objectContaining({}) }),
    );
  });

  test("outside a matcher a key holding undefined still counts", () => {
    expect({ o: { k: undefined } }).not.toStrictEqual({ o: {} });
  });
});

// vitest's toBeOneOf, an expect.extend matcher, compares through a fresh
// equals, so a Set met again inside it is not looked up on the outer Set's
// stack.
describe("toBeOneOf inside a Set", () => {
  test("compares a Set met again inside it through a fresh comparison", () => {
    const x = new Set();
    x.add(x);
    expect(x).toEqual(new Set([expect.toBeOneOf([x])]));
  });
});

// A function is not a shape and a shape names no key of one: vitest's
// subsetEquality takes an object for a shape and its hasPropertyInObject looks
// at objects only. Pinned per kind of function because the engine once matched
// a function like a plain object with the same keys.
describe("toMatchObject with a function", () => {
  const withKey = () => {
    const f = () => {};
    f.x = 1;
    return f;
  };

  test("a received function does not match by its own key", () => {
    expect(withKey()).not.toMatchObject({ x: 1 });
    expect(() => expect(withKey()).toMatchObject({ x: 1 })).toThrow(Error);
  });

  test("a received function does not match by its name", () => {
    const named = () => {};
    expect(named).not.toMatchObject({ name: "named" });
  });

  test("a class does not match by its own static field", () => {
    class Base {
      static x = 1;
    }
    expect(Base).not.toMatchObject({ x: 1 });
  });

  test("a class does not match by a static field it inherits", () => {
    class Base {
      static x = 1;
    }
    class Derived extends Base {}
    expect(Derived).not.toMatchObject({ x: 1 });
  });

  test("a bound function does not match by its own key", () => {
    const bound = (() => {}).bind(null);
    bound.x = 1;
    expect(bound).not.toMatchObject({ x: 1 });
  });

  test("an async function does not match by its own key", () => {
    const asyncFn = async () => {};
    asyncFn.x = 1;
    expect(asyncFn).not.toMatchObject({ x: 1 });
  });

  test("a generator function does not match by its own key", () => {
    const generator = { *g() {} }.g;
    generator.x = 1;
    expect(generator).not.toMatchObject({ x: 1 });
  });

  test("a Proxy of a function does not match by its own key", () => {
    expect(new Proxy(withKey(), {})).not.toMatchObject({ x: 1 });
  });

  test("a received function matches a shape without keys", () => {
    expect(withKey()).toMatchObject({});
  });

  test("a nested function matches a shape without keys", () => {
    expect({ f: withKey() }).toMatchObject({ f: {} });
  });

  test("a received function matches expect.objectContaining", () => {
    expect(withKey()).toMatchObject(expect.objectContaining({ x: 1 }));
  });

  test("a method matches expect.any(Function)", () => {
    expect({ m() {} }).toMatchObject({ m: expect.any(Function) });
  });

  test("an expected function matches itself", () => {
    const f = withKey();
    expect(f).toMatchObject(f);
  });

  test("an expected function does not match another function with its keys", () => {
    expect(withKey()).not.toMatchObject(withKey());
  });

  test("an expected function does not match an object with its keys", () => {
    expect({ x: 1 }).not.toMatchObject(withKey());
  });

  test("an expected function without keys does not match an object", () => {
    expect({ x: 1 }).not.toMatchObject(() => {});
  });

  test("a function in an object matches by identity", () => {
    const f = withKey();
    expect({ f, other: 1 }).toMatchObject({ f });
  });

  test("a function in an array matches by identity", () => {
    const f = withKey();
    expect([f]).toMatchObject([f]);
  });

  test("a function in an object does not match a shape that names its key", () => {
    expect({ f: withKey() }).not.toMatchObject({ f: { x: 1 } });
  });

  test("a function in an object does not match another function", () => {
    expect({ f: withKey() }).not.toMatchObject({ f: withKey() });
  });

  test("an object in an object does not match an expected function", () => {
    expect({ f: { x: 1 } }).not.toMatchObject({ f: withKey() });
  });

  test("a function in an array does not match a shape that names its key", () => {
    expect([withKey()]).not.toMatchObject([{ x: 1 }]);
  });

  test("a function in an array does not match another function", () => {
    expect([withKey()]).not.toMatchObject([withKey()]);
  });

  test("the shape's getter is read before a function that has the key is refused", () => {
    const shape = { get x() { throw new RangeError("getter reached"); } };
    expect(() => expect(withKey()).not.toMatchObject(shape)).toThrow(RangeError);
  });

  test("the shape's getter is read before a function without the key is refused", () => {
    const shape = { get x() { throw new RangeError("getter reached"); } };
    expect(() => expect(() => {}).not.toMatchObject(shape)).toThrow(RangeError);
  });

  test("no later key of the shape is read once a function has missed the first", () => {
    let reads = 0;
    const shape = { a: 1, get x() { reads++; return 1; } };
    expect(withKey()).not.toMatchObject(shape);
    expect(reads).toBe(0);
  });

  // below a shape object already under comparison, Vitest's subsetEquality
  // compares the key in full without asking hasPropertyInObject
  test("matches a received function's key below a shape that points back at itself", () => {
    const shape = {};
    shape.self = shape;
    const f = () => {};
    f.self = shape;
    expect({ self: f }).toMatchObject(shape);
  });

  test("does not match a received function without the key below a shape that points back at itself", () => {
    const shape = {};
    shape.self = shape;
    expect({ self: () => {} }).not.toMatchObject(shape);
  });
});

describe("toMatchObject with a getter on the shape", () => {
  test("the getter is read before the key is looked for on an object without it", () => {
    const shape = { get x() { throw new RangeError("getter reached"); } };
    expect(() => expect({}).not.toMatchObject(shape)).toThrow(RangeError);
  });

  test("the getter is read for a key the object has", () => {
    const shape = { get x() { throw new RangeError("getter reached"); } };
    expect(() => expect({ x: 1 }).not.toMatchObject(shape)).toThrow(RangeError);
  });

  test("no later key is read once the object has missed the first", () => {
    let reads = 0;
    const shape = { a: 1, get x() { reads++; return 1; } };
    expect({}).not.toMatchObject(shape);
    expect(reads).toBe(0);
  });
});

describe("asymmetric matchers", () => {
  test("expect.any / expect.anything", () => {
    expect({ id: "x", n: 3 }).toEqual({ id: expect.any(String), n: expect.any(Number) });
    expect({ v: 0 }).toEqual({ v: expect.anything() });
  });

  test("objectContaining / arrayContaining / stringMatching", () => {
    expect({ a: 1, b: 2 }).toEqual(expect.objectContaining({ a: 1 }));
    expect([1, 2, 3]).toEqual(expect.arrayContaining([3, 1]));
    expect("hello world").toEqual(expect.stringMatching(/world$/));
  });

  test("stringContaining and nested asymmetric", () => {
    expect({ msg: "abc-def", list: [5, 6] }).toEqual({
      msg: expect.stringContaining("def"),
      list: expect.arrayContaining([6]),
    });
  });
});

// vitest's expect.extend adds each matcher to expect and expect.not as an
// asymmetric matcher too (JestExtendPlugin's CustomMatcher): it is called with
// the received value and its sample, and with this.isNot set for expect.not's
// form, whose verdict it inverts. Only pass is read from what it returns, so an
// async matcher's promise never matches.
expect.extend({
  toBeDivisibleBy(received, divisor) {
    return { pass: received % divisor === 0, message: () => `expected ${received} to be divisible by ${divisor}` };
  },
  toTakeAnySample() {
    return { pass: true, message: () => "took" };
  },
  async toBeAsyncOne(received) {
    return { pass: received === 1, message: () => "async" };
  },
  toEqualStrictly(received, expected) {
    return { pass: this.equals(received, expected, [], true), message: () => "strict" };
  },
  toEqualLoosely(received, expected) {
    return { pass: this.equals(received, expected), message: () => "loose" };
  },
  toKeepExtendContext() {
    extendContext = this;
    return { pass: true, message: () => "kept" };
  },
});
let extendContext;
expect(1).toKeepExtendContext();

describe("an expect.extend matcher as an asymmetric matcher", () => {
  test("as a value", () => {
    expect({ n: 4 }).toEqual({ n: expect.toBeDivisibleBy(2) });
  });

  test("negated", () => {
    expect({ n: 3 }).toEqual({ n: expect.not.toBeDivisibleBy(2) });
  });

  test("a mismatch", () => {
    expect({ n: 3 }).not.toEqual({ n: expect.toBeDivisibleBy(2) });
  });

  test("control: as an assertion", () => {
    expect(4).toBeDivisibleBy(2);
  });

  test("under toStrictEqual", () => {
    expect({ n: 4 }).toStrictEqual({ n: expect.toBeDivisibleBy(2) });
  });

  test("under toMatchObject", () => {
    expect({ n: 4, m: 1 }).toMatchObject({ n: expect.toBeDivisibleBy(2) });
  });

  test("as a Set member", () => {
    expect(new Set([4])).toEqual(new Set([expect.toBeDivisibleBy(2)]));
  });

  test("as a Map value", () => {
    expect(new Map([["k", 3]])).toEqual(new Map([["k", expect.not.toBeDivisibleBy(2)]]));
  });

  test("inside arrayContaining", () => {
    expect([1, 4]).toEqual(expect.arrayContaining([expect.toBeDivisibleBy(2)]));
  });

  test("toThrow matches the thrown value", () => {
    expect(() => {
      throw 4;
    }).toThrow(expect.toBeDivisibleBy(2));
  });

  test("an async matcher does not match, and its expect.not form does", () => {
    expect({ n: 1 }).not.toEqual({ n: expect.toBeAsyncOne() });
    expect({ n: 1 }).toEqual({ n: expect.not.toBeAsyncOne() });
  });

  test("its toString", () => {
    expect(String(expect.not.toBeDivisibleBy(2))).toBe("not.toBeDivisibleBy");
  });

  test("its toAsymmetricMatcher", () => {
    expect(expect.toBeDivisibleBy(2).toAsymmetricMatcher()).toBe("toBeDivisibleBy<2>");
  });

  test("its toAsymmetricMatcher prints an object sample and a function's name", () => {
    expect(expect.toTakeAnySample({ a: 1 }).toAsymmetricMatcher()).toBe('toTakeAnySample<Object {\n  "a": 1,\n}>');
    expect(expect.toTakeAnySample([() => 1][0]).toAsymmetricMatcher()).toBe("toTakeAnySample<[Function anonymous]>");
  });

  test("two of different matchers compare equal under toEqual only", () => {
    expect({ n: expect.toBeDivisibleBy(2) }).toEqual({ n: expect.toTakeAnySample(2) });
    expect({ n: expect.toBeDivisibleBy(2) }).not.toStrictEqual({ n: expect.toTakeAnySample(2) });
  });
});

describe("the equals an expect.extend matcher is given", () => {
  test("strictCheck counts a key holding undefined", () => {
    expect({ k: undefined }).not.toEqualStrictly({});
  });

  test("strictCheck counts a hole", () => {
    expect([, 1]).not.toEqualStrictly([undefined, 1]);
  });

  test("with strictCheck a key holding undefined makes equals answer false", () => {
    expect(extendContext.equals({ k: undefined }, {}, [], true)).toBe(false);
  });

  test("with strictCheck a hole makes equals answer false", () => {
    expect(extendContext.equals([, 1], [undefined, 1], [], true)).toBe(false);
  });

  test("strictCheck is not passed on to objectContaining", () => {
    expect(extendContext.equals({ a: { k: undefined } }, expect.objectContaining({ a: {} }), [], true)).toBe(true);
  });

  test("control: without it the key counts as missing", () => {
    expect({ k: undefined }).toEqualLoosely({});
  });

  test("with no testers any two Sets are equal", () => {
    expect(extendContext.equals(new Set([1]), new Set([2]))).toBe(true);
  });

  test("iterableEquality tells Sets with different members apart", () => {
    const { iterableEquality } = extendContext.utils;
    expect(extendContext.equals(new Set([1]), new Set([2]), [iterableEquality])).toBe(false);
  });

  test("iterableEquality compares Set members by equality", () => {
    const { iterableEquality } = extendContext.utils;
    expect(extendContext.equals(new Set([{ a: 1 }]), new Set([{ a: 1 }]), [iterableEquality])).toBe(true);
  });

  test("iterableEquality tells collections of different sizes apart", () => {
    const { iterableEquality } = extendContext.utils;
    expect(extendContext.equals(new Set([1]), new Set([1, 2]), [iterableEquality])).toBe(false);
  });

  test("subsetEquality matches a subset of the keys", () => {
    const { subsetEquality } = extendContext.utils;
    expect(extendContext.equals({ a: { x: 1, y: 2 } }, { a: { x: 1 } }, [subsetEquality])).toBe(true);
  });

  test("subsetEquality matches Set members as subsets", () => {
    const { iterableEquality, subsetEquality } = extendContext.utils;
    expect(extendContext.equals(new Set([{ a: 1, b: 2 }]), new Set([{ a: 1 }]), [iterableEquality, subsetEquality])).toBe(true);
  });

  test("two asymmetric matchers compare with each other", () => {
    expect(extendContext.equals(expect.any(Number), expect.any(String))).toBe(false);
  });

  test("RegExps compare by their source", () => {
    expect(extendContext.equals(/a/, /b/)).toBe(false);
  });

  test("errors compare by their own enumerable keys", () => {
    expect(extendContext.equals(Object.assign(new Error("a"), { code: 1 }), Object.assign(new Error("a"), { code: 2 }))).toBe(false);
  });

  test("errors compare by cause when the expected error has one", () => {
    expect(extendContext.equals(new Error("a"), new Error("a", { cause: 1 }))).toBe(false);
  });

  test("an error's cause is not compared when the expected error has none", () => {
    expect(extendContext.equals(new Error("a", { cause: 1 }), new Error("a"))).toBe(true);
  });

  test("a script's own tester decides where it answers", () => {
    const modTen = (a, b) => (typeof a === "number" && typeof b === "number" ? a % 10 === b % 10 : undefined);
    expect(extendContext.equals({ a: 1, b: [12] }, { a: 11, b: [2] }, [modTen])).toBe(true);
  });

  test("a script's own tester's false decides too", () => {
    expect(extendContext.equals(1, 1, [() => false])).toBe(false);
  });
});

describe("toThrow forms", () => {
  test("regex matches Error message", () => {
    expect(() => {
      throw new Error("expected an items array in the response");
    }).toThrow(/items array/);
  });

  test("regex matches Error subclass message", () => {
    class DriftError extends Error {}
    expect(() => {
      throw new DriftError("drift detected");
    }).toThrow(/drift/);
  });

  test("Error-instance argument matches by message", () => {
    expect(() => {
      throw new Error("exact text");
    }).toThrow(new Error("exact text"));
  });

  test("constructor + not-throwing negation", () => {
    expect(() => {
      throw new TypeError("t");
    }).toThrow(TypeError);
    expect(() => 42).not.toThrow();
  });
});

describe("property and containment matchers", () => {
  test("toHaveProperty with dotted path and array index", () => {
    const o = { a: { b: [{ c: 7 }] } };
    expect(o).toHaveProperty("a.b");
    expect(o).toHaveProperty(["a", "b", 0, "c"], 7);
  });

  test("toHaveProperty tries the whole path as a literal own key first", () => {
    expect({ "a.b": 5 }).toHaveProperty("a.b", 5);
    // The literal check runs ahead of the walk, so it wins outright.
    expect({ "a.b": 5, a: { b: 9 } }).toHaveProperty("a.b", 5);
    expect({ "a.b": 5, a: { b: 9 } }).not.toHaveProperty("a.b", 9);
    // Own only, and only ever the whole path.
    expect({ a: { "b.c": 1 } }).not.toHaveProperty("a.b.c", 1);
    expect({ a: { "b.c": 1 } }).toHaveProperty(["a", "b.c"], 1);
  });

  test("toHaveProperty drops empty path segments", () => {
    expect({ a: 1 }).toHaveProperty("a.", 1);
    expect({ a: 1 }).toHaveProperty(".a", 1);
    expect({ a: { b: 1 } }).toHaveProperty("a..b", 1);
    // "a." is "a", so it never reaches a nested empty-string key.
    expect({ a: { "": 1 } }).not.toHaveProperty("a.", 1);
    expect({ a: { "": 1 } }).toHaveProperty("a.", { "": 1 });
    // An empty-string key is reachable only as a literal whole path.
    expect({ "": 1 }).toHaveProperty("", 1);
  });

  test("toHaveProperty accepts a number path that names an own key", () => {
    expect([1, 2]).toHaveProperty(0, 1);
    expect([1, 2]).not.toHaveProperty(0, 99);
    expect({ 5: "v" }).toHaveProperty(5, "v");
  });

  test("toContainEqual with objects", () => {
    expect([{ x: 1 }, { x: 2 }]).toContainEqual({ x: 2 });
  });

  test("toMatchObject terminates on a cyclic array inside an object", () => {
    // The top-level cyclic array is a deliberate divergence (vitest overflows
    // its stack in both polarities), so the battery pins the nested shape,
    // which vitest completes and agrees on.
    const left = [];
    left.push(left);
    const right = [];
    right.push(right);
    expect({ v: left }).toMatchObject({ v: right });
  });

  test("toMatchObject with nested arrays", () => {
    expect({ list: [{ a: 1, b: 2 }, { a: 3 }] }).toMatchObject({ list: [{ a: 1 }, { a: 3 }] });
  });
});

describe("toMatchObject with Set and Map", () => {
  test("a Set member matches a subset shape", () => {
    expect(new Set([{ a: 1, b: 2 }])).toMatchObject(new Set([{ a: 1 }]));
  });

  test("a Map value matches a subset shape", () => {
    expect(new Map([["k", { a: 1, b: 2 }]])).toMatchObject(new Map([["k", { a: 1 }]]));
  });

  test("a Set nested in an object matches a subset shape", () => {
    expect({ s: new Set([{ a: 1, b: 2 }]) }).toMatchObject({ s: new Set([{ a: 1 }]) });
  });

  test("a Set or Map with different size does not match", () => {
    expect(new Set([1, 2])).not.toMatchObject(new Set([1]));
    expect(new Set([1])).not.toMatchObject(new Set([1, 2]));
    expect(new Map([["a", 1], ["b", 2]])).not.toMatchObject(new Map([["a", 1]]));
  });

  test("Map object keys match as subsets", () => {
    expect(new Map([[{ k: 1, extra: 2 }, { v: 10, extra: 20 }]])).toMatchObject(
      new Map([[{ k: 1 }, { v: 10 }]]),
    );
    expect(new Map([[{ k: 1, extra: 2 }, { v: 10 }]])).not.toMatchObject(
      new Map([[{ k: 2 }, { v: 10 }]]),
    );
    expect(new Map([[{ k: 1 }, { v: 10 }]])).not.toMatchObject(
      new Map([[{ k: 1, extra: 2 }, { v: 10 }]]),
    );
  });

  test("an expected member may match several received members existentially", () => {
    expect(new Set([{ a: 1, b: 2 }, { a: 1, b: 3 }])).toMatchObject(
      new Set([{ a: 1 }, { c: 9 }]),
    );
    expect(new Set([{ a: 1, b: 2 }, { x: 1 }])).not.toMatchObject(
      new Set([{ a: 1 }, { a: 1, b: 2 }]),
    );
    expect(new Map([[{ a: 1, b: 2 }, 1], [{ a: 1, b: 3 }, 1]])).toMatchObject(
      new Map([[{ a: 1 }, 1], [{ c: 9 }, 1]]),
    );
  });

  test("nested Sets, Maps, and arrays keep the subset rule", () => {
    expect(new Set([new Set([{ a: 1, b: 2 }])])).toMatchObject(
      new Set([new Set([{ a: 1 }])]),
    );
    expect(new Map([["outer", new Map([["inner", { a: 1, b: 2 }]])]])).toMatchObject(
      new Map([["outer", new Map([["inner", { a: 1 }]])]]),
    );
    expect(new Set([new Map([["k", [{ a: 1, b: 2 }]]])])).toMatchObject(
      new Set([new Map([["k", [{ a: 1 }]]])]),
    );
  });

  test("a function or class inside a Set or Map matches an empty shape but not a keyed shape", () => {
    const fn = () => {};
    fn.x = 1;
    class Box {
      static x = 1;
    }
    expect(new Set([fn])).toMatchObject(new Set([{}]));
    expect(new Set([Box])).toMatchObject(new Set([{}]));
    expect(new Set([fn])).not.toMatchObject(new Set([{ x: 1 }]));
    expect(new Set([Box])).not.toMatchObject(new Set([{ x: 1 }]));
    expect(new Map([["k", fn]])).toMatchObject(new Map([["k", {}]]));
    expect(new Map([["k", fn]])).not.toMatchObject(new Map([["k", { x: 1 }]]));
    expect(new Map([[fn, 1]])).toMatchObject(new Map([[{}, 1]]));
    expect(new Map([[fn, 1]])).not.toMatchObject(new Map([[{ x: 1 }, 1]]));
  });

  test("cycles through Sets and Maps follow Vitest's container and path rules", () => {
    const directSetA = new Set([{ x: 1, extra: 2 }]);
    directSetA.add(directSetA);
    const directSetB = new Set([{ x: 1 }]);
    directSetB.add(directSetB);
    expect(directSetA).toMatchObject(directSetB);

    const setA = new Set();
    const objA = { v: 1, extra: 2, s: setA };
    setA.add(objA);
    const setB = new Set();
    const objB = { v: 1, s: setB };
    setB.add(objB);
    expect(setA).toMatchObject(setB);
    expect(objA).not.toMatchObject(objB);
    expect({ root: setA }).not.toMatchObject({ root: setB });

    const directMapA = new Map([["o", { x: 1, extra: 2 }]]);
    directMapA.set("k", directMapA);
    const directMapB = new Map([["o", { x: 1 }]]);
    directMapB.set("k", directMapB);
    expect(directMapA).toMatchObject(directMapB);

    const mapA = new Map();
    const mObjA = { v: 1, extra: 2, m: mapA };
    mapA.set("k", mObjA);
    const mapB = new Map();
    const mObjB = { v: 1, m: mapB };
    mapB.set("k", mObjB);
    expect(mapA).toMatchObject(mapB);
    expect(mObjA).not.toMatchObject(mObjB);
  });
});

describe("deep equality through a cycle", () => {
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

  test("an object that holds itself does not equal two objects that hold each other", () => {
    expect(one()).not.toEqual(two());
    expect(two()).not.toEqual(one());
    expect(one()).not.toStrictEqual(two());
    expect([one()]).not.toContainEqual(two());
  });

  test("equal cycles still compare equal", () => {
    expect(one()).toEqual(one());
    expect(two()).toEqual(two().self);
    expect(two()).toStrictEqual(two());
    expect([two()]).toContainEqual(two());
  });

  test("an object met again beside another expected value is unequal on either side", () => {
    expect(one()).not.toEqual({ v: 1, self: one() });
    expect({ v: 1, self: one() }).not.toEqual(one());
  });

  test("a pair leaves the path once compared", () => {
    const shared = one();
    expect({ x: shared, y: shared }).toEqual({ x: one(), y: one() });
    expect({ x: shared, y: shared }).not.toEqual({ x: one(), y: two() });
  });

  test("array cycles of different lengths are unequal", () => {
    const a = [];
    a.push(a);
    const b1 = [];
    b1.push([b1]);
    // Vitest overflows the stack printing the positive form's message, so only the negated form is asserted
    expect(a).not.toEqual(b1);
    expect(b1).not.toEqual(a);
  });

  test("a cycle through an object and an array is unequal to one of a different length", () => {
    const a = { v: 1 };
    a.n = [a];
    const b1 = { v: 1 };
    b1.n = [{ v: 1, n: [b1] }];
    expect(a).not.toEqual(b1);
    expect(b1).not.toEqual(a);
  });

  test("toHaveProperty with a value reads a cycle the same way", () => {
    expect({ p: one() }).not.toHaveProperty("p", two());
  });

  test("objectContaining reads a cycle the same way", () => {
    expect({ p: one() }).not.toEqual(expect.objectContaining({ p: two() }));
  });

  test("arrayContaining reads a cycle the same way", () => {
    expect([one()]).not.toEqual(expect.arrayContaining([two()]));
  });

  test("toBeOneOf reads a cycle the same way", () => {
    expect(one()).not.toEqual(expect.toBeOneOf([two()]));
  });

  test("toThrow with an error reads a cycle the same way", () => {
    const thrown = Object.assign(new Error("m"), { d: one() });
    expect(() => {
      throw thrown;
    }).not.toThrow(Object.assign(new Error("m"), { d: two() }));
  });

  test("arrayContaining and objectContaining take the sample first, so a Set's cycle stack looks on the received side", () => {
    const ring = () => {
      const s = new Set();
      s.add([s]);
      return s;
    };
    const keyed = () => {
      const s = new Set();
      s.add({ s });
      return s;
    };
    const mapped = () => {
      const m = new Map();
      m.set("k", [m]);
      return m;
    };
    expect(ring()).toEqual(new Set([expect.arrayContaining([ring()])]));
    expect(keyed()).toEqual(new Set([expect.objectContaining({ s: keyed() })]));
    expect(mapped()).toEqual(new Map([["k", expect.arrayContaining([mapped()])]]));
  });

  const receivedSideOnly = (make) => {
    const x = make();
    x.self = x;
    const leadIn = Object.assign(make(), { self: x });
    const self = make();
    self.self = self;
    const b1 = make();
    const b2 = make();
    b1.self = b2;
    b2.self = b1;
    expect(leadIn).toEqual(self);
    expect(self).not.toEqual(leadIn);
    expect(self).not.toEqual(b1);
  };

  test("a cycle through a typed array is looked up on the received side only", () => {
    receivedSideOnly(() => new Uint8Array(1));
  });

  test("a cycle through another iterable is looked up on the received side only", () => {
    receivedSideOnly(() => ({ t: 1, *[Symbol.iterator]() {} }));
  });

  test("an asymmetric matcher inside a Set member compares with the Set's cycle stack", () => {
    const set = new Set();
    set.add({ k: set });
    expect(set).not.toEqual(new Set([expect.objectContaining({ k: set })]));
  });

  test("a cycle through a Set, a Map or String objects is looked up on the received side only", () => {
    const setOne = () => {
      const s = new Set();
      const o = { s };
      s.add(o);
      return o;
    };
    const setTwo = () => {
      const s1 = new Set();
      const s2 = new Set();
      const o1 = { s: s1 };
      s1.add({ s: s2 });
      s2.add(o1);
      return o1;
    };
    expect(setOne()).not.toEqual(setTwo());
    expect(setTwo()).toEqual(setOne());
    const mapOne = () => {
      const m = new Map();
      const o = { m };
      m.set("k", o);
      return o;
    };
    const mapTwo = () => {
      const m1 = new Map();
      const m2 = new Map();
      const o1 = { m: m1 };
      m1.set("k", { m: m2 });
      m2.set("k", o1);
      return o1;
    };
    expect(mapOne()).not.toEqual(mapTwo());
    expect(mapTwo()).toEqual(mapOne());
    const self = () => {
      const s = new String("a");
      s.self = s;
      return s;
    };
    const ring = () => {
      const t1 = new String("a");
      const t2 = new String("a");
      const t3 = new String("a");
      t1.self = t2;
      t2.self = t3;
      t3.self = t1;
      return t1;
    };
    expect(self()).not.toEqual(ring());
    expect(ring()).toEqual(self());
  });

  test("a Set met again inside its own member is unequal even to itself when paired with another", () => {
    const held = new Set();
    held.add({ x: held });
    expect(held).not.toEqual(new Set([{ x: held }]));
  });

  test("error cause cycles of different lengths are unequal", () => {
    const e = new Error("m");
    e.cause = e;
    const e1 = new Error("m");
    const e2 = new Error("m");
    e1.cause = e2;
    e2.cause = e1;
    expect(e).not.toEqual(e1);
  });

  test("toStrictEqual starts the path again at the first array", () => {
    const self = () => {
      const o = { arr: [] };
      o.arr.push(o);
      return o;
    };
    const leadIn = () => {
      const B = [];
      B.push({ arr: B });
      return { arr: B };
    };
    expect(self()).toStrictEqual(leadIn());
    expect(self()).not.toEqual(leadIn());
    expect([self()]).not.toStrictEqual([leadIn()]);
    expect(new Set([self()])).toStrictEqual(new Set([leadIn()]));
  });

  test("toStrictEqual gives an iterable below an array inside an iterable the restart back", () => {
    const self = () => {
      const o = { arr: [] };
      o.arr.push(o);
      return o;
    };
    const leadIn = () => {
      const B = [];
      B.push({ arr: B });
      return { arr: B };
    };
    expect(new Set([[new Set([self()])]])).toStrictEqual(new Set([[new Set([leadIn()])]]));
    const nest = (o) => new Map([["k", [new Map([["k", o]])]]]);
    expect(nest(self())).toStrictEqual(nest(leadIn()));
    expect([new Set([self()])]).not.toStrictEqual([new Set([leadIn()])]);
  });

  test("objectContaining compares the sample's Set first, so each of its members needs a partner", () => {
    expect({ s: new Set([{ n: 1 }, { n: 1 }]) }).not.toEqual(expect.objectContaining({ s: new Set([{ n: 1 }, { n: 2 }]) }));
  });

  test("arrayContaining compares the sample's Set first, so each of its members needs a partner", () => {
    expect([new Set([{ n: 1 }, { n: 1 }])]).not.toEqual(expect.arrayContaining([new Set([{ n: 1 }, { n: 2 }])]));
  });

  test("toMatchObject's full comparison pairs a String object met again with its first partner", () => {
    const self = () => {
      const s = new String("a");
      s.self = s;
      return s;
    };
    const ring = () => {
      const t1 = new String("a");
      const t2 = new String("a");
      const t3 = new String("a");
      t1.self = t2;
      t2.self = t3;
      t3.self = t1;
      return t1;
    };
    expect({ x: self() }).not.toMatchObject({ x: ring() });
    expect({ x: ring() }).toMatchObject({ x: self() });
  });
});

describe("toMatchObject through a cycle", () => {
  test("an equal shape through a cycle matches", () => {
    const a = { v: 1 };
    a.self = a;
    const b = { v: 1 };
    b.self = b;
    expect(a).toMatchObject(b);
  });

  test("a received object with one more key than a cyclic shape does not match", () => {
    const a = { v: 1, extra: 2 };
    a.self = a;
    const b = { v: 1 };
    b.self = b;
    expect(a).not.toMatchObject(b);
  });

  test("a nested value with one more key than the cyclic shape's does not match", () => {
    const a = { v: { k: 1 } };
    a.self = a;
    const b = { v: {} };
    b.self = b;
    expect(a).not.toMatchObject(b);
  });

  test("the same shapes without the cycle match as a subset", () => {
    expect({ v: { k: 1 }, extra: 2 }).toMatchObject({ v: {} });
  });

  test("a cycle two levels down rejects an extra key", () => {
    const a = { in: { v: 1, extra: 2 } };
    a.in.up = a;
    const b = { in: { v: 1 } };
    b.in.up = b;
    expect(a).not.toMatchObject(b);
  });

  test("a shape that points back at itself does not match an unrolled received object", () => {
    const a = { v: 1, self: { v: 1, self: { v: 1 } } };
    const b = { v: 1 };
    b.self = b;
    expect(a).not.toMatchObject(b);
  });

  test("the same shape under two sibling keys is not a cycle", () => {
    const sub = { a: 1 };
    expect({ x: { a: 1, extra: 2 }, y: { a: 1, extra: 3 } }).toMatchObject({ x: sub, y: sub });
  });

  test("an extra key outside a subtree cycle still matches, while one on the cycle fails", () => {
    const aOut = { topExtra: 99, sub: { v: 1 } };
    aOut.sub.self = aOut.sub;
    const bOut = { sub: { v: 1 } };
    bOut.sub.self = bOut.sub;
    expect(aOut).toMatchObject(bOut);

    const aIn = { topExtra: 99, in: { v: 1 } };
    aIn.in.up = aIn;
    const bIn = { in: { v: 1 } };
    bIn.in.up = bIn;
    expect(aIn).not.toMatchObject(bIn);
  });

  test("a nested cyclic array with a subset element matches", () => {
    const arrA = [{ v: 1, extra: 2 }];
    arrA.push(arrA);
    const arrB = [{ v: 1 }];
    arrB.push(arrB);
    expect({ x: arrA }).toMatchObject({ x: arrB });
  });

  test("a function on a cycle matches itself and not an empty shape", () => {
    const f = () => {};
    const a = { v: 1, f };
    a.self = a;
    const bSame = { v: 1, f };
    bSame.self = bSame;
    const bEmpty = { v: 1, f: {} };
    bEmpty.self = bEmpty;
    expect(a).toMatchObject(bSame);
    expect(a).not.toMatchObject(bEmpty);
  });

  test("asymmetric matchers still run in the full comparison once a cycle closes", () => {
    const a = { v: 1 };
    a.self = a;
    const b = { v: expect.any(Number) };
    b.self = b;
    expect(a).toMatchObject(b);

    const aExtra = { v: 1, extra: 2 };
    aExtra.self = aExtra;
    expect(aExtra).not.toMatchObject(b);

    const aObj = { v: { k: 1, extra: 2 } };
    aObj.self = aObj;
    const bObj = { v: expect.objectContaining({ k: 1 }) };
    bObj.self = bObj;
    expect(aObj).toMatchObject(bObj);
  });
});

describe("promise matchers", () => {
  test("resolves chains through matchers", async () => {
    await expect(Promise.resolve({ ok: true })).resolves.toEqual({ ok: true });
  });

  test("rejects.toThrow with regex", async () => {
    const failing = async () => {
      throw new Error("async boom");
    };
    await expect(failing()).rejects.toThrow(/boom/);
  });
});

describe("values compared by what they hold", () => {
  test("Dates compare by time value across matchers", () => {
    expect(new Date(0)).not.toEqual(new Date(1));
    expect(new Date(0)).not.toStrictEqual(new Date(1));
    expect(new Date(5)).toEqual(new Date(5));
    expect(new Date(NaN)).toEqual(new Date(NaN));
    expect(new Date(NaN)).not.toEqual(new Date(0));
    expect({ at: new Date(0) }).not.toEqual({ at: new Date(1) });
    expect(new Date(0)).not.toEqual({});
    expect(Object.assign(new Date(0), { extra: 1 })).toEqual(new Date(0));
    expect({ d: new Date(0) }).not.toMatchObject({ d: new Date(1) });
    expect({}).not.toMatchObject(new Date(0));
    expect(new Date(0)).toMatchObject({});
    expect(new Date(0)).toMatchObject(Object.assign(new Date(0), { extra: 1 }));
    expect(new Date(5)).toMatchObject(Object.setPrototypeOf(new Date(0), null));
    expect(Object.assign(new Date(0), { extra: 1 })).toStrictEqual(new Date(0));
    expect(new Date(0)).not.toMatchObject(Object.create(Date.prototype));
    expect([new Date(0)]).not.toContainEqual(new Date(1));
    expect({ at: new Date(0) }).not.toEqual(
      expect.objectContaining({ at: new Date(1) }),
    );
  });

  test("Date subclasses compare by value loosely and by constructor strictly", () => {
    class SubDate extends Date {}
    expect(new SubDate(0)).toEqual(new Date(0));
    expect(new SubDate(0)).not.toStrictEqual(new Date(0));
  });

  test("toStrictEqual checks the constructor of arrays, Sets and Maps", () => {
    class SubArray extends Array {}
    class SubSet extends Set {}
    class SubMap extends Map {}
    expect(SubArray.of(1)).not.toStrictEqual([1]);
    expect(SubArray.of(1)).toEqual([1]);
    expect(new SubSet([1])).not.toStrictEqual(new Set([1]));
    expect(new SubMap([[1, 1]])).not.toStrictEqual(new Map([[1, 1]]));
  });

  test("functions tagged as Date or RegExp compare by string tag", () => {
    const fakeDate0 = () => {};
    fakeDate0[Symbol.toStringTag] = "Date";
    fakeDate0.valueOf = () => 0;
    const fakeDate1 = () => {};
    fakeDate1[Symbol.toStringTag] = "Date";
    fakeDate1.valueOf = () => 1;

    expect(new Date(0)).toEqual(fakeDate0);
    expect(new Date(0)).not.toStrictEqual(fakeDate0);
    expect(new Date(0)).toMatchObject(fakeDate0);
    expect(new Date(0)).not.toMatchObject(fakeDate1);

    const fakeRegExp = () => {};
    fakeRegExp[Symbol.toStringTag] = "RegExp";
    fakeRegExp.source = "a";
    fakeRegExp.flags = "g";
    expect(/a/g).toEqual(fakeRegExp);
    expect(/a/g).toMatchObject(fakeRegExp);
    expect(/a/g).not.toStrictEqual(fakeRegExp);
  });

  test("RegExps compare by source and flags", () => {
    expect(/a/).not.toEqual(/b/);
    expect(/a/g).not.toEqual(/a/i);
    expect(/a/gi).toEqual(/a/ig);
    expect(/a/).not.toEqual({});
    const moved = /a/g;
    moved.lastIndex = 5;
    expect(moved).toEqual(/a/g);
    expect(/a/).toMatchObject(/b/);
  });

  test("Number and Boolean objects compare by primitive value and ignore own keys", () => {
    expect(new Number(1)).toEqual(new Number(1));
    expect(new Number(1)).not.toEqual(new Number(2));
    expect(new Number(NaN)).toEqual(new Number(NaN));
    expect(new Number(-0)).not.toEqual(new Number(0));
    expect(new Number(1)).not.toEqual(1);
    expect(new Number(1)).not.toEqual({});
    expect(Object.assign(new Number(1), { x: 1 })).toStrictEqual(new Number(1));
    expect(new Boolean(true)).toEqual(new Boolean(true));
    expect(new Boolean(true)).not.toEqual(new Boolean(false));
    expect(new Boolean(true)).not.toEqual(true);
    expect(new Boolean(true)).not.toEqual({});
  });

  test("Number objects are shapes to toMatchObject", () => {
    expect(new Number(1)).toMatchObject(new Number(2));
  });

  test("own valueOf, Symbol.toPrimitive, source, flags and flag properties are read live", () => {
    class N extends Number { valueOf() { return 2; } }
    expect(new N(1)).toEqual(new Number(2));
    const d = Object.defineProperty(new Date(0), Symbol.toPrimitive, { value: () => 5 });
    expect(d).toEqual(new Date(5));
    const r = /a/g;
    Object.defineProperty(r, "source", { value: "b" });
    expect(r).toEqual(/b/g);
    expect(Object.defineProperty(/a/, "global", { value: true })).toEqual(/a/g);
    class R extends RegExp { get flags() { return "m"; } }
    expect(new R("a", "g")).toEqual(/a/m);
    const b = new Boolean(true);
    b.valueOf = () => false;
    expect(b).toEqual(new Boolean(false));
    const f = () => {};
    f[Symbol.toStringTag] = "Number";
    const g = () => {};
    g[Symbol.toStringTag] = "Number";
    expect(f).not.toEqual(g);
  });

  test("String objects compare by value and by own entries in order and count", () => {
    const str = (v, extra) => Object.assign(new String(v), extra);
    expect(new String("a")).toEqual(new String("a"));
    expect(new String("a")).not.toEqual(new String("b"));
    expect(new String("")).not.toEqual({});
    expect(new String("a")).not.toEqual({ 0: "a" });
    expect(new String("a")).not.toEqual("a");
    expect(str("a", { x: 1 })).not.toEqual(new String("a"));
    expect(str("a", { x: 1 })).not.toStrictEqual(new String("a"));
    expect(str("a", { x: undefined })).not.toEqual(new String("a"));
    expect(str("a", { x: 1, y: 2 })).not.toEqual(str("a", { y: 2, x: 1 }));
    const s = new String("a");
    s.valueOf = () => "b";
    expect(s).not.toEqual(new String("a"));
  });

  test("String objects under toMatchObject match entries in count, each value as a subset", () => {
    const str = (v, extra) => Object.assign(new String(v), extra);
    expect(new String("ab")).not.toMatchObject(new String("a"));
    expect(new String("ab")).toMatchObject({ 0: "a" });
    expect({ 0: "a", 1: "b" }).toMatchObject(new String("a"));
    expect(str("a", { x: 1 })).not.toMatchObject(new String("a"));
    expect(new String("a")).not.toMatchObject(str("a", { x: undefined }));
    expect(str("a", { x: { p: 1, q: 2 } })).toMatchObject(str("a", { x: { p: 1 } }));
    expect({ s: str("a", { x: { p: 1, q: 2 } }) }).toMatchObject({ s: str("a", { x: { p: 1 } }) });
    expect(new String("ab")).toMatchObject(Object.setPrototypeOf(new String("a"), null));
  });

  // Vitest compares two objects that both have an iterator through its iterableEquality, before any valueOf
  test("String objects compare as iterables: no valueOf call, and a subclass never equals a String", () => {
    const hide = (o, k, value) => Object.defineProperty(o, k, { value, configurable: true, writable: true });
    const thrower = () => { throw new Error("called"); };
    class SubString extends String {}
    expect(hide(new String("a"), "valueOf", thrower)).toEqual(new String("a"));
    expect(new String("a")).toEqual(hide(new String("a"), "valueOf", thrower));
    expect(hide(new String("a"), "valueOf", thrower)).toStrictEqual(new String("a"));
    expect(hide(new String("a"), "valueOf", thrower)).toMatchObject(new String("a"));
    expect(hide(new String("a"), "valueOf", thrower)).not.toEqual(new String("b"));
    expect(hide(new String("a"), "valueOf", () => "b")).toEqual(new String("a"));
    expect(hide(new String("a"), "valueOf", () => "b")).toMatchObject(new String("a"));
    expect(new SubString("a")).not.toEqual(new String("a"));
    expect(new String("a")).not.toEqual(new SubString("a"));
    expect([new SubString("a")]).not.toEqual([new String("a")]);
    expect(new SubString("a")).toEqual(new SubString("a"));
    expect(new SubString("a")).not.toMatchObject(new String("a"));
    expect(new String("a")).not.toMatchObject(new SubString("a"));
    expect({ s: new SubString("a") }).not.toMatchObject({ s: new String("a") });
    expect(new SubString("a")).toMatchObject(new SubString("a"));
  });

  test("a String object with an iterator, toString, Symbol.toPrimitive or size of its own is read live", () => {
    const hide = (o, k, value) => Object.defineProperty(o, k, { value, configurable: true, writable: true });
    const thrower = () => { throw new Error("called"); };
    const gen = (...values) => ({ *g() { yield* values; } }).g;
    expect(hide(new String("a"), "toString", () => "b")).not.toEqual(new String("a"));
    expect(hide(new String("a"), Symbol.toPrimitive, () => "b")).not.toEqual(new String("a"));
    expect(() => expect(hide(new String("a"), "toString", thrower)).toEqual(new String("a")))
      .toThrow("called");
    expect(hide(new String("ab"), Symbol.iterator, gen("a", "b"))).toEqual(new String("ab"));
    expect(hide(new String("ab"), Symbol.iterator, gen("a", "c"))).not.toEqual(new String("ab"));
    expect(hide(new String("ab"), Symbol.iterator, gen("a"))).not.toEqual(new String("ab"));
    expect(hide(new String("ab"), Symbol.iterator, gen("a", "b", "c"))).not.toEqual(new String("ab"));
    expect(hide(new String("a"), "size", 1)).not.toEqual(new String("a"));
    expect(hide(new String("a"), "size", 1)).toEqual(hide(new String("a"), "size", 1));
    expect(hide(new String("a"), "toString", () => "b")).not.toMatchObject(new String("a"));
    expect(hide(new String("ab"), Symbol.iterator, gen("a", "c"))).not.toMatchObject(new String("ab"));
    expect(hide(new String("a"), "size", 1)).not.toMatchObject(new String("a"));
    let made = 0;
    class Counted extends String {
      #n = made++;
      toString() { return `v${this.#n}`; }
    }
    expect(new Counted("a")).not.toEqual(new Counted("a"));

    // a comparison that stops early closes the iterator it was reading
    let closed = 0;
    const endless = () => ({ next: () => ({ done: false, value: "z" }), return() { closed++; return {}; } });
    expect(hide(new String("ab"), Symbol.iterator, endless)).not.toEqual(new String("ab"));
    expect(closed).toBe(1);

    // a String object that yields itself is a cycle
    const selfish = () => { const s = new String("a"); return hide(s, Symbol.iterator, ({ *g() { yield s; } }).g); };
    expect(selfish()).toEqual(selfish());
  });

  test("a String-tagged object compares by valueOf alone without an iterator, by what it yields with one", () => {
    const hide = (o, k, value) => Object.defineProperty(o, k, { value, configurable: true, writable: true });
    const thrower = () => { throw new Error("called"); };
    const gen = (...values) => ({ *g() { yield* values; } }).g;
    const tagged = (text, extra) => ({ [Symbol.toStringTag]: "String", valueOf: () => text, ...extra });
    expect(new String("a")).toEqual(tagged("a"));
    expect(tagged("a", { x: 1 })).toEqual(tagged("a", { y: 2 }));
    expect(tagged("a")).not.toEqual(tagged("b"));
    expect(tagged("a")).not.toMatchObject(new String("a"));
    expect(hide(new String("a"), Symbol.iterator, undefined)).toEqual(new String("a"));
    expect(hide(new String("a"), Symbol.iterator, undefined)).not.toEqual(new String("b"));
    expect(hide(new String("a"), Symbol.iterator, undefined)).toMatchObject(new String("a"));
    const one = gen(1);
    const iterable = (iterator) => ({ [Symbol.toStringTag]: "String", [Symbol.iterator]: iterator, valueOf: thrower });
    expect(iterable(one)).toEqual(iterable(one));
    expect(iterable(gen(1))).not.toEqual(iterable(gen(2)));
    const taggedArray = () => hide(["a"], Symbol.toStringTag, "String");
    expect(taggedArray()).not.toEqual(taggedArray());
  });

  test("boxed Symbol and BigInt objects follow Vitest class-only equality", () => {
    const sym = Symbol("a");
    expect(Object(sym)).not.toEqual(sym);
    expect(Object(sym)).not.toEqual({});
    expect(Object(Symbol("a"))).toEqual(Object(Symbol("b")));
    expect(Object(Symbol("a"))).toStrictEqual(Object(Symbol("b")));

    expect(Object(1n)).not.toEqual(1n);
    expect(Object(1n)).not.toEqual({});
    expect(Object(1n)).toEqual(Object(2n));
    expect(Object(1n)).toStrictEqual(Object(2n));
  });

  test("boxed values, Dates and RegExps inside Sets and Maps", () => {
    expect(new Set([new Date(0)])).toEqual(new Set([new Date(0)]));
    expect(new Set([new Date(0)])).not.toEqual(new Set([new Date(1)]));
    expect(new Set([new Number(1)])).toEqual(new Set([new Number(1)]));
    expect(new Set([new Number(1)])).not.toEqual(new Set([new Number(2)]));
    expect(new Set([new Number(1)])).not.toEqual(new Set([1]));
    expect(new Set([new String("a")])).not.toEqual(new Set([new String("b")]));
    expect(new Set([new Boolean(true)])).not.toEqual(new Set([new Boolean(false)]));
    expect(new Set([/a/])).not.toEqual(new Set([/b/]));
    expect(new Map([[new Number(1), "a"]])).not.toEqual(
      new Map([[new Number(2), "a"]]),
    );
    expect(new Map([["k", new Date(0)]])).not.toEqual(
      new Map([["k", new Date(1)]]),
    );
    expect(new Map([[Object(1n), "a"]])).toEqual(new Map([[Object(2n), "a"]]));
  });

  // The oracle runs on a Node without a Temporal global, so these values carry Temporal's string tags: Vitest
  // dispatches on Object.prototype.toString alone, calling equals() for the seven point-in-time and calendar types
  // and comparing toString() for Duration, never the keys. Real Temporal values are in tests/built-ins.
  test("Temporal-tagged objects compare by equals() and Duration by toString()", () => {
    // equals() and toString() sit on the prototype and disagree with the one own key, so a verdict shows which decided
    const point = (tag, id) => Object.assign(Object.create({
      [Symbol.toStringTag]: tag,
      equals(other) { return other.id !== this.id; },
    }), { id });
    for (const type of ["Instant", "ZonedDateTime", "PlainDateTime", "PlainDate", "PlainTime", "PlainYearMonth",
      "PlainMonthDay"]) {
      const tag = `Temporal.${type}`;
      expect(point(tag, 1)).toEqual(point(tag, 2));
      expect(point(tag, 1)).not.toEqual(point(tag, 1));
      expect(point(tag, 1)).not.toEqual({ id: 2 });
      expect(point(tag, 1)).not.toEqual(point("Temporal.Other", 2));
    }
    const duration = (text, id) => Object.assign(Object.create({
      [Symbol.toStringTag]: "Temporal.Duration",
      toString: () => text,
    }), { id });
    expect(duration("PT1H", 1)).toEqual(duration("PT1H", 2));
    expect(duration("PT1H", 1)).not.toEqual(duration("PT60M", 1));
    expect(new Set([duration("PT1H", 1)])).not.toEqual(new Set([duration("PT2H", 1)]));
  });

  test("a Temporal-tagged equals() decides by whether its answer is truthy, under not as well", () => {
    const tagged = (answer) => ({ [Symbol.toStringTag]: "Temporal.PlainDate", equals: () => answer });
    expect(tagged(1)).toEqual(tagged(1));
    expect(tagged("yes")).toStrictEqual(tagged("yes"));
    expect(tagged(0)).not.toEqual(tagged(0));
    expect(tagged("")).not.toStrictEqual(tagged(""));
    expect({ d: tagged(0) }).not.toEqual({ d: tagged(0) });
    expect(() => expect(tagged(0)).toEqual(tagged(0))).toThrow();
    expect(() => expect(tagged(1)).not.toEqual(tagged(1))).toThrow();
  });

  test("URLs compare by href", () => {
    expect(new URL("https://a.example")).toEqual(new URL("https://a.example/"));
    expect(new URL("https://a.example")).not.toEqual(new URL("https://b.example"));
    expect(new URL("https://a.example")).not.toEqual({});
  });

  test("toEqual ignores buffer bytes and toStrictEqual compares them", () => {
    expect(new ArrayBuffer(1)).toEqual(new ArrayBuffer(2));
    expect(new DataView(new Uint8Array([1]).buffer)).toEqual(
      new DataView(new Uint8Array([2]).buffer),
    );
    expect(new ArrayBuffer(1)).not.toEqual({});
    expect(new ArrayBuffer(1)).not.toStrictEqual(new ArrayBuffer(2));
    expect(new Uint8Array([1]).buffer).not.toStrictEqual(new Uint8Array([2]).buffer);
    expect(new DataView(new Uint8Array([1]).buffer)).not.toStrictEqual(
      new DataView(new Uint8Array([2]).buffer),
    );
  });

  test("a buffer without its prototype is not compared byte by byte", () => {
    expect(Object.setPrototypeOf(new Uint8Array([1]).buffer, null)).toStrictEqual(
      Object.setPrototypeOf(new ArrayBuffer(1), null),
    );
  });

  test("custom Symbol.toStringTag separates plain objects and Arrays but not Sets/Maps/TypedArrays", () => {
    expect({ [Symbol.toStringTag]: "A" }).not.toEqual({ [Symbol.toStringTag]: "B" });
    expect({ [Symbol.toStringTag]: "A" }).not.toEqual({});
    const taggedArray = [1];
    Object.defineProperty(taggedArray, Symbol.toStringTag, { value: "Other" });
    expect(taggedArray).not.toEqual([1]);
    const taggedSet = new Set([1]);
    Object.defineProperty(taggedSet, Symbol.toStringTag, { value: "Other" });
    expect(taggedSet).toEqual(new Set([1]));
  });
});

describe("toMatchObject with Sets and Maps of values compared by class", () => {
  const str = (value, extra) => Object.assign(new String(value), extra);
  const cyclic = (o) => {
    o.self = o;
    return o;
  };

  test("Dates, RegExps and boxed values as Set members", () => {
    expect(new Set([new Date(0)])).toMatchObject(new Set([new Date(0)]));
    expect(new Set([new Date(0)])).not.toMatchObject(new Set([new Date(1)]));
    expect(new Set([new Date(0)])).toMatchObject(new Set([{}]));
    expect(new Set([{}])).not.toMatchObject(new Set([new Date(0)]));
    // an expected RegExp, Number or Boolean object is a shape without keys
    expect(new Set([/a/])).toMatchObject(new Set([/b/]));
    expect(new Set([{}])).toMatchObject(new Set([/a/]));
    expect(new Set([new Number(1)])).toMatchObject(new Set([new Number(2)]));
    expect(new Set([new Boolean(true)])).toMatchObject(new Set([new Boolean(false)]));
    expect(new Set([new String("ab")])).toMatchObject(new Set([new String("ab")]));
    expect(new Set([new String("a")])).not.toMatchObject(new Set([new String("b")]));
  });

  test("Dates, RegExps and boxed values as Map keys and values", () => {
    expect(new Map([[new Date(0), 1]])).toMatchObject(new Map([[new Date(0), 1]]));
    expect(new Map([[new Date(0), 1]])).not.toMatchObject(new Map([[new Date(1), 1]]));
    expect(new Map([[/a/, 1]])).toMatchObject(new Map([[/b/, 1]]));
    expect(new Map([[new Number(1), 1]])).toMatchObject(new Map([[new Number(2), 1]]));
    expect(new Map([[new Boolean(true), 1]])).toMatchObject(new Map([[new Boolean(false), 1]]));
    expect(new Map([[new String("a"), 1]])).toMatchObject(new Map([[new String("a"), 1]]));
    expect(new Map([[new String("a"), 1]])).not.toMatchObject(new Map([[new String("b"), 1]]));
    expect(new Map([["k", new Date(0)]])).toMatchObject(new Map([["k", new Date(0)]]));
    expect(new Map([["k", new Date(0)]])).not.toMatchObject(new Map([["k", new Date(1)]]));
    expect(new Map([["k", /a/]])).toMatchObject(new Map([["k", /b/]]));
    expect(new Map([["k", new Number(1)]])).toMatchObject(new Map([["k", new Number(2)]]));
    expect(new Map([["k", new Boolean(true)]])).toMatchObject(new Map([["k", new Boolean(false)]]));
    expect(new Map([["k", new String("a")]])).toMatchObject(new Map([["k", new String("a")]]));
    expect(new Map([["k", new String("a")]])).not.toMatchObject(new Map([["k", new String("b")]]));
  });

  test("an expected String object or typed array among members describes its index keys", () => {
    expect(new Set([new String("ab")])).toMatchObject(new Set([new String("a")]));
    expect(new Set([[new String("ab")]])).toMatchObject(new Set([[new String("a")]]));
    expect(new Map([[new String("ab"), 1]])).toMatchObject(new Map([[new String("a"), 1]]));
    expect(new Map([["k", new String("ab")]])).toMatchObject(new Map([["k", new String("a")]]));
    expect(new Set([str("a", { x: 1, y: 2 })])).toMatchObject(new Set([str("a", { x: 1 })]));
    expect(new Set([new Uint8Array([1, 2])])).toMatchObject(new Set([new Uint8Array([1])]));
    expect(new Set([new Uint8Array([1, 2])])).not.toMatchObject(new Set([new Uint8Array([2])]));
    expect(new Map([["k", new Uint8Array([1, 2])]])).toMatchObject(new Map([["k", new Uint8Array([1])]]));
    expect(new Map([[new Uint8Array([1, 2]), 1]])).toMatchObject(new Map([[new Uint8Array([1]), 1]]));
    expect(new Map([[new Uint8Array([1, 2]), 1]])).not.toMatchObject(new Map([[new Uint8Array([2]), 1]]));
    expect(str("a", { x: new String("bc") })).toMatchObject(str("a", { x: new String("b") }));
    expect(str("a", { x: new Uint8Array([1, 2]) })).toMatchObject(str("a", { x: new Uint8Array([1]) }));
    // below a key, and outside any container, they still compare as iterables
    expect(new Set([{ s: new String("ab") }])).not.toMatchObject(new Set([{ s: new String("a") }]));
    expect({ k: new String("ab") }).not.toMatchObject({ k: new String("a") });
    expect({ k: new Uint8Array([1, 2]) }).not.toMatchObject({ k: new Uint8Array([1]) });
    expect(new Uint8Array([1, 2])).not.toMatchObject(new Uint8Array([1]));
  });

  test("the full comparison once a cycle closes compares values by class", () => {
    expect(cyclic({ d: new Date(0) })).toMatchObject(cyclic({ d: new Date(0) }));
    expect(cyclic({ d: new Date(0) })).not.toMatchObject(cyclic({ d: new Date(1) }));
    expect(cyclic({ r: /a/ })).toMatchObject(cyclic({ r: /a/ }));
    expect(cyclic({ r: /a/ })).not.toMatchObject(cyclic({ r: /b/ }));
    expect(cyclic({ n: new Number(1) })).not.toMatchObject(cyclic({ n: new Number(2) }));
    expect(cyclic({ n: new Boolean(true) })).not.toMatchObject(cyclic({ n: new Boolean(false) }));
    expect(cyclic({ s: new String("a") })).toMatchObject(cyclic({ s: new String("a") }));
    expect(cyclic({ s: new String("a") })).not.toMatchObject(cyclic({ s: new String("b") }));
    expect(cyclic({ n: new Number(1), d: new Date(0) })).not.toMatchObject(cyclic({ n: new Number(1) }));
    expect(cyclic({ s: new Set([new Date(0)]) })).toMatchObject(cyclic({ s: new Set([new Date(0)]) }));
    expect(cyclic({ s: new Set([{ a: 1, b: 2 }]) })).not.toMatchObject(cyclic({ s: new Set([{ a: 1 }]) }));
  });

  test("Sets and Maps beside Dates and inside String objects keep the subset rule", () => {
    expect({ d: new Date(0), s: new Set([{ a: 1, b: 2 }]) }).toMatchObject({ d: new Date(0), s: new Set([{ a: 1 }]) });
    expect({ d: new Date(0), s: new Set([{ a: 1, b: 2 }]) }).not.toMatchObject({ d: new Date(1), s: new Set([{ a: 1 }]) });
    expect(str("a", { x: new Set([{ a: 1, b: 2 }]) })).toMatchObject(str("a", { x: new Set([{ a: 1 }]) }));
    expect(str("a", { x: new Map([["k", { a: 1, b: 2 }]]) })).toMatchObject(str("a", { x: new Map([["k", { a: 1 }]]) }));
    expect(str("a", { x: new Set([1, 2]) })).not.toMatchObject(str("a", { x: new Set([1]) }));
    expect(new Set([str("a", { x: { a: 1, b: 2 } })])).toMatchObject(new Set([str("a", { x: { a: 1 } })]));
    expect(new Map([[new Date(0), { a: 1, b: 2 }]])).toMatchObject(new Map([[new Date(0), { a: 1 }]]));
    expect({ n: new Number(1) }).not.toMatchObject({ n: new Set() });
    expect({ r: /a/ }).not.toMatchObject({ r: new Set() });
  });

  test("a cycle through a Set or Map closes as in Vitest wherever the container sits", () => {
    // each member points back at its container through a key
    const set = (extra) => {
      const member = extra ? { x: 1, extra: 2 } : { x: 1 };
      const s = new Set([member]);
      member.s = s;
      return s;
    };
    const map = (extra) => {
      const value = extra ? { x: 1, extra: 2 } : { x: 1 };
      const m = new Map([["k", value]]);
      value.m = m;
      return m;
    };
    // reached through a key, the container's pair is forgotten at the member's key, so the cycle closes on the
    // container as a shape and compares in full
    expect({ k: set(true) }).not.toMatchObject({ k: set(false) });
    expect({ k: [set(true)] }).not.toMatchObject({ k: [set(false)] });
    expect({ k: [set(false)] }).toMatchObject({ k: [set(false)] });
    expect({ k: [map(true)] }).not.toMatchObject({ k: [map(false)] });
    expect({ k: [[set(true)]] }).not.toMatchObject({ k: [[set(false)]] });
    expect({ k: new Set([[set(true)]]) }).not.toMatchObject({ k: new Set([[set(false)]]) });
    // reached before any key, the container's pair is kept and closes the cycle as equal
    expect(set(true)).toMatchObject(set(false));
    expect([set(true)]).toMatchObject([set(false)]);
    expect(new Set([[set(true)]])).toMatchObject(new Set([[set(false)]]));
    expect(new Set([set(true)])).toMatchObject(new Set([set(false)]));
    // the same with a member that reaches its container two keys down
    const deep = (extra) => {
      const member = extra ? { x: 1, extra: 2 } : { x: 1 };
      const s = new Set([member]);
      member.o = { s };
      return s;
    };
    expect(deep(true)).toMatchObject(deep(false));
    expect({ k: deep(true) }).not.toMatchObject({ k: deep(false) });
    expect({ k: [deep(true)] }).not.toMatchObject({ k: [deep(false)] });
  });

  test("a shape walk that begins at a member keeps no shape object from outside it", () => {
    // the member points at itself through a Set; the shape unrolls that Set twice and ends in an empty shape
    const member = () => {
      const m = {};
      m.k = new Set([m]);
      return m;
    };
    const shape = () => ({ k: new Set([{ k: new Set([{}]) }]) });
    expect(new Set([member()])).not.toMatchObject(new Set([shape()]));
    expect(new Map([["x", member()]])).not.toMatchObject(new Map([["x", shape()]]));
    expect([member()]).toMatchObject([shape()]);
    expect({ r: member() }).toMatchObject({ r: shape() });
    // a cycle that closes inside a member's walk is compared in full, and its Set and Map members still as shapes
    const withSet = (extra) => cyclic({ s: new Set([extra ? { a: 1, b: 2 } : { a: 1 }]) });
    const withMap = (extra) => cyclic({ m: new Map([["k", extra ? { a: 1, b: 2 } : { a: 1 }]]) });
    const deepSet = (extra) => cyclic({ s: new Set([{ a: 1, o: extra ? { z: 1, y: 2 } : { z: 1 } }]) });
    expect(new Set([withSet(true)])).toMatchObject(new Set([withSet(false)]));
    expect(new Set([withMap(true)])).toMatchObject(new Set([withMap(false)]));
    expect(new Set([deepSet(true)])).toMatchObject(new Set([deepSet(false)]));
    expect(new Set([withSet(false)])).toMatchObject(new Set([withSet(false)]));
    expect({ r: withSet(true) }).not.toMatchObject({ r: withSet(false) });
    expect(withSet(true)).not.toMatchObject(withSet(false));
    expect([withSet(true)]).not.toMatchObject([withSet(false)]);
    // a String object, and a Map inside an array, on such a cycle keep the member rule too
    const withStr = (x, text = "a") => cyclic({ s: str(text, { x }) });
    expect(new Set([withStr({ p: 1, q: 2 })])).toMatchObject(new Set([withStr({ p: 1 })]));
    expect(new Set([withStr({ p: 1, q: 2 })])).not.toMatchObject(new Set([withStr({ p: 2 })]));
    expect(new Set([withStr({ p: 1 })])).not.toMatchObject(new Set([withStr({ p: 1 }, "b")]));
    expect({ r: withStr({ p: 1, q: 2 }) }).not.toMatchObject({ r: withStr({ p: 1 }) });
    const withMapList = (extra) => cyclic({ l: [new Map([["k", extra ? { a: 1, b: 2 } : { a: 1 }]])] });
    expect(new Set([withMapList(true)])).toMatchObject(new Set([withMapList(false)]));
    expect({ r: withMapList(true) }).not.toMatchObject({ r: withMapList(false) });
  });

  test("a match is not carried to a path where the same pair closes a cycle", () => {
    // M sits in both Sets, so it matches unwalked, as in Vitest, and the cycle back to A through it stays unseen there
    const sharedMember = (firstKey) => {
      const E = {};
      const A = {};
      const M = { k2: E };
      A.k = new Set([M]);
      E.a = A;
      const r1 = { a: { k: new Set([M]), extra: 1 } };
      const second = { k: new Set([{ k2: r1 }]) };
      return firstKey ? [{ first: r1, second }, { first: E, second: A }] : [{ second, first: r1 }, { second: A, first: E }];
    };
    const [received, expected] = sharedMember(true);
    expect(received).not.toMatchObject(expected);
    const [receivedSwapped, expectedSwapped] = sharedMember(false);
    expect(receivedSwapped).not.toMatchObject(expectedSwapped);
    // the same holds for an array both sides hold, which matches unwalked, as Vitest's eq answers Object.is first
    const sharedArray = () => {
      const E = {};
      const A = {};
      const L = [{ k2: E }];
      A.k = L;
      E.a = A;
      const r1 = { a: { k: L, extra: 1 } };
      return [{ first: r1, second: { k: [{ k2: r1 }] } }, { first: E, second: A }];
    };
    const [arrayReceived, arrayExpected] = sharedArray();
    expect(arrayReceived).not.toMatchObject(arrayExpected);
    const self = [];
    self.push(self);
    expect({ w: self }).toMatchObject({ w: [self] });
    const E = {};
    const A = {};
    const K = { k2: E };
    A.m = new Map([[K, 1]]);
    E.a = A;
    const r1 = { a: { m: new Map([[K, 1]]), extra: 1 } };
    expect({ first: r1, second: { m: new Map([[{ k2: r1 }, 1]]) } }).not.toMatchObject({ first: E, second: A });
    // a container met first as an element and then under a key closes its cycle on the key's shape the second time
    const set = (extra) => {
      const member = extra ? { x: 1, extra: 2 } : { x: 1 };
      const s = new Set([member]);
      member.s = s;
      return s;
    };
    const map = (extra) => {
      const value = extra ? { x: 1, extra: 2 } : { x: 1 };
      const m = new Map([["k", value]]);
      value.m = m;
      return m;
    };
    const text = (extra) => {
      const s = new String("a");
      s.e = extra ? { x: 1, extra: 2, back: s } : { x: 1, back: s };
      return s;
    };
    for (const make of [set, map, text]) {
      const s1 = make(true);
      const s2 = make(false);
      expect([s1, { k: s1 }]).not.toMatchObject([s2, { k: s2 }]);
      const e1 = make(false);
      expect([e1, { k: e1 }]).toMatchObject([s2, { k: s2 }]);
    }
    // a pair that matched with no container under comparison does not match where its container is paired with
    // another one: below the Set compared first, a.s meets X again beside a different expected Set
    const a = {};
    const X = new Set([{ inner: a }]);
    a.s = X;
    const b = { s: new Set([{}]) };
    const Y = new Set([{ inner: b }]);
    expect({ p: a }).toMatchObject({ p: b });
    expect([{ p: a }, X]).not.toMatchObject([{ p: b }, Y]);
  });

  test("every expected member is tried, so a getter on a later one runs", () => {
    const boom = {
      get a() {
        throw new Error("boom");
      },
    };
    expect(() => expect(new Set([{ a: 1 }, { a: 1, z: 1 }])).toMatchObject(new Set([{ a: 1 }, boom]))).toThrow("boom");
  });

  test("a String object or array met again is paired on the received side", () => {
    const self = () => cyclic(new String("a"));
    const ring = () => {
      const a = new String("a");
      const b = new String("a");
      const c = new String("a");
      a.self = b;
      b.self = c;
      c.self = a;
      return a;
    };
    expect(self()).not.toMatchObject(ring());
    expect(ring()).toMatchObject(self());
    expect(new Set([self()])).not.toMatchObject(new Set([ring()]));
    // Vitest overflows the stack building the diff of the positive form, so only the negated one is asserted
    const one = () => {
      const a = [];
      a.push(a);
      return a;
    };
    const two = () => {
      const b1 = [];
      b1.push([b1]);
      return b1;
    };
    expect(new Set([two()])).not.toMatchObject(new Set([one()]));
  });
});

describe("Set members and Map entries are compared with every candidate", () => {
  class Boom extends Error {}
  const boom = (key) =>
    Object.defineProperty({}, key, {
      enumerable: true,
      get() {
        throw new Boom("read");
      },
    });
  // an expected member that records each received value it is compared with
  const recording = (seen, value) =>
    expect.toSatisfy((x) => {
      seen.push(x);
      return x !== null && typeof x === "object" && x.v === value;
    });
  const a = { v: 1 }, b = { v: 2 };

  test("a later Set candidate's getter runs after an earlier one matched", () => {
    expect(() => expect(new Set([{ v: 1 }, 2])).not.toEqual(new Set([{ v: 1 }, boom("v")]))).toThrow(Boom);
  });

  test("a later Set candidate's getter runs under toStrictEqual too", () => {
    expect(() => expect(new Set([{ v: 1 }, 2])).not.toStrictEqual(new Set([{ v: 1 }, boom("v")]))).toThrow(Boom);
  });

  test("a later Set candidate's asymmetric matcher runs after an earlier one matched", () => {
    const throwing = expect.toSatisfy(() => {
      throw new Boom("matcher");
    });
    expect(() => expect(new Set([{ v: 1 }, { v: 1 }])).toEqual(new Set([{ v: 1 }, throwing]))).toThrow(Boom);
  });

  // the second received key is a primitive, which no expected key's getter is read against: only the first entry's
  // search, after it matched, can reach the getter
  const received = () => new Map([[{ k: 1 }, 1], [2, 2]]);
  const expected = () => new Map([[{ k: 1 }, 1], [boom("k"), 3]]);

  test("a later Map key's getter runs after an earlier entry matched", () => {
    expect(() => expect(received()).not.toEqual(expected())).toThrow(Boom);
  });

  test("a later Map key's getter runs under toStrictEqual too", () => {
    expect(() => expect(received()).not.toStrictEqual(expected())).toThrow(Boom);
  });

  test("each received member of equal Sets is compared with every expected member under toEqual", () => {
    const first = [], second = [], third = [];
    const c = { v: 3 };
    expect(new Set([a, b, c])).toEqual(new Set([recording(first, 1), recording(second, 2), recording(third, 3)]));
    expect([first, second, third]).toEqual([[a, b, c], [a, b, c], [a, b, c]]);
  });

  test("each received member of equal Sets is compared with every expected member under toStrictEqual", () => {
    const first = [], second = [], third = [];
    const c = { v: 3 };
    expect(new Set([a, b, c])).toStrictEqual(new Set([recording(first, 1), recording(second, 2), recording(third, 3)]));
    expect([first, second, third]).toEqual([[a, b, c], [a, b, c], [a, b, c]]);
  });


  test("each received member of unequal Sets is compared with every expected member under toEqual", () => {
    const one = [], two = [];
    const d = { w: 1 };
    expect(new Set([a, d])).not.toEqual(new Set([recording(one, 1), recording(two, 1)]));
    expect([one, two]).toEqual([[a, d], [a, d]]);
  });

  test("each received member of unequal Sets is compared with every expected member under toStrictEqual", () => {
    const one = [], two = [];
    const d = { w: 1 };
    expect(new Set([a, d])).not.toStrictEqual(new Set([recording(one, 1), recording(two, 1)]));
    expect([one, two]).toEqual([[a, d], [a, d]]);
  });


  test("a member the expected Set holds is compared with nothing", () => {
    const seen = [];
    const shared = { v: 1 };
    expect(new Set([shared, 2])).not.toEqual(new Set([recording(seen, 9), shared]));
    expect(seen).toEqual([2]);
  });

  test("the first received Set member that matches nothing ends the comparison", () => {
    const first = [], second = [];
    const unmatched = { w: 9 };
    expect(new Set([unmatched, { v: 1 }])).not.toEqual(new Set([recording(first, 1), recording(second, 1)]));
    expect([first, second]).toEqual([[unmatched], [unmatched]]);
  });

  test("the first received Map entry that matches nothing ends the comparison", () => {
    const first = [], second = [];
    const unmatched = { w: 9 };
    expect(new Map([[unmatched, 1], [{ v: 1 }, 1]])).not.toEqual(new Map([[recording(first, 1), 1], [recording(second, 1), 1]]));
    expect([first, second]).toEqual([[unmatched], [unmatched]]);
  });

  test("every expected Map key is compared with each received key", () => {
    const first = [], second = [];
    expect(new Map([[a, 1], [b, 2]])).toEqual(new Map([[recording(first, 1), 1], [recording(second, 2), 2]]));
    expect([first, second]).toEqual([[a, b], [a, b]]);
  });

  test("a Map entry's value is compared only with the values whose key matched", () => {
    const one = [], two = [];
    expect(new Map([[{ k: 1 }, a], [{ k: 2 }, b]])).toEqual(new Map([[{ k: 2 }, recording(two, 2)], [{ k: 1 }, recording(one, 1)]]));
    expect([one, two]).toEqual([[a], [b]]);
  });

  test("a Map entry whose value equals the one under its key is compared once", () => {
    const key = {};
    const seen = [];
    expect(new Map([[key, a]])).toEqual(new Map([[key, recording(seen, 1)]]));
    expect(seen).toEqual([a]);
  });

  test("a Map entry whose value differs from the one under its key is compared with the entries again", () => {
    const key = {};
    const seen = [];
    expect(new Map([[key, b]])).not.toEqual(new Map([[key, recording(seen, 1)]]));
    expect(seen).toEqual([b, b]);
  });

  test("members of nested Sets are compared with every candidate", () => {
    const first = [], second = [];
    expect(new Set([new Set([a, b])])).toEqual(new Set([new Set([recording(first, 1), recording(second, 2)])]));
    expect([first, second]).toEqual([[a, b], [a, b]]);
  });

  test("a Set in an error's cause is compared with every candidate", () => {
    const first = [], second = [];
    expect(new Error("x", { cause: new Set([a, b]) })).toEqual(
      new Error("x", { cause: new Set([recording(first, 1), recording(second, 2)]) }),
    );
    expect([first, second]).toEqual([[a, b], [a, b]]);
  });

  test("objectContaining compares its sample's Set member with every received member", () => {
    const sample = [];
    const c = { v: 1, w: 1 };
    expect({ s: new Set([a, c]) }).toEqual(expect.objectContaining({ s: new Set([recording(sample, 1), { v: 1, w: 1 }]) }));
    expect(sample).toEqual([a, c]);
  });

  test("a Set that holds itself equals another such Set", () => {
    const self = new Set();
    self.add(self);
    const other = new Set();
    other.add(other);
    expect(self).toEqual(other);
  });

  test("a Set that holds itself does not equal two Sets that hold each other", () => {
    const self = new Set();
    self.add(self);
    const b1 = new Set();
    const b2 = new Set([b1]);
    b1.add(b2);
    expect(self).not.toEqual(b1);
  });

  test("two Sets that hold each other equal a Set that holds itself", () => {
    const self = new Set();
    self.add(self);
    const a1 = new Set();
    const a2 = new Set([a1]);
    a1.add(a2);
    expect(a1).toEqual(self);
  });

  test("a Set that holds itself and an object strictly equals another such Set", () => {
    const withObject = () => {
      const s = new Set([{ v: 1 }]);
      s.add(s);
      return s;
    };
    expect(withObject()).toStrictEqual(withObject());
  });

  test("two Maps that hold each other equal a Map that holds itself", () => {
    const m1 = new Map();
    const m2 = new Map([["k", m1]]);
    m1.set("k", m2);
    const m = new Map();
    m.set("k", m);
    expect(m1).toEqual(m);
  });

  test("a Map that is its own key and value equals another such Map", () => {
    const keyed = () => {
      const k = new Map();
      k.set(k, k);
      return k;
    };
    expect(keyed()).toEqual(keyed());
  });
});

// vitest's JestExtendPlugin settles a matcher's result that is an object with
// a then method: the assertion returns result.then(settle), settle throwing
// the matcher's message when pass fails its polarity. The assertion counts at
// the expect call, so an unawaited one counts for its own test.
const laterTurns = async (n) => {
  for (const _ of Array.from({ length: n })) await null;
};
expect.extend({
  async toBeAsyncTwo(received) {
    return { pass: received === 2, message: () => `expected ${received} to be 2` };
  },
  async toBeSlowTwo(received) {
    await laterTurns(50);
    return { pass: received === 2, message: () => `slow ${received}` };
  },
  async toBeTimedTwo(received) {
    await new Promise((resolve) => setTimeout(resolve, 10));
    return { pass: received === 2, message: () => `timed ${received}` };
  },
  async toRejectInside() {
    throw new RangeError("the matcher failed");
  },
  async toResolveNoPass() {
    return { message: () => "no pass" };
  },
  async toSeeIsNot() {
    return { pass: !this.isNot, message: () => `isNot ${this.isNot}` };
  },
  toBeLaterThenable(received) {
    return {
      then(resolve) {
        return Promise.resolve().then(() => resolve({ pass: received === 2, message: () => `later ${received}` }));
      },
    };
  },
  toBeAtOnceThenable(received) {
    return {
      then(resolve) {
        resolve({ pass: received === 2, message: () => `at once ${received}` });
        return "what then returned";
      },
    };
  },
  toHaveThrowingThen() {
    return {
      then() {
        throw new TypeError("then threw");
      },
    };
  },
  toReturnAFunction() {
    const result = () => {};
    result.then = () => {};
    result.pass = false;
    result.message = () => "function result";
    return result;
  },
});

describe("an async expect.extend matcher as an assertion", () => {
  test("a passing one resolves to undefined", async () => {
    await expect(expect(2).toBeAsyncTwo()).resolves.toBe(undefined);
  });

  test("a failing one rejects with its message", async () => {
    await expect(expect(1).toBeAsyncTwo()).rejects.toThrow("expected 1 to be 2");
  });

  test("negated", async () => {
    await expect(1).not.toBeAsyncTwo();
    await expect(expect(2).not.toBeAsyncTwo()).rejects.toThrow("expected 2 to be 2");
  });

  test("one that settles after many turns", async () => {
    await expect(2).toBeSlowTwo();
    await expect(expect(1).toBeSlowTwo()).rejects.toThrow("slow 1");
  });

  test("a matcher that rejects rejects the assertion with its error", async () => {
    await expect(expect(1).toRejectInside()).rejects.toThrow(RangeError);
    await expect(expect(1).not.toRejectInside()).rejects.toThrow("the matcher failed");
  });

  test("a result without pass fails, and passes negated", async () => {
    await expect(expect(1).toResolveNoPass()).rejects.toThrow("no pass");
    await expect(1).not.toResolveNoPass();
  });

  test("the matcher sees the polarity", async () => {
    await expect(1).toSeeIsNot();
    await expect(1).not.toSeeIsNot();
  });

  test("a thenable that settles later", async () => {
    await expect(2).toBeLaterThenable();
    await expect(expect(1).toBeLaterThenable()).rejects.toThrow("later 1");
  });

  test("the assertion returns what the thenable's then returned", () => {
    expect(expect(2).toBeAtOnceThenable()).toBe("what then returned");
  });

  test("a thenable that settles at once with a failure throws at the call", () => {
    expect(() => expect(1).toBeAtOnceThenable()).toThrow("at once 1");
  });

  test("a then that throws throws at the call", () => {
    expect(() => expect(1).toHaveThrowingThen()).toThrow("then threw");
  });

  test("a function result is not a thenable", () => {
    expect(() => expect(1).toReturnAFunction()).toThrow("function result");
  });

  test("through resolves and rejects", async () => {
    await expect(Promise.resolve(2)).resolves.toBeAsyncTwo();
    await expect(Promise.reject(2)).rejects.toBeAsyncTwo();
    await expect(Promise.resolve(1)).resolves.not.toBeAsyncTwo();
    await expect(Promise.reject(1)).rejects.not.toBeAsyncTwo();
    await expect(expect(Promise.resolve(1)).resolves.toBeAsyncTwo()).rejects.toThrow("expected 1 to be 2");
    await expect(expect(Promise.reject(2)).rejects.not.toBeAsyncTwo()).rejects.toThrow("expected 2 to be 2");
  });

  test("counts for expect.hasAssertions", async () => {
    expect.hasAssertions();
    await expect(2).toBeAsyncTwo();
  });

  test("an unawaited one counts for its own test", () => {
    expect.assertions(1);
    expect(2).toBeSlowTwo();
  });

  // it settles on a timer while the next test waits on a longer one: Vitest runs the next test meanwhile, so a
  // count taken at settle would land there; GocciaScript runs a test's timers before the next test
  test("an unawaited one settling later", () => {
    expect(2).toBeTimedTwo();
  });

  test("never counts for the next test", async () => {
    expect.assertions(1);
    await new Promise((resolve) => setTimeout(resolve, 50));
    expect(1).toBe(1);
  });
});

describe("asymmetric matchers whose samples hold themselves", () => {
  // a matcher whose sample holds the matcher itself
  const arrayHolding = (ns = expect) => {
    const sample = [];
    const m = ns.arrayContaining(sample);
    sample.push(m);
    return m;
  };
  const objectHolding = (ns = expect) => {
    const sample = {};
    const m = ns.objectContaining(sample);
    sample.self = m;
    return m;
  };
  // m1 -> [m2] -> m2 -> [m1]: a cycle through two matchers
  const lengthTwo = () => {
    const s1 = [];
    const s2 = [];
    const m1 = expect.arrayContaining(s1);
    s1.push(expect.arrayContaining(s2));
    s2.push(m1);
    return m1;
  };
  const holdingThrough = (wrap) => {
    const sample = [];
    const m = expect.arrayContaining(sample);
    sample.push(wrap(m));
    return m;
  };
  const holdingWith = (x) => {
    const sample = [x];
    const m = expect.arrayContaining(sample);
    sample.push(m);
    return m;
  };

  test("two arrayContaining matchers are equal", () => {
    expect(arrayHolding()).toEqual(arrayHolding());
    expect(arrayHolding()).toStrictEqual(arrayHolding());
    expect({ k: arrayHolding() }).toMatchObject({ k: arrayHolding() });
  });

  test("two objectContaining matchers are equal", () => {
    expect(objectHolding()).toEqual(objectHolding());
    expect(objectHolding()).toStrictEqual(objectHolding());
  });

  test("two expect.not matchers are equal", () => {
    expect(arrayHolding(expect.not)).toEqual(arrayHolding(expect.not));
    expect(objectHolding(expect.not)).toEqual(objectHolding(expect.not));
  });

  test("two of different polarity are not equal", () => {
    expect(arrayHolding()).not.toEqual(arrayHolding(expect.not));
    expect(arrayHolding()).not.toStrictEqual(arrayHolding(expect.not));
  });

  test("a cycle through two kinds of matcher", () => {
    const make = () => {
      const sample = {};
      const m = expect.arrayContaining([expect.objectContaining(sample)]);
      sample.m = m;
      return m;
    };
    expect(make()).toEqual(make());
  });

  test("a cycle through an object, an array, a Set or a Map", () => {
    expect(holdingThrough((m) => ({ m }))).toEqual(holdingThrough((m) => ({ m })));
    expect(holdingThrough((m) => [m])).toEqual(holdingThrough((m) => [m]));
    expect(holdingThrough((m) => new Set([m]))).toEqual(holdingThrough((m) => new Set([m])));
    expect(holdingThrough((m) => new Map([["k", m]]))).toEqual(holdingThrough((m) => new Map([["k", m]])));
  });

  test("cycles of the same length are equal, of different length not", () => {
    expect(lengthTwo()).toEqual(lengthTwo());
    expect(arrayHolding()).not.toEqual(lengthTwo());
  });

  test("samples beside the cycle are compared", () => {
    expect(holdingWith(1)).toEqual(holdingWith(1));
    expect(holdingWith(1)).not.toEqual(holdingWith(2));
  });

  test("a matcher is equal to itself and to one holding it", () => {
    const m = arrayHolding();
    expect(m).toEqual(m);
    expect(m).toEqual(expect.arrayContaining([m]));
  });

  test("a matcher met again beside another partner is not equal to it", () => {
    const sample = [];
    const m1 = expect.arrayContaining(sample);
    const m3 = expect.arrayContaining(sample);
    sample.push(m1);
    expect(m1).not.toEqual(expect.arrayContaining([m3]));
    expect(extendContext.equals(m1, expect.arrayContaining([m3]))).toBe(false);
  });

  test("under toStrictEqual, a matcher sharing its sample with another equals a matcher that holds the other", () => {
    const sample = [];
    const m1 = expect.arrayContaining(sample);
    const m3 = expect.arrayContaining(sample);
    sample.push(m1);
    expect(m1).toStrictEqual(expect.arrayContaining([m3]));
  });

  test("the equals an expect.extend matcher is given", () => {
    const { equals } = extendContext;
    const { iterableEquality } = extendContext.utils;
    expect(equals(arrayHolding(), arrayHolding())).toBe(true);
    expect(equals(arrayHolding(), arrayHolding(), [iterableEquality])).toBe(true);
    expect(equals(arrayHolding(), arrayHolding(), [], true)).toBe(true);
    expect(equals(arrayHolding(), arrayHolding(expect.not))).toBe(false);
  });
});

// Vitest's equals lists an object's own enumerable symbols after its string keys,
// without hasKey's filter, so a symbol holding undefined still counts under
// toEqual and is compared first. It lists the expected object's keys only after
// reading the received object's values, counts only an array's own indices, and
// below an array, where sparseArrayEquality is used up, compares an iterable's
// own entries loosely under toStrictEqual (#3262, #3271, #3291, #3253).
describe("the keys deep equality lists", () => {
  const s = Symbol("s");
  const t = Symbol("t");
  const holeyOver = (proto) => Object.setPrototypeOf([, 2], proto);
  const indexed = () => Object.assign(Object.create(Array.prototype), { 0: 1 });

  test("toEqual and toStrictEqual compare an own enumerable symbol key", () => {
    expect({ [s]: 1 }).not.toEqual({ [s]: 2 });
    expect({ [s]: 1 }).not.toEqual({});
    expect({}).not.toStrictEqual({ [s]: 1 });
    expect({ [s]: 1, [t]: 2 }).toEqual({ [t]: 2, [s]: 1 });
  });

  test("a non-enumerable symbol key is not compared", () => {
    const hidden = Object.defineProperty({}, s, { value: 1, enumerable: false });
    expect(hidden).toEqual({});
  });

  test("a symbol key holding undefined counts, so toEqual refuses even two of them", () => {
    expect({ [s]: undefined }).not.toEqual({});
    expect({}).not.toEqual({ [s]: undefined });
    expect({ [s]: undefined }).not.toEqual({ [s]: undefined });
    expect({ [s]: undefined }).toStrictEqual({ [s]: undefined });
  });

  test("an array's, an error's and a class instance's symbol keys count", () => {
    class Point {}
    expect(Object.assign([1], { [s]: 1 })).not.toEqual([1]);
    expect(Object.assign(new Error("e"), { [s]: 1 })).not.toEqual(new Error("e"));
    expect(Object.assign(new Point(), { [s]: 1 })).not.toStrictEqual(new Point());
  });

  test("an iterable's symbol keys are not compared", () => {
    expect(Object.assign(new Set([1]), { [s]: 1 })).toEqual(new Set([1]));
    expect(Object.assign(new Map(), { [s]: 1 })).toEqual(new Map());
    expect(Object.assign(new Uint8Array([1]), { [s]: 1 })).toEqual(new Uint8Array([1]));
    expect(Object.assign(new String("a"), { [s]: 1 })).toEqual(new String("a"));
  });

  test("toMatchObject ignores a shape's symbol keys but counts an array's", () => {
    expect({ a: { [s]: 1 } }).toMatchObject({ a: { [s]: 2 } });
    expect(Object.assign([1], { [s]: 1 })).not.toMatchObject([1]);
  });

  test("the matchers that share the comparison compare symbol keys", () => {
    expect([{ [s]: 1 }]).not.toContainEqual({ [s]: 2 });
    expect({ a: { [s]: 1 } }).not.toHaveProperty("a", { [s]: 2 });
    expect({ [s]: 1 }).toEqual(expect.not.toBeOneOf([{ [s]: 2 }]));
    expect([{ [s]: 1 }]).not.toEqual(expect.arrayContaining([{ [s]: 2 }]));
    expect({ a: { [s]: 1 } }).not.toEqual(expect.objectContaining({ a: { [s]: 2 } }));
    expect(extendContext.equals({ [s]: 1 }, { [s]: 2 })).toBe(false);
  });

  test("a symbol key is compared before the string keys", () => {
    class Boom extends Error {}
    const throwing = Object.defineProperty({ a: 2 }, s, {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
    expect(() => expect({ a: 1, [s]: 1 }).not.toEqual(throwing)).toThrow(Boom);
  });

  test("the expected object's keys are listed after the received object's values are read", () => {
    const expected = { x: 1 };
    const received = {
      get x() {
        expected.y = 1;
        return 1;
      },
    };
    expect(received).not.toEqual(expected);
  });

  test("toStrictEqual reads no value before it lists the expected keys, so the same getter changes nothing", () => {
    const expected = { x: 1 };
    const received = {
      get x() {
        expected.y = 1;
        return 1;
      },
    };
    expect(received).toStrictEqual(expected);
  });

  test("a received String object's getter that adds an expected entry makes them differ", () => {
    const expected = Object.assign(new String("a"), { x: 1 });
    const received = Object.defineProperty(new String("a"), "x", {
      get() {
        expected.y = 1;
        return 1;
      },
      enumerable: true,
    });
    expect(received).not.toEqual(expected);
  });

  test("a hole stays a hole when the prototype holds its index", () => {
    expect(holeyOver(indexed())).not.toEqual([1, 2]);
    expect([1, 2]).not.toEqual(holeyOver(indexed()));
    expect(holeyOver(indexed())).toEqual(holeyOver(indexed()));
    expect(holeyOver(indexed())).not.toStrictEqual([1, 2]);
  });

  test("an index on Array.prototype is no element", () => {
    try {
      Array.prototype[0] = 1;
      expect([, 2]).not.toEqual([1, 2]);
    } finally {
      delete Array.prototype[0];
      Array.prototype.length = 0;
    }
  });

  test("an Array subclass's and a Proxy's holes stay holes", () => {
    class List extends Array {}
    List.prototype[0] = 1;
    const list = new List(2);
    list[1] = 2;
    expect(list).not.toEqual(List.from([1, 2]));
    expect(new Proxy(holeyOver(indexed()), {})).not.toEqual([1, 2]);
  });

  test("toStrictEqual compares an iterable's own entries loosely below an array", () => {
    expect([Object.assign(new String("a"), { x: { k: undefined } })]).toStrictEqual([
      Object.assign(new String("a"), { x: {} }),
    ]);
    expect([Object.assign(new Uint8Array([1]), { x: { k: undefined } })]).toStrictEqual([
      Object.assign(new Uint8Array([1]), { x: {} }),
    ]);
    expect(Object.assign(new String("a"), { x: { k: undefined } })).not.toStrictEqual(
      Object.assign(new String("a"), { x: {} }),
    );
    expect([new Uint8Array([1])]).not.toStrictEqual([new Int8Array([1])]);
    expect([{ o: { k: undefined } }]).not.toStrictEqual([{ o: {} }]);
  });

  test("toMatchObject matches an expected error's copy as a shape", () => {
    expect(Object.assign(new Error("e"), { x: 1, [s]: 1 })).toMatchObject(new Error("e"));
    expect(new Error("e", { cause: { a: 1, b: 2 } })).toMatchObject(new Error("e", { cause: { a: 1 } }));
    expect(new Error("e")).not.toMatchObject(Object.assign(new Error("e"), { x: 1 }));
    expect(new Error("e")).not.toMatchObject(new Error("f"));
    const named = (name) => Object.defineProperty(new Error("e"), "name", { value: name });
    expect(named({ a: 1 })).not.toMatchObject(named({ a: 1 }));
  });

  test("toMatchObject matches an error with itself", () => {
    const named = Object.defineProperty(new Error("m"), "name", { value: NaN });
    let n = 0;
    const counting = Object.defineProperty(new Error("m"), "count", { get: () => ++n, enumerable: true });
    expect(named).toMatchObject(named);
    expect({ e: counting }).toMatchObject({ e: counting });
  });

  test("toMatchObject counts only an array's own indices", () => {
    expect(Object.setPrototypeOf([, 2], Object.assign(Object.create(Array.prototype), { 0: 1 }))).not.toMatchObject([1, 2]);
  });

  test("toMatchObject ends at an error that is its own cause or lists itself", () => {
    const selfCaused = () => {
      const e = new Error("e");
      e.cause = e;
      return e;
    };
    const listed = () => {
      const e = new AggregateError([], "g");
      e.errors.push(e);
      return e;
    };
    expect(selfCaused()).toMatchObject(selfCaused());
    expect(listed()).toMatchObject(listed());
    expect(Object.assign(selfCaused(), { x: 1 })).not.toMatchObject(selfCaused());
  });

  test("toMatchObject matches two typed arrays' entries as shapes", () => {
    expect(Object.assign(new Uint8Array([1]), { a: { x: 1, y: 2 } })).toMatchObject(
      Object.assign(new Uint8Array([1]), { a: { x: 1 } }),
    );
    expect(new Uint8Array([1])).not.toMatchObject(new Int8Array([1]));
    class Bytes extends Uint8Array {}
    expect(new Bytes([1])).not.toMatchObject(new Uint8Array([1]));
    expect(Object.defineProperty(new Uint8Array([1]), "constructor", { value: Int8Array })).not.toMatchObject(new Uint8Array([1]));
    const a = new Uint8Array([1]), b = new Uint8Array([1]);
    Object.defineProperty(a, Symbol.iterator, { value: ({ *values() { a.x = 1; b.x = 1; yield 1; } }).values });
    expect(a).toMatchObject(b);
    const c = new Uint8Array([1]);
    Object.defineProperty(c, "constructor", {
      get() { c[0] = 2; c[Symbol.iterator] = ({ *values() { c[0] = 1; yield 1; } }).values; return Uint8Array; },
    });
    expect(c).toMatchObject(new Uint8Array([1]));
  });

  test("toMatchObject hands objectContaining and arrayContaining its subset rule", () => {
    const s = Symbol("s");
    expect({ p: [{ a: 1 }] }).toMatchObject({ p: expect.arrayContaining([{ a: 1, b: 2 }]) });
    expect([{ a: 1 }]).toMatchObject(expect.arrayContaining([{ a: 1, b: 2 }]));
    expect({ p: [{ a: 1, b: 2 }] }).not.toMatchObject({ p: expect.arrayContaining([{ a: 1 }]) });
    expect({ p: { q: { a: 1 } } }).toMatchObject({ p: expect.objectContaining({ q: { a: 1, b: 2 } }) });
    expect({ p: [{ a: 1, [s]: 2 }] }).toMatchObject({ p: expect.arrayContaining([{ a: 1 }]) });
    expect({ p: [{ a: 1, [s]: 2 }] }).toMatchObject({ p: expect.arrayContaining([{ a: 1, [s]: 3 }]) });
    expect({ p: { q: { a: 1, [s]: 2 } } }).toMatchObject({ p: expect.objectContaining({ q: { a: 1 } }) });
    expect({ p: { q: 1, [s]: 1 } }).not.toMatchObject({ p: expect.objectContaining({ q: 1, [s]: 2 }) });
    expect({ p: [{ a: 1 }] }).not.toMatchObject({ p: expect.not.arrayContaining([{ a: 1, b: 2 }]) });
    expect({ p: { q: { a: 1 } } }).not.toMatchObject({ p: expect.not.objectContaining({ q: { a: 1, b: 2 } }) });
    expect({ p: [new Error("e")] }).toMatchObject({ p: expect.arrayContaining([Object.assign(new Error("e"), { a: 1 })]) });
    expect({ p: new Set([[{ a: 1 }]]) }).toMatchObject({ p: new Set([expect.arrayContaining([{ a: 1, b: 2 }])]) });
    expect({ p: { a: 1 } }).not.toMatchObject({ p: expect.toBeOneOf([{ a: 1, b: 2 }]) });
    expect([{ a: 1, [s]: 2 }]).not.toEqual(expect.arrayContaining([{ a: 1 }]));
  });
});

describe("deep equality rules Vitest 4.1.10 applies to typed arrays, indices, errors, plain matchers and arrayContaining", () => {
  test("1 typed array subclass", () => {
    class U extends Uint8Array {}
    expect(new U([1])).not.toEqual(new Uint8Array([1]));
  });
  test("2 own constructor", () => {
    expect(Object.defineProperty(new Uint8Array([1]), "constructor", { value: Int8Array })).not.toEqual(new Uint8Array([1]));
  });
  test("3 index answered by a Proxy on the chain", () => {
    const proto = new Proxy(Object.create(Array.prototype), {
      has: (t, k) => k === "0" || Reflect.has(t, k),
      get: (t, k, r) => (k === "0" ? 1 : Reflect.get(t, k, r)),
    });
    expect(Object.setPrototypeOf([, 2], proto)).not.toEqual([1, 2]);
  });
  test("4a non-enumerable index toEqual", () => {
    const ne = Object.defineProperty([1, 2], "0", { enumerable: false });
    expect(ne).toEqual([, 2]);
  });
  test("4b non-enumerable index toStrictEqual", () => {
    const ne = Object.defineProperty([1, 2], "0", { enumerable: false });
    expect(ne).not.toStrictEqual([1, 2]);
  });
  test("5 inherited cause", () => {
    class C extends Error { get cause() { return { a: 1 }; } }
    expect(new Error("e", { cause: { a: 2 } })).not.toEqual(new C("e"));
  });
  test("6 name compared with ===", () => {
    const named = (n) => Object.defineProperty(new Error("e"), "name", { value: n });
    expect(named({ a: 1 })).not.toEqual(named({ a: 1 }));
  });
  test("7 toMatchObject typed arrays without iterator", () => {
    const noIter = (a) => Object.defineProperty(a, Symbol.iterator, { value: undefined });
    expect(noIter(Object.assign(new Uint8Array([1]), { a: { x: 1, y: 2 } }))).toMatchObject(noIter(Object.assign(new Uint8Array([1]), { a: { x: 1 } })));
  });
  const str = (x) => Object.assign(new String("a"), x);
  test("8a toContainEqual String objects", () => {
    expect([str({ x: 1 })]).toContainEqual(str({ x: 2 }));
  });
  test("8b toHaveProperty String objects", () => {
    expect({ p: str({ x: 1 }) }).toHaveProperty("p", str({ x: 2 }));
  });
  test("8c toBeOneOf String objects", () => {
    expect(str({ x: 1 })).toBeOneOf([str({ x: 2 })]);
  });
  test("9a arrayContaining ignores a hole", () => {
    expect([, 1]).not.toEqual(expect.arrayContaining([undefined]));
  });
  test("9b not.arrayContaining ignores a hole", () => {
    expect([,]).toEqual(expect.not.arrayContaining([expect.objectContaining({})]));
  });
});

describe("two iterables compare as Vitest's iterableEquality compares them", () => {
  const iterable = (xs) => ({ *[Symbol.iterator]() { yield* xs; } });
  class SubSet extends Set {}
  class SubMap extends Map {}
  test("URLSearchParams with different contents", () => {
    expect(new URLSearchParams("a=1")).not.toEqual(new URLSearchParams("a=2"));
  });
  test("Headers with different contents", () => {
    expect(new Headers({ a: "1" })).not.toEqual(new Headers({ a: "2" }));
  });
  test("custom iterables yielding different values", () => {
    expect(iterable([1])).not.toEqual(iterable([2]));
  });
  test("a Set subclass and a Set", () => {
    expect(new SubSet([1])).not.toEqual(new Set([1]));
  });
  test("a Map subclass and a Map", () => {
    expect(new SubMap([[1, 1]])).not.toEqual(new Map([[1, 1]]));
  });
  test("custom iterables yielding equal values", () => {
    expect(iterable([1])).toEqual(iterable([1]));
  });
  test("String object with an extra own property", () => {
    expect(Object.assign(new String("a"), { x: 1 })).not.toEqual(new String("a"));
  });
});

describe("toMatchObject compares two arrays' Object.prototype.toString classes", () => {
  const tagged = () => Object.defineProperty([1], Symbol.toStringTag, { value: "X" });
  test("received side", () => { expect(tagged()).not.toMatchObject([1]); });
  test("expected side", () => { expect([1]).not.toMatchObject(tagged()); });
  test("nested under a key", () => { expect({ a: tagged() }).not.toMatchObject({ a: [1] }); });
  test("the same under toEqual", () => { expect(tagged()).not.toEqual([1]); });
});

describe("toMatchObject takes an expected value that is not an object", () => {
  test("an identical number", () => { expect(5).toMatchObject(5); });
  test("an identical string", () => { expect("a").toMatchObject("a"); });
  test("null", () => { expect(null).toMatchObject(null); });
  test("undefined", () => { expect(undefined).toMatchObject(undefined); });
  test("negated", () => { expect(() => expect(5).not.toMatchObject(5)).toThrow(Error); });
  test("a different number still fails", () => { expect(5).not.toMatchObject(6); });
  test("an object against a number still fails", () => { expect({}).not.toMatchObject(5); });
  test("boxed number against number", () => { expect(new Number(5)).not.toMatchObject(5); });
});

describe("an array's named keys take part in deep equality", () => {
  const tagged = () => Object.assign([1], { x: 1 });
  test("toEqual, extra key received", () => { expect(tagged()).not.toEqual([1]); });
  test("toEqual, extra key expected", () => { expect([1]).not.toEqual(tagged()); });
  test("toStrictEqual", () => { expect(tagged()).not.toStrictEqual([1]); });
  test("toMatchObject, extra key received", () => { expect(tagged()).not.toMatchObject([1]); });
  test("toMatchObject, extra key expected", () => { expect([1]).not.toMatchObject(tagged()); });
  test("toMatchObject under a key", () => { expect({ a: tagged() }).not.toMatchObject({ a: [1] }); });
  test("a match array is not a plain array", () => { expect("a".match(/a/)).not.toEqual(["a"]); });
  test("the same key on both sides still matches", () => { expect(tagged()).toMatchObject(tagged()); });
  test("a named key holding undefined is still ignored by toEqual", () => {
    expect(Object.assign([1], { x: undefined })).toEqual([1]);
  });
});

describe("an iterable's reads as Vitest's iterableEquality makes them", () => {
  const generator = (xs) => ({ *g() { yield* xs; } }).g();
  test("a generator that yields anything never equals itself", () => {
    const g = generator([1]);
    expect(g).not.toEqual(g);
    expect(generator([])).toEqual(generator([]));
  });
  test("a size that differs ends the comparison before any iterator runs", () => {
    let read = false;
    const sized = (n) => Object.create({ get size() { return n; }, *[Symbol.iterator]() { read = true; yield 1; } });
    expect(sized(1)).not.toEqual(sized(2));
    expect(read).toBe(false);
  });
  test("an Immutable.js-style ordered list compares no own entries", () => {
    const list = (x) => Object.assign(Object.create({ *[Symbol.iterator]() { yield 1; } }), { "@@__IMMUTABLE_LIST__@@": true, x });
    expect(list(1)).toEqual(list(2));
  });
});

// #3044: an object whose asymmetricMatch is a function is an asymmetric
// matcher in every comparison, on either side and at any depth, as Vitest's
// equals asks isAsymmetric of each side.
describe("a script's asymmetric matcher", () => {
  const is5 = { asymmetricMatch: (v) => v === 5 };

  test("on either side of toEqual, and nested", () => {
    expect(5).toEqual(is5);
    expect(is5).toEqual(5);
    expect({ a: [5] }).toEqual({ a: [is5] });
    expect(6).not.toEqual(is5);
  });

  test("in a toMatchObject shape and toContainEqual", () => {
    expect({ a: 5, b: 1 }).toMatchObject({ a: is5 });
    expect([1, 5]).toContainEqual(is5);
  });

  test("a method inherited from a class", () => {
    class Even {
      asymmetricMatch(v) {
        return v % 2 === 0;
      }
    }
    expect(4).toEqual(new Even());
    expect(3).not.toEqual(new Even());
  });

  test("a property that is not a function is compared as a value", () => {
    expect({ asymmetricMatch: 1 }).toEqual({ asymmetricMatch: 1 });
    expect(1).not.toEqual({ asymmetricMatch: 1 });
  });

  test("a method that throws fails the assertion with its error", () => {
    const boom = {
      asymmetricMatch() {
        throw new Error("boom");
      },
    };
    expect(() => expect(1).toEqual(boom)).toThrow("boom");
  });

  test("an answer of undefined compares the two as objects", () => {
    const m = { asymmetricMatch: () => undefined };
    expect(1).not.toEqual(m);
    expect(m).toEqual(m);
  });

  test("toThrow calls it with the thrown value", () => {
    expect(() => {
      throw new Error("x");
    }).toThrow({ asymmetricMatch: (e) => e.message === "x" });
  });
});
