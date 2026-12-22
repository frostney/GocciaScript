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
