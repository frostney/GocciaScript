import { arrayHolding, objectHolding, lengthTwo, holdingThrough, holdingWith, extendHolding } from "./helpers/self-holding.js";

class Point {
  constructor(x) {
    this.x = x;
  }
}

class Other {
  constructor(x) {
    this.x = x;
  }
}

class CustomError extends Error {}

class NamedError extends Error {
  constructor(message) {
    super(message);
    this.name = "NamedError";
  }
}

describe("toEqual", () => {
  test("compares primitives with Object.is semantics", () => {
    expect(1).toEqual(1);
    expect("a").toEqual("a");
    expect({ v: NaN }).toEqual({ v: NaN });
    expect([-0]).not.toEqual([0]);
    expect([0]).not.toEqual([-0]);
  });

  test("ignores object keys whose value is undefined", () => {
    expect({ a: 1, b: undefined }).toEqual({ a: 1 });
    expect({ a: 1 }).toEqual({ a: 1, b: undefined });
    expect({ a: 1, b: undefined }).toEqual({ a: 1, b: undefined });
  });

  test("ignores undefined keys recursively", () => {
    expect({ n: { a: 1, b: undefined } }).toEqual({ n: { a: 1 } });
    expect([{ a: 1, b: undefined }]).toEqual([{ a: 1 }]);
  });

  test("still compares keys that hold a defined value", () => {
    expect({ a: 1, b: 2 }).not.toEqual({ a: 1 });
    expect({ a: 1 }).not.toEqual({ a: 1, b: 2 });
    expect({ a: 1, b: null }).not.toEqual({ a: 1 });
  });

  test("requires arrays to match in length", () => {
    // Vitest compares arrays length-first: a trailing undefined is a real
    // element, not padding.
    expect([1, undefined]).not.toEqual([1]);
    expect([2]).not.toEqual([2, undefined]);
    expect([]).not.toEqual([undefined]);
    expect([1, 2]).not.toEqual([1, 2, undefined, undefined]);
    expect([[1, undefined]]).not.toEqual([[1]]);
    expect([1, undefined]).toEqual([1, undefined]);
  });

  test("does not shift array items to absorb an undefined", () => {
    expect([undefined, 1]).not.toEqual([1]);
    expect([1, undefined, 2]).not.toEqual([1, 2]);
  });

  test("treats an array hole as undefined", () => {
    expect([1, , 3]).toEqual([1, undefined, 3]);
    expect([1, , 3]).toEqual([1, , 3]);
  });

  test("ignores the object type", () => {
    expect(new Point(1)).toEqual({ x: 1 });
    expect({ x: 1 }).toEqual(new Point(1));
    expect(new Point(1)).toEqual(new Other(1));
  });

  test("compares Sets without regard to insertion order", () => {
    expect(new Set([1, 2])).toEqual(new Set([2, 1]));
    expect(new Set([{ a: 1 }, { b: 2 }])).toEqual(new Set([{ b: 2 }, { a: 1 }]));
    expect(new Set([1, 2])).not.toEqual(new Set([1]));
    expect(new Set([1, 2])).not.toEqual(new Set([1, 3]));
    expect(new Set([undefined])).not.toEqual(new Set());
  });

  test("compares Maps without regard to insertion order", () => {
    expect(new Map([["k", [1, 2]]])).toEqual(new Map([["k", [1, 2]]]));
    expect(new Map([["a", 1], ["b", 2]])).toEqual(
      new Map([["b", 2], ["a", 1]]),
    );
    expect(new Map([["a", { z: 1 }], ["b", 2]])).toEqual(
      new Map([["b", 2], ["a", { z: 1 }]]),
    );
    expect(new Map([[{ id: 1 }, "v"]])).toEqual(new Map([[{ id: 1 }, "v"]]));
    expect(new Map([["a", 1]])).not.toEqual(new Map([["a", 2]]));
    expect(new Map([["a", 1]])).not.toEqual(new Map());
    expect(new Map([["a", undefined]])).not.toEqual(new Map());
  });

  test("never equates different kinds of container", () => {
    expect(new Map([["a", 1]])).not.toEqual({ a: 1 });
    expect(new Set([1, 2])).not.toEqual([1, 2]);
    expect({ 0: 1, length: 1 }).not.toEqual([1]);
    expect(new Set([1])).not.toEqual(new Map([[1, 1]]));
  });

  test("pairs members off so a matcher cannot strand a literal", () => {
    // The literal 1 must claim its partner before expect.any(Number) takes it.
    expect(new Set([1, 2])).toEqual(new Set([expect.any(Number), 1]));
    expect(new Set([1, 2])).toEqual(new Set([1, expect.any(Number)]));
    expect(new Set([1, 2])).toEqual(
      new Set([expect.any(Number), expect.any(Number)]),
    );
    expect(new Set([{ a: 1 }, { a: 2 }])).toEqual(
      new Set([expect.objectContaining({ a: 2 }), { a: 1 }]),
    );
    expect(new Set([1, 2])).not.toEqual(new Set([expect.any(String), 1]));
  });

  test("pairs Map entries off the same way", () => {
    expect(new Map([[1, "x"], [2, "x"]])).toEqual(
      new Map([[expect.any(Number), "x"], [1, "x"]]),
    );
    expect(new Map([[1, "x"], [2, "x"]])).toEqual(
      new Map([[1, "x"], [expect.any(Number), "x"]]),
    );
    expect(new Map([["a", 1], ["b", 2]])).toEqual(
      new Map([["b", expect.any(Number)], ["a", 1]]),
    );
    expect(new Map([[1, "x"]])).not.toEqual(
      new Map([[expect.any(String), "x"]]),
    );
  });

  test("scans membership existentially rather than pairing off", () => {
    // Vitest is the oracle: sizes must match and every ACTUAL member must
    // deep-equal SOME expected member, but an expected member may match
    // several actual members or none at all.
    expect(new Set([1, 2])).toEqual(new Set([expect.any(Number), 3]));
    expect(new Set([1, 2])).toEqual(
      new Set([expect.any(Number), expect.any(String)]),
    );
    expect(new Set([{ a: 1 }, { a: 1 }])).toEqual(
      new Set([{ a: 1 }, { b: 2 }]),
    );

    // An actual member matching nothing still fails, in either direction.
    expect(new Set([{ a: 1 }, { b: 2 }])).not.toEqual(
      new Set([{ a: 1 }, { a: 1 }]),
    );
    expect(new Set([1, "x"])).not.toEqual(new Set([expect.any(Number), 1]));
    expect(new Map([[1, "x"], [2, "y"]])).not.toEqual(
      new Map([[expect.any(Number), "x"], [3, "x"]]),
    );
  });

  test("counts a trailing hole as an element", () => {
    // [1, ,] has length 2, so it does not equal [1].
    expect([1, ,]).not.toEqual([1]);
    expect([1, ,]).toEqual([1, ,]);
    expect([1, ,]).toEqual([1, undefined]);
  });

  test("handles cyclic arrays", () => {
    const left = [];
    left.push(left);
    const right = [];
    right.push(right);

    expect(left).toEqual(right);

    const leftNested = [1, []];
    leftNested[1].push(leftNested);
    const rightNested = [1, []];
    rightNested[1].push(rightNested);

    expect(leftNested).toEqual(rightNested);
  });

  test("handles cyclic structures", () => {
    const left = { name: "root" };
    left.self = left;
    const right = { name: "root" };
    right.self = right;

    expect(left).toEqual(right);
  });

  test("compares errors on name and message", () => {
    expect(new Error("a")).toEqual(new Error("a"));
    expect(new Error("a")).not.toEqual(new Error("b"));
    expect(new TypeError("m")).toEqual(new TypeError("m"));
    expect(new TypeError("m")).not.toEqual(new Error("m"));
  });

  test("compares an error's own enumerable properties", () => {
    const withCode = new Error("m");
    withCode.code = 1;
    const sameCode = new Error("m");
    sameCode.code = 1;
    const otherCode = new Error("m");
    otherCode.code = 2;

    expect(withCode).toEqual(sameCode);
    expect(withCode).not.toEqual(otherCode);
    expect(withCode).not.toEqual(new Error("m"));

    // The undefined-key rule still applies inside errors.
    const undefinedCode = new Error("m");
    undefinedCode.code = undefined;
    expect(undefinedCode).toEqual(new Error("m"));
  });

  test("never equates an error with a plain object", () => {
    expect(new Error("a")).not.toEqual({});
    expect(new Error("a")).not.toEqual({ message: "a" });
    expect(new Error("a")).not.toEqual({ name: "Error", message: "a" });
    expect({}).not.toEqual(new Error("a"));
  });

  test("keys error subclasses on name rather than the class", () => {
    // A subclass that leaves name alone inherits "Error" and matches one.
    expect(new CustomError("m")).toEqual(new Error("m"));
    expect(new CustomError("m")).toEqual(new CustomError("m"));
    expect(new NamedError("m")).not.toEqual(new Error("m"));

    const renamed = new Error("m");
    renamed.name = "Weird";
    const sameName = new Error("m");
    sameName.name = "Weird";
    expect(renamed).toEqual(sameName);
    expect(renamed).not.toEqual(new Error("m"));
  });

  test("compares the cause, driven by the expected side", () => {
    expect(new Error("m", { cause: "c" })).toEqual(
      new Error("m", { cause: "c" }),
    );
    expect(new Error("m", { cause: "c" })).not.toEqual(
      new Error("m", { cause: "d" }),
    );
    expect(new Error("m")).not.toEqual(new Error("m", { cause: "c" }));
    expect(new Error("m", { cause: { a: 1 } })).toEqual(
      new Error("m", { cause: { a: 1 } }),
    );
    expect(new Error("m", { cause: { a: 1 } })).not.toEqual(
      new Error("m", { cause: { a: 2 } }),
    );

    // A cause the expectation does not mention is ignored.
    expect(new Error("m", { cause: "c" })).toEqual(new Error("m"));
  });

  test("terminates on a cyclic cause chain", () => {
    const left = new Error("m");
    left.cause = left;
    const right = new Error("m");
    right.cause = right;
    expect(left).toEqual(right);

    const outerLeft = new Error("outer");
    const innerLeft = new Error("inner");
    outerLeft.cause = innerLeft;
    innerLeft.cause = outerLeft;
    const outerRight = new Error("outer");
    const innerRight = new Error("inner");
    outerRight.cause = innerRight;
    innerRight.cause = outerRight;
    expect(outerLeft).toEqual(outerRight);
  });

  test("compares AggregateError contents", () => {
    expect(new AggregateError([new Error("x")], "agg")).toEqual(
      new AggregateError([new Error("x")], "agg"),
    );
    expect(new AggregateError([new Error("x")], "agg")).not.toEqual(
      new AggregateError([new Error("y")], "agg"),
    );
    expect(
      new AggregateError([new Error("x"), new Error("y")], "agg"),
    ).not.toEqual(new AggregateError([new Error("x")], "agg"));
    expect(new AggregateError([new Error("x")], "agg")).not.toEqual(
      new AggregateError([new Error("x")], "other"),
    );
  });

  test("ignores stack entirely", () => {
    const left = new Error("m");
    left.stack = "one";
    const right = new Error("m");
    right.stack = "two";
    expect(left).toEqual(right);

    const restacked = new Error("m");
    restacked.stack = "different";
    expect(new Error("m")).toEqual(restacked);
  });

  test("keys error-ness on the error slot, not the prototype chain", () => {
    // Inheriting from Error.prototype does not make an object an error; only
    // the slot an error constructor installs does.
    expect(Object.create(Error.prototype)).toEqual({});
    expect(Object.setPrototypeOf({}, Error.prototype)).toEqual({});
    expect(Object.create(Error.prototype)).not.toEqual(new Error(""));
    expect(new CustomError("m")).not.toEqual({});
  });

  test("forgives a cause that is present but undefined", () => {
    expect(new Error("m", { cause: undefined })).toEqual(new Error("m"));
    expect(new Error("m")).toEqual(new Error("m", { cause: undefined }));
    expect(new Error("m", { cause: undefined })).toStrictEqual(new Error("m"));
  });

  test("compares name by value rather than by its string form", () => {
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
  });

  test("never stringifies name, so a throwing toString stays put", () => {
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

  test("compares an AggregateError nested inside a cause", () => {
    expect(
      new Error("m", { cause: new AggregateError([new Error("x")], "agg") }),
    ).toEqual(
      new Error("m", { cause: new AggregateError([new Error("x")], "agg") }),
    );
    expect(
      new Error("m", { cause: new AggregateError([new Error("x")], "agg") }),
    ).not.toEqual(
      new Error("m", { cause: new AggregateError([new Error("y")], "agg") }),
    );
  });

  test("compares DOMExceptions as errors by name and message", () => {
    // DOMException instances carry [[ErrorData]] per Web IDL, so deep equality
    // takes the error branch (matching Vitest's @vitest/expect): two
    // DOMExceptions compare by name, message, cause and own enumerable fields.
    expect(new DOMException("a", "AbortError")).toEqual(
      new DOMException("a", "AbortError"),
    );
    expect(new DOMException("a", "AbortError")).not.toEqual(
      new DOMException("b", "AbortError"),
    );
    expect(new DOMException("a", "AbortError")).not.toEqual(
      new DOMException("a", "TimeoutError"),
    );
  });

  test("does not equate a DOMException with a plain object", () => {
    expect(new DOMException("a", "AbortError")).not.toEqual({
      name: "AbortError",
      message: "a",
      code: 20,
    });
  });

  test("does not equate a DOMException with an Error of the same name and message", () => {
    // a DOMException has no own name, message or code, and new DOMException("m")
    // is named "Error": only its kind tells it apart, as in Vitest's isErrorEqual
    const e = new DOMException("m");
    expect(e.name).toBe(new Error("m").name);
    expect(e).not.toEqual(new Error("m"));
  });

  test("does not equate an Error with a DOMException of the same name and message", () => {
    const e = new DOMException("m");
    expect(e.name).toBe(new Error("m").name);
    expect(new Error("m")).not.toEqual(e);
  });

  test("does not equate errors whose Symbol.toStringTag differs", () => {
    class TaggedError extends Error {
      get [Symbol.toStringTag]() {
        return "Tagged";
      }
    }
    expect(new TaggedError("m")).not.toEqual(new Error("m"));
  });

  test("equates errors whose Symbol.toStringTag is the same", () => {
    class TaggedError extends Error {
      get [Symbol.toStringTag]() {
        return "Tagged";
      }
    }
    expect(new TaggedError("m")).toEqual(new TaggedError("m"));
  });

  test("equates a DOMException subclass instance with a DOMException of the same name and message", () => {
    class SubException extends DOMException {}
    expect(new SubException("m", "AbortError")).toEqual(
      new DOMException("m", "AbortError"),
    );
  });

  test("does not equate DOMExceptions whose names and codes differ", () => {
    const notFound = new DOMException("m", "NotFoundError");
    const custom = new DOMException("m", "CustomError");
    expect([notFound.code, custom.code]).toEqual([8, 0]);
    expect(notFound).not.toEqual(custom);
  });

  test("compares errors nested in containers", () => {
    expect([new Error("x")]).toEqual([new Error("x")]);
    expect([new Error("x")]).not.toEqual([new Error("y")]);
    expect(new Set([new Error("x")])).toEqual(new Set([new Error("x")]));
    expect(new Set([new Error("x")])).not.toEqual(new Set([new Error("y")]));
    expect(new Map([["k", new Error("x")]])).toEqual(
      new Map([["k", new Error("x")]]),
    );
    expect(new Map([["k", new Error("x")]])).not.toEqual(
      new Map([["k", new Error("y")]]),
    );
    expect({ e: new Error("x") }).toEqual({ e: new Error("x") });
    expect({ e: new Error("x") }).not.toEqual({ e: new Error("y") });
    expect([new Error("x")]).toContainEqual(new Error("x"));
    expect([new Error("x")]).not.toContainEqual(new Error("y"));
  });

  test("matches objectContaining against Map keys", () => {
    // Protected parity: goccia and vitest agree here, bun does not.
    expect(
      new Map([
        [{ a: 1 }, "v"],
        [{ a: 1, b: 2 }, "w"],
      ]),
    ).toEqual(
      new Map([
        [expect.objectContaining({ a: 1 }), "v"],
        [expect.objectContaining({ a: 1 }), "w"],
      ]),
    );
  });

  test("lets a throwing name getter propagate", () => {
    // Protected parity with vitest: reading name runs the getter, so its
    // error escapes the matcher rather than being swallowed. bun differs.
    const thrower = new Error("m");
    Object.defineProperty(thrower, "name", {
      get: () => {
        throw new Error("boom-getter");
      },
      configurable: true,
    });

    expect(() => expect(thrower).toEqual(new Error("m"))).toThrow(
      "boom-getter",
    );
  });

  test("finds Set members with toContainEqual", () => {
    expect(new Set([{ a: 1 }])).toContainEqual({ a: 1 });
    expect(new Set([1, 2])).toContainEqual(1);
    expect(new Set([{ a: 1 }])).not.toContainEqual({ a: 2 });
  });

  test("supports negation", () => {
    expect({ a: 1 }).not.toEqual({ a: 2 });
    expect([1]).not.toEqual([1, 2]);
  });
});

// Two things are exposed here. The deep walk reads the same key from both
// sides, so the first result sits unrooted while the second getter runs and
// both stay unrooted for the recursion. And expect(<expression>) holds its
// actual value in a native field of the expectation, which is what keeps a
// value with no other referent alive for the whole assertion.
describe.runIf(typeof Goccia !== "undefined")("toEqual under explicit GC", () => {
  // A bare gc() usually leaves the freed slot readable; the allocation churn
  // afterwards is what makes a collected value observable.
  const gcChurn = () => {
    Goccia.gc();
    let total = 0;
    for (const i of [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]) {
      const scratch = { a: i * 7.5, b: [i, i + 1], c: "x" + i };
      total += scratch.a + scratch.b[0];
    }
    return total;
  };

  // Reachable only from the expectation while the comparison runs.
  const freshExpected = () => ({
    get k() {
      gcChurn();
      return { x: 1, arr: [1, 2, 3] };
    },
  });

  test("compares through getters that collect", () => {
    expect({ k: { x: 1, arr: [1, 2, 3] } }).toEqual(freshExpected());
  });

  test("compares a temporary actual against a collecting getter", () => {
    expect({ k: { x: 1, arr: [1, 2, 3] }, extra: "tail" }).toEqual({
      get k() {
        gcChurn();
        return { x: 1, arr: [1, 2, 3] };
      },
      extra: "tail",
    });
  });

  test("still reports inequality after a getter collects", () => {
    expect({ k: { x: 2, arr: [1, 2, 3] } }).not.toEqual(freshExpected());
  });
});

describe("toEqual with typed arrays", () => {
  test("compares the elements", () => {
    expect(new Uint8Array([1, 2])).toEqual(new Uint8Array([1, 2]));
    expect(new Uint8Array([1, 2])).not.toEqual(new Uint8Array([3, 4]));
    expect(new BigInt64Array([1n])).not.toEqual(new BigInt64Array([2n]));
  });

  test("compares the lengths", () => {
    expect(new Uint8Array([1])).not.toEqual(new Uint8Array([1, 2]));
    expect(new Uint8Array([1, 2])).not.toEqual(new Uint8Array([1]));
  });

  test("compares elements with Object.is semantics", () => {
    expect(new Float64Array([NaN])).toEqual(new Float64Array([NaN]));
    expect(new Float64Array([-0])).not.toEqual(new Float64Array([0]));
  });

  test("never equals a typed array of another kind", () => {
    expect(new Uint8Array([1])).not.toEqual(new Int8Array([1]));
    expect(new Float32Array([1])).not.toEqual(new Float64Array([1]));
  });

  test("never equals an array or a plain object with the same entries", () => {
    expect(new Uint8Array([1])).not.toEqual([1]);
    expect([1]).not.toEqual(new Uint8Array([1]));
    expect(new Uint8Array([1])).not.toEqual({ 0: 1 });
    expect({ 0: 1 }).not.toEqual(new Uint8Array([1]));
  });

  test("compares typed arrays nested in objects", () => {
    expect({ data: new Uint8Array([1]) }).toEqual({ data: new Uint8Array([1]) });
    expect({ data: new Uint8Array([1]) }).not.toEqual({
      data: new Uint8Array([2]),
    });
  });

  test("compares named own properties", () => {
    const withExtra = new Uint8Array([1]);
    withExtra.extra = 1;
    expect(withExtra).not.toEqual(new Uint8Array([1]));
  });
});

describe("toEqual with Dates, RegExps, boxed values, Temporal, URL and classes", () => {
  class SubDate extends Date {}
  class SubRegExp extends RegExp {}
  class SubNumber extends Number {}
  class SubBoolean extends Boolean {}
  class SubURL extends URL {}

  test("compares Dates by time value and treats two invalid Dates as equal", () => {
    expect(new Date(5)).toEqual(new Date(5));
    expect(new Date(0)).not.toEqual(new Date(1));
    expect(new Date(NaN)).toEqual(new Date(NaN));
    expect(new Date(NaN)).not.toEqual(new Date(0));
    expect({ at: new Date(0) }).not.toEqual({ at: new Date(1) });
    expect(new Date(0)).not.toEqual({});
    expect(new Date(0)).not.toEqual(0);
    expect(Object.assign(new Date(0), { extra: 1 })).toEqual(new Date(0));
    expect(new SubDate(0)).toEqual(new Date(0));
    expect(new SubDate(0)).not.toEqual(new Date(1));
  });

  test("honours an own valueOf override or a Date-tagged function", () => {
    const overridden = new Date(0);
    overridden.valueOf = () => 1;
    expect(overridden).toEqual(new Date(1));
    expect(overridden).not.toEqual(new Date(0));

    const fakeDate = () => {};
    fakeDate[Symbol.toStringTag] = "Date";
    fakeDate.valueOf = () => 0;
    expect(new Date(0)).toEqual(fakeDate);
    expect(new Date(1)).not.toEqual(fakeDate);

    const negZeroDate = { [Symbol.toStringTag]: "Date", valueOf: () => -0 };
    expect(new Date(0)).toEqual(negZeroDate);
  });

  test("compares RegExps by source and flags and ignores lastIndex and own keys", () => {
    expect(/a/gi).toEqual(/a/ig);
    expect(/a/).not.toEqual(/b/);
    expect(/a/g).not.toEqual(/a/i);
    expect(/a/).not.toEqual({});

    const moved = /a/g;
    moved.lastIndex = 5;
    expect(moved).toEqual(/a/g);
    expect(Object.assign(/a/, { extra: 1 })).toEqual(/a/);
    expect(new SubRegExp("a", "g")).toEqual(/a/g);

    const fakeRegExp = () => {};
    fakeRegExp[Symbol.toStringTag] = "RegExp";
    fakeRegExp.source = "a";
    fakeRegExp.flags = "g";
    expect(/a/g).toEqual(fakeRegExp);
    expect(/a/i).not.toEqual(fakeRegExp);
  });

  test("compares Number objects by primitive value and ignores their own keys", () => {
    expect(new Number(1)).toEqual(new Number(1));
    expect(new Number(1)).not.toEqual(new Number(2));
    expect(new Number(NaN)).toEqual(new Number(NaN));
    expect(new Number(-0)).not.toEqual(new Number(0));
    expect(new Number(1)).not.toEqual(1);
    expect(new Number(1)).not.toEqual({});
    expect(Object.assign(new Number(1), { extra: 1 })).toEqual(new Number(1));
    expect(new SubNumber(1)).toEqual(new Number(1));

    const overriddenNum = new Number(1);
    overriddenNum.valueOf = () => 2;
    expect(overriddenNum).toEqual(new Number(2));
    expect(overriddenNum).not.toEqual(new Number(1));

    const fakeNumFn = () => {};
    fakeNumFn[Symbol.toStringTag] = "Number";
    fakeNumFn.valueOf = () => 1;
    expect(new Number(1)).not.toEqual(fakeNumFn);
  });

  test("compares Boolean objects by primitive value", () => {
    expect(new Boolean(true)).toEqual(new Boolean(true));
    expect(new Boolean(true)).not.toEqual(new Boolean(false));
    expect(new Boolean(true)).not.toEqual(true);
    expect(new Boolean(true)).not.toEqual({});
    expect(new SubBoolean(true)).toEqual(new Boolean(true));
  });

  test("compares String objects by primitive value and their own keys", () => {
    expect(new String("a")).toEqual(new String("a"));
    expect(new String("a")).not.toEqual(new String("b"));
    expect(new String("")).toEqual(new String(""));
    expect(new String("")).not.toEqual({});
    expect(new String("a")).not.toEqual("a");
    expect(new String("a")).not.toEqual({ 0: "a" });
    expect(new String("a")).not.toEqual(["a"]);
    expect(Object.assign(new String("a"), { extra: 1 })).not.toEqual(new String("a"));
    expect(Object.assign(new String("a"), { extra: 1 })).not.toEqual(
      Object.assign(new String("a"), { extra: 2 }),
    );
    expect(Object.assign(new String("a"), { extra: 1 })).toEqual(
      Object.assign(new String("a"), { extra: 1 }),
    );
  });

  test("compares a String object's own entries in order and count, one holding undefined included", () => {
    const str = (v, extra) => Object.assign(new String(v), extra);
    expect(str("a", { x: undefined })).not.toEqual(new String("a"));
    expect(str("a", { x: 1, y: 2 })).not.toEqual(str("a", { y: 2, x: 1 }));
    expect(str("a", { x: { p: 1 } })).toEqual(str("a", { x: { p: 1 } }));

    const a = new String("a");
    a.self = a;
    const b = new String("a");
    b.self = b;
    expect(a).toEqual(b);
  });

  test("does not match a String object's own key holding undefined with a matcher that accepts undefined", () => {
    const str = (v) => Object.assign(new String("a"), { x: v });
    expect(str(undefined)).not.toEqual(str(expect.toBeOneOf([undefined, 1])));
  });

  test("compares two String objects as iterables: no valueOf call, the same constructor", () => {
    const hide = (o, k, value) => Object.defineProperty(o, k, { value, configurable: true, writable: true });
    const thrower = () => { throw new Error("called"); };
    class SubString extends String {}
    expect(hide(new String("a"), "valueOf", thrower)).toEqual(new String("a"));
    expect(new String("a")).toEqual(hide(new String("a"), "valueOf", thrower));
    expect(hide(new String("a"), "valueOf", thrower)).not.toEqual(new String("b"));
    expect(hide(new String("a"), "valueOf", () => "b")).toEqual(new String("a"));
    expect(new SubString("a")).not.toEqual(new String("a"));
    expect(new String("a")).not.toEqual(new SubString("a"));
    expect([new SubString("a")]).not.toEqual([new String("a")]);
    expect(new SubString("a")).toEqual(new SubString("a"));
    expect(new String("a\u{1F600}")).toEqual(new String("a\u{1F600}"));
  });

  test("iterates a String object with an iterator, toString, Symbol.toPrimitive or size of its own", () => {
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
    class Shout extends String {
      toString() { return "x"; }
    }
    expect(new Shout("a")).toEqual(new Shout("a"));
    expect(new Shout("a")).not.toEqual(new Shout("b"));

    let closed = 0;
    const endless = () => ({ next: () => ({ done: false, value: "z" }), return() { closed++; return {}; } });
    expect(hide(new String("ab"), Symbol.iterator, endless)).not.toEqual(new String("ab"));
    expect(closed).toBe(1);

    const selfish = () => { const s = new String("a"); return hide(s, Symbol.iterator, ({ *g() { yield s; } }).g); };
    expect(selfish()).toEqual(selfish());
  });

  test("reads an unmodified String object from the captured intrinsics beside a modified one", () => {
    const hide = (o, k, value) => Object.defineProperty(o, k, { value, configurable: true, writable: true });
    const gen = (...values) => ({ *g() { yield* values; } }).g;
    // every member the comparison reads of the modified object is its own, so only the unmodified one could reach
    // String.prototype
    const modified = (text, ...values) => {
      const s = hide(new String(text), Symbol.iterator, gen(...values));
      return hide(hide(s, "constructor", String), "size", undefined);
    };
    const replacing = (keys, descriptor, run) => {
      const saved = keys.map((k) => Object.getOwnPropertyDescriptor(String.prototype, k));
      keys.forEach((k) => Object.defineProperty(String.prototype, k, { ...descriptor, configurable: true }));
      try {
        run();
      } finally {
        keys.forEach((k, i) => {
          if (saved[i] === undefined) delete String.prototype[k];
          else Object.defineProperty(String.prototype, k, saved[i]);
        });
      }
    };
    const throwing = { get() { throw new Error("String.prototype was read"); } };
    replacing([Symbol.iterator, "constructor", "size", "toString", Symbol.toPrimitive], throwing, () => {
      expect(modified("ab", "a", "b")).toEqual(new String("ab"));
      expect(new String("ab")).toEqual(modified("ab", "a", "b"));
      expect(modified("ab", "a", "c")).not.toEqual(new String("ab"));
      expect(new String("ab")).not.toEqual(modified("ab", "a"));
      expect(new String("a\u{1F600}")).toEqual(modified("a\u{1F600}", "a", "\u{1F600}"));
      expect([modified("ab", "a", "b")]).toEqual([new String("ab")]);
    });
    replacing([Symbol.iterator], { value: gen("z", "z"), writable: true }, () => {
      expect(modified("ab", "a", "b")).toEqual(new String("ab"));
      expect(new String("ab")).toEqual(modified("ab", "a", "b"));
      expect(modified("ab", "z", "z")).not.toEqual(new String("ab"));
      expect(new String("ab")).toStrictEqual(modified("ab", "a", "b"));
    });
    replacing([Symbol.iterator], throwing, () => {
      expect(modified("ab", "a", "b")).toStrictEqual(new String("ab"));
    });
  });

  test("compares a String-tagged object by valueOf alone without an iterator, and by what it yields with one", () => {
    const hide = (o, k, value) => Object.defineProperty(o, k, { value, configurable: true, writable: true });
    const thrower = () => { throw new Error("called"); };
    const gen = (...values) => ({ *g() { yield* values; } }).g;
    const tagged = (text, extra) => ({ [Symbol.toStringTag]: "String", valueOf: () => text, ...extra });
    expect(new String("a")).toEqual(tagged("a"));
    expect(tagged("a", { x: 1 })).toEqual(tagged("a", { y: 2 }));
    expect(tagged("a")).not.toEqual(tagged("b"));
    expect(hide(new String("a"), Symbol.iterator, undefined)).toEqual(new String("a"));
    expect(hide(new String("a"), Symbol.iterator, undefined)).not.toEqual(new String("b"));
    const bare = () => Object.setPrototypeOf(new String("a"), null);
    expect(() => expect(bare()).toEqual(bare())).toThrow(TypeError);
    const one = gen(1);
    const iterable = (iterator) => ({ [Symbol.toStringTag]: "String", [Symbol.iterator]: iterator, valueOf: thrower });
    expect(iterable(one)).toEqual(iterable(one));
    expect(iterable(gen(1))).not.toEqual(iterable(gen(2)));
    const taggedArray = () => hide(["a"], Symbol.toStringTag, "String");
    expect(taggedArray()).not.toEqual(taggedArray());
  });

  test("reads a subclass's or an own valueOf, Symbol.toPrimitive, source, flags and flag property live", () => {
    class TwoNumber extends Number {
      valueOf() { return 2; }
    }
    expect(new TwoNumber(1)).toEqual(new Number(2));
    expect(Object.defineProperty(new Date(0), Symbol.toPrimitive, { value: () => 5 })).toEqual(new Date(5));
    expect(Object.defineProperty(/a/g, "source", { value: "b" })).toEqual(/b/g);
    expect(Object.defineProperty(/a/g, "flags", { value: "i" })).toEqual(/a/i);
    expect(Object.defineProperty(/a/, "global", { value: true })).toEqual(/a/g);
    class MultilineRegExp extends RegExp {
      get flags() { return "m"; }
    }
    expect(new MultilineRegExp("a", "g")).toEqual(/a/m);

    const bool = new Boolean(true);
    bool.valueOf = () => false;
    expect(bool).toEqual(new Boolean(false));

    const f = () => {};
    f[Symbol.toStringTag] = "Number";
    const g = () => {};
    g[Symbol.toStringTag] = "Number";
    expect(f).not.toEqual(g);
  });

  test("distinguishes boxed Symbol and BigInt objects from primitives and plain objects", () => {
    const sym = Symbol("a");
    expect(Object(sym)).not.toEqual(sym);
    expect(Object(sym)).not.toEqual({});
    expect(Object(Symbol("a"))).toEqual(Object(Symbol("b")));

    expect(Object(1n)).not.toEqual(1n);
    expect(Object(1n)).not.toEqual({});
    expect(Object(1n)).toEqual(Object(2n));
  });

  test("compares Temporal objects by value and never equates them with plain objects", () => {
    expect(Temporal.Instant.from("2025-01-01T00:00:00Z")).toEqual(
      Temporal.Instant.from("2025-01-01T00:00:00Z"),
    );
    expect(Temporal.Instant.from("2025-01-01T00:00:00Z")).not.toEqual(
      Temporal.Instant.from("2025-01-02T00:00:00Z"),
    );
    expect(Temporal.ZonedDateTime.from("2025-01-01T00:00:00[UTC]")).toEqual(
      Temporal.ZonedDateTime.from("2025-01-01T00:00:00[Etc/UTC]"),
    );
    expect(Temporal.ZonedDateTime.from("2025-01-01T00:00:00[UTC]")).not.toEqual(
      Temporal.ZonedDateTime.from("2025-01-02T00:00:00[UTC]"),
    );
    expect(Temporal.PlainDateTime.from("2025-01-01T10:00:00")).not.toEqual(
      Temporal.PlainDateTime.from("2025-01-01T11:00:00"),
    );
    expect(Temporal.PlainDate.from("2025-01-01")).toEqual(
      Temporal.PlainDate.from("2025-01-01"),
    );
    expect(Temporal.PlainDate.from("2025-01-01")).not.toEqual(
      Temporal.PlainDate.from("2025-01-02"),
    );
    expect(Temporal.PlainDate.from("2025-01-01")).not.toEqual({});
    // an equals of its own decides by whether its answer is truthy, under not as well
    const answering = (answer) =>
      Object.defineProperty(Temporal.PlainDate.from("2025-01-01"), "equals", { value: () => answer });
    expect(answering(1)).toEqual(Temporal.PlainDate.from("2025-01-02"));
    expect(answering(0)).not.toEqual(Temporal.PlainDate.from("2025-01-01"));
    expect({ d: answering("") }).not.toEqual({ d: Temporal.PlainDate.from("2025-01-01") });
    expect(() => expect(answering(0)).toEqual(Temporal.PlainDate.from("2025-01-01"))).toThrow();
    expect(() => expect(answering(1)).not.toEqual(Temporal.PlainDate.from("2025-01-02"))).toThrow();
    expect(Temporal.PlainTime.from("10:00:00")).not.toEqual(
      Temporal.PlainTime.from("11:00:00"),
    );
    expect(Temporal.PlainYearMonth.from("2025-01")).not.toEqual(
      Temporal.PlainYearMonth.from("2025-02"),
    );
    expect(Temporal.PlainMonthDay.from("01-01")).not.toEqual(
      Temporal.PlainMonthDay.from("01-02"),
    );
    expect(Temporal.Duration.from({ hours: 1 })).toEqual(
      Temporal.Duration.from({ hours: 1 }),
    );
    expect(Temporal.Duration.from({ days: 0 })).toEqual(
      Temporal.Duration.from({ seconds: 0 }),
    );
    expect(Temporal.Duration.from({ hours: 1 })).not.toEqual(
      Temporal.Duration.from({ minutes: 60 }),
    );
    expect(Temporal.Duration.from({ hours: 1 })).not.toEqual(
      Temporal.Duration.from({ hours: 2 }),
    );
  });

  test("compares URLs by href and never equates them with plain or fake objects", () => {
    expect(new URL("https://a.example")).toEqual(new URL("https://a.example/"));
    expect(new URL("https://a.example")).not.toEqual(new URL("https://b.example"));
    expect(new URL("https://a.example")).not.toEqual({});
    expect(new URL("https://a.example")).not.toEqual({
      [Symbol.toStringTag]: "URL",
      href: "https://a.example/",
    });
    expect(new SubURL("https://a.example")).toEqual(new URL("https://a.example"));

    const taggedUrl = new URL("https://a.example");
    Object.defineProperty(taggedUrl, Symbol.toStringTag, { value: "Other" });
    expect(taggedUrl).toEqual(new URL("https://a.example"));
  });

  test("distinguishes values by Object.prototype.toString class", () => {
    expect({ [Symbol.toStringTag]: "A" }).not.toEqual({ [Symbol.toStringTag]: "B" });
    expect({ [Symbol.toStringTag]: "A" }).not.toEqual({});
    expect({ [Symbol.toStringTag]: "A", x: 1 }).toEqual({
      [Symbol.toStringTag]: "A",
      x: 1,
    });
    expect(new ArrayBuffer(1)).not.toEqual({});
    expect(new ArrayBuffer(1)).toEqual(new ArrayBuffer(2));
    expect(new SharedArrayBuffer(1)).not.toEqual({});
    expect(new DataView(new ArrayBuffer(1))).not.toEqual({});
    expect(new WeakMap()).not.toEqual({});
    expect(Promise.resolve(1)).not.toEqual({});

    const taggedArray = [1];
    Object.defineProperty(taggedArray, Symbol.toStringTag, { value: "Other" });
    expect(taggedArray).not.toEqual([1]);

    const taggedSet = new Set([1]);
    Object.defineProperty(taggedSet, Symbol.toStringTag, { value: "Other" });
    expect(taggedSet).toEqual(new Set([1]));

    const taggedMap = new Map([["a", 1]]);
    Object.defineProperty(taggedMap, Symbol.toStringTag, { value: "Other" });
    expect(taggedMap).toEqual(new Map([["a", 1]]));

    const taggedTyped = new Uint8Array([1]);
    Object.defineProperty(taggedTyped, Symbol.toStringTag, { value: "Other" });
    expect(taggedTyped).toEqual(new Uint8Array([1]));
  });

  test("ignores ArrayBuffer and DataView bytes", () => {
    expect(new Uint8Array([1]).buffer).toEqual(new Uint8Array([2]).buffer);
    expect(new DataView(new Uint8Array([1]).buffer)).toEqual(
      new DataView(new Uint8Array([2]).buffer),
    );
  });

  test("applies value equality inside Sets, Maps, toContainEqual, objectContaining and mocks", () => {
    expect(new Set([new Date(0)])).toEqual(new Set([new Date(0)]));
    expect(new Set([new Date(0)])).not.toEqual(new Set([new Date(1)]));
    expect(new Set([new Number(1)])).toEqual(new Set([new Number(1)]));
    expect(new Set([new Number(1)])).not.toEqual(new Set([new Number(2)]));
    expect(new Set([new Number(1)])).not.toEqual(new Set([1]));
    expect(new Set([new String("a")])).not.toEqual(new Set([new String("b")]));
    expect(new Set([new Boolean(true)])).not.toEqual(new Set([new Boolean(false)]));
    expect(new Set([/a/])).not.toEqual(new Set([/b/]));
    expect(new Set([Temporal.PlainDate.from("2025-01-01")])).not.toEqual(
      new Set([Temporal.PlainDate.from("2025-01-02")]),
    );
    expect(new Set([new URL("https://a.example")])).not.toEqual(
      new Set([new URL("https://b.example")]),
    );

    expect(new Map([[new Number(1), "a"]])).not.toEqual(
      new Map([[new Number(2), "a"]]),
    );
    expect(new Map([["k", new Date(0)]])).not.toEqual(
      new Map([["k", new Date(1)]]),
    );

    expect([new Date(0)]).not.toContainEqual(new Date(1));
    expect([new Date(0)]).toContainEqual(new Date(0));
    expect({ at: new Date(0) }).not.toEqual(
      expect.objectContaining({ at: new Date(1) }),
    );
    expect({ at: new Date(0) }).toEqual(
      expect.objectContaining({ at: new Date(0) }),
    );
    expect([new Date(0)]).not.toEqual(expect.arrayContaining([new Date(1)]));
    expect({ at: new Date(0) }).not.toHaveProperty("at", new Date(1));

    const fn = mock(() => new Date(0));
    fn(new Date(0));
    expect(fn).toHaveBeenCalledWith(new Date(0));
    expect(fn).not.toHaveBeenCalledWith(new Date(1));
    expect(fn).toHaveReturnedWith(new Date(0));
    expect(fn).not.toHaveReturnedWith(new Date(1));
  });
});

describe("toEqual through a cycle", () => {
  const one = () => {
    const a = { v: 1 };
    a.self = a;
    return a;
  };
  const two = () => {
    const b = { v: 1 };
    const b2 = { v: 1, self: b };
    b.self = b2;
    return b;
  };
  const three = () => {
    const c = { v: 1 };
    const c2 = { v: 1 };
    const c3 = { v: 1, self: c };
    c.self = c2;
    c2.self = c3;
    return c;
  };
  // 70 objects, enough for the comparison to start remembering equal pairs: the last key of each literal below, so
  // they are compared before the other keys, as the keys are compared from the last one down
  const pad = () => Array.from({ length: 70 }, (_, i) => ({ i }));

  test("an object that holds itself does not equal two objects that hold each other", () => {
    expect(one()).not.toEqual(two());
    expect(two()).not.toEqual(one());
  });

  test("cycles of two and three objects are unequal", () => {
    expect(two()).not.toEqual(three());
    expect(three()).not.toEqual(two());
  });

  test("equal cycles of the same length still compare equal from any starting object", () => {
    expect(two()).toEqual(two());
    expect(two()).toEqual(two().self);
    expect(three()).toEqual(three().self.self);
  });

  test("an object met again beside another expected value is unequal, on the received or the expected side", () => {
    const leadIn = () => ({ v: 1, self: one() });
    expect(one()).not.toEqual(leadIn());
    expect(leadIn()).not.toEqual(one());
  });

  test("array cycles of different lengths are unequal", () => {
    const arrayOne = () => {
      const a = [];
      a.push(a);
      return a;
    };
    const arrayTwo = () => {
      const b1 = [];
      b1.push([b1]);
      return b1;
    };
    expect(arrayOne()).not.toEqual(arrayTwo());
    expect(arrayTwo()).not.toEqual(arrayOne());
    expect(arrayTwo()).toEqual(arrayTwo());
  });

  test("a cycle through an object and an array is unequal to one of a different length", () => {
    const period1 = () => {
      const a = { v: 1 };
      a.n = [a];
      return a;
    };
    const period2 = () => {
      const b1 = { v: 1 };
      const b2 = { v: 1, n: [b1] };
      b1.n = [b2];
      return b1;
    };
    expect(period1()).not.toEqual(period2());
    expect(period2()).not.toEqual(period1());
    expect(period1()).toEqual(period1());
  });

  test("an object held in its own array does not equal one that reaches it through another object", () => {
    // toStrictEqual takes these as equal: the path starts again at the first array there (toStrictEqual.js)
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
    expect(self()).not.toEqual(leadIn());
  });

  test("a pair leaves the path once compared, so one shared object may meet distinct equal copies", () => {
    const shared = { v: 1 };
    expect({ x: shared, y: shared }).toEqual({ x: { v: 1 }, y: { v: 1 } });
    expect({ x: { v: 1 }, y: { v: 1 } }).toEqual({ x: shared, y: shared });
    const cyclic = one();
    expect({ x: cyclic, y: cyclic }).toEqual({ x: one(), y: one() });
    expect({ x: one(), y: one() }).toEqual({ x: cyclic, y: cyclic });
    expect({ x: cyclic, y: cyclic }).not.toEqual({ x: one(), y: two() });
  });

  test("a cycle through a Set is looked up on the received side only", () => {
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
    expect(setOne()).toEqual(setOne());
  });

  test("a cycle through a Map is looked up on the received side only", () => {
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
    expect(mapOne()).toEqual(mapOne());
  });

  test("a cycle through String objects is looked up on the received side only", () => {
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
    expect({ x: self() }).not.toEqual({ x: ring() });
    expect(ring()).toEqual(self());
  });

  const receivedSideOnly = (make) => {
    const leadIn = () => {
      const x = make();
      x.self = x;
      const a = make();
      a.self = x;
      return a;
    };
    const self = () => {
      const b = make();
      b.self = b;
      return b;
    };
    const two = () => {
      const b1 = make();
      const b2 = make();
      b1.self = b2;
      b2.self = b1;
      return b1;
    };
    expect(leadIn()).toEqual(self());
    expect(self()).not.toEqual(leadIn());
    expect(self()).not.toEqual(two());
    expect(self()).toEqual(self());
  };

  test("a cycle through a typed array is looked up on the received side only", () => {
    receivedSideOnly(() => new Uint8Array(1));
  });

  test("a cycle through another iterable is looked up on the received side only", () => {
    receivedSideOnly(() => ({ t: 1, *[Symbol.iterator]() {} }));
  });

  test("a typed array met again inside a Set's member is unequal even to itself when paired with another", () => {
    const t = new Uint8Array(1);
    const set = new Set();
    t.up = set;
    set.add({ s: set, t });
    const other = new Set();
    other.add({ s: other, t });
    expect({ s: set, t }).not.toEqual({ s: other, t });
  });

  test("a String object met again inside its own entries is unequal even to itself when paired with another", () => {
    const h = new String("a");
    h.o = { x: h };
    expect(h).not.toEqual(Object.assign(new String("a"), { o: { x: h } }));
  });

  test("an asymmetric matcher inside a Set member compares with the Set's cycle stack", () => {
    const set = new Set();
    set.add({ k: set });
    expect(set).not.toEqual(new Set([expect.objectContaining({ k: set })]));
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

  test("a Set met again inside its own member is unequal even to itself when paired with another", () => {
    const held = new Set();
    held.add({ x: held });
    expect(held).not.toEqual(new Set([{ x: held }]));
  });

  test("a Set met again through a Map inside its own member is unequal even to itself when paired with another", () => {
    const set = new Set();
    const map = new Map([["k", set]]);
    set.add({ m: map });
    expect(set).not.toEqual(new Set([{ m: map }]));
  });

  test("error cause cycles of different lengths are unequal", () => {
    const causeOne = () => {
      const e = new Error("m");
      e.cause = e;
      return e;
    };
    const causeTwo = () => {
      const e1 = new Error("m");
      const e2 = new Error("m");
      e1.cause = e2;
      e2.cause = e1;
      return e1;
    };
    expect(causeOne()).not.toEqual(causeTwo());
    expect(causeTwo()).not.toEqual(causeOne());
  });

  test("toContainEqual reads a cycle the same way", () => {
    expect([one()]).not.toContainEqual(two());
    expect([one()]).toContainEqual(one());
  });

  test("a pair equal where its cycle closed is compared again where the cycle meets another partner", () => {
    const m = { up: null };
    const A = { down: m };
    m.up = A;
    const n = { up: null };
    const B = { down: n };
    n.up = B;
    expect({ q: A, p: m, pad: pad() }).not.toEqual({ q: { down: n }, p: n, pad: pad() });
  });

  test("a pair of arrays equal where its cycle closed is compared again where the cycle meets another partner", () => {
    const m = [null];
    const A = [m];
    m[0] = A;
    const n = [null];
    const B = [n];
    n[0] = B;
    expect({ q: A, p: m, pad: pad() }).not.toEqual({ q: [n], p: n, pad: pad() });
  });

  test("a pair equal where its cycle closed through a Set is compared again where the Set meets another", () => {
    const x = {};
    const U = new Set([{ up: x }]);
    x.s = U;
    const y = {};
    y.s = new Set([{ up: y }]);
    expect({ second: U, first: x, pad: pad() }).not.toEqual({ second: new Set([{ up: y }]), first: y, pad: pad() });
  });

  test("a pair equal where its cycle closed through a String object is compared again where it meets another", () => {
    const str = (up) => Object.assign(new String("a"), { m: { up } });
    const x = {};
    const U = str(x);
    x.s = U;
    const y = {};
    y.s = str(y);
    expect({ second: U, first: x, pad: pad() }).not.toEqual({ second: str(y), first: y, pad: pad() });
  });

  test("a pair equal through an object both sides hold is compared again elsewhere", () => {
    const m = { k2: null };
    const x = { p: { k: m } };
    m.k2 = x;
    const y = { p: { k: m } };
    expect({ second: x.p, first: x, pad: pad() }).not.toEqual({ second: { k: { k2: y } }, first: y, pad: pad() });
  });

  test("a pair equal without the cause its expected error lacks is compared again where the cause is expected", () => {
    const x = {};
    const U = new Error("m", { cause: x });
    x.e = U;
    const y = { e: new Error("m") };
    expect({ second: U, first: x, pad: pad() }).not.toEqual({ second: new Error("m", { cause: y }), first: y, pad: pad() });
  });

  test("a pair equal through a member both Sets hold is compared again elsewhere", () => {
    const x = { o: {} };
    const m = { up: x };
    const U = new Set([m]);
    x.s = U;
    const y = { o: {}, s: new Set([m]) };
    expect({ second: U, first: x, pad: pad() }).not.toEqual({ second: new Set([{ up: y }]), first: y, pad: pad() });
  });

  test("a pair equal through a key both Maps hold is compared again elsewhere", () => {
    const x = { o: {} };
    const m = { up: x };
    const U = new Map([[m, 1]]);
    x.s = U;
    const y = { o: {}, s: new Map([[m, 1]]) };
    expect({ second: U, first: x, pad: pad() }).not.toEqual({ second: new Map([[{ up: y }, 1]]), first: y, pad: pad() });
  });

});

describe("toEqual with matchers whose samples hold themselves", () => {
  expect.extend({
    toHoldAnything() {
      return { pass: true, message: () => "" };
    },
  });
  const standard = { version: 1, vendor: "test", validate: () => ({ value: 1 }) };
  const oneOfHolding = () => {
    const sample = [];
    const m = expect.toBeOneOf(sample);
    sample.push(m);
    return m;
  };
  const schemaHolding = () => {
    const sample = { "~standard": standard };
    const m = expect.schemaMatching(sample);
    sample.self = m;
    return m;
  };

  test("two arrayContaining matchers are equal", () => {
    expect(arrayHolding()).toEqual(arrayHolding());
  });

  test("two objectContaining matchers are equal", () => {
    expect(objectHolding()).toEqual(objectHolding());
  });

  test("two toBeOneOf matchers are equal", () => {
    expect(oneOfHolding()).toEqual(oneOfHolding());
  });

  test("two schemaMatching matchers are equal", () => {
    expect(schemaHolding()).toEqual(schemaHolding());
  });

  test("two expect.extend matchers are equal", () => {
    expect(extendHolding("toHoldAnything")).toEqual(extendHolding("toHoldAnything"));
  });

  test("two expect.not matchers are equal", () => {
    expect(arrayHolding(expect.not)).toEqual(arrayHolding(expect.not));
    expect(objectHolding(expect.not)).toEqual(objectHolding(expect.not));
  });

  test("two of different polarity are not equal", () => {
    expect(arrayHolding()).not.toEqual(arrayHolding(expect.not));
  });

  test("one matcher is equal to itself", () => {
    const m = arrayHolding();
    expect(m).toEqual(m);
  });

  test("a cycle through two matchers of different kinds", () => {
    const make = () => {
      const sample = {};
      const m = expect.arrayContaining([expect.objectContaining(sample)]);
      sample.m = m;
      return m;
    };
    expect(make()).toEqual(make());
  });

  test("a cycle through a plain object", () => {
    expect(holdingThrough((m) => ({ m }))).toEqual(holdingThrough((m) => ({ m })));
  });

  test("a cycle through an array", () => {
    expect(holdingThrough((m) => [m])).toEqual(holdingThrough((m) => [m]));
  });

  test("a cycle through a Set", () => {
    expect(holdingThrough((m) => new Set([m]))).toEqual(holdingThrough((m) => new Set([m])));
  });

  test("a cycle through a Map", () => {
    expect(holdingThrough((m) => new Map([["k", m]]))).toEqual(holdingThrough((m) => new Map([["k", m]])));
  });

  test("a cycle through a plain object outside the matcher", () => {
    const make = () => {
      const o = {};
      o.m = expect.arrayContaining([o]);
      return o;
    };
    expect(make()).toEqual(make());
  });

  test("two cycles of length two are equal", () => {
    expect(lengthTwo()).toEqual(lengthTwo());
  });

  test("cycles of length one and two are not equal", () => {
    expect(arrayHolding()).not.toEqual(lengthTwo());
  });

  test("samples that differ beside the cycle are not equal", () => {
    expect(holdingWith(1)).not.toEqual(holdingWith(2));
  });

  test("samples that agree beside the cycle are equal", () => {
    expect(holdingWith(1)).toEqual(holdingWith(1));
  });

  test("as Set members", () => {
    expect(new Set([arrayHolding()])).toEqual(new Set([arrayHolding()]));
  });

  test("a matcher met again beside another partner is not equal to it", () => {
    // m1 and m3 share their sample [m1]: below the pair (m1, m2), m1 meets m3
    const sample = [];
    const m1 = expect.arrayContaining(sample), m3 = expect.arrayContaining(sample);
    sample.push(m1);
    expect(m1).not.toEqual(expect.arrayContaining([m3]));
  });

  test("a matcher met again beside itself is equal to it", () => {
    const m1 = arrayHolding();
    expect(m1).toEqual(expect.arrayContaining([m1]));
  });

  test("a pair found equal only because the matchers met again is not remembered", () => {
    // after the padding, first finds [m1, {}] equal to [m2, {}] because the pair (m1, m2) is met again on its path;
    // second compares the same two arrays below the pair (m1, m4), where m1 meets m2 beside another partner
    const pad = () => Array.from({ length: 70 }, (_, i) => ({ i }));
    const x = [], y = [];
    const m1 = expect.arrayContaining([x]), m2 = expect.arrayContaining([y]), m4 = expect.arrayContaining([y]);
    x.push(m1, {});
    y.push(m2, {});
    expect({ second: m1, first: m1, pad: pad() }).not.toEqual({ second: m4, first: m2, pad: pad() });
  });
});

describe("toEqual on shared objects", () => {
  const pad = () => Array.from({ length: 70 }, (_, i) => ({ i }));

  test("an asymmetric matcher in a shared object runs on every path", () => {
    let calls = 0;
    const counted = expect.toSatisfy((v) => {
      calls++;
      return v === 1;
    });
    const s = { in: { m: 1 } };
    const t = { in: { m: counted } };
    expect({ y: s, x: s, pad: pad() }).toEqual({ y: t, x: t, pad: pad() });
    expect(calls).toBe(2);
  });

  test("a getter on a shared object runs on every path while the comparison is small", () => {
    let reads = 0;
    const s = {
      get v() {
        reads++;
        return 1;
      },
      o: {},
    };
    const t = { v: 1, o: {} };
    // Vitest's key step reads the received value twice on each path: once to count the defined keys, once to compare
    expect({ x: s, y: s }).toEqual({ x: t, y: t });
    expect(reads).toBe(4);
    reads = 0;
    // the keys are compared from the last one down, so the padding comes first and the second path meets the memo
    expect({ y: s, x: s, pad: pad() }).toEqual({ y: t, x: t, pad: pad() });
    expect(reads).toBe(2);
  });

  // 2^30 paths through 31 objects: comparing every path would outlast the file's time limit
  const shared = (leaf) => Array.from({ length: 30 }).reduce((e) => ({ x: e, y: e }), leaf);
  const levels = (node) => Array.from({ length: 30 }).reduce(node, { v: 1 });

  test("an object shared down many levels is compared once per pair", () => {
    expect(shared({ v: 1 })).toEqual(shared({ v: 1 }));
    expect(shared({ v: 1 })).not.toEqual(shared({ v: 2 }));
  });

  test("an object shared down many levels above an array is compared once per pair", () => {
    expect(shared([{ v: 1 }])).toEqual(shared([{ v: 1 }]));
  });

  test("an object shared down many levels above a Set is compared once per pair", () => {
    expect(shared(new Set([{ a: 1 }]))).toEqual(shared(new Set([{ a: 1 }])));
  });

  test("an object shared down many levels above a Map is compared once per pair", () => {
    expect(shared(new Map([["k", { a: 1 }]]))).toEqual(shared(new Map([["k", { a: 1 }]])));
  });

  test("an object shared down many levels above a String object is compared once per pair", () => {
    expect(shared(Object.assign(new String("ab"), { o: { a: 1 } }))).toEqual(
      shared(Object.assign(new String("ab"), { o: { a: 1 } })),
    );
  });

  test("an object shared within each side that meets several partners is compared once per pair", () => {
    // each received object meets three expected objects, which hold the same three children in rotated order
    const rotated = (bs) => [0, 1, 2].map((i) => ({ l: bs[i % 3], m: bs[(i + 1) % 3], r: bs[(i + 2) % 3] }));
    const [a, bs] = Array.from({ length: 30 }).reduce(
      ([x, ys]) => [{ l: x, m: x, r: x }, rotated(ys)],
      [{ v: 1 }, [{ v: 1 }, { v: 1 }, { v: 1 }]],
    );
    expect(a).toEqual(bs[0]);
  });

  test("a Map shared down many levels is compared once per pair", () => {
    const maps = () => levels((e) => new Map([["x", e], ["y", e]]));
    expect(maps()).toEqual(maps());
  });

  test("a Set shared down many levels is compared once per pair", () => {
    const sets = () => levels((e) => new Set([{ x: e }, { y: e }]));
    expect(sets()).toEqual(sets());
  });

  test("a String object shared down many levels is compared once per pair", () => {
    const strings = () => levels((e) => Object.assign(new String("a"), { x: e, y: e }));
    expect(strings()).toEqual(strings());
  });

  test("an object holding a built-in matcher on a value, shared down many levels, is compared once per pair", () => {
    expect(shared({ v: 1, s: "ab" })).toEqual(shared({ v: expect.any(Number), s: expect.stringContaining("a") }));
    expect(shared({ v: 1 })).not.toEqual(shared({ v: expect.any(String) }));
  });

  test("an object holding a function both sides hold, shared down many levels, is compared once per pair", () => {
    const f = () => 1;
    expect(shared({ f })).toEqual(shared({ f }));
  });
});

// Some of these tests pin rules that held before every candidate was compared (the has and get shortcuts, the first
// unmatched member ending the comparison, a value compared only where its key matched): they guard them against it
describe("toEqual compares a Set member or Map entry with every candidate, as Vitest does", () => {
  class Boom extends Error {}
  const boom = () => ({
    get v() {
      throw new Boom("read");
    },
  });
  // a key whose getter throws once it is compared with any received object, as Vitest reads every value of both
  // before it compares a key; the second received key is a primitive, which is never walked, so only the first
  // entry's comparison with every expected key reaches the getter
  const boomKey = () => ({
    get k() {
      throw new Boom("read");
    },
  });
  // an expected member that records each received value it is compared with
  const recording = (seen, value) =>
    expect.toSatisfy((x) => {
      seen.push(x);
      return x !== null && typeof x === "object" && x.v === value;
    });

  test("a later Set candidate's getter runs after an earlier one matched", () => {
    expect(() =>
      expect(new Set([{ v: 1 }, 2])).not.toEqual(new Set([{ v: 1 }, boom()])),
    ).toThrow(Boom);
  });

  test("a later Map key's getter runs after an earlier entry matched", () => {
    expect(() =>
      expect(new Map([[{ k: 1 }, 1], [2, 2]])).not.toEqual(new Map([[{ k: 1 }, 1], [boomKey(), 3]])),
    ).toThrow(Boom);
  });

  test("a Set of one object equals another such Set", () => {
    expect(new Set([{ v: 1 }])).toEqual(new Set([{ v: 1 }]));
  });

  test("Sets of objects in another order still compare equal", () => {
    expect(new Set([{ v: 1 }, { v: 2 }])).toEqual(new Set([{ v: 2 }, { v: 1 }]));
  });

  test("each received Set member is compared with every expected member", () => {
    const first = [], second = [];
    const a = { v: 1 }, b = { v: 2 };
    expect(new Set([a, b])).toEqual(new Set([recording(first, 1), recording(second, 2)]));
    expect(first).toEqual([a, b]);
    expect(second).toEqual([a, b]);
  });

  test("a received Set member the expected Set holds is compared with nothing", () => {
    const seen = [];
    const shared = { v: 1 };
    expect(new Set([shared, 2])).not.toEqual(new Set([recording(seen, 9), shared]));
    expect(seen).toEqual([2]);
  });

  test("the first received Set member that matches nothing ends the comparison", () => {
    const first = [], second = [];
    const unmatched = { w: 9 };
    expect(new Set([unmatched, { v: 1 }])).not.toEqual(new Set([recording(first, 1), recording(second, 1)]));
    expect(first).toEqual([unmatched]);
    expect(second).toEqual([unmatched]);
  });

  test("members of nested Sets are compared with every candidate too", () => {
    const first = [], second = [];
    const a = { v: 1 }, b = { v: 2 };
    expect(new Set([new Set([a, b])])).toEqual(new Set([new Set([recording(first, 1), recording(second, 2)])]));
    expect(first).toEqual([a, b]);
    expect(second).toEqual([a, b]);
  });

  test("each received Map entry's key is compared with every expected key", () => {
    const first = [], second = [];
    const a = { v: 1 }, b = { v: 2 };
    expect(new Map([[a, 1], [b, 2]])).toEqual(new Map([[recording(first, 1), 1], [recording(second, 2), 2]]));
    expect(first).toEqual([a, b]);
    expect(second).toEqual([a, b]);
  });

  test("a Map entry's value is compared only with the values whose key matched", () => {
    const one = [], two = [];
    const a = { v: 1 }, b = { v: 2 };
    expect(new Map([[{ k: 1 }, a], [{ k: 2 }, b]])).toEqual(
      new Map([[{ k: 2 }, recording(two, 2)], [{ k: 1 }, recording(one, 1)]]),
    );
    expect(one).toEqual([a]);
    expect(two).toEqual([b]);
  });

  test("a Map entry whose value equals the one under its key is compared once", () => {
    const seen = [];
    const key = {}, value = { v: 1 };
    expect(new Map([[key, value]])).toEqual(new Map([[key, recording(seen, 1)]]));
    expect(seen).toEqual([value]);
  });

  test("a Map entry whose value differs from the one under its key is compared with the entries again", () => {
    const seen = [];
    const key = {}, value = { v: 2 };
    expect(new Map([[key, value]])).not.toEqual(new Map([[key, recording(seen, 1)]]));
    expect(seen).toEqual([value, value]);
  });

  test("an asymmetric matcher on a later Set candidate runs, and what it throws propagates", () => {
    const throwing = expect.toSatisfy(() => {
      throw new Boom("matcher");
    });
    expect(() => expect(new Set([{ v: 1 }, { v: 1 }])).toEqual(new Set([{ v: 1 }, throwing]))).toThrow(Boom);
  });

  test("the first received Map entry that matches nothing ends the comparison", () => {
    const first = [], second = [];
    const unmatched = { w: 9 };
    expect(new Map([[unmatched, 1], [{ v: 1 }, 1]])).not.toEqual(
      new Map([[recording(first, 1), 1], [recording(second, 1), 1]]),
    );
    expect(first).toEqual([unmatched]);
    expect(second).toEqual([unmatched]);
  });
});

describe("toEqual keeps its cycle verdicts for Sets and Maps while comparing every candidate", () => {
  test("a Set that holds itself and an object equals another such Set", () => {
    const a = new Set([{ v: 1 }]);
    a.add(a);
    const b = new Set([{ v: 1 }]);
    b.add(b);
    expect(a).toEqual(b);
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

  test("two Maps that hold each other equal a Map that holds itself", () => {
    const m1 = new Map();
    const m2 = new Map([["k", m1]]);
    m1.set("k", m2);
    const m = new Map();
    m.set("k", m);
    expect(m1).toEqual(m);
  });

  test("a Map that is its own key and value equals another such Map", () => {
    const k = new Map();
    k.set(k, k);
    const j = new Map();
    j.set(j, j);
    expect(k).toEqual(j);
  });
});

// Vitest's toContainEqual, toHaveProperty with a value and return-value matchers pass no iterableEquality, so they
// take any two Sets as equal there; these tests pin Goccia's own rule for them
describe("toContainEqual compares a Set member with every candidate", () => {
  const recording = (seen, value) =>
    expect.toSatisfy((x) => {
      seen.push(x);
      return x !== null && typeof x === "object" && x.v === value;
    });

  test("an element's Set member is compared with every expected member", () => {
    const first = [], second = [];
    const a = { v: 1 }, b = { v: 2 };
    expect([new Set([a, b])]).toContainEqual(new Set([recording(first, 1), recording(second, 2)]));
    expect(first).toEqual([a, b]);
    expect(second).toEqual([a, b]);
  });

  test("the elements are still searched only up to the first that matches", () => {
    const seen = [];
    const a = { v: 1 }, b = { v: 1 };
    expect([a, b]).toContainEqual(recording(seen, 1));
    expect(seen).toEqual([a]);
  });
});

describe("toEqual reads every value of both sides and counts the defined keys before it compares them, as Vitest does", () => {
  class Boom extends Error {}
  const boom = () => ({
    get v() {
      throw new Boom("read");
    },
  });
  // o (a new object by default) with keys that are getters recording each read in log, under the name side.key
  const logged = (log, side, entries, o = {}) => {
    for (const [k, value] of entries)
      Object.defineProperty(o, k, {
        get() {
          log.push(`${side}.${k}`);
          return value;
        },
        enumerable: true,
      });
    return o;
  };
  const undefinedOrOne = () => expect.toBeOneOf([undefined, 1]);

  test("an expected getter whose key the received object lacks runs", () => {
    expect(() => expect({ k: 1 }).not.toEqual(boom())).toThrow(Boom);
  });

  test("an expected getter runs when the received object has more keys", () => {
    expect(() => expect({ k: 1, x: 1 }).not.toEqual(boom())).toThrow(Boom);
  });

  // Vitest's hasDefinedKey checks Object.hasOwn when a key's turn comes, and Object.entries reads a key's own
  // descriptor then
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

  test("a key a getter deleted before its turn still does not count, though the prototype holds it", () => {
    expect(deleting(Object.create({ q: 3 }))).not.toEqual({ p: 1, q: 3 });
  });

  test("a typed array's or String object's own key a getter deleted before its turn is no entry", () => {
    expect(deleting(new Uint8Array([1]))).toEqual(Object.assign(new Uint8Array([1]), { p: 1 }));
    expect(deleting(new String("x"))).toEqual(Object.assign(new String("x"), { p: 1 }));
  });

  test("a received getter whose key the expected object lacks still runs", () => {
    const received = Object.defineProperty({}, "v", {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
    expect(() => expect(received).not.toEqual({ k: 1 })).toThrow(Boom);
  });

  test("an expected Set member's getter runs against a member without its key", () => {
    expect(() => expect(new Set([{ k: 1 }])).not.toEqual(new Set([boom()]))).toThrow(Boom);
  });

  test("an expected Map key's getter runs against a key without it", () => {
    expect(() =>
      expect(new Map([[{ k: 1 }, 1], [{ k: 2 }, 2]])).not.toEqual(new Map([[{ k: 1 }, 1], [boom(), 3]])),
    ).toThrow(Boom);
  });

  test("an expected getter runs after an earlier key already differs", () => {
    const expected = Object.defineProperty({ a: 2 }, "v", {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
    expect(() => expect({ a: 1, v: 1 }).not.toEqual(expected)).toThrow(Boom);
  });

  test("an expected array element's getter runs after an earlier element already differs", () => {
    const expected = Object.defineProperty([9, 0], "1", {
      get() {
        throw new Boom("read");
      },
    });
    expect(() => expect([1, 2]).not.toEqual(expected)).toThrow(Boom);
  });

  test("a non-enumerable or inherited getter is never read", () => {
    const hidden = Object.defineProperty({ k: 1 }, "v", {
      get() {
        throw new Boom("read");
      },
    });
    const inherited = Object.create(boom());
    inherited.k = 1;
    expect({ k: 1 }).toEqual(hidden);
    expect({ k: 1 }).toEqual(inherited);
  });

  test("the received values are read, then the expected ones, then each key from the last is compared", () => {
    const log = [];
    const received = logged(log, "r", [["a", 1], ["b", 2]]);
    const expected = logged(log, "e", [["a", 1], ["b", 2]]);
    expect(received).toEqual(expected);
    expect(log).toEqual(["r.a", "r.b", "e.a", "e.b", "e.b", "r.b", "e.b", "e.a", "r.a", "e.a"]);
  });

  test("a nested getter below the last key runs before an earlier key is compared", () => {
    expect(() => expect({ a: 1, o: { v: 1 } }).not.toEqual({ a: 2, o: boom() })).toThrow(Boom);
  });

  test("a nested getter below an earlier key does not run once the last key differs", () => {
    expect({ o: { v: 1 }, a: 1 }).not.toEqual({ o: boom(), a: 2 });
  });

  test("a String object's entry getter between two differing entries runs", () => {
    const received = Object.assign(new String("a"), { x: 1 });
    Object.defineProperty(received, "g", {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
    received.z = 1;
    expect(() => expect(received).not.toEqual(Object.assign(new String("a"), { x: 2, g: 1, z: 2 }))).toThrow(Boom);
  });

  test("a String object's entries are compared from the last one down", () => {
    const str = (o) => Object.assign(new String("a"), o);
    expect(() => expect(str({ x: 1, o: { v: 1 } })).not.toEqual(str({ x: 2, o: boom() }))).toThrow(Boom);
    expect(str({ o: { v: 1 }, x: 1 })).not.toEqual(str({ o: boom(), x: 2 }));
  });

  test("a typed array's own getter between two differing keys runs", () => {
    const received = Object.assign(new Uint8Array([1]), { x: 1 });
    Object.defineProperty(received, "g", {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
    received.z = 1;
    expect(() => expect(received).not.toEqual(Object.assign(new Uint8Array([1]), { x: 2, g: 1, z: 2 }))).toThrow(Boom);
  });

  test("a String object's own getter still does not run when its characters differ", () => {
    const expected = Object.defineProperty(new String("b"), "g", {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
    expect(new String("a")).not.toEqual(expected);
  });

  test("a typed array's own getter still does not run when its elements differ", () => {
    const tagged = (values) =>
      Object.defineProperty(new Uint8Array(values), "g", {
        get() {
          throw new Boom("read");
        },
        enumerable: true,
      });
    expect(new Uint8Array([1])).not.toEqual(tagged([2]));
    expect(new Uint8Array([1])).not.toEqual(tagged([1, 2]));
  });

  test("a String object's and a typed array's own getters are read once on each side", () => {
    const log = [];
    const entries = [["x", 1], ["y", 2]];
    expect(logged(log, "r", entries, new String("a"))).toEqual(logged(log, "e", entries, new String("a")));
    expect(logged(log, "r", entries, new Uint8Array([1]))).toEqual(logged(log, "e", entries, new Uint8Array([1])));
    expect(log).toEqual(["r.x", "r.y", "e.x", "e.y", "r.x", "r.y", "e.x", "e.y"]);
  });

  test("an error's and another iterable's own getters are read once on each side", () => {
    class Bag {
      constructor(items) {
        this.items = items;
      }
      *[Symbol.iterator]() {
        yield* this.items;
      }
    }
    const log = [];
    const entries = [["x", 1], ["y", 2]];
    expect(logged(log, "r", entries, new Error("m"))).toEqual(logged(log, "e", entries, new Error("m")));
    expect(logged(log, "r", entries, new Bag([1]))).toEqual(logged(log, "e", entries, new Bag([1])));
    expect(log).toEqual(["r.x", "r.y", "e.x", "e.y", "r.x", "r.y", "e.x", "e.y"]);
  });

  test("a typed array's own key holding undefined does not match a missing key, as a String object's does not", () => {
    const tagged = (x) => Object.assign(new Uint8Array([1]), { x });
    expect(tagged(undefined)).not.toEqual(new Uint8Array([1]));
    expect(new Uint8Array([1])).not.toEqual(tagged(undefined));
    expect({ v: tagged(undefined) }).not.toEqual({ v: new Uint8Array([1]) });
    expect(Object.assign(new String("a"), { x: undefined })).not.toEqual(new String("a"));
  });

  test("a typed array's own key holding undefined matches only another undefined", () => {
    const tagged = (x) => Object.assign(new Uint8Array([1]), { x });
    expect(tagged(undefined)).toEqual(tagged(undefined));
    expect(tagged(undefined)).not.toEqual(tagged(undefinedOrOne()));
  });

  test("a typed array's own entries are all read before their numbers are compared", () => {
    const expected = Object.defineProperty(new Uint8Array([1]), "g", {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
    expect(() => expect(Object.assign(new Uint8Array([1]), { x: 1, y: 2 })).not.toEqual(expected)).toThrow(Boom);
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
    expect(received).not.toEqual(expected);
  });

  test("a typed array's own keys are compared in order", () => {
    expect(Object.assign(new Uint8Array([1]), { x: 1, y: 2 })).not.toEqual(
      Object.assign(new Uint8Array([1]), { y: 2, x: 1 }),
    );
  });

  test("a key holding undefined is not matched by an expected matcher that accepts undefined", () => {
    expect({ a: undefined }).not.toEqual({ a: undefinedOrOne() });
    expect({ a: undefined }).not.toEqual({ a: expect.not.stringContaining("x") });
    expect({ a: undefined }).not.toEqual({ a: expect.toSatisfy((v) => v === undefined) });
  });

  test("an undefined array element is not matched by an expected matcher that accepts undefined", () => {
    expect([undefined]).not.toEqual([undefinedOrOne()]);
    expect([undefined, 1]).not.toEqual([expect.not.stringContaining("x"), 1]);
  });

  test("an array hole is not matched by an expected matcher that accepts undefined", () => {
    const holed = [];
    holed[1] = 1;
    expect(holed).not.toEqual([undefinedOrOne(), 1]);
  });

  test("a received matcher that accepts undefined does not match an expected key holding undefined", () => {
    expect({ a: undefinedOrOne() }).not.toEqual({ a: undefined });
    expect([undefinedOrOne()]).not.toEqual([undefined]);
    // as many keys that count on each side, so only the key itself tells them apart
    expect({ a: undefinedOrOne() }).not.toEqual({ a: undefined, b: 1 });
  });

  test("a received matcher that accepts undefined does not match an expected hole", () => {
    const holed = [];
    holed[1] = 1;
    expect([undefinedOrOne(), 1]).not.toEqual(holed);
  });

  test("the rule holds below an object key and an array", () => {
    expect({ o: { a: undefined } }).not.toEqual({ o: { a: undefinedOrOne() } });
    expect([{ a: undefined }]).not.toEqual([{ a: undefinedOrOne() }]);
  });

  test("the rule holds below a Set member and a Map key and value", () => {
    expect(new Set([{ a: undefined }])).not.toEqual(new Set([{ a: undefinedOrOne() }]));
    expect(new Map([[{ a: undefined }, 1]])).not.toEqual(new Map([[{ a: undefinedOrOne() }, 1]]));
    expect(new Map([[1, { a: undefined }]])).not.toEqual(new Map([[1, { a: undefinedOrOne() }]]));
  });

  test("the rule holds inside objectContaining and arrayContaining", () => {
    expect({ o: { a: undefined } }).not.toEqual(expect.objectContaining({ o: { a: undefinedOrOne() } }));
    expect([{ a: undefined }]).not.toEqual(expect.arrayContaining([{ a: undefinedOrOne() }]));
  });

  test("the rule holds for a class instance's and an error's own keys", () => {
    class Point {
      constructor(x) {
        this.x = x;
      }
    }
    expect(new Point(undefined)).not.toEqual(new Point(undefinedOrOne()));
    expect(Object.assign(new Error("m"), { a: undefined })).not.toEqual(
      Object.assign(new Error("m"), { a: undefinedOrOne() }),
    );
  });

  test("a key holding undefined still matches a missing key or another undefined", () => {
    expect({ a: undefined, k: 1 }).toEqual({ k: 1 });
    expect({ k: 1 }).toEqual({ a: undefined, k: 1 });
    expect({ a: undefined }).toEqual({ a: undefined });
    expect([undefined, 1]).toEqual([, 1]);
  });

  test("a missing key is not matched by an expected matcher either", () => {
    expect({}).not.toEqual({ a: undefinedOrOne() });
  });

  test("a defined value is still matched by an expected matcher", () => {
    expect({ a: 1 }).toEqual({ a: undefinedOrOne() });
    expect([1]).toEqual([undefinedOrOne()]);
  });
});

describe("toEqual compares an object's own enumerable symbol keys, as Vitest does", () => {
  class Boom extends Error {}
  const s = Symbol("s");
  const t = Symbol("t");
  const messageOf = (f) => {
    try {
      f();
    } catch (e) {
      return e.message;
    }
    return undefined;
  };

  test("symbol keys holding different values differ", () => {
    expect({ [s]: 1 }).not.toEqual({ [s]: 2 });
  });

  test("an object with a symbol key differs from one without it", () => {
    expect({ [s]: 1 }).not.toEqual({});
    expect({}).not.toEqual({ [s]: 1 });
  });

  test("a symbol key holding undefined still counts, unlike a string key", () => {
    expect({}).not.toEqual({ [s]: undefined });
    expect({ [s]: undefined }).not.toEqual({});
    expect({ k: undefined }).toEqual({});
  });

  test("an expected symbol key holding undefined matches nothing, as Vitest's hasDefinedKey refuses it", () => {
    expect({ [s]: undefined }).not.toEqual({ [s]: undefined });
    expect({ [s]: 1 }).not.toEqual({ [s]: undefined });
  });

  test("equal symbol keys match in any order", () => {
    expect({ [s]: 1, [t]: 2 }).toEqual({ [t]: 2, [s]: 1 });
  });

  test("a symbol key that is not enumerable is not compared", () => {
    expect(Object.defineProperty({}, s, { value: 1, enumerable: false })).toEqual({});
  });

  test("an array's symbol keys count", () => {
    expect(Object.assign([1], { [s]: 1 })).not.toEqual([1]);
    expect(Object.assign([1], { [s]: 1 })).toEqual(Object.assign([1], { [s]: 1 }));
  });

  test("an error's and a class instance's symbol keys count", () => {
    class Box {}
    expect(Object.assign(new Error("e"), { [s]: 1 })).not.toEqual(new Error("e"));
    expect(Object.assign(new Box(), { [s]: 1 })).not.toEqual(new Box());
  });

  test("a Set's or Map's symbol keys are not compared, as Vitest compares iterables by their members", () => {
    expect(Object.assign(new Set([1]), { [s]: 1 })).toEqual(new Set([1]));
    expect(Object.assign(new Map([[1, 1]]), { [s]: 1 })).toEqual(new Map([[1, 1]]));
  });

  test("a String object's or typed array's symbol keys are not compared, as Vitest compares only their entries", () => {
    expect(Object.assign(new String("a"), { [s]: 1 })).toEqual(new String("a"));
    expect(Object.assign(new Uint8Array([1]), { [s]: 1 })).toEqual(new Uint8Array([1]));
  });

  test("the symbol keys are compared before the string keys", () => {
    const throwing = Object.defineProperty({ a: 2 }, s, {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
    expect(() => expect({ a: 1, [s]: 1 }).not.toEqual(throwing)).toThrow(Boom);
  });

  test("a symbol getter runs once on the received side and twice on the expected side", () => {
    const log = [];
    const logged = (side) =>
      Object.defineProperty({}, s, {
        get() {
          log.push(side);
          return 1;
        },
        enumerable: true,
      });
    expect(logged("received")).toEqual(logged("expected"));
    expect(log).toEqual(["expected", "received", "expected"]);
  });

  test("a failure message prints an object's symbol keys", () => {
    class Point {}
    expect(messageOf(() => expect({ [s]: 1 }).toEqual({ [s]: 2 }))).toBe(
      "Expected { [Symbol(s)]: 1 } to equal { [Symbol(s)]: 2 }",
    );
    expect(messageOf(() => expect(Object.assign(new Point(), { [s]: 1 })).toEqual({}))).toBe(
      "Expected { [Symbol(s)]: 1 } to equal {}",
    );
  });

  test("a failure message prints no symbol key of an array, as Vitest prints none", () => {
    expect(messageOf(() => expect(Object.assign([1], { [s]: 1 })).toEqual([1]))).toBe(
      "Expected [ 1 ] to equal [ 1 ] (the difference is not printed)",
    );
  });

  test("a failure message prints no symbol key of a String object, as Vitest prints none", () => {
    expect(messageOf(() => expect(Object.assign(new String("a"), { [s]: 1 })).toEqual(1))).toBe(
      "Expected { 0: 'a' } to equal 1",
    );
  });

  test("a failure message prints no symbol key of an error, as Vitest prints none", () => {
    expect(messageOf(() => expect(Object.assign(new Error("e"), { [s]: 1 })).toEqual(new Error("e")))).toBe(
      "Expected Error: e to equal Error: e (the difference is not printed)",
    );
  });

  test("a failure message prints no symbol key of a Date, a RegExp, a Promise, a WeakMap or a WeakSet", () => {
    for (const value of [new Date(0), /x/, Promise.resolve(1), new WeakMap(), new WeakSet()]) {
      const plain = messageOf(() => expect(Object.assign(value, { k: 2 })).toEqual(1));
      expect(messageOf(() => expect(Object.assign(value, { [s]: 1 })).toEqual(1))).toBe(plain);
    }
  });

  test("a failure message prints no symbol key of an object tagged as a primitive, as Vitest prints its tag", () => {
    const tagged = () => Object.defineProperty({ k: 2 }, Symbol.toStringTag, { value: "Number", enumerable: true });
    const plain = messageOf(() => expect(tagged()).toEqual(1));
    expect(messageOf(() => expect(Object.assign(tagged(), { [s]: 1 })).toEqual(1))).toBe(plain);
  });

  test("building the message runs no symbol getter of a String object", () => {
    const received = Object.defineProperty(new String("a"), s, {
      get() {
        throw new Error("read");
      },
      enumerable: true,
    });
    expect(messageOf(() => expect(received).toEqual(1))).toBe("Expected { 0: 'a' } to equal 1");
  });
});

describe("toEqual lists the expected object's keys after it reads the received object's values, as Vitest does", () => {
  test("a received getter that adds a key to the expected object makes them differ", () => {
    const b = { x: 1 };
    const a = {
      get x() {
        b.y = 1;
        return 1;
      },
    };
    expect(a).not.toEqual(b);
  });

  test("a received getter that adds a symbol key to the expected object makes them differ", () => {
    const s = Symbol("s");
    const b = { x: 1 };
    const a = {
      get x() {
        b[s] = 1;
        return 1;
      },
    };
    expect(a).not.toEqual(b);
  });

  test("a received String object's getter that adds an entry to the expected one makes them differ", () => {
    const b = Object.assign(new String("a"), { x: 1 });
    const a = Object.defineProperty(new String("a"), "x", {
      get() {
        b.y = 1;
        return 1;
      },
      enumerable: true,
    });
    expect(a).not.toEqual(b);
  });

  test("a received error's getter that adds a key to the expected error makes them differ", () => {
    const b = Object.assign(new Error("e"), { x: 1 });
    const a = Object.defineProperty(new Error("e"), "x", {
      get() {
        b.y = 1;
        return 1;
      },
      enumerable: true,
    });
    expect(a).not.toEqual(b);
  });

  test("a received typed array's getter that adds an entry to the expected one makes them differ, below an array too", () => {
    const pair = () => {
      const b = Object.assign(new Uint8Array([1]), { x: 1 });
      const a = Object.defineProperty(new Uint8Array([1]), "x", {
        get() {
          b.y = 1;
          return 1;
        },
        enumerable: true,
      });
      return { a, b };
    };
    const top = pair();
    expect(top.a).not.toEqual(top.b);
    const below = pair();
    expect([below.a]).not.toEqual([below.b]);
  });

  test("toStrictEqual reads no value before it lists the expected keys, so the same getter changes nothing there", () => {
    const b = { x: 1 };
    const a = {
      get x() {
        b.y = 1;
        return 1;
      },
    };
    expect(a).toStrictEqual(b);
  });
});

// an array prototype that holds index 0
const indexedPrototype = () => Object.assign(Object.create(Array.prototype), { 0: 1 });

describe("toEqual counts only an array's own indices, as Vitest does", () => {
  // an array with a hole at 0 whose prototype holds index 0
  const holeOverIndex = () => Object.setPrototypeOf([, 2], indexedPrototype());

  test("a hole whose index the prototype holds stays a hole", () => {
    expect(holeOverIndex()).not.toEqual([1, 2]);
  });

  test("an element the expected array holds differs from a hole the prototype fills", () => {
    expect([1, 2]).not.toEqual(holeOverIndex());
  });

  test("two holes that the prototype fills are equal", () => {
    expect(holeOverIndex()).toEqual([, 2]);
  });

  test("an index on Array.prototype is no element", () => {
    Array.prototype[0] = 1;
    try {
      expect([, 2]).not.toEqual([1, 2]);
      expect([1, 2]).not.toEqual([, 2]);
    } finally {
      delete Array.prototype[0];
      Array.prototype.length = 0;
    }
  });

  test("an index on an Array subclass's prototype is no element", () => {
    class List extends Array {}
    List.prototype[0] = 1;
    const a = Object.setPrototypeOf([, 2], List.prototype);
    expect(a).not.toEqual(Object.setPrototypeOf([1, 2], List.prototype));
  });

  test("a Proxy's hole stays a hole when its target's prototype holds the index", () => {
    expect(new Proxy(holeOverIndex(), {})).not.toEqual([1, 2]);
  });
});

describe("toContainEqual compares symbol keys and own indices as toEqual does", () => {
  const s = Symbol("s");

  test("a member's symbol key counts", () => {
    expect([{ [s]: 1 }]).toContainEqual({ [s]: 1 });
    expect([{ [s]: 1 }]).not.toContainEqual({ [s]: 2 });
    expect([{}]).not.toContainEqual({ [s]: 1 });
  });

  test("a member's hole stays a hole when the prototype holds its index", () => {
    const holey = Object.setPrototypeOf([, 2], indexedPrototype());
    expect([holey]).not.toContainEqual([1, 2]);
  });
});

describe("toEqual counts only an array's own indices whatever its length and other keys", () => {
  // twenty elements (or length), more than the short-array check covers, with index 0 a hole over the prototype's 1
  const longPair = (length = 20) => {
    const long = Array.from({ length }, (_, i) => i);
    const holey = Object.setPrototypeOf(long.slice(), indexedPrototype());
    delete holey[0];
    long[0] = 1;
    return { long, holey };
  };

  test("a hole in a long array stays a hole when the prototype holds its index", () => {
    const { long, holey } = longPair();
    expect(holey).not.toEqual(long);
  });

  test("a hole in a long expected array stays a hole when the prototype holds its index", () => {
    const { long, holey } = longPair();
    expect(long).not.toEqual(holey);
  });

  test("a hole stays a hole at eight elements, the longest array the short check covers", () => {
    const { long, holey } = longPair(8);
    expect(holey).not.toEqual(long);
    expect(long).not.toEqual(holey);
  });

  test("a hole stays a hole at nine elements, the shortest array the prototype walk covers", () => {
    const { long, holey } = longPair(9);
    expect(holey).not.toEqual(long);
    expect(long).not.toEqual(holey);
  });

  test("an index a prototype lists after another key is no element", () => {
    // a Proxy lists its keys in its trap's order, so the index is not its first key
    const listed = (t, k) => k === "x" || k === "0";
    const proto = new Proxy(Object.create(Array.prototype), {
      ownKeys: () => ["x", "0"],
      getOwnPropertyDescriptor: (t, k) =>
        listed(t, k)
          ? { value: k === "0" ? 1 : 0, writable: true, enumerable: true, configurable: true }
          : Reflect.getOwnPropertyDescriptor(t, k),
      has: (t, k) => listed(t, k) || Reflect.has(t, k),
      get: (t, k, r) => (k === "0" ? 1 : k === "x" ? 0 : Reflect.get(t, k, r)),
    });
    const holey = Object.setPrototypeOf([, 2], proto);
    expect(holey).not.toEqual([1, 2]);
    expect([1, 2]).not.toEqual(holey);
  });

  test("an index on Object.prototype is no element, even after a comparison that found none there", () => {
    const { long, holey } = longPair();
    Object.setPrototypeOf(holey, Array.prototype);
    expect(holey).not.toEqual(long);
    // the prototype's value is the element's, so only counting the hole as no element tells them apart
    Object.prototype[0] = 1;
    try {
      expect(holey).not.toEqual(long);
      expect([, 2]).not.toEqual([1, 2]);
    } finally {
      delete Object.prototype[0];
    }
  });

  test("a hole stays a hole in an array that also holds a named key", () => {
    const holey = Object.assign(Object.setPrototypeOf([, 2], indexedPrototype()), { x: 1 });
    expect(holey).not.toEqual(Object.assign([1, 2], { x: 1 }));
  });

  test("an array that holds every index compares its elements whatever its prototype holds", () => {
    expect(Object.setPrototypeOf([1, 2], indexedPrototype())).toEqual([1, 2]);
    expect(Object.setPrototypeOf([5, 2], indexedPrototype())).not.toEqual([1, 2]);
  });
});

describe("toEqual compares two iterables as Vitest's iterableEquality does", () => {
  const iterable = (xs) => ({ *[Symbol.iterator]() { yield* xs; } });
  const generator = (xs) => ({ *g() { yield* xs; } }).g();
  class SubSet extends Set {}
  class SubMap extends Map {}

  test("two custom iterables compare what they yield, in order", () => {
    expect(iterable([1])).toEqual(iterable([1]));
    expect(iterable([1])).not.toEqual(iterable([2]));
    expect(iterable([1, 2])).not.toEqual(iterable([2, 1]));
    expect(iterable([1])).not.toEqual(iterable([1, 1]));
  });

  test("two iterables with different constructors differ", () => {
    class Yielding {
      *[Symbol.iterator]() {
        yield 1;
      }
    }
    expect(new Yielding()).not.toEqual(iterable([1]));
    expect(new SubSet([1])).not.toEqual(new Set([1]));
    expect(new Set()).not.toEqual(new SubSet());
    expect(new SubMap([[1, 1]])).not.toEqual(new Map([[1, 1]]));
  });

  test("the constructor is read from the object, an own one included", () => {
    expect(Object.assign(new Set([1]), { constructor: Map })).not.toEqual(new Set([1]));
    const a = iterable([1]);
    Object.defineProperty(a, "constructor", { value: Array });
    expect(a).not.toEqual(iterable([1]));
  });

  test("a typed array subclass or an own constructor makes two typed arrays differ", () => {
    class Bytes extends Uint8Array {}
    expect(new Bytes([1])).not.toEqual(new Uint8Array([1]));
    expect(Object.defineProperty(new Uint8Array([1]), "constructor", { value: Int8Array })).not.toEqual(new Uint8Array([1]));
  });

  test("URLSearchParams and Headers compare their entries", () => {
    expect(new URLSearchParams("a=1")).toEqual(new URLSearchParams("a=1"));
    expect(new URLSearchParams("a=1")).not.toEqual(new URLSearchParams("a=2"));
    expect(new URLSearchParams("a=1&b=2")).not.toEqual(new URLSearchParams("b=2&a=1"));
    expect(new Headers({ a: "1" })).toEqual(new Headers({ a: "1" }));
    expect(new Headers({ a: "1" })).not.toEqual(new Headers({ a: "2" }));
  });

  test("an iterator read only once is read on both sides, so a generator never equals itself once it has values", () => {
    const g = generator([1, 2]);
    expect(g).not.toEqual(g);
    expect(generator([])).toEqual(generator([]));
    expect(generator([1, 2])).toEqual(generator([1, 2]));
    const once = generator([1]);
    expect({ a: once }).not.toEqual({ a: once });
  });

  test("an iterator that throws propagates", () => {
    const throwing = { *[Symbol.iterator]() { throw new SyntaxError("stop"); } };
    expect(() => expect(throwing).toEqual(iterable([1]))).toThrow(SyntaxError);
  });

  test("an endless iterator on either side ends the comparison once the other is done", () => {
    const naturals = Object.create({
      *from(i) {
        yield i;
        yield* this.from(i + 1);
      },
      [Symbol.iterator]() {
        return this.from(0);
      },
    });
    expect(naturals).not.toEqual(iterable([0, 1]));
    expect(iterable([0, 1])).not.toEqual(naturals);
  });

  test("own keys beside the iteration take part, as Object.entries lists them", () => {
    expect(Object.assign(iterable([1]), { x: 1 })).not.toEqual(Object.assign(iterable([1]), { x: 2 }));
    // iterators on the prototype, so the two hold no other own key
    const inherited = () => Object.create({ *[Symbol.iterator]() { yield 1; } });
    expect(Object.assign(inherited(), { x: undefined })).not.toEqual(inherited());
    expect(Object.assign(new String("a"), { x: 1 })).not.toEqual(new String("a"));
  });

  test("a Set's or a Map's own keys do not take part", () => {
    expect(Object.assign(new Set([1]), { x: 1 })).toEqual(new Set([1]));
    expect(Object.assign(new Map([[1, 1]]), { x: 1 })).toEqual(new Map([[1, 1]]));
  });

  test("a Set or a Map whose tag was changed compares in order", () => {
    const tagged = (c) => Object.defineProperty(c, Symbol.toStringTag, { value: "X" });
    expect(tagged(new Set([1, 2]))).not.toEqual(new Set([2, 1]));
    expect(tagged(new Set([1, 2]))).toEqual(new Set([1, 2]));
    expect(tagged(new Map([[1, 1], [2, 2]]))).not.toEqual(new Map([[2, 2], [1, 1]]));
  });

  test("a Set or a Map whose iterator was removed compares by its class and own keys", () => {
    const noIterator = (c) => Object.defineProperty(c, Symbol.iterator, { value: undefined });
    expect(noIterator(new Set([1]))).toEqual(noIterator(new Set([2])));
    expect(noIterator(new Map([[1, 1]]))).toEqual(noIterator(new Map([[1, 2]])));
    expect(Object.assign(noIterator(new Set([1])), { x: 1 })).not.toEqual(noIterator(new Set([1])));
  });

  test("a Set whose size is undefined compares in order", () => {
    class Unsized extends Set {
      get size() {
        return undefined;
      }
    }
    expect(new Unsized([1, 2])).not.toEqual(new Unsized([2, 1]));
    expect(new Unsized([1, 2])).toEqual(new Unsized([1, 2]));
  });

  test("an object tagged as a Set, with a size, compares without order", () => {
    const setLike = (xs) =>
      Object.create({
        [Symbol.toStringTag]: "Set",
        size: xs.length,
        has: (x) => xs.includes(x),
        *[Symbol.iterator]() {
          yield* xs;
        },
      });
    expect(setLike([1, 2])).toEqual(setLike([2, 1]));
    expect(setLike([1, 2])).not.toEqual(setLike([1, 3]));
  });

  test("a size that differs makes two iterables differ before they are read", () => {
    let read = false;
    // size and iterator on the prototype, so the two hold no own key
    const sized = (n) =>
      Object.create({
        get size() {
          return n;
        },
        *[Symbol.iterator]() {
          read = true;
          yield 1;
        },
      });
    expect(sized(1)).not.toEqual(sized(2));
    expect(read).toBe(false);
  });

  test("a cycle through what an iterable yields ends", () => {
    const yieldingItself = (v) => {
      const o = Object.create({
        *[Symbol.iterator]() {
          yield o;
          yield v;
        },
      });
      return o;
    };
    expect(yieldingItself(1)).toEqual(yieldingItself(1));
    expect(yieldingItself(1)).not.toEqual(yieldingItself(2));
  });

  // what Vitest recognises by Immutable.js's sentinel keys, on the prototype so that the two hold no own key
  const immutable = (flags, xs) =>
    Object.create({
      ...flags,
      size: xs.length,
      has: (x) => xs.some((y) => y === x || (Array.isArray(y) && y[0] === x)),
      get: (k) => xs.find((y) => y[0] === k)[1],
      *[Symbol.iterator]() {
        yield* xs;
      },
    });

  test("an unordered Immutable.js set or keyed collection compares without order", () => {
    const set = (xs) => immutable({ "@@__IMMUTABLE_SET__@@": true }, xs);
    const keyed = (xs) => immutable({ "@@__IMMUTABLE_KEYED__@@": true }, xs);
    expect(set([1, 2])).toEqual(set([2, 1]));
    expect(keyed([[1, "a"], [2, "b"]])).toEqual(keyed([[2, "b"], [1, "a"]]));
    expect(keyed([[1, "a"]])).not.toEqual(keyed([[1, "b"]]));
  });

  test("an ordered Immutable.js collection or a record compares in order and no own keys", () => {
    const orderedSet = (xs) => immutable({ "@@__IMMUTABLE_SET__@@": true, "@@__IMMUTABLE_ORDERED__@@": true }, xs);
    expect(orderedSet([1, 2])).not.toEqual(orderedSet([2, 1]));
    const record = (x) =>
      Object.assign(Object.create({ "@@__IMMUTABLE_RECORD__@@": true, *[Symbol.iterator]() { yield 1; } }), { x });
    expect(record(1)).toEqual(record(2));
  });

  test("an iterable identical to itself is still compared, so its own keys are read", () => {
    let reads = 0;
    const a = Object.defineProperty(iterable([1]), "x", {
      enumerable: true,
      get: () => {
        reads++;
        return 1;
      },
    });
    expect(a).toEqual(a);
    expect(reads).toBeGreaterThan(0);
  });
});

describe("toEqual compares errors as Vitest's isErrorEqual does", () => {
  test("a cause inherited by the expected error is compared", () => {
    class Caused extends Error {
      get cause() {
        return { a: 1 };
      }
    }
    expect(new Error("e", { cause: { a: 2 } })).not.toEqual(new Caused("e"));
    expect(new Error("e", { cause: { a: 1 } })).toEqual(new Caused("e"));
  });

  test("names are compared with ===", () => {
    const named = (n) => Object.defineProperty(new Error("e"), "name", { value: n });
    expect(named({ a: 1 })).not.toEqual(named({ a: 1 }));
  });
});

describe("toEqual compares every own enumerable key of an array, as Vitest does", () => {
  test("a named key on either side makes two arrays differ", () => {
    expect(Object.assign([1], { x: 1 })).not.toEqual([1]);
    expect([1]).not.toEqual(Object.assign([1], { x: 1 }));
    expect(Object.assign([1], { x: 1 })).toEqual(Object.assign([1], { x: 1 }));
    expect(Object.assign([1], { x: undefined })).toEqual([1]);
    expect("a".match(/a/)).not.toEqual(["a"]);
  });

  test("a named key differs below a Set or a Map too", () => {
    expect(new Set([Object.assign([1], { x: 1 })])).not.toEqual(new Set([[1]]));
    expect(new Map([[1, Object.assign([1], { x: 1 })]])).not.toEqual(new Map([[1, [1]]]));
  });

  test("a non-enumerable index is no element", () => {
    expect(Object.defineProperty([1, 2], "0", { enumerable: false })).toEqual([, 2]);
  });

  test("an index a Proxy on the prototype chain answers is no element", () => {
    const proto = new Proxy(Object.create(Array.prototype), {
      has: (t, k) => k === "0" || Reflect.has(t, k),
      get: (t, k, r) => (k === "0" ? 1 : Reflect.get(t, k, r)),
    });
    expect(Object.setPrototypeOf([, 2], proto)).not.toEqual([1, 2]);
  });
});

describe("a failure whose two sides print alike says that the difference is not printed", () => {
  const messageOf = (f) => {
    try {
      f();
    } catch (e) {
      return e.message;
    }
    return undefined;
  };
  const named = () => Object.assign([1], { x: 1 });

  test("an array's named key", () => {
    expect(messageOf(() => expect(named()).toEqual([1]))).toBe("Expected [ 1 ] to equal [ 1 ] (the difference is not printed)");
  });

  test("under toStrictEqual and toMatchObject too", () => {
    expect(messageOf(() => expect(named()).toStrictEqual([1]))).toBe(
      "Expected [ 1 ] to strictly equal [ 1 ] (the difference is not printed)",
    );
    expect(messageOf(() => expect(named()).toMatchObject([1]))).toBe(
      "Expected [ 1 ] to match object [ 1 ] (the difference is not printed)",
    );
  });

  test("an inherited cause", () => {
    class Caused extends Error {
      #cause;
      constructor(cause) {
        super("e");
        this.#cause = cause;
      }
      get cause() {
        return this.#cause;
      }
    }
    expect(messageOf(() => expect(new Caused(2)).toEqual(new Caused(1)))).toBe(
      "Expected Error: e to equal Error: e (the difference is not printed)",
    );
  });

  test("a negated failure, whose two sides are equal, gets no note", () => {
    expect(messageOf(() => expect([1]).not.toEqual([1]))).toBe("Expected [ 1 ] not to equal [ 1 ]");
  });
});

describe("a comparison that meets one object at every level", () => {
  // #3431's tenth case: each level is a fresh comparison inside the matcher, so no cycle is found and the stack
  // overflows, as Vitest's does; telling o apart from a Set or a Map is done once, not again at every level
  test("ends with a RangeError, as Vitest's overflows its stack", () => {
    const o = {};
    const received = [o];
    o.p = received;
    const s = {};
    const matcher = expect.arrayContaining([s]);
    s.p = matcher;
    expect(() => expect(received).toEqual(matcher)).toThrow(RangeError);
  });
});
