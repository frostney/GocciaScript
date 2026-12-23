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

describe("toStrictEqual", () => {
  test("compares plain values like toEqual", () => {
    expect({ a: 1, b: [2, 3] }).toStrictEqual({ a: 1, b: [2, 3] });
    expect({ v: NaN }).toStrictEqual({ v: NaN });
    expect([-0]).not.toStrictEqual([0]);
  });

  test("enforces keys whose value is undefined", () => {
    expect({ a: 1, b: undefined }).not.toStrictEqual({ a: 1 });
    expect({ a: 1 }).not.toStrictEqual({ a: 1, b: undefined });
    expect({ a: 1, b: undefined }).toStrictEqual({ a: 1, b: undefined });
  });

  test("enforces undefined keys recursively", () => {
    expect({ n: { a: 1, b: undefined } }).not.toStrictEqual({ n: { a: 1 } });
  });

  test("enforces array length against undefined items", () => {
    expect([2]).not.toStrictEqual([2, undefined]);
    expect([2, undefined]).not.toStrictEqual([2]);
    expect([2, undefined]).toStrictEqual([2, undefined]);
  });

  test("preserves array sparseness", () => {
    expect([1, , 3]).not.toStrictEqual([1, undefined, 3]);
    expect([1, undefined, 3]).not.toStrictEqual([1, , 3]);
    expect([1, , 3]).toStrictEqual([1, , 3]);
  });

  test("distinguishes a class instance from a plain object", () => {
    expect(new Point(1)).not.toStrictEqual({ x: 1 });
    expect({ x: 1 }).not.toStrictEqual(new Point(1));
  });

  test("distinguishes instances of different classes", () => {
    expect(new Point(1)).not.toStrictEqual(new Other(1));
  });

  test("accepts instances of the same class", () => {
    expect(new Point(1)).toStrictEqual(new Point(1));
    expect(new Point(1)).not.toStrictEqual(new Point(2));
  });

  test("keys the type check on the resolved constructor", () => {
    // Vitest is the oracle here: an object whose prototype is an ordinary
    // object still resolves to Object, so it stays strictly equal to a
    // literal, while a null prototype or a built-in one does not.
    const shared = { marker: true };
    const left = Object.create(shared);
    left.x = 1;
    const right = Object.create(shared);
    right.x = 1;
    expect(left).toStrictEqual(right);
    expect(left).toStrictEqual({ x: 1 });

    const nullPrototype = Object.create(null);
    nullPrototype.x = 1;
    expect(nullPrototype).not.toStrictEqual({ x: 1 });
    expect(nullPrototype).toStrictEqual(Object.create(null, {
      x: { value: 1, enumerable: true },
    }));

    const arrayPrototype = Object.create(Array.prototype);
    expect(arrayPrototype).not.toStrictEqual({});

    const pointPrototype = Object.create(Point.prototype);
    pointPrototype.x = 1;
    expect(pointPrototype).not.toStrictEqual({ x: 1 });
    // Both resolve to Point, so they are strictly equal.
    expect(new Point(1)).toStrictEqual(pointPrototype);
  });

  test("resolves an accessor-backed constructor by reading it", () => {
    // The type check reads `constructor` as an ordinary property, so a
    // prototype accessor RUNS during the comparison. Vitest 4.1.10 is the
    // oracle and does the same (its typeEquality compares
    // `a.constructor === b.constructor`): a getter returning a fresh object
    // makes two instances of one class differ, and only a getter with a
    // stable result behaves like the data slot it replaced. Resolving a
    // "stable type identity" without reading the property would be a
    // divergence from the oracle, not a fix.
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
    expect(new Fresh(1)).not.toStrictEqual({ x: 1 });
    // The type never participates in loose equality.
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

  test("keeps same-named anonymous classes distinct", () => {
    // Protected divergence: goccia and vitest agree, bun does not.
    const First = class Same {};
    const Second = class Same {};
    expect(new First()).not.toStrictEqual(new Second());
    expect(new First()).toEqual(new Second());
  });

  test("keeps Set and Map order-insensitive", () => {
    expect(new Set([1, 2])).toStrictEqual(new Set([2, 1]));
    expect(new Map([["a", 1], ["b", 2]])).toStrictEqual(
      new Map([["b", 2], ["a", 1]]),
    );
  });

  test("applies the type check to Set members", () => {
    expect(new Set([new Point(1)])).not.toStrictEqual(new Set([{ x: 1 }]));
    expect(new Set([new Point(1)])).toStrictEqual(new Set([new Point(1)]));
  });

  test("handles cyclic arrays", () => {
    const left = [];
    left.push(left);
    const right = [];
    right.push(right);

    expect(left).toStrictEqual(right);
  });

  test("applies error identity and the constructor check", () => {
    expect(new Error("a")).toStrictEqual(new Error("a"));
    expect(new Error("a")).not.toStrictEqual(new Error("b"));
    expect(new TypeError("m")).not.toStrictEqual(new Error("m"));
    expect(new Error("a")).not.toStrictEqual({});

    // Vitest is the oracle: unlike toEqual, the strict matcher separates a
    // subclass instance from a base Error even when name and message match.
    expect(new CustomError("m")).not.toStrictEqual(new Error("m"));
    expect(new CustomError("m")).toStrictEqual(new CustomError("m"));
  });

  test("compares the cause strictly too", () => {
    expect(new Error("m", { cause: "c" })).toStrictEqual(
      new Error("m", { cause: "c" }),
    );
    expect(new Error("m", { cause: "c" })).not.toStrictEqual(
      new Error("m", { cause: "d" }),
    );
  });

  test("reads cause from the expected side only", () => {
    // An expected error without a cause does not constrain the actual one.
    expect(new Error("m", { cause: undefined })).toStrictEqual(new Error("m"));
    expect(new Error("m", { cause: "c" })).toStrictEqual(new Error("m"));
    expect(new Error("m")).toStrictEqual(new Error("m", { cause: undefined }));
    expect(new Error("m")).not.toStrictEqual(new Error("m", { cause: "c" }));
  });

  test("supports negation", () => {
    expect({ a: 1 }).not.toStrictEqual({ a: 2 });
    expect([1]).not.toStrictEqual([1, 2]);
  });
});

// Same exposure as toEqual: see that file for the rationale.
describe.runIf(typeof Goccia !== "undefined")("toStrictEqual under explicit GC", () => {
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
    expect({ k: { x: 1, arr: [1, 2, 3] } }).toStrictEqual(freshExpected());
  });
});

describe("toStrictEqual with typed arrays", () => {
  test("compares the elements and the lengths", () => {
    expect(new Uint8Array([1, 2])).toStrictEqual(new Uint8Array([1, 2]));
    expect(new Uint8Array([1, 2])).not.toStrictEqual(new Uint8Array([2, 1]));
    expect(new Uint8Array([1])).not.toStrictEqual(new Uint8Array([1, 2]));
  });

  test("never equals a typed array of another kind", () => {
    expect(new Uint8Array([1])).not.toStrictEqual(new Int8Array([1]));
  });
});

describe("toStrictEqual with Dates, RegExps, boxed values, Temporal, URL and buffers", () => {
  class SubDate extends Date {}
  class SubRegExp extends RegExp {}
  class SubNumber extends Number {}
  class SubBoolean extends Boolean {}
  class SubString extends String {}
  class SubURL extends URL {}

  test("compares Dates strictly by time value and constructor", () => {
    expect(new Date(5)).toStrictEqual(new Date(5));
    expect(new Date(0)).not.toStrictEqual(new Date(1));
    expect(new Date(NaN)).toStrictEqual(new Date(NaN));
    expect(new SubDate(0)).not.toStrictEqual(new Date(0));
    expect(Object.assign(new Date(0), { extra: 1 })).toStrictEqual(new Date(0));

    const fakeDate = () => {};
    fakeDate[Symbol.toStringTag] = "Date";
    fakeDate.valueOf = () => 0;
    expect(new Date(0)).not.toStrictEqual(fakeDate);
  });

  test("compares RegExps strictly by source, flags and constructor", () => {
    expect(/a/g).toStrictEqual(/a/g);
    expect(/a/).not.toStrictEqual(/b/);
    expect(/a/g).not.toStrictEqual(/a/i);
    expect(new SubRegExp("a")).not.toStrictEqual(/a/);
  });

  test("compares Number and Boolean objects strictly by value and constructor, ignoring own keys", () => {
    expect(new Number(1)).toStrictEqual(new Number(1));
    expect(new Number(1)).not.toStrictEqual(new Number(2));
    expect(new Number(NaN)).toStrictEqual(new Number(NaN));
    expect(new Number(-0)).not.toStrictEqual(new Number(0));
    expect(new SubNumber(1)).not.toStrictEqual(new Number(1));
    expect(Object.assign(new Number(1), { extra: 1 })).toStrictEqual(new Number(1));

    expect(new Boolean(true)).toStrictEqual(new Boolean(true));
    expect(new Boolean(true)).not.toStrictEqual(new Boolean(false));
    expect(new SubBoolean(true)).not.toStrictEqual(new Boolean(true));
    expect(Object.assign(new Boolean(true), { extra: 1 })).toStrictEqual(new Boolean(true));
  });

  test("compares String objects strictly by value, constructor and own keys", () => {
    expect(new String("a")).toStrictEqual(new String("a"));
    expect(new String("a")).not.toStrictEqual(new String("b"));
    expect(new String("")).not.toStrictEqual({});
    expect(new SubString("a")).not.toStrictEqual(new String("a"));
    expect(Object.assign(new String("a"), { extra: 1 })).not.toStrictEqual(new String("a"));
    // their valueOf is never called
    const thrower = () => { throw new Error("called"); };
    const guarded = () =>
      Object.assign(Object.defineProperty(new String("a"), "valueOf", { value: thrower }), { x: 1 });
    expect(guarded()).toStrictEqual(guarded());
    expect(guarded()).not.toStrictEqual(new String("a"));
  });

  test("matches a String object's own key holding undefined with a matcher that accepts undefined", () => {
    const str = (v) => Object.assign(new String("a"), { x: v });
    expect(str(undefined)).toStrictEqual(str(expect.toBeOneOf([undefined, 1])));
  });

  test("compares URLs strictly by href and constructor", () => {
    expect(new URL("https://a.example")).toStrictEqual(new URL("https://a.example"));
    expect(new URL("https://a.example")).not.toStrictEqual(new URL("https://b.example"));
    expect(new SubURL("https://a.example")).not.toStrictEqual(new URL("https://a.example"));
  });

  test("compares Temporal values strictly by value", () => {
    expect(Temporal.PlainDate.from("2025-01-01")).toStrictEqual(
      Temporal.PlainDate.from("2025-01-01"),
    );
    expect(Temporal.PlainDate.from("2025-01-01")).not.toStrictEqual(
      Temporal.PlainDate.from("2025-01-02"),
    );
    const answering = (answer) =>
      Object.defineProperty(Temporal.PlainDate.from("2025-01-01"), "equals", { value: () => answer });
    expect(answering("")).not.toStrictEqual(Temporal.PlainDate.from("2025-01-01"));
    expect(answering("yes")).toStrictEqual(Temporal.PlainDate.from("2025-01-02"));
  });

  test("compares ArrayBuffer and DataView bytes strictly", () => {
    expect(new ArrayBuffer(2)).toStrictEqual(new ArrayBuffer(2));
    expect(new ArrayBuffer(1)).not.toStrictEqual(new ArrayBuffer(2));
    expect(new Uint8Array([1, 2]).buffer).toStrictEqual(new Uint8Array([1, 2]).buffer);
    expect(new Uint8Array([1, 2]).buffer).not.toStrictEqual(new Uint8Array([1, 3]).buffer);

    const buf = new Uint8Array([1, 2, 1, 2]).buffer;
    expect(new DataView(buf, 0, 2)).toStrictEqual(new DataView(buf, 2, 2));
    expect(new DataView(buf, 0, 2)).not.toStrictEqual(new DataView(buf, 1, 2));
    expect(new DataView(buf, 0, 1)).not.toStrictEqual(new DataView(buf, 0, 2));
  });

  test("leaves a detached ArrayBuffer and a SharedArrayBuffer to the key comparison", () => {
    const detached = new ArrayBuffer(1);
    structuredClone(detached, { transfer: [detached] });
    expect(detached).toStrictEqual(new ArrayBuffer(1));

    expect(new SharedArrayBuffer(1)).toStrictEqual(new SharedArrayBuffer(2));
  });

  test("does not compare the bytes of a buffer without its prototype", () => {
    // as Vitest's instanceof checks decide
    const orphan = new Uint8Array([1]).buffer;
    expect(Object.setPrototypeOf(orphan, null)).toStrictEqual(
      Object.setPrototypeOf(new ArrayBuffer(1), null),
    );
  });

  test("applies strict equality to boxed values and Dates inside Sets and Maps", () => {
    expect(new Set([new Date(0)])).not.toStrictEqual(new Set([new Date(1)]));
    expect(new Set([new SubDate(0)])).not.toStrictEqual(new Set([new Date(0)]));
    expect(new Set([new Number(1)])).not.toStrictEqual(new Set([new Number(2)]));
    expect(new Map([["k", new Number(1)]])).not.toStrictEqual(
      new Map([["k", new Number(2)]]),
    );
  });

  test("applies the constructor check to arrays, Sets and Maps as well", () => {
    class SubArray extends Array {}
    class SubSet extends Set {}
    class SubMap extends Map {}
    expect(SubArray.of(1)).not.toStrictEqual([1]);
    expect(SubArray.of(1)).toStrictEqual(SubArray.of(1));
    expect(SubArray.of(1)).toEqual([1]);
    expect(new SubSet([1])).not.toStrictEqual(new Set([1]));
    expect(new SubMap([[1, 1]])).not.toStrictEqual(new Map([[1, 1]]));
  });
});

describe("toStrictEqual through a cycle", () => {
  // o holds itself in an array; the expected object's array holds c, whose array is that same array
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

  test("an object that holds itself does not strictly equal two objects that hold each other", () => {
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
    expect(one()).not.toStrictEqual(two());
    expect(two()).not.toStrictEqual(one());
    expect(two()).toStrictEqual(two());
  });

  test("the path starts again at the first array, as Vitest's sparseArrayEquality compares it afresh", () => {
    expect(self()).toStrictEqual(leadIn());
  });

  test("an array above the first one has already started the path again", () => {
    expect([self()]).not.toStrictEqual([leadIn()]);
  });

  test("a Set member keeps the path's restart at its first array", () => {
    expect(new Set([self()])).toStrictEqual(new Set([leadIn()]));
    expect([new Set([self()])]).not.toStrictEqual([new Set([leadIn()])]);
  });

  test("a Set below an array inside a Set gets the restart back, as Vitest hands it the outer Set's testers", () => {
    expect(new Set([[new Set([self()])]])).toStrictEqual(new Set([[new Set([leadIn()])]]));
  });

  test("a Map below an array inside a Map gets the restart back, as Vitest hands it the outer Map's testers", () => {
    const nest = (o) => new Map([["k", [new Map([["k", o]])]]]);
    expect(nest(self())).toStrictEqual(nest(leadIn()));
  });

  test("a String object's entries are compared as an array that has already started the path again", () => {
    expect(Object.assign(new String("a"), { o: self() })).not.toStrictEqual(
      Object.assign(new String("a"), { o: leadIn() }),
    );
  });
});

describe("toStrictEqual compares a Set member or Map entry with every candidate, as Vitest does", () => {
  class Boom extends Error {}
  const boom = () => ({
    get v() {
      throw new Boom("read");
    },
  });
  // a key whose getter throws once it is compared with a received key that has k; a received key without k is
  // told apart from it here before the getter is read, where Vitest reads it first (#3251), so the second received
  // key is { j: 2 }: with { k: 2 } that entry would reach the getter on a search that stops at the first match too
  const boomKey = () => ({
    get k() {
      throw new Boom("read");
    },
  });
  const recording = (seen, value) =>
    expect.toSatisfy((x) => {
      seen.push(x);
      return x !== null && typeof x === "object" && x.v === value;
    });

  test("a later Set candidate's getter runs after an earlier one matched", () => {
    expect(() =>
      expect(new Set([{ v: 1 }, { w: 1 }])).not.toStrictEqual(new Set([{ v: 1 }, boom()])),
    ).toThrow(Boom);
  });

  test("a later Map key's getter runs after an earlier entry matched", () => {
    expect(() =>
      expect(new Map([[{ k: 1 }, 1], [{ j: 2 }, 2]])).not.toStrictEqual(new Map([[{ k: 1 }, 1], [boomKey(), 3]])),
    ).toThrow(Boom);
  });

  test("each received Set member is compared with every expected member", () => {
    const first = [], second = [];
    const a = { v: 1 }, b = { v: 2 };
    expect(new Set([a, b])).toStrictEqual(new Set([recording(first, 1), recording(second, 2)]));
    expect(first).toEqual([a, b]);
    expect(second).toEqual([a, b]);
  });

  test("each received Map entry's key is compared with every expected key", () => {
    const first = [], second = [];
    const a = { v: 1 }, b = { v: 2 };
    expect(new Map([[a, 1], [b, 2]])).toStrictEqual(new Map([[recording(first, 1), 1], [recording(second, 2), 2]]));
    expect(first).toEqual([a, b]);
    expect(second).toEqual([a, b]);
  });
});
