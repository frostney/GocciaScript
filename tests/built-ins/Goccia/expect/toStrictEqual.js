import { arrayHolding, objectHolding, lengthTwo } from "./helpers/self-holding.js";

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

  test("keeps the class check inside a String object's own entries below an array", () => {
    const tagged = (x) => Object.assign(new String("a"), { x });
    expect([tagged(new Point(1))]).not.toStrictEqual([tagged({ x: 1 })]);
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

// Vitest's ObjectContaining and ArrayContaining compare through equals(sample, other, customTesters): toStrictEqual's
// testers (typeEquality, sparseArrayEquality, arrayBufferEquality) stay, its strict key check does not
describe("toStrictEqual inside an asymmetric matcher", () => {
  const u8 = (n) => new Uint8Array([n]).buffer;
  // more than EQUAL_MEMO_AFTER (64) objects, so the comparison starts keeping equal pairs before the keys listed before
  // it, as the keys are compared from the last one down
  const pad = () => Object.fromEntries(Array.from({ length: 70 }, (_, i) => ["p" + i, {}]));

  test("objectContaining counts a received key holding undefined as missing", () => {
    expect({ o: { k: undefined } }).toStrictEqual(expect.objectContaining({ o: {} }));
  });

  test("objectContaining counts an expected key holding undefined as missing", () => {
    expect({ o: {} }).toStrictEqual(expect.objectContaining({ o: { k: undefined } }));
  });

  test("arrayContaining counts a key holding undefined as missing", () => {
    expect([{ k: undefined }]).toStrictEqual(expect.arrayContaining([{}]));
  });

  test("expect.not.objectContaining gives the inverse verdict", () => {
    expect({ o: { k: undefined } }).not.toStrictEqual(expect.not.objectContaining({ o: {} }));
  });

  test("a matcher nested in a matcher compares the same way", () => {
    expect({ v: { w: { k: undefined } } }).toStrictEqual(
      expect.objectContaining({ v: expect.objectContaining({ w: {} }) }),
    );
  });

  test("a matcher inside a plain object inside a matcher compares the same way", () => {
    expect({ v: { w: { u: { k: undefined } } } }).toStrictEqual(
      expect.objectContaining({ v: { w: expect.objectContaining({ u: {} }) } }),
    );
  });

  test("a matcher inside a plain object outside any matcher compares the same way", () => {
    expect({ v: { w: { k: undefined } } }).toStrictEqual({ v: expect.objectContaining({ w: {} }) });
  });

  test("an error's own key holding undefined counts as missing", () => {
    expect({ v: Object.assign(new Error("m"), { x: undefined }) }).toStrictEqual(
      expect.objectContaining({ v: new Error("m") }),
    );
  });

  test("a Set member's key holding undefined counts as missing", () => {
    expect({ v: new Set([{ k: undefined }]) }).toStrictEqual(expect.objectContaining({ v: new Set([{}]) }));
  });

  test("the class check stays", () => {
    expect({ p: new Point(1) }).not.toStrictEqual(expect.objectContaining({ p: { x: 1 } }));
  });

  test("the sparse-array check stays", () => {
    expect({ a: [, 1] }).not.toStrictEqual(expect.objectContaining({ a: [undefined, 1] }));
  });

  test("the class check stays inside an array", () => {
    expect({ a: [new Point(1)] }).not.toStrictEqual(expect.objectContaining({ a: [{ x: 1 }] }));
  });

  test("the class check stays inside a Set member", () => {
    expect({ v: new Set([new Point(1)]) }).not.toStrictEqual(expect.objectContaining({ v: new Set([{ x: 1 }]) }));
  });

  test("the class check stays below an array and a matcher inside it", () => {
    expect({ v: [{ w: new Point(1) }] }).not.toStrictEqual(
      expect.objectContaining({ v: [expect.objectContaining({ w: { x: 1 } })] }),
    );
  });

  test("the class check stays inside a String object's own entries", () => {
    const tagged = (x) => Object.assign(new String("a"), { x });
    expect({ v: tagged(new Point(1)) }).not.toStrictEqual(expect.objectContaining({ v: tagged({ x: 1 }) }));
  });

  test("the class check stays inside a typed array's own entries", () => {
    const tagged = (x) => Object.assign(new Uint8Array([1]), { x });
    expect({ v: tagged(new Point(1)) }).not.toStrictEqual(expect.objectContaining({ v: tagged({ x: 1 }) }));
  });

  test("the ArrayBuffer byte comparison stays", () => {
    expect({ b: u8(1) }).not.toStrictEqual(expect.objectContaining({ b: u8(2) }));
  });

  test("the DataView byte comparison stays", () => {
    expect({ d: new DataView(u8(1)) }).not.toStrictEqual(expect.objectContaining({ d: new DataView(u8(2)) }));
  });

  test("an array inside the matcher compares its elements with the strict key check, as sparseArrayEquality does", () => {
    expect({ a: [{ k: undefined }] }).not.toStrictEqual(expect.objectContaining({ a: [{}] }));
  });

  test("an object shared within each side is compared strictly again inside an array", () => {
    const s = { k: undefined };
    const t = {};
    expect({ v: { b: [s], a: s, pad: pad() } }).not.toStrictEqual(
      expect.objectContaining({ v: { b: [t], a: t, pad: pad() } }),
    );
  });

  test("a matcher below that array counts a key holding undefined as missing again", () => {
    expect({ v: [{ w: { k: undefined } }] }).toStrictEqual(
      expect.objectContaining({ v: [expect.objectContaining({ w: {} })] }),
    );
  });

  test("a matcher below that array no longer applies the sparse-array check", () => {
    expect({ v: [{ w: [, 1] }] }).toStrictEqual(
      expect.objectContaining({ v: [expect.objectContaining({ w: [undefined, 1] })] }),
    );
  });

  test("a typed array's own entries compare with the strict key check, as sparseArrayEquality takes them", () => {
    const tagged = (x) => Object.assign(new Uint8Array([1]), { x });
    expect({ v: tagged({ k: undefined }) }).not.toStrictEqual(expect.objectContaining({ v: tagged({}) }));
  });

  test("a typed array below an iterable and an array keeps the strict key check, as the iterable hands it its testers", () => {
    const tagged = (o) => Object.assign(new Uint8Array(1), { o });
    expect(new Set([[{ t: tagged({ k: undefined }) }]])).not.toStrictEqual(
      new Set([[expect.objectContaining({ t: tagged({}) })]]),
    );
  });

  test("a typed array below a typed array's own entries and an array keeps the strict key check", () => {
    const tagged = (o) => Object.assign(new Uint8Array(1), { o });
    const outer = (p) => Object.assign(new Uint8Array(1), { p });
    expect(outer([{ t: tagged({ k: undefined }) }])).not.toStrictEqual(
      outer([expect.objectContaining({ t: tagged({}) })]),
    );
  });

  test("a String object's own entries compare with the strict key check, as sparseArrayEquality takes them", () => {
    const tagged = (x) => Object.assign(new String("a"), { x });
    expect({ v: tagged({ k: undefined }) }).not.toStrictEqual(expect.objectContaining({ v: tagged({}) }));
  });

  test("a String object's own entry holding undefined meets a matcher there, as the strict key check compares it", () => {
    const tagged = (x) => Object.assign(new String("a"), { x });
    expect({ v: tagged(undefined) }).toStrictEqual(expect.objectContaining({ v: tagged(expect.toSatisfy(() => true)) }));
  });

  test("an ownEquality a script puts on Object.prototype leaves the matcher's checks in place", () => {
    Object.defineProperty(Object.prototype, "ownEquality", { get: () => true, configurable: true });
    try {
      expect({ a: [, 1] }).not.toStrictEqual(expect.objectContaining({ a: [undefined, 1] }));
      expect({ p: new Point(1) }).not.toStrictEqual(expect.objectContaining({ p: { x: 1 } }));
    } finally {
      delete Object.prototype.ownEquality;
    }
  });

  test("two matchers compare their samples with the strict key check outside a matcher", () => {
    expect(expect.objectContaining({ a: undefined })).not.toStrictEqual(expect.objectContaining({}));
  });

  test("two matchers compare their samples with the loose key check inside a matcher", () => {
    expect({ v: expect.objectContaining({ a: undefined }) }).toStrictEqual(
      expect.objectContaining({ v: expect.objectContaining({}) }),
    );
  });

  test("two matchers compare their samples with the strict key check below an array inside a matcher", () => {
    expect({ v: [expect.objectContaining({ a: undefined })] }).not.toStrictEqual(
      expect.objectContaining({ v: [expect.objectContaining({})] }),
    );
  });

  test("toBeOneOf counts a key holding undefined as missing", () => {
    expect({ k: undefined }).toStrictEqual(expect.toBeOneOf([{}]));
  });

  test("toBeOneOf takes none of toStrictEqual's testers, so the class check does not apply", () => {
    expect(new Point(1)).toStrictEqual(expect.toBeOneOf([{ x: 1 }]));
  });

  test("a matcher inside toBeOneOf takes none of them either", () => {
    expect({ w: new Point(1) }).toStrictEqual(expect.toBeOneOf([expect.objectContaining({ w: { x: 1 } })]));
  });

  test("outside a matcher a key holding undefined still counts", () => {
    expect({ o: { k: undefined } }).not.toStrictEqual({ o: {} });
  });
});

describe("toStrictEqual compares a Set member or Map entry with every candidate, as Vitest does", () => {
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
  const recording = (seen, value) =>
    expect.toSatisfy((x) => {
      seen.push(x);
      return x !== null && typeof x === "object" && x.v === value;
    });

  test("a later Set candidate's getter runs after an earlier one matched", () => {
    expect(() =>
      expect(new Set([{ v: 1 }, 2])).not.toStrictEqual(new Set([{ v: 1 }, boom()])),
    ).toThrow(Boom);
  });

  test("a later Map key's getter runs after an earlier entry matched", () => {
    expect(() =>
      expect(new Map([[{ k: 1 }, 1], [2, 2]])).not.toStrictEqual(new Map([[{ k: 1 }, 1], [boomKey(), 3]])),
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

describe("toStrictEqual compares keys from the last one down and Set and Map members loosely, as Vitest does", () => {
  class Boom extends Error {}
  class Point {
    constructor(x) {
      this.x = x;
    }
  }
  const throwing = (o, k) =>
    Object.defineProperty(o, k, {
      get() {
        throw new Boom("read");
      },
      enumerable: true,
    });
  const boom = () => throwing({}, "v");

  test("a key the received object lacks is never read", () => {
    expect({ k: 1 }).not.toStrictEqual(boom());
  });

  test("a getter on the last key runs before an earlier key is compared", () => {
    expect(() => expect({ a: 1, v: 1 }).not.toStrictEqual(throwing({ a: 2 }, "v"))).toThrow(Boom);
  });

  test("a getter on an earlier key does not run once the last key differs", () => {
    expect(Object.assign(throwing({}, "v"), { a: 1 })).not.toStrictEqual({ v: 1, a: 2 });
  });

  test("an error's own values are read before its keys are counted", () => {
    expect(() => expect(new Error("a")).not.toStrictEqual(throwing(new Error("a"), "x"))).toThrow(Boom);
  });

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

  test("an error's own key a getter deleted before its turn is not copied", () => {
    expect(deleting(new Error("m"))).toStrictEqual(Object.assign(new Error("m"), { p: 1 }));
  });

  test("an error's received values are still read before its expected ones", () => {
    class Received extends Error {}
    const received = Object.defineProperty(new Error("a"), "x", {
      get() {
        throw new Received("read");
      },
      enumerable: true,
    });
    expect(() => expect(received).toStrictEqual(throwing(new Error("a"), "x"))).toThrow(Received);
  });

  test("a String object's or typed array's extra entry is still compared with nothing", () => {
    const asked = () =>
      expect.toSatisfy(() => {
        throw new Boom("asked");
      });
    expect(Object.assign(new Uint8Array([1]), { x: asked() })).not.toStrictEqual(new Uint8Array([1]));
    expect(Object.assign(new String("a"), { x: asked() })).not.toStrictEqual(new String("a"));
  });

  test("a String object's or typed array's own getter still does not run when its values differ", () => {
    expect(new String("a")).not.toStrictEqual(throwing(new String("b"), "g"));
    expect(new Uint8Array([1])).not.toStrictEqual(throwing(new Uint8Array([2]), "g"));
  });

  test("an expected Set member's getter runs against a member without its key", () => {
    expect(() => expect(new Set([{ k: 1 }])).not.toStrictEqual(new Set([boom()]))).toThrow(Boom);
  });

  // Vitest compares Object.entries of both, so every own entry is read before any is compared, under the strict key
  // check too; a getter between two differing entries is reached by neither a forward nor a backward comparison
  test("a String object's entry getter between two differing entries runs", () => {
    const received = Object.assign(throwing(Object.assign(new String("a"), { x: 1 }), "g"), { z: 1 });
    expect(() =>
      expect(received).not.toStrictEqual(Object.assign(new String("a"), { x: 2, g: 1, z: 2 })),
    ).toThrow(Boom);
  });

  test("a typed array's own getter between two differing keys runs", () => {
    const received = Object.assign(throwing(Object.assign(new Uint8Array([1]), { x: 1 }), "g"), { z: 1 });
    expect(() =>
      expect(received).not.toStrictEqual(Object.assign(new Uint8Array([1]), { x: 2, g: 1, z: 2 })),
    ).toThrow(Boom);
  });

  test("Set members that differ only by a key holding undefined are equal", () => {
    expect(new Set([{ k: undefined }])).toStrictEqual(new Set([{}]));
  });

  test("Map values that differ only by a key holding undefined are equal", () => {
    expect(new Map([["a", { k: undefined }]])).toStrictEqual(new Map([["a", {}]]));
  });

  test("Map keys that differ only by a key holding undefined are equal", () => {
    expect(new Map([[{ k: undefined }, 1]])).toStrictEqual(new Map([[{}, 1]]));
  });

  test("the members of a Set nested in a Set, or below an object key or an array, compare loosely too", () => {
    expect(new Set([new Set([{ k: undefined }])])).toStrictEqual(new Set([new Set([{}])]));
    expect({ s: new Set([{ k: undefined }]) }).toStrictEqual({ s: new Set([{}]) });
    expect([new Map([["a", { k: undefined }]])]).toStrictEqual([new Map([["a", {}]])]);
  });

  test("a Set member's key holding undefined is not matched by an expected matcher that accepts undefined", () => {
    expect(new Set([{ a: undefined }])).not.toStrictEqual(new Set([{ a: expect.toBeOneOf([undefined, 1]) }]));
  });

  test("a Set member's type and an array member's holes are still compared", () => {
    expect(new Set([new Point(1)])).not.toStrictEqual(new Set([{ x: 1 }]));
    expect(new Set([[, 1]])).not.toStrictEqual(new Set([[undefined, 1]]));
  });

  test("a value a String-tagged iterable yields compares loosely", () => {
    const items = new WeakMap();
    class Yielding extends String {
      constructor(s, item) {
        super(s);
        items.set(this, item);
      }
      *[Symbol.iterator]() {
        yield items.get(this);
      }
    }
    expect(new Yielding("a", { k: undefined })).toStrictEqual(new Yielding("a", {}));
    expect(new Yielding("a", new Point(1))).not.toStrictEqual(new Yielding("a", { x: 1 }));
  });

  test("outside a Set or Map a key holding undefined still differs from a missing one, and asks the matcher", () => {
    expect({ v: { k: undefined } }).not.toStrictEqual({ v: {} });
    expect([{ k: undefined }]).not.toStrictEqual([{}]);
    expect({ a: undefined }).toStrictEqual({ a: expect.toBeOneOf([undefined, 1]) });
  });
});

describe("toStrictEqual with matchers whose samples hold themselves", () => {
  test("two arrayContaining matchers are equal", () => {
    expect(arrayHolding()).toStrictEqual(arrayHolding());
    expect({ k: [arrayHolding()] }).toStrictEqual({ k: [arrayHolding()] });
  });

  test("two objectContaining matchers are equal", () => {
    expect(objectHolding()).toStrictEqual(objectHolding());
  });

  test("two of different polarity are not equal", () => {
    expect(arrayHolding()).not.toStrictEqual(arrayHolding(expect.not));
  });

  test("two cycles of length two are equal", () => {
    expect(lengthTwo()).toStrictEqual(lengthTwo());
  });

  test("cycles of length one and two are not equal", () => {
    expect(arrayHolding()).not.toStrictEqual(lengthTwo());
  });

  test("a matcher sharing its sample with another equals a matcher that holds the other, as in Vitest", () => {
    const sample = [];
    const m1 = expect.arrayContaining(sample), m3 = expect.arrayContaining(sample);
    sample.push(m1);
    expect(m1).toStrictEqual(expect.arrayContaining([m3]));
  });
});

describe("toStrictEqual compares an object's own enumerable symbol keys, as Vitest does", () => {
  const s = Symbol("s");

  test("an object with a symbol key differs from one without it", () => {
    expect({ [s]: 1 }).not.toStrictEqual({});
  });

  test("symbol keys holding different values differ", () => {
    expect({ [s]: 1 }).not.toStrictEqual({ [s]: 2 });
  });

  test("symbol keys holding undefined match", () => {
    expect({ [s]: undefined }).toStrictEqual({ [s]: undefined });
    expect({ [s]: undefined }).not.toStrictEqual({});
  });

  test("an array's symbol keys count", () => {
    expect(Object.assign([1], { [s]: 1 })).not.toStrictEqual([1]);
  });
});

describe("toStrictEqual counts only an array's own indices, as Vitest does", () => {
  test("a hole whose index the prototype holds stays a hole", () => {
    const a = Object.setPrototypeOf([,], Object.assign(Object.create(Array.prototype), { 0: 1 }));
    expect(a).not.toStrictEqual([1]);
  });
});

describe("toStrictEqual compares the own entries of an iterable below an array loosely, as Vitest does", () => {
  const str = (x) => Object.assign(new String("a"), { x });
  const typed = (x) => Object.assign(new Uint8Array([1]), { x });

  test("a String object in an array", () => {
    expect([str({ k: undefined })]).toStrictEqual([str({})]);
  });

  test("a typed array in an array", () => {
    expect([typed({ k: undefined })]).toStrictEqual([typed({})]);
  });

  test("a String object not in an array still counts a key holding undefined", () => {
    expect(str({ k: undefined })).not.toStrictEqual(str({}));
  });

  test("a typed array not in an array still counts a key holding undefined", () => {
    expect(typed({ k: undefined })).not.toStrictEqual(typed({}));
  });

  test("a plain object in an array still counts a key holding undefined", () => {
    expect([{ o: { k: undefined } }]).not.toStrictEqual([{ o: {} }]);
  });

  test("the type check stays below the array", () => {
    class Box {
      constructor(k) {
        this.k = k;
      }
    }
    expect([str(new Box(1))]).not.toStrictEqual([str({ k: 1 })]);
  });

  test("an ArrayBuffer below the array is still compared byte by byte", () => {
    const buffer = (bytes) => new Uint8Array(bytes).buffer;
    expect([buffer([1, 2])]).toStrictEqual([buffer([1, 2])]);
    expect([buffer([1, 2])]).not.toStrictEqual([buffer([1, 3])]);
    expect([buffer([1])]).not.toStrictEqual([buffer([1, 0])]);
  });

  test("a typed array below the array still differs from one of another kind", () => {
    expect([new Uint8Array([1])]).not.toStrictEqual([new Int8Array([1])]);
  });
});

describe("toStrictEqual lists the expected keys of an error, String object or typed array late, as Vitest does", () => {
  // a received value whose getter for x adds y to the expected value, which Vitest's eq lists after it reads x
  const pair = (make) => {
    const b = Object.assign(make(), { x: 1 });
    const a = Object.defineProperty(make(), "x", {
      get() {
        b.y = 1;
        return 1;
      },
      enumerable: true,
    });
    return { a, b };
  };

  test("an error", () => {
    const { a, b } = pair(() => new Error("e"));
    expect(a).not.toStrictEqual(b);
  });

  test("a String object", () => {
    const { a, b } = pair(() => new String("a"));
    expect(a).not.toStrictEqual(b);
  });

  test("a typed array", () => {
    const { a, b } = pair(() => new Uint8Array([1]));
    expect(a).not.toStrictEqual(b);
  });

  test("a String object or typed array below an array", () => {
    const str = pair(() => new String("a"));
    expect([str.a]).not.toStrictEqual([str.b]);
    const typed = pair(() => new Uint8Array([1]));
    expect([typed.a]).not.toStrictEqual([typed.b]);
  });
});

describe("toStrictEqual compares every own enumerable key of an array, as Vitest does", () => {
  test("a non-enumerable index differs from an element", () => {
    expect(Object.defineProperty([1, 2], "0", { enumerable: false })).not.toStrictEqual([1, 2]);
  });

  test("named keys in another order make two arrays differ", () => {
    const a = Object.assign([1], { x: 1, y: 2 }), b = Object.assign([1], { y: 2, x: 1 });
    expect(a).not.toStrictEqual(b);
    expect({ a }).not.toStrictEqual({ a: b });
    expect(a).toEqual(b);
  });

  test("a named key on either side makes two arrays differ, one holding undefined too", () => {
    expect(Object.assign([1], { x: 1 })).not.toStrictEqual([1]);
    expect(Object.assign([1], { x: undefined })).not.toStrictEqual([1]);
  });
});
