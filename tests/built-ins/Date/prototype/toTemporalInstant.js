/*---
description: Date.prototype.toTemporalInstant makes its instant with CreateTemporalInstant, which reads nothing a script can change
features: [Date, Temporal]
---*/

// Temporal proposal, Date.prototype.toTemporalInstant: RequireInternalSlot
// (dateObject, [[DateValue]]), NumberToBigInt(t) × 10^6, then
// CreateTemporalInstant, which takes %Temporal.Instant.prototype% as it is.
// No property of the global object, Temporal or Temporal.Instant is read.
const ORIGINAL = {
  Temporal,
  Instant: Temporal.Instant,
  from: Temporal.Instant.fromEpochMilliseconds,
  toString: Temporal.Instant.prototype.toString,
  epochMilliseconds: Object.getOwnPropertyDescriptor(Temporal.Instant.prototype, "epochMilliseconds").get,
};
const isInstantOf = (instant, ms) => {
  expect(Object.getPrototypeOf(instant)).toBe(ORIGINAL.Instant.prototype);
  expect(ORIGINAL.toString.call(instant)).toBe(new Date(ms).toISOString().replace(".000Z", "Z"));
  expect(ORIGINAL.epochMilliseconds.call(instant)).toBe(ms);
};
const define = (o, key, value) => Object.defineProperty(o, key, { value, writable: true, enumerable: false, configurable: true });
const throwingGetter = (o, key, counter) => Object.defineProperty(o, key, { get() { counter.reads++; throw new Error("read"); }, configurable: true });

describe("the instant", () => {
  test("of the epoch and of a date before it", () => {
    isInstantOf(new Date(0).toTemporalInstant(), 0);
    isInstantOf(new Date(-1).toTemporalInstant(), -1);
  });

  test("of the ends of a Date's range", () => {
    expect(new Date(8.64e15).toTemporalInstant().epochNanoseconds).toBe(8640000000000000000000n);
    expect(new Date(-8.64e15).toTemporalInstant().epochNanoseconds).toBe(-8640000000000000000000n);
  });

  test("an invalid date is a RangeError", () => {
    expect(() => new Date(NaN).toTemporalInstant()).toThrow(RangeError);
  });

  test("a receiver without [[DateValue]] is a TypeError", () => {
    expect(() => Date.prototype.toTemporalInstant.call({})).toThrow(TypeError);
    expect(() => Date.prototype.toTemporalInstant.call(Date.prototype)).toThrow(TypeError);
  });
});

describe("what a script did to Temporal changes nothing", () => {
  test("Temporal.Instant.fromEpochMilliseconds replaced", () => {
    let calls = 0;
    Temporal.Instant.fromEpochMilliseconds = () => {
      calls++;
      return 1;
    };
    try {
      isInstantOf(new Date(0).toTemporalInstant(), 0);
      expect(calls).toBe(0);
    } finally {
      define(ORIGINAL.Instant, "fromEpochMilliseconds", ORIGINAL.from);
    }
  });

  test("Temporal.Instant.fromEpochMilliseconds deleted", () => {
    delete Temporal.Instant.fromEpochMilliseconds;
    try {
      isInstantOf(new Date(5).toTemporalInstant(), 5);
    } finally {
      define(ORIGINAL.Instant, "fromEpochMilliseconds", ORIGINAL.from);
    }
  });

  test("Temporal.Instant.fromEpochMilliseconds made an accessor", () => {
    const counter = { reads: 0 };
    throwingGetter(ORIGINAL.Instant, "fromEpochMilliseconds", counter);
    try {
      isInstantOf(new Date(5).toTemporalInstant(), 5);
      expect(counter.reads).toBe(0);
    } finally {
      define(ORIGINAL.Instant, "fromEpochMilliseconds", ORIGINAL.from);
    }
  });

  test("Temporal.Instant replaced", () => {
    Temporal.Instant = class {};
    try {
      isInstantOf(new Date(7).toTemporalInstant(), 7);
    } finally {
      define(ORIGINAL.Temporal, "Instant", ORIGINAL.Instant);
    }
  });

  test("Temporal.Instant deleted", () => {
    delete Temporal.Instant;
    try {
      isInstantOf(new Date(7).toTemporalInstant(), 7);
    } finally {
      define(ORIGINAL.Temporal, "Instant", ORIGINAL.Instant);
    }
  });

  test("Temporal.Instant made an accessor", () => {
    const counter = { reads: 0 };
    throwingGetter(ORIGINAL.Temporal, "Instant", counter);
    try {
      isInstantOf(new Date(7).toTemporalInstant(), 7);
      expect(counter.reads).toBe(0);
    } finally {
      define(ORIGINAL.Temporal, "Instant", ORIGINAL.Instant);
    }
  });

  test("the Temporal global replaced", () => {
    globalThis.Temporal = { Instant: { fromEpochMilliseconds: () => 1 } };
    try {
      isInstantOf(new Date(0).toTemporalInstant(), 0);
    } finally {
      define(globalThis, "Temporal", ORIGINAL.Temporal);
    }
  });

  test("the Temporal global set to undefined", () => {
    globalThis.Temporal = undefined;
    try {
      isInstantOf(new Date(0).toTemporalInstant(), 0);
    } finally {
      define(globalThis, "Temporal", ORIGINAL.Temporal);
    }
  });

  test("the Temporal global deleted, which stays deleted", () => {
    delete globalThis.Temporal;
    try {
      isInstantOf(new Date(0).toTemporalInstant(), 0);
      expect("Temporal" in globalThis).toBe(false);
    } finally {
      define(globalThis, "Temporal", ORIGINAL.Temporal);
    }
  });

  test("the Temporal global made an accessor", () => {
    const counter = { reads: 0 };
    throwingGetter(globalThis, "Temporal", counter);
    try {
      isInstantOf(new Date(0).toTemporalInstant(), 0);
      expect(counter.reads).toBe(0);
    } finally {
      define(globalThis, "Temporal", ORIGINAL.Temporal);
    }
  });

  test("Temporal.Instant.prototype's members made accessors", () => {
    const proto = ORIGINAL.Instant.prototype;
    const saved = Reflect.ownKeys(proto).map((key) => [key, Object.getOwnPropertyDescriptor(proto, key)]);
    const counter = { reads: 0 };
    try {
      for (const [key] of saved) if (key !== "constructor") throwingGetter(proto, key, counter);
      const instant = new Date(11).toTemporalInstant();
      expect(counter.reads).toBe(0);
      expect(Object.getPrototypeOf(instant)).toBe(proto);
      expect(ORIGINAL.Instant.compare(instant, ORIGINAL.from(11))).toBe(0);
    } finally {
      for (const [key, d] of saved) Object.defineProperty(proto, key, d);
    }
  });

  // last: freezing cannot be undone
  test("Temporal, Temporal.Instant and its prototype frozen", () => {
    Object.freeze(Temporal.Instant.prototype);
    Object.freeze(Temporal.Instant);
    Object.freeze(Temporal);
    isInstantOf(new Date(9).toTemporalInstant(), 9);
  });
});
