/*---
description: Date.prototype.toTemporalInstant makes its instant with CreateTemporalInstant, which reads nothing a script can change
features: [Date, Temporal]
---*/

// Temporal proposal, Date.prototype.toTemporalInstant: RequireInternalSlot
// (dateObject, [[DateValue]]), NumberToBigInt(t) × 10^6, then
// CreateTemporalInstant, which takes %Temporal.Instant.prototype% as it is.
// No property of the global object, Temporal or Temporal.Instant is read.
const isInstantOf = (instant, ms) => {
  const proto = ORIGINAL.Instant.prototype;
  expect(Object.getPrototypeOf(instant)).toBe(proto);
  expect(ORIGINAL.toString.call(instant)).toBe(new Date(ms).toISOString().replace(".000Z", "Z"));
  expect(ORIGINAL.epochMilliseconds.call(instant)).toBe(ms);
};
const ORIGINAL = {
  Temporal,
  Instant: Temporal.Instant,
  from: Temporal.Instant.fromEpochMilliseconds,
  toString: Temporal.Instant.prototype.toString,
  epochMilliseconds: Object.getOwnPropertyDescriptor(Temporal.Instant.prototype, "epochMilliseconds").get,
};
const restore = () => {
  Object.defineProperty(globalThis, "Temporal", { value: ORIGINAL.Temporal, writable: true, enumerable: false, configurable: true });
};

describe("the instant", () => {
  test("of the epoch, of a date before it and of the ends of a Date's range", () => {
    isInstantOf(new Date(0).toTemporalInstant(), 0);
    isInstantOf(new Date(-1).toTemporalInstant(), -1);
    const max = new Date(8.64e15).toTemporalInstant();
    expect(max.epochNanoseconds).toBe(8640000000000000000000n);
    expect(new Date(-8.64e15).toTemporalInstant().epochNanoseconds).toBe(-8640000000000000000000n);
  });

  test("an invalid date is a RangeError, and a receiver without [[DateValue]] a TypeError", () => {
    expect(() => new Date(NaN).toTemporalInstant()).toThrow(RangeError);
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
      Temporal.Instant.fromEpochMilliseconds = ORIGINAL.from;
    }
  });

  test("Temporal.Instant.fromEpochMilliseconds deleted, or made an accessor", () => {
    delete Temporal.Instant.fromEpochMilliseconds;
    try {
      isInstantOf(new Date(5).toTemporalInstant(), 5);
      let reads = 0;
      Object.defineProperty(Temporal.Instant, "fromEpochMilliseconds", { get() { reads++; throw new Error("read"); }, configurable: true });
      isInstantOf(new Date(5).toTemporalInstant(), 5);
      expect(reads).toBe(0);
    } finally {
      Object.defineProperty(Temporal.Instant, "fromEpochMilliseconds", { value: ORIGINAL.from, writable: true, enumerable: false, configurable: true });
    }
  });

  test("Temporal.Instant replaced, deleted or made an accessor", () => {
    let reads = 0;
    try {
      Temporal.Instant = class {};
      isInstantOf(new Date(7).toTemporalInstant(), 7);
      delete Temporal.Instant;
      isInstantOf(new Date(7).toTemporalInstant(), 7);
      Object.defineProperty(Temporal, "Instant", { get() { reads++; throw new Error("read"); }, configurable: true });
      expect(Object.getPrototypeOf(new Date(7).toTemporalInstant())).toBe(ORIGINAL.Instant.prototype);
      expect(reads).toBe(0);
    } finally {
      Object.defineProperty(Temporal, "Instant", { value: ORIGINAL.Instant, writable: true, enumerable: false, configurable: true });
    }
  });

  test("the Temporal global replaced, set to undefined, deleted or made an accessor", () => {
    let reads = 0;
    try {
      globalThis.Temporal = { Instant: { fromEpochMilliseconds: () => 1 } };
      expect(Object.getPrototypeOf(new Date(0).toTemporalInstant())).toBe(ORIGINAL.Instant.prototype);
      globalThis.Temporal = undefined;
      expect(Object.getPrototypeOf(new Date(0).toTemporalInstant())).toBe(ORIGINAL.Instant.prototype);
      delete globalThis.Temporal;
      expect(Object.getPrototypeOf(new Date(0).toTemporalInstant())).toBe(ORIGINAL.Instant.prototype);
      expect("Temporal" in globalThis).toBe(false);
      Object.defineProperty(globalThis, "Temporal", { get() { reads++; throw new Error("read"); }, configurable: true });
      const instant = new Date(0).toTemporalInstant();
      expect(reads).toBe(0);
      expect(Object.getPrototypeOf(instant)).toBe(ORIGINAL.Instant.prototype);
    } finally {
      restore();
    }
  });

  test("Temporal.Instant.prototype's members replaced with accessors are not read", () => {
    const proto = ORIGINAL.Instant.prototype;
    const saved = Reflect.ownKeys(proto).map((key) => [key, Object.getOwnPropertyDescriptor(proto, key)]);
    let reads = 0;
    try {
      for (const [key] of saved) {
        if (key !== "constructor") Object.defineProperty(proto, key, { get() { reads++; throw new Error("read"); }, configurable: true });
      }
      const instant = new Date(11).toTemporalInstant();
      expect(reads).toBe(0);
      expect(Object.getPrototypeOf(instant)).toBe(proto);
      expect(ORIGINAL.Instant.compare(instant, ORIGINAL.from(11))).toBe(0);
    } finally {
      for (const [key, d] of saved) Object.defineProperty(proto, key, d);
    }
  });

  test("Temporal, Temporal.Instant and its prototype frozen", () => {
    Object.freeze(Temporal.Instant.prototype);
    Object.freeze(Temporal.Instant);
    Object.freeze(Temporal);
    isInstantOf(new Date(9).toTemporalInstant(), 9);
  });
});
