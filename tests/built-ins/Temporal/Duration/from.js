/*---
description: Temporal.Duration.from
features: [Temporal]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.Duration.from", () => {
  test("from() with string", () => {
    const d = Temporal.Duration.from("P1Y2M3DT4H5M6S");
    expect(d.years).toBe(1);
    expect(d.months).toBe(2);
    expect(d.days).toBe(3);
    expect(d.hours).toBe(4);
    expect(d.minutes).toBe(5);
    expect(d.seconds).toBe(6);
  });

  test("from() with object", () => {
    const d = Temporal.Duration.from({ hours: 5, minutes: 30 });
    expect(d.hours).toBe(5);
    expect(d.minutes).toBe(30);
    expect(d.days).toBe(0);
  });

  test("from() refuses a text that ends in a number without a unit", () => {
    for (const text of ["P5", "-P5", "PT5", "PT5.5", "P1Y5", "P1D5", "PT1H5", "P1DT5"]) {
      expect(() => Temporal.Duration.from(text)).toThrow(RangeError);
    }
    expect(() => Temporal.Duration.from("P5")).toThrow("invalid duration: P5");
  });

  test("a duration text without a unit is refused wherever one is taken", () => {
    const date = Temporal.PlainDate.from("2020-01-01");
    expect(() => date.add("P5")).toThrow(RangeError);
    expect(() => date.subtract("P5")).toThrow(RangeError);
    expect(() => Temporal.Duration.compare("PT5", "PT5H")).toThrow(RangeError);
    expect(() => Temporal.Duration.from("PT1H").add("PT5")).toThrow(RangeError);
  });

  test("from() takes a unit in either case, and only an ASCII letter", () => {
    expect(Temporal.Duration.from("p1y2m3w4dt5h6m7.5s").toString()).toBe("P1Y2M3W4DT5H6M7.5S");
    expect(() => Temporal.Duration.from("PT1\u017F")).toThrow(RangeError);
    expect(() => Temporal.Duration.from("P1y\u0308")).toThrow(RangeError);
    expect(() => Temporal.Duration.from("P1\u0179")).toThrow(RangeError);
  });

  test("from() preserves BigInt-backed duration components", () => {
    const i1 = Temporal.Instant.fromEpochMilliseconds(-8640000000000000);
    const i2 = Temporal.Instant.fromEpochMilliseconds(8640000000000000);
    const d = i1.until(i2, { largestUnit: "microseconds" });
    expect(Temporal.Duration.from(d).toString()).toBe("PT17280000000000S");
  });
});

describe.runIf(typeof Temporal !== "undefined")("Temporal.Duration.from components beyond Int64", () => {
  test("nanoseconds near the 2^53-second cap are preserved exactly", () => {
    const d = Temporal.Duration.from({ nanoseconds: 9.007199254740991e24 });
    expect(d.nanoseconds).toBe(9.007199254740991e24);
  });

  test("nanoseconds past the 2^53-second cap throw RangeError", () => {
    expect(() => Temporal.Duration.from({ nanoseconds: 1e30 })).toThrow(RangeError);
  });

  test("non-integral fields throw RangeError", () => {
    expect(() => Temporal.Duration.from({ seconds: 1.5 })).toThrow(RangeError);
  });
});
