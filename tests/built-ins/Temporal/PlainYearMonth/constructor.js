/*---
description: Temporal.PlainYearMonth constructor
features: [Temporal, Proxy, Reflect]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.PlainYearMonth constructor", () => {
  test("constructor", () => {
    const ym = new Temporal.PlainYearMonth(2024, 3);
    expect(ym.year).toBe(2024);
    expect(ym.month).toBe(3);
  });

  test("calendarId is iso8601", () => {
    const ym = new Temporal.PlainYearMonth(2024, 1);
    expect(ym.calendarId).toBe("iso8601");
  });

  test("monthCode", () => {
    expect(new Temporal.PlainYearMonth(2024, 1).monthCode).toBe("M01");
    expect(new Temporal.PlainYearMonth(2024, 12).monthCode).toBe("M12");
  });

  test("daysInMonth", () => {
    expect(new Temporal.PlainYearMonth(2024, 2).daysInMonth).toBe(29);
    expect(new Temporal.PlainYearMonth(2023, 2).daysInMonth).toBe(28);
    expect(new Temporal.PlainYearMonth(2024, 1).daysInMonth).toBe(31);
  });

  test("daysInYear", () => {
    expect(new Temporal.PlainYearMonth(2024, 1).daysInYear).toBe(366);
    expect(new Temporal.PlainYearMonth(2023, 1).daysInYear).toBe(365);
  });

  test("monthsInYear", () => {
    expect(new Temporal.PlainYearMonth(2024, 1).monthsInYear).toBe(12);
  });

  test("inLeapYear", () => {
    expect(new Temporal.PlainYearMonth(2024, 1).inLeapYear).toBe(true);
    expect(new Temporal.PlainYearMonth(2023, 1).inLeapYear).toBe(false);
  });

  test("invalid month throws", () => {
    expect(() => new Temporal.PlainYearMonth(2024, 0)).toThrow(RangeError);
    expect(() => new Temporal.PlainYearMonth(2024, 13)).toThrow(RangeError);
  });
});

describe.runIf(isTemporal)("Temporal.PlainYearMonth constructor calendar argument position", () => {
  test("third argument is the calendar, not the reference day", () => {
    expect(new Temporal.PlainYearMonth(2000, 5, "iso8601").toString()).toBe("2000-05");
  });

  test("fourth argument is the reference ISO day", () => {
    expect(new Temporal.PlainYearMonth(2000, 5, "iso8601", 7).toString()).toBe("2000-05");
  });
});

// a new.target that records each property read of it
const recordingNewTarget = (log) =>
  new Proxy(class {}, {
    get(target, key, receiver) {
      log.push(String(key));
      return Reflect.get(target, key, receiver);
    },
  });

describe.runIf(isTemporal)("Temporal.PlainYearMonth constructor and new.target", () => {
  test("rejects an invalid year-month before it reads new.target.prototype", () => {
    const log = [];
    expect(() => Reflect.construct(Temporal.PlainYearMonth, [2020, 13], recordingNewTarget(log))).toThrow(RangeError);
    expect(log).toEqual([]);
  });

  test("reads new.target.prototype once for valid arguments", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Temporal.PlainYearMonth, [2020, 12], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(Temporal.PlainYearMonth.prototype.toString.call(value)).toBe(new Temporal.PlainYearMonth(...[2020, 12]).toString());
  });

  test("takes Temporal.PlainYearMonth.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Temporal.PlainYearMonth, [2020, 12], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Temporal.PlainYearMonth.prototype);
  });

  test("keeps its prototype chain and requires new", () => {
    expect(Object.getPrototypeOf(Temporal.PlainYearMonth)).toBe(Function.prototype);
    expect(Object.getPrototypeOf(Temporal.PlainYearMonth.prototype)).toBe(Object.prototype);
    expect(() => Temporal.PlainYearMonth(...[2020, 12])).toThrow(TypeError);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Temporal.PlainYearMonth {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[2020, 12]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(sub.toString()).toBe(new Temporal.PlainYearMonth(...[2020, 12]).toString());
  });

  test("a value carries the Temporal.PlainYearMonth brand only", () => {
    const value = new Temporal.PlainYearMonth(...[2020, 12]);
    expect(() => Temporal.Duration.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.Instant.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDate.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDateTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainMonthDay.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.ZonedDateTime.prototype.toString.call(value)).toThrow(TypeError);
  });
});
