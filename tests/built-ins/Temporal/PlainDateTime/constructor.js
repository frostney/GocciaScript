/*---
description: Temporal.PlainDateTime constructor
features: [Temporal, Proxy, Reflect]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.PlainDateTime constructor", () => {
  test("constructor", () => {
    const dt = new Temporal.PlainDateTime(2024, 3, 15, 10, 30, 45);
    expect(dt.year).toBe(2024);
    expect(dt.month).toBe(3);
    expect(dt.day).toBe(15);
    expect(dt.hour).toBe(10);
    expect(dt.minute).toBe(30);
    expect(dt.second).toBe(45);
  });

  test("constructor with defaults", () => {
    const dt = new Temporal.PlainDateTime(2024, 1, 1);
    expect(dt.hour).toBe(0);
    expect(dt.minute).toBe(0);
    expect(dt.second).toBe(0);
    expect(dt.millisecond).toBe(0);
  });

  test("calendarId", () => {
    const dt = new Temporal.PlainDateTime(2024, 1, 1);
    expect(dt.calendarId).toBe("iso8601");
  });

  test("date getters", () => {
    const dt = new Temporal.PlainDateTime(2024, 3, 15, 10, 30);
    expect(dt.dayOfWeek).toBe(5);
    expect(dt.daysInMonth).toBe(31);
    expect(dt.daysInYear).toBe(366);
    expect(dt.inLeapYear).toBe(true);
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

describe.runIf(isTemporal)("Temporal.PlainDateTime constructor and new.target", () => {
  test("rejects an invalid time before it reads new.target.prototype", () => {
    const log = [];
    expect(() => Reflect.construct(Temporal.PlainDateTime, [2020, 1, 1, 25], recordingNewTarget(log))).toThrow(RangeError);
    expect(log).toEqual([]);
  });

  test("reads new.target.prototype once for valid arguments", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Temporal.PlainDateTime, [2020, 1, 1, 12], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(Temporal.PlainDateTime.prototype.toString.call(value)).toBe(new Temporal.PlainDateTime(...[2020, 1, 1, 12]).toString());
  });

  test("takes Temporal.PlainDateTime.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Temporal.PlainDateTime, [2020, 1, 1, 12], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Temporal.PlainDateTime.prototype);
  });

  test("keeps its prototype chain and requires new", () => {
    expect(Object.getPrototypeOf(Temporal.PlainDateTime)).toBe(Function.prototype);
    expect(Object.getPrototypeOf(Temporal.PlainDateTime.prototype)).toBe(Object.prototype);
    expect(() => Temporal.PlainDateTime(...[2020, 1, 1, 12])).toThrow(TypeError);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Temporal.PlainDateTime {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[2020, 1, 1, 12]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(sub.toString()).toBe(new Temporal.PlainDateTime(...[2020, 1, 1, 12]).toString());
  });

  test("a value carries the Temporal.PlainDateTime brand only", () => {
    const value = new Temporal.PlainDateTime(...[2020, 1, 1, 12]);
    expect(() => Temporal.Duration.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.Instant.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDate.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainMonthDay.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainYearMonth.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.ZonedDateTime.prototype.toString.call(value)).toThrow(TypeError);
  });
});
