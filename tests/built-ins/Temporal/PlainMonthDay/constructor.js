/*---
description: Temporal.PlainMonthDay constructor
features: [Temporal, Proxy, Reflect]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.PlainMonthDay constructor", () => {
  test("constructor", () => {
    const md = new Temporal.PlainMonthDay(12, 25);
    expect(md.monthCode).toBe("M12");
    expect(md.day).toBe(25);
  });

  test("calendarId is iso8601", () => {
    const md = new Temporal.PlainMonthDay(1, 1);
    expect(md.calendarId).toBe("iso8601");
  });

  test("Feb 29 is valid", () => {
    const md = new Temporal.PlainMonthDay(2, 29);
    expect(md.day).toBe(29);
    expect(md.monthCode).toBe("M02");
  });

  test("invalid day throws", () => {
    expect(() => new Temporal.PlainMonthDay(2, 30)).toThrow(RangeError);
    expect(() => new Temporal.PlainMonthDay(0, 1)).toThrow(RangeError);
    expect(() => new Temporal.PlainMonthDay(13, 1)).toThrow(RangeError);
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

describe.runIf(isTemporal)("Temporal.PlainMonthDay constructor and new.target", () => {
  test("rejects an invalid month-day before it reads new.target.prototype", () => {
    const log = [];
    expect(() => Reflect.construct(Temporal.PlainMonthDay, [2, 30], recordingNewTarget(log))).toThrow(RangeError);
    expect(log).toEqual([]);
  });

  test("reads new.target.prototype once for valid arguments", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Temporal.PlainMonthDay, [2, 29], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(Temporal.PlainMonthDay.prototype.toString.call(value)).toBe(new Temporal.PlainMonthDay(...[2, 29]).toString());
  });

  test("takes Temporal.PlainMonthDay.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Temporal.PlainMonthDay, [2, 29], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Temporal.PlainMonthDay.prototype);
  });

  test("keeps its prototype chain and requires new", () => {
    expect(Object.getPrototypeOf(Temporal.PlainMonthDay)).toBe(Function.prototype);
    expect(Object.getPrototypeOf(Temporal.PlainMonthDay.prototype)).toBe(Object.prototype);
    expect(() => Temporal.PlainMonthDay(...[2, 29])).toThrow(TypeError);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Temporal.PlainMonthDay {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[2, 29]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(sub.toString()).toBe(new Temporal.PlainMonthDay(...[2, 29]).toString());
  });

  test("a value carries the Temporal.PlainMonthDay brand only", () => {
    const value = new Temporal.PlainMonthDay(...[2, 29]);
    expect(() => Temporal.Duration.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.Instant.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDate.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDateTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainYearMonth.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.ZonedDateTime.prototype.toString.call(value)).toThrow(TypeError);
  });
});
