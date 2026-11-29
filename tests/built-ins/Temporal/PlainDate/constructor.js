/*---
description: Temporal.PlainDate constructor
features: [Temporal, Proxy, Reflect]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.PlainDate constructor", () => {
  test("constructor", () => {
    const d = new Temporal.PlainDate(2024, 3, 15);
    expect(d.year).toBe(2024);
    expect(d.month).toBe(3);
    expect(d.day).toBe(15);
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

describe.runIf(isTemporal)("Temporal.PlainDate constructor and new.target", () => {
  test("rejects an invalid date before it reads new.target.prototype", () => {
    const log = [];
    expect(() => Reflect.construct(Temporal.PlainDate, [2020, 13, 1], recordingNewTarget(log))).toThrow(RangeError);
    expect(log).toEqual([]);
  });

  test("reads new.target.prototype once for valid arguments", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Temporal.PlainDate, [2020, 1, 1], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(Temporal.PlainDate.prototype.toString.call(value)).toBe(new Temporal.PlainDate(...[2020, 1, 1]).toString());
  });

  test("takes Temporal.PlainDate.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Temporal.PlainDate, [2020, 1, 1], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Temporal.PlainDate.prototype);
  });

  test("keeps its prototype chain and requires new", () => {
    expect(Object.getPrototypeOf(Temporal.PlainDate)).toBe(Function.prototype);
    expect(Object.getPrototypeOf(Temporal.PlainDate.prototype)).toBe(Object.prototype);
    expect(() => Temporal.PlainDate(...[2020, 1, 1])).toThrow(TypeError);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Temporal.PlainDate {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[2020, 1, 1]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(sub.toString()).toBe(new Temporal.PlainDate(...[2020, 1, 1]).toString());
  });

  test("a value carries the Temporal.PlainDate brand only", () => {
    const value = new Temporal.PlainDate(...[2020, 1, 1]);
    expect(() => Temporal.Duration.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.Instant.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDateTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainMonthDay.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainYearMonth.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.ZonedDateTime.prototype.toString.call(value)).toThrow(TypeError);
  });
});
