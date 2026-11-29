/*---
description: Temporal.Duration constructor
features: [Temporal, Proxy, Reflect]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.Duration constructor", () => {
  test("constructor with all zeros", () => {
    const d = new Temporal.Duration();
    expect(d.years).toBe(0);
    expect(d.months).toBe(0);
    expect(d.weeks).toBe(0);
    expect(d.days).toBe(0);
    expect(d.hours).toBe(0);
    expect(d.minutes).toBe(0);
    expect(d.seconds).toBe(0);
    expect(d.milliseconds).toBe(0);
    expect(d.microseconds).toBe(0);
    expect(d.nanoseconds).toBe(0);
  });

  test("constructor with components", () => {
    const d = new Temporal.Duration(1, 2, 3, 4, 5, 6, 7, 8, 9, 10);
    expect(d.years).toBe(1);
    expect(d.months).toBe(2);
    expect(d.weeks).toBe(3);
    expect(d.days).toBe(4);
    expect(d.hours).toBe(5);
    expect(d.minutes).toBe(6);
    expect(d.seconds).toBe(7);
    expect(d.milliseconds).toBe(8);
    expect(d.microseconds).toBe(9);
    expect(d.nanoseconds).toBe(10);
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

describe.runIf(isTemporal)("Temporal.Duration constructor and new.target", () => {
  test("rejects a mixed-sign duration before it reads new.target.prototype", () => {
    const log = [];
    expect(() => Reflect.construct(Temporal.Duration, [1, -1], recordingNewTarget(log))).toThrow(RangeError);
    expect(log).toEqual([]);
  });

  test("reads new.target.prototype once for valid arguments", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Temporal.Duration, [1, 2], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(Temporal.Duration.prototype.toString.call(value)).toBe(new Temporal.Duration(...[1, 2]).toString());
  });

  test("takes Temporal.Duration.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Temporal.Duration, [1, 2], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Temporal.Duration.prototype);
  });

  test("keeps its prototype chain and requires new", () => {
    expect(Object.getPrototypeOf(Temporal.Duration)).toBe(Function.prototype);
    expect(Object.getPrototypeOf(Temporal.Duration.prototype)).toBe(Object.prototype);
    expect(() => Temporal.Duration(...[1, 2])).toThrow(TypeError);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Temporal.Duration {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[1, 2]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(sub.toString()).toBe(new Temporal.Duration(...[1, 2]).toString());
  });

  test("a value carries the Temporal.Duration brand only", () => {
    const value = new Temporal.Duration(...[1, 2]);
    expect(() => Temporal.Instant.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDate.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDateTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainMonthDay.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainYearMonth.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.ZonedDateTime.prototype.toString.call(value)).toThrow(TypeError);
  });
});
