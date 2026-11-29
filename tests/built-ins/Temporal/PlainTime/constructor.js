/*---
description: Temporal.PlainTime constructor
features: [Temporal, Proxy, Reflect]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.PlainTime constructor", () => {
  test("constructor with defaults", () => {
    const t = new Temporal.PlainTime();
    expect(t.hour).toBe(0);
    expect(t.minute).toBe(0);
    expect(t.second).toBe(0);
    expect(t.millisecond).toBe(0);
    expect(t.microsecond).toBe(0);
    expect(t.nanosecond).toBe(0);
  });

  test("constructor with values", () => {
    const t = new Temporal.PlainTime(13, 45, 30, 500, 200, 100);
    expect(t.hour).toBe(13);
    expect(t.minute).toBe(45);
    expect(t.second).toBe(30);
    expect(t.millisecond).toBe(500);
    expect(t.microsecond).toBe(200);
    expect(t.nanosecond).toBe(100);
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

describe.runIf(isTemporal)("Temporal.PlainTime constructor and new.target", () => {
  test("rejects an invalid time before it reads new.target.prototype", () => {
    const log = [];
    expect(() => Reflect.construct(Temporal.PlainTime, [25], recordingNewTarget(log))).toThrow(RangeError);
    expect(log).toEqual([]);
  });

  test("reads new.target.prototype once for valid arguments", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Temporal.PlainTime, [12], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(Temporal.PlainTime.prototype.toString.call(value)).toBe(new Temporal.PlainTime(...[12]).toString());
  });

  test("takes Temporal.PlainTime.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Temporal.PlainTime, [12], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Temporal.PlainTime.prototype);
  });

  test("keeps its prototype chain and requires new", () => {
    expect(Object.getPrototypeOf(Temporal.PlainTime)).toBe(Function.prototype);
    expect(Object.getPrototypeOf(Temporal.PlainTime.prototype)).toBe(Object.prototype);
    expect(() => Temporal.PlainTime(...[12])).toThrow(TypeError);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Temporal.PlainTime {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[12]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(sub.toString()).toBe(new Temporal.PlainTime(...[12]).toString());
  });

  test("a value carries the Temporal.PlainTime brand only", () => {
    const value = new Temporal.PlainTime(...[12]);
    expect(() => Temporal.Duration.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.Instant.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDate.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDateTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainMonthDay.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainYearMonth.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.ZonedDateTime.prototype.toString.call(value)).toThrow(TypeError);
  });
});
