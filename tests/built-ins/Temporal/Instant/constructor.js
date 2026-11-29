/*---
description: Temporal.Instant constructor
features: [Temporal, Proxy, Reflect]
---*/

const isTemporal = typeof Temporal !== "undefined";

// a new.target that records each property read of it
const recordingNewTarget = (log) =>
  new Proxy(class {}, {
    get(target, key, receiver) {
      log.push(String(key));
      return Reflect.get(target, key, receiver);
    },
  });

describe.runIf(isTemporal)("Temporal.Instant constructor and new.target", () => {
  test("rejects an out-of-range epoch before it reads new.target.prototype", () => {
    const log = [];
    expect(() => Reflect.construct(Temporal.Instant, [10n ** 30n], recordingNewTarget(log))).toThrow(RangeError);
    expect(log).toEqual([]);
  });

  test("reads new.target.prototype once for valid arguments", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Temporal.Instant, [0n], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(Temporal.Instant.prototype.toString.call(value)).toBe(new Temporal.Instant(...[0n]).toString());
  });

  test("takes Temporal.Instant.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Temporal.Instant, [0n], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Temporal.Instant.prototype);
  });

  test("keeps its prototype chain and requires new", () => {
    expect(Object.getPrototypeOf(Temporal.Instant)).toBe(Function.prototype);
    expect(Object.getPrototypeOf(Temporal.Instant.prototype)).toBe(Object.prototype);
    expect(() => Temporal.Instant(...[0n])).toThrow(TypeError);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Temporal.Instant {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[0n]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(sub.toString()).toBe(new Temporal.Instant(...[0n]).toString());
  });

  test("a value carries the Temporal.Instant brand only", () => {
    const value = new Temporal.Instant(...[0n]);
    expect(() => Temporal.Duration.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDate.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDateTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainMonthDay.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainYearMonth.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.ZonedDateTime.prototype.toString.call(value)).toThrow(TypeError);
  });
});
