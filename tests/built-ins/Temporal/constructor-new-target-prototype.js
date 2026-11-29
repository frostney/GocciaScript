/*---
description: Temporal constructors check their arguments before they read new.target.prototype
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

// each constructor with arguments it rejects (and the error) and arguments it accepts
const cases = isTemporal
  ? [
      ["Duration", [1, -1], RangeError, [1, 2]],
      ["Instant", [10n ** 30n], RangeError, [0n]],
      ["PlainDate", [2020, 13, 1], RangeError, [2020, 1, 1]],
      ["PlainDateTime", [2020, 1, 1, 25], RangeError, [2020, 1, 1, 12]],
      ["PlainMonthDay", [2, 30], RangeError, [2, 29]],
      ["PlainTime", [25], RangeError, [12]],
      ["PlainYearMonth", [2020, 13], RangeError, [2020, 12]],
      ["ZonedDateTime", [0n, 1], TypeError, [0n, "UTC"]],
    ]
  : [];

describe.runIf(isTemporal)("Temporal constructors and new.target.prototype", () => {
  test.each(cases)("%s rejects its arguments before it reads new.target.prototype", (name, bad, error) => {
    const log = [];
    expect(() => Reflect.construct(Temporal[name], bad, recordingNewTarget(log))).toThrow(error);
    expect(log).toEqual([]);
  });

  test.each(cases)("%s reads new.target.prototype once for valid arguments", (name, bad, error, good) => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Temporal[name], good, newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(Temporal[name].prototype.toString.call(value)).toBe(new Temporal[name](...good).toString());
  });

  test.each(cases)("%s takes its own prototype when new.target.prototype is not an object", (name, bad, error, good) => {
    const value = Reflect.construct(Temporal[name], good, (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Temporal[name].prototype);
  });

  test.each(cases)("%s keeps its class shape and subclasses", (name, bad, error, good) => {
    const C = Temporal[name];
    expect(Object.getPrototypeOf(C)).toBe(Function.prototype);
    expect(Object.getPrototypeOf(C.prototype)).toBe(Object.prototype);
    expect(() => C(...good)).toThrow(TypeError);
    class Sub extends C {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...good);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(sub.toString()).toBe(new C(...good).toString());
  });

  test("each Temporal class keeps its own brand", () => {
    const values = cases.map(([name, bad, error, good]) => new Temporal[name](...good));
    cases.forEach(([name], i) => {
      values.forEach((value, j) => {
        if (i === j) expect(() => Temporal[name].prototype.toString.call(value)).not.toThrow();
        else expect(() => Temporal[name].prototype.toString.call(value)).toThrow(TypeError);
      });
    });
  });
});
