/*---
description: Intl.DurationFormat constructor
features: [Intl, Proxy, Reflect]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl && typeof Intl.DurationFormat !== "undefined")("Intl.DurationFormat constructor", () => {
  test("creates an instance with a locale argument", () => {
    const df = new Intl.DurationFormat("en");
    expect(df).toBeInstanceOf(Intl.DurationFormat);
  });

  test("creates an instance with no arguments", () => {
    const df = new Intl.DurationFormat();
    expect(df).toBeInstanceOf(Intl.DurationFormat);
  });

  test("format property is a function", () => {
    const df = new Intl.DurationFormat("en");
    expect(typeof df.format).toBe("function");
  });

  test("format returns a string for a duration object", () => {
    const df = new Intl.DurationFormat("en");
    const result = df.format({ hours: 1, minutes: 30 });
    expect(typeof result).toBe("string");
    expect(result.length > 0).toBe(true);
  });

  test("resolvedOptions returns an object with locale", () => {
    const df = new Intl.DurationFormat("en");
    const options = df.resolvedOptions();
    expect(typeof options.locale).toBe("string");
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

describe.runIf(isIntl)("Intl.DurationFormat constructor and new.target", () => {
  test("reads new.target.prototype once", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Intl.DurationFormat, [], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(typeof Intl.DurationFormat.prototype.resolvedOptions.call(value).locale).toBe("string");
  });

  test("rejects a revoked proxy behind a bound new.target before it reads its options", () => {
    const log = [];
    const revocable = Proxy.revocable(class {}, {});
    const newTarget = revocable.proxy.bind();
    revocable.revoke();
    expect(() => Reflect.construct(Intl.DurationFormat, ["en", new Proxy({}, { get(target, key) { log.push(String(key)); return undefined; } })], newTarget)).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("takes Intl.DurationFormat.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Intl.DurationFormat, [], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Intl.DurationFormat.prototype);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Intl.DurationFormat {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(Object.prototype.toString.call(sub)).toBe("[object Intl.DurationFormat]");
  });
});
