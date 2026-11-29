/*---
description: Intl.RelativeTimeFormat constructor
features: [Intl, Proxy, Reflect]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl && typeof Intl.RelativeTimeFormat !== "undefined")("Intl.RelativeTimeFormat constructor", () => {
  test("creates an instance with a locale argument", () => {
    const rtf = new Intl.RelativeTimeFormat("en");
    expect(rtf).toBeInstanceOf(Intl.RelativeTimeFormat);
  });

  test("creates an instance with no arguments", () => {
    const rtf = new Intl.RelativeTimeFormat();
    expect(rtf).toBeInstanceOf(Intl.RelativeTimeFormat);
  });

  test("format property is a function", () => {
    const rtf = new Intl.RelativeTimeFormat("en");
    expect(typeof rtf.format).toBe("function");
  });

  test("format returns a string for a relative day value", () => {
    const rtf = new Intl.RelativeTimeFormat("en", { numeric: "always" });
    const result = rtf.format(-1, "day");
    expect(typeof result).toBe("string");
    expect(result.length > 0).toBe(true);
  });

  test("resolvedOptions returns an object with locale and numeric", () => {
    const rtf = new Intl.RelativeTimeFormat("en");
    const options = rtf.resolvedOptions();
    expect(typeof options.locale).toBe("string");
    expect(typeof options.numeric).toBe("string");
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

describe.runIf(isIntl)("Intl.RelativeTimeFormat constructor and new.target", () => {
  test("reads new.target.prototype once", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Intl.RelativeTimeFormat, [], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(typeof Intl.RelativeTimeFormat.prototype.resolvedOptions.call(value).locale).toBe("string");
  });

  test("rejects a revoked proxy behind a bound new.target before it reads its options", () => {
    const log = [];
    const revocable = Proxy.revocable(class {}, {});
    const newTarget = revocable.proxy.bind();
    revocable.revoke();
    expect(() => Reflect.construct(Intl.RelativeTimeFormat, ["en", new Proxy({}, { get(target, key) { log.push(String(key)); return undefined; } })], newTarget)).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("takes Intl.RelativeTimeFormat.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Intl.RelativeTimeFormat, [], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Intl.RelativeTimeFormat.prototype);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Intl.RelativeTimeFormat {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(Object.prototype.toString.call(sub)).toBe("[object Intl.RelativeTimeFormat]");
  });
});
