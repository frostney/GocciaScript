/*---
description: Intl.ListFormat constructor
features: [Intl, Proxy, Reflect]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl && typeof Intl.ListFormat !== "undefined")("Intl.ListFormat constructor", () => {
  test("creates an instance with a locale argument", () => {
    const lf = new Intl.ListFormat("en");
    expect(lf).toBeInstanceOf(Intl.ListFormat);
  });

  test("creates an instance with no arguments", () => {
    const lf = new Intl.ListFormat();
    expect(lf).toBeInstanceOf(Intl.ListFormat);
  });

  test("format property is a function", () => {
    const lf = new Intl.ListFormat("en");
    expect(typeof lf.format).toBe("function");
  });

  test("resolvedOptions returns an object with locale and type", () => {
    const lf = new Intl.ListFormat("en");
    const options = lf.resolvedOptions();
    expect(typeof options.locale).toBe("string");
    expect(typeof options.type).toBe("string");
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

describe.runIf(isIntl)("Intl.ListFormat constructor and new.target", () => {
  test("reads new.target.prototype once", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Intl.ListFormat, [], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(typeof Intl.ListFormat.prototype.resolvedOptions.call(value).locale).toBe("string");
  });

  test("rejects a revoked proxy behind a bound new.target before it reads its options", () => {
    const log = [];
    const revocable = Proxy.revocable(class {}, {});
    const newTarget = revocable.proxy.bind();
    revocable.revoke();
    expect(() => Reflect.construct(Intl.ListFormat, ["en", new Proxy({}, { get(target, key) { log.push(String(key)); return undefined; } })], newTarget)).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("takes Intl.ListFormat.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Intl.ListFormat, [], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Intl.ListFormat.prototype);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Intl.ListFormat {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(Object.prototype.toString.call(sub)).toBe("[object Intl.ListFormat]");
  });
});
