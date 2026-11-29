/*---
description: Intl.NumberFormat constructor
features: [Intl, Proxy, Reflect]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl)("Intl.NumberFormat constructor", () => {
  test("creates an instance with no arguments", () => {
    const nf = new Intl.NumberFormat();
    expect(nf).toBeInstanceOf(Intl.NumberFormat);
  });

  test("creates an instance with a locale argument", () => {
    const nf = new Intl.NumberFormat("en-US");
    expect(nf).toBeInstanceOf(Intl.NumberFormat);
  });

  test("format property is a function", () => {
    const nf = new Intl.NumberFormat("en-US");
    expect(typeof nf.format).toBe("function");
  });

  test("resolvedOptions returns an object with locale", () => {
    const nf = new Intl.NumberFormat("en-US");
    const options = nf.resolvedOptions();
    expect(typeof options.locale).toBe("string");
  });
});

describe.runIf(isIntl)("Intl.NumberFormat non-finite digit options", () => {
  test("maximumFractionDigits Infinity throws RangeError", () => {
    expect(() => new Intl.NumberFormat("en", { maximumFractionDigits: Infinity })).toThrow(RangeError);
  });

  test("maximumFractionDigits NaN throws RangeError", () => {
    expect(() => new Intl.NumberFormat("en", { maximumFractionDigits: NaN })).toThrow(RangeError);
  });

  test("minimumIntegerDigits -Infinity throws RangeError", () => {
    expect(() => new Intl.NumberFormat("en", { minimumIntegerDigits: -Infinity })).toThrow(RangeError);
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

describe.runIf(isIntl)("Intl.NumberFormat constructor and new.target", () => {
  test("reads new.target.prototype once", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Intl.NumberFormat, [], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(typeof Intl.NumberFormat.prototype.resolvedOptions.call(value).locale).toBe("string");
  });

  test("called without new, creates an object of Intl.NumberFormat.prototype", () => {
    expect(Object.getPrototypeOf(Intl.NumberFormat(...[]))).toBe(Intl.NumberFormat.prototype);
  });

  test("rejects a revoked proxy behind a bound new.target before it reads its options", () => {
    const log = [];
    const revocable = Proxy.revocable(class {}, {});
    const newTarget = revocable.proxy.bind();
    revocable.revoke();
    expect(() => Reflect.construct(Intl.NumberFormat, ["en", new Proxy({}, { get(target, key) { log.push(String(key)); return undefined; } })], newTarget)).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("takes Intl.NumberFormat.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Intl.NumberFormat, [], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Intl.NumberFormat.prototype);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Intl.NumberFormat {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(Object.prototype.toString.call(sub)).toBe("[object Intl.NumberFormat]");
  });
});
