/*---
description: Intl.DateTimeFormat constructor
features: [Intl, Proxy, Reflect]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl)("Intl.DateTimeFormat constructor", () => {
  test("creates an instance with no arguments", () => {
    const dtf = new Intl.DateTimeFormat();
    expect(dtf).toBeInstanceOf(Intl.DateTimeFormat);
  });

  test("creates an instance with a locale argument", () => {
    const dtf = new Intl.DateTimeFormat("en-US");
    expect(dtf).toBeInstanceOf(Intl.DateTimeFormat);
  });

  test("format property is a function", () => {
    const dtf = new Intl.DateTimeFormat("en-US");
    expect(typeof dtf.format).toBe("function");
  });

  test("format returns a string for a Date object", () => {
    const dtf = new Intl.DateTimeFormat("en-US");
    const result = dtf.format(new Date(2025, 0, 1));
    expect(typeof result).toBe("string");
    expect(result.length > 0).toBe(true);
  });

  test("resolvedOptions returns an object with locale and timeZone", () => {
    const dtf = new Intl.DateTimeFormat("en-US");
    const options = dtf.resolvedOptions();
    expect(typeof options.locale).toBe("string");
    expect(typeof options.timeZone).toBe("string");
  });
});

describe.runIf(isIntl)("Intl.DateTimeFormat non-finite fractionalSecondDigits", () => {
  test("Infinity throws RangeError", () => {
    expect(() => new Intl.DateTimeFormat("en", { fractionalSecondDigits: Infinity })).toThrow(RangeError);
  });

  test("NaN throws RangeError", () => {
    expect(() => new Intl.DateTimeFormat("en", { fractionalSecondDigits: NaN })).toThrow(RangeError);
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

describe.runIf(isIntl)("Intl.DateTimeFormat constructor and new.target", () => {
  test("reads new.target.prototype once", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Intl.DateTimeFormat, [], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(typeof Intl.DateTimeFormat.prototype.resolvedOptions.call(value).locale).toBe("string");
  });

  test("called without new, creates an object of Intl.DateTimeFormat.prototype", () => {
    expect(Object.getPrototypeOf(Intl.DateTimeFormat(...[]))).toBe(Intl.DateTimeFormat.prototype);
  });

  test("rejects a revoked proxy behind a bound new.target before it reads its options", () => {
    const log = [];
    const revocable = Proxy.revocable(class {}, {});
    const newTarget = revocable.proxy.bind();
    revocable.revoke();
    expect(() => Reflect.construct(Intl.DateTimeFormat, ["en", new Proxy({}, { get(target, key) { log.push(String(key)); return undefined; } })], newTarget)).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("takes Intl.DateTimeFormat.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Intl.DateTimeFormat, [], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Intl.DateTimeFormat.prototype);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Intl.DateTimeFormat {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(Object.prototype.toString.call(sub)).toBe("[object Intl.DateTimeFormat]");
  });

  test("a time zone name with a letter outside ASCII is a RangeError", () => {
    // a file system that ignores case can find Europe/Brussels under the first two
    for (const timeZone of ["europe/brußels", "europe/bruſsels", "asıa/baku", "Europe/İstanbul"]) {
      expect(() => new Intl.DateTimeFormat("en", { timeZone })).toThrow(RangeError);
    }
    expect(new Intl.DateTimeFormat("en", { timeZone: "europe/brussels" }).resolvedOptions().timeZone).toBe("Europe/Brussels");
  });
});
