/*---
description: Intl.PluralRules constructor
features: [Intl, Proxy, Reflect]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl)("Intl.PluralRules constructor", () => {
  test("creates an instance with a locale argument", () => {
    const pr = new Intl.PluralRules("en");
    expect(pr).toBeInstanceOf(Intl.PluralRules);
  });

  test("creates an instance with no arguments", () => {
    const pr = new Intl.PluralRules();
    expect(pr).toBeInstanceOf(Intl.PluralRules);
  });

  test("select property is a function", () => {
    const pr = new Intl.PluralRules("en");
    expect(typeof pr.select).toBe("function");
  });

  test("resolvedOptions returns an object with locale", () => {
    const pr = new Intl.PluralRules("en");
    const options = pr.resolvedOptions();
    expect(typeof options.locale).toBe("string");
  });

  test("options are coerced with ToObject unless undefined", () => {
    expect(() => new Intl.PluralRules("en", null)).toThrow(TypeError);
    expect(new Intl.PluralRules("en", true)).toBeInstanceOf(Intl.PluralRules);
    expect(new Intl.PluralRules("en", undefined)).toBeInstanceOf(Intl.PluralRules);
  });
});

describe.runIf(isIntl)("Intl.PluralRules non-finite digit options", () => {
  test("minimumIntegerDigits Infinity throws RangeError", () => {
    expect(() => new Intl.PluralRules("en", { minimumIntegerDigits: Infinity })).toThrow(RangeError);
  });

  test("maximumSignificantDigits NaN throws RangeError", () => {
    expect(() => new Intl.PluralRules("en", { maximumSignificantDigits: NaN })).toThrow(RangeError);
  });
});

describe.runIf(isIntl)("Intl.PluralRules finite digit range validation", () => {
  test("minimumIntegerDigits above 21 throws RangeError", () => {
    expect(() => new Intl.PluralRules("en", { minimumIntegerDigits: 22 })).toThrow(RangeError);
  });

  test("maximumFractionDigits above 100 throws RangeError", () => {
    expect(() => new Intl.PluralRules("en", { maximumFractionDigits: 101 })).toThrow(RangeError);
  });
});

describe.runIf(isIntl)("Intl.PluralRules digit option edge validation", () => {
  test("negative minimumFractionDigits throws RangeError", () => {
    expect(() => new Intl.PluralRules("en", { minimumFractionDigits: -1 })).toThrow(RangeError);
  });

  test("minimumFractionDigits above maximumFractionDigits throws RangeError", () => {
    expect(() => new Intl.PluralRules("en", { minimumFractionDigits: 5, maximumFractionDigits: 2 })).toThrow(RangeError);
  });

  test("minimumSignificantDigits above maximumSignificantDigits throws RangeError", () => {
    expect(() => new Intl.PluralRules("en", { minimumSignificantDigits: 10, maximumSignificantDigits: 5 })).toThrow(RangeError);
  });

  test("minimumFractionDigits alone raises the maximum to match", () => {
    const rules = new Intl.PluralRules("en", { minimumFractionDigits: 7 });
    expect(typeof rules.select(1)).toBe("string");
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

describe.runIf(isIntl)("Intl.PluralRules constructor and new.target", () => {
  test("reads new.target.prototype once", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Intl.PluralRules, [], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(typeof Intl.PluralRules.prototype.resolvedOptions.call(value).locale).toBe("string");
  });

  test("rejects a revoked proxy behind a bound new.target before it reads its options", () => {
    const log = [];
    const revocable = Proxy.revocable(class {}, {});
    const newTarget = revocable.proxy.bind();
    revocable.revoke();
    expect(() => Reflect.construct(Intl.PluralRules, ["en", new Proxy({}, { get(target, key) { log.push(String(key)); return undefined; } })], newTarget)).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("takes Intl.PluralRules.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Intl.PluralRules, [], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Intl.PluralRules.prototype);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Intl.PluralRules {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(Object.prototype.toString.call(sub)).toBe("[object Intl.PluralRules]");
  });
});
