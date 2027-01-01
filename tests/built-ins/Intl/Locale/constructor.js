/*---
description: Intl.Locale constructor
features: [Intl, Proxy, Reflect]
---*/

const isIntl = typeof Intl !== "undefined";
const hasFullICU = isIntl && new Intl.NumberFormat("en-US").format(NaN) === "NaN";

describe.runIf(isIntl && typeof Intl.Locale !== "undefined")("Intl.Locale constructor", () => {
  test("creates an instance from a locale string", () => {
    const locale = new Intl.Locale("en-US");
    expect(locale).toBeInstanceOf(Intl.Locale);
  });

  test("language property returns the language subtag", () => {
    const locale = new Intl.Locale("en-US");
    expect(locale.language).toBe("en");
  });

  test("the subtags are those of the canonical tag", () => {
    expect(new Intl.Locale("sgn-DE").language).toBe("gsg");
  });

  test("region property returns the region subtag", () => {
    const locale = new Intl.Locale("en-US");
    expect(locale.region).toBe("US");
  });

  test("toString returns the canonical locale string", () => {
    const locale = new Intl.Locale("en-US");
    expect(locale.toString()).toBe("en-US");
  });

  test("parses Unicode extension keywords into properties", () => {
    const locale = new Intl.Locale("en-US-u-nu-latn-ca-gregory-co-phonebk-hc-h24-kf-upper-kn");
    expect(locale.calendar).toBe("gregory");
    expect(locale.numberingSystem).toBe("latn");
    expect(locale.collation).toBe("phonebk");
    expect(locale.hourCycle).toBe("h24");
    expect(locale.caseFirst).toBe("upper");
    expect(locale.numeric).toBe(true);
    expect(locale.baseName).toBe("en-US");
  });

  test("constructor options override Unicode extension keywords", () => {
    const locale = new Intl.Locale("en-u-kf-upper-kn", {
      caseFirst: "lower",
      numeric: false,
    });
    expect(locale.caseFirst).toBe("lower");
    expect(locale.numeric).toBe(false);
    expect(locale.toString()).toBe("en-u-kf-lower-kn-false");
  });

  test("constructor language and region options update the canonical locale", () => {
    const locale = new Intl.Locale("en", { language: "ar", region: "EG" });
    expect(locale.toString()).toBe("ar-EG");
    expect(locale.baseName).toBe("ar-EG");
  });

  test("numeric Unicode extension canonicalizes true to a keyword", () => {
    const locale = new Intl.Locale("en-u-kn-true");
    expect(locale.numeric).toBe(true);
    expect(locale.toString()).toBe("en-u-kn");
  });

  test("preserves empty caseFirst Unicode extension keyword", () => {
    const locale = new Intl.Locale("de-u-kf");
    expect(locale.toString()).toBe("de-u-kf");
    if (hasFullICU) {
      expect(locale.maximize().toString()).toBe("de-Latn-DE-u-kf");
    } else {
      expect(locale.maximize().toString()).toBe("de-u-kf");
    }
  });

  test("baseName strips all extensions and private use subtags", () => {
    const locale = new Intl.Locale("en-US-a-foo-u-ca-gregory-x-bar");
    expect(locale.baseName).toBe("en-US");
    expect(locale.calendar).toBe("gregory");
  });

  test("script property returns the script subtag when present", () => {
    const locale = new Intl.Locale("zh-Hant-TW");
    expect(locale.script).toBe("Hant");
  });

  test("throws TypeError when called without new", () => {
    expect(() => Intl.Locale("en-US")).toThrow(TypeError);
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

describe.runIf(isIntl)("Intl.Locale constructor and new.target", () => {
  test("reads new.target.prototype once", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Intl.Locale, ["en"], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(Intl.Locale.prototype.toString.call(value)).toBe("en");
  });

  test("reads new.target.prototype once before it rejects a tag that is not a string or an object", () => {
    const log = [];
    expect(() => Reflect.construct(Intl.Locale, [1], recordingNewTarget(log))).toThrow(TypeError);
    expect(log).toEqual(["prototype"]);
  });

  test("rejects a revoked proxy behind a bound new.target before it reads its tag", () => {
    const log = [];
    const revocable = Proxy.revocable(class {}, {});
    const newTarget = revocable.proxy.bind();
    revocable.revoke();
    expect(() => Reflect.construct(Intl.Locale, [{ toString() { log.push("toString"); return "en"; } }], newTarget)).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("takes Intl.Locale.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Intl.Locale, ["en"], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Intl.Locale.prototype);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Intl.Locale {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...["en"]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(Object.prototype.toString.call(sub)).toBe("[object Intl.Locale]");
  });
});
