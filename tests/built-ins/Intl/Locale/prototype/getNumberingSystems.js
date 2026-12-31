/*---
description: Intl.Locale.prototype.getNumberingSystems
features: [Intl]
---*/

const isSupported = typeof Intl !== "undefined" && typeof Intl.Locale !== "undefined";
const hasFullICU = isSupported && new Intl.NumberFormat("en-US").format(NaN) === "NaN";
const hasICU = isSupported && Intl.NumberFormat.supportedLocalesOf("en").length === 1;

describe.runIf(isSupported)("Intl.Locale.prototype.getNumberingSystems", () => {
  test("returns locale preferences and honors an explicit numbering system", () => {
    expect(new Intl.Locale("en").getNumberingSystems()).toEqual(["latn"]);
    expect(new Intl.Locale("ar-u-nu-latn").getNumberingSystems()).toEqual(["latn"]);
    expect(new Intl.Locale("ar-u-nu-arab").getNumberingSystems()).toEqual(["arab"]);
  });

  test("lists the default numbering system first, then the native one", () => {
    // CLDR 46 moved ar's default to latn and kept arab as its native digits
    expect(new Intl.Locale("ar").getNumberingSystems()).toEqual(["latn", "arab"]);
    expect(new Intl.Locale("hi").getNumberingSystems()).toEqual(["latn", "deva"]);
    expect(new Intl.Locale("th").getNumberingSystems()).toEqual(["latn", "thai"]);
    expect(new Intl.Locale("zh").getNumberingSystems()).toEqual(["latn", "hanidec"]);
  });

  test("lists a numbering system once when the default is also the native one", () => {
    expect(new Intl.Locale("ar-SA").getNumberingSystems()).toEqual(["arab"]);
    expect(new Intl.Locale("ar-EG").getNumberingSystems()).toEqual(["arab"]);
  });

  test("leaves out the algorithmic numbering systems Intl.NumberFormat does not support", () => {
    // ja's traditional (jpan) and finance (jpanfin) and zh-Hant's (hant, hantfin) are algorithmic
    expect(new Intl.Locale("ja").getNumberingSystems()).toEqual(["latn"]);
    expect(new Intl.Locale("zh-Hant-TW").getNumberingSystems()).toEqual(["latn", "hanidec"]);
  });

  test.runIf(hasFullICU)("the default numbering system is the one Intl.NumberFormat resolves", () => {
    for (const tag of ["en", "ar", "ar-SA", "ar-MA", "hi", "th", "ja", "zh-Hant-TW"]) {
      const first = new Intl.Locale(tag).getNumberingSystems()[0];
      expect(new Intl.NumberFormat(tag).resolvedOptions().numberingSystem).toBe(first);
    }
  });

  test("lists the numbering systems of the tag's own script, not its language's", () => {
    // without ICU the tag's own list; an ICU can lack a locale, and the list is then that of the tag it resolves to
    for (const [tag, systems] of [
      ["uz-Arab", ["arabext"]],
      ["uz-AF", ["arabext"]],
      ["pa-PK", ["arabext"]],
      ["sd-IN", ["latn"]],
      ["pa-Arab", ["arabext"]],
      ["sd-Deva", ["latn"]],
      ["ff-Adlm", ["adlm"]],
      ["sat", ["olck", "latn"]],
      ["uz", ["latn"]],
      ["pa", ["latn", "guru"]],
      ["sd", ["arab"]],
    ].filter(([tag]) => !hasICU || new Intl.NumberFormat(tag).resolvedOptions().locale === tag)) {
      expect([tag, new Intl.Locale(tag).getNumberingSystems()]).toEqual([tag, systems]);
    }
  });

  test("uses constructor language and region overrides", () => {
    expect(new Intl.Locale("en", { language: "ar", region: "EG" }).getNumberingSystems()).toEqual(["arab"]);
    expect(new Intl.Locale("en", { language: "ar", region: "MA" }).getNumberingSystems()).toEqual(["latn", "arab"]);
  });
});
