/*---
description: Intl constructor supportedLocalesOf
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";
const hasFullICU = isIntl && new Intl.NumberFormat("en-US").format(NaN) === "NaN";

describe.runIf(isIntl)("Intl constructor supportedLocalesOf", () => {
  const constructors = [
    Intl.Collator,
    Intl.DateTimeFormat,
    Intl.DisplayNames,
    Intl.DurationFormat,
    Intl.ListFormat,
    // Intl.Locale has no supportedLocalesOf (ECMA-402 15.2 lists only its prototype)
    Intl.NumberFormat,
    Intl.PluralRules,
    Intl.RelativeTimeFormat,
    Intl.Segmenter,
  ].filter((constructor) => typeof constructor !== "undefined");

  test("ignores Unicode extensions when matching available locales", () => {
    for (const constructor of constructors) {
      const result = constructor.supportedLocalesOf(["de-u-co-phonebk"]);
      if (!hasFullICU) {
        expect(Array.isArray(result)).toBe(true);
        continue;
      }
      expect(result.length).toBe(1);
      expect(result[0]).toBe("de-u-co-phonebk");
    }
  });

  test("finds ICU's language and regional locales, and no other language", () => {
    if (!hasFullICU) return;
    const requested = ["en", "ar-EG", "zh-Hant-TW", "es-419", "xx", "xx-DE"];
    for (const constructor of constructors) {
      expect(constructor.supportedLocalesOf(requested)).toEqual(["en", "ar-EG", "zh-Hant-TW", "es-419"]);
    }
  });

  // ICU lists these only with a script. An ICU can lack one, as on WebAssembly
  test("finds a language with a region that ICU has with its script", () => {
    const scripted = [["zh-HK", "zh-Hant-HK"], ["zh-CN", "zh-Hans-CN"], ["sr-ME", "sr-Latn-ME"], ["sr-BA", "sr-Cyrl-BA"],
      ["pa-PK", "pa-Arab-PK"], ["uz-AF", "uz-Arab-AF"], ["shi-MA", "shi-Tfng-MA"], ["ff-GN", "ff-Latn-GN"]];
    const locales = scripted
      .filter(([, listed]) => new Intl.NumberFormat(listed).resolvedOptions().locale === listed)
      .map(([locale]) => locale);
    for (const constructor of constructors) {
      const options = constructor === Intl.DisplayNames ? { type: "region" } : undefined;
      expect(constructor.supportedLocalesOf(locales)).toEqual(locales);
      for (const locale of locales) {
        expect(new constructor(locale, options).resolvedOptions().locale).toBe(locale);
      }
    }
  });
});
