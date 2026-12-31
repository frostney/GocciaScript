/*---
description: the numbering system the Intl formatters use without a request for one
features: [Intl]
---*/

// ES2026 402 §9.2.7 ResolveLocale: the first `nu` value of the locale's own data
const expected = [
  // locales CLDR does not rate at modern coverage
  ["bho", "deva", "१"],
  ["ccp", "cakm", "𑄷"],
  ["ckb", "arab", "١"],
  ["dz", "tibt", "༡"],
  ["ks", "arabext", "۱"],
  ["lrc", "arabext", "۱"],
  ["mni", "beng", "১"],
  ["mzn", "arabext", "۱"],
  ["nqo", "nkoo", "߁"],
  ["raj", "deva", "१"],
  ["sa", "deva", "१"],
  ["sat", "olck", "᱑"],
  // a script or region with another default than its language
  ["ff-Adlm", "adlm", "𞥑"],
  ["pa-Arab-PK", "arabext", "۱"],
  ["uz-Arab", "arabext", "۱"],
  ["sd-Deva", "latn", "1"],
  ["ks-Deva", "latn", "1"],
  ["ar-EG", "arab", "١"],
  ["ur-IN", "arabext", "۱"],
  // the language's own default
  ["pa-Guru-IN", "latn", "1"],
  ["uz-Latn-UZ", "latn", "1"],
  ["sd-Arab-PK", "arab", "١"],
  ["ff-Latn-SN", "latn", "1"],
  ["fa-AF", "arabext", "۱"],
  ["ar", "latn", "1"],
  ["ar-AE", "latn", "1"],
  ["ur", "latn", "1"],
  ["en-US", "latn", "1"],
];

describe("the default numbering system of a locale", () => {
  // an ICU can lack a locale: without ICU all of them, on WebAssembly most
  for (const [locale, numberingSystem, one] of expected) {
    const isSupported = Intl.NumberFormat.supportedLocalesOf(locale).length === 1;

    test.runIf(isSupported)(`${locale} formats with ${numberingSystem}`, () => {
      const numberFormat = new Intl.NumberFormat(locale);
      expect(numberFormat.resolvedOptions().locale).toBe(locale);
      expect(numberFormat.format(1)).toBe(one);
      for (const Format of [Intl.NumberFormat, Intl.DateTimeFormat, Intl.RelativeTimeFormat, Intl.DurationFormat]) {
        expect(new Format(locale).resolvedOptions().numberingSystem).toBe(numberingSystem);
      }
      expect(new Intl.Locale(locale).getNumberingSystems()[0]).toBe(numberingSystem);
    });
  }

  test.runIf(Intl.NumberFormat.supportedLocalesOf("ckb").length === 1)("a requested one replaces it", () => {
    expect(new Intl.NumberFormat("ckb-u-nu-latn").resolvedOptions().numberingSystem).toBe("latn");
    expect(new Intl.NumberFormat("ckb", { numberingSystem: "deva" }).format(1)).toBe("१");
  });
});
