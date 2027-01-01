/*---
description: Intl.PluralRules.prototype.resolvedOptions
features: [Intl]
---*/

describe("Intl.PluralRules.prototype.resolvedOptions", () => {
  test("default includes all spec-required fields", () => {
    const opts = new Intl.PluralRules("en-US").resolvedOptions();
    expect(opts.locale).toBe("en-US");
    expect(opts.type).toBe("cardinal");
    expect(opts.minimumIntegerDigits).toBe(1);
    expect(opts.minimumFractionDigits).toBe(0);
    expect(opts.maximumFractionDigits).toBe(3);
  });

  // [locale, cardinal categories, ordinal categories]: CLDR's rules, the same
  // in every ICU the engine is tested with. pt-PT has rules of its own; every
  // other tag with a script or a region takes its language's.
  const CATEGORIES = [
    ["en", "one other", "one two few other"],
    ["en-US", "one other", "one two few other"],
    ["en-Latn-US", "one other", "one two few other"],
    ["pl", "one few many other", "other"],
    ["pl-PL", "one few many other", "other"],
    ["ar-EG", "zero one two few many other", "other"],
    ["cy-GB", "zero one two few many other", "zero one two few many other"],
    ["pt-BR", "one many other", "other"],
    ["pt-PT", "one many other", "other"],
    ["it-IT", "one many other", "many other"],
    ["sr-Latn-RS", "one few other", "other"],
    ["az-Latn-AZ", "one other", "one few many other"],
    ["zh-Hant-TW", "other", "other"],
  ];
  // WebAssembly's ICU data holds fewer locales
  const SUPPORTED = CATEGORIES.filter(
    ([locale]) => Intl.PluralRules.supportedLocalesOf(locale).length === 1,
  );
  const categories = (locale, type) =>
    new Intl.PluralRules(locale, { type }).resolvedOptions().pluralCategories;

  test("the locales with a region or a script are supported", () => {
    const locales = SUPPORTED.map(([locale]) => locale);
    for (const locale of ["en-US", "en-Latn-US", "pl-PL", "ar-EG", "pt-PT", "zh-Hant-TW"]) {
      expect(locales).toContain(locale);
    }
  });

  test.each(SUPPORTED)("pluralCategories of %s", (locale, cardinal, ordinal) => {
    expect(categories(locale, "cardinal")).toEqual(cardinal.split(" "));
    expect(categories(locale, "ordinal")).toEqual(ordinal.split(" "));
  });

  // the built-in data and the ICU in use can be of different CLDR versions,
  // which differ for gl and bg among others, so the list is held to select()
  test("pluralCategories are the categories select() returns", () => {
    const numbers = [0.5, 1.5, 2.1, 10.25, 1e6, 2e6, ...Array(201).keys()];
    const locales = SUPPORTED.map(([locale]) => locale).concat(
      Intl.PluralRules.supportedLocalesOf([
        "bg", "bg-BG", "ca-ES", "cs-CZ", "de-AT", "es-MX", "fr-CA", "ga-IE",
        "gl", "gl-ES", "he-IL", "hi-IN", "ja-JP", "lt-LT", "lv-LV", "mk-MK",
        "ro-RO", "ru-RU", "sl-SI", "sv-SE", "uk-UA",
      ]),
    );
    for (const locale of locales) {
      for (const type of ["cardinal", "ordinal"]) {
        const rules = new Intl.PluralRules(locale, { type });
        const selected = new Set(numbers.map((n) => rules.select(n)));
        const listed = rules.resolvedOptions().pluralCategories;
        expect([locale, type, ...listed]).toEqual([
          locale,
          type,
          ...["zero", "one", "two", "few", "many", "other"].filter((c) => selected.has(c)),
        ]);
      }
    }
  });

  test("ordinal type is preserved", () => {
    const opts = new Intl.PluralRules("en-US", {
      type: "ordinal",
    }).resolvedOptions();
    expect(opts.type).toBe("ordinal");
  });

  test("significantDigits rounding omits fraction digit fields", () => {
    const opts = new Intl.PluralRules("en-US", {
      minimumSignificantDigits: 1,
      maximumSignificantDigits: 5,
    }).resolvedOptions();
    expect(opts.minimumSignificantDigits).toBe(1);
    expect(opts.maximumSignificantDigits).toBe(5);
    expect(opts.minimumFractionDigits).toBe(undefined);
    expect(opts.maximumFractionDigits).toBe(undefined);
  });
});
