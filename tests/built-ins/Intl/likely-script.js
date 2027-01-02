/*---
description: A locale of a language and a region takes the data of its likely script (#4074)
features: [Intl]
---*/

// each with the tag ICU lists it by
const LOCALES = [
  ["zh-HK", "zh-Hant-HK"],
  ["zh-TW", "zh-Hant-TW"],
  ["zh-CN", "zh-Hans-CN"],
  ["sr-ME", "sr-Latn-ME"],
  ["sr-RS", "sr-Cyrl-RS"],
  ["pa-PK", "pa-Arab-PK"],
  ["uz-AF", "uz-Arab-AF"],
  ["sd-IN", "sd-Deva-IN"],
  // from ICU 78 on, which has only this script for Iraq and no data by the short tag
  ["ku-IQ", "ku-Latn-IQ"],
];

describe("A locale of a language and a region takes the data of its likely script", () => {
  // an ICU can lack a locale: without ICU all of them, on WebAssembly most
  const isAvailable = (locale) => new Intl.NumberFormat(locale).resolvedOptions().locale === locale;

  for (const [locale, listed] of LOCALES) {
    test.runIf(isAvailable(listed))(`${locale} is written as ${listed}`, () => {
      expect(new Intl.NumberFormat(locale).resolvedOptions().locale).toBe(locale);
      const both = (format) => expect(format(locale)).toEqual(format(listed));
      both((l) => new Intl.DateTimeFormat(l, { dateStyle: "full", timeZone: "UTC" }).format(0));
      both((l) => new Intl.NumberFormat(l, { style: "currency", currency: "USD", currencyDisplay: "name" }).format(1234.5));
      both((l) => new Intl.DisplayNames(l, { type: "region" }).of("NZ"));
      both((l) => new Intl.DisplayNames(l, { type: "currency" }).of("USD"));
      both((l) => new Intl.ListFormat(l).format(["a", "b", "c"]));
      both((l) => new Intl.DurationFormat(l, { style: "long" }).format({ hours: 2, minutes: 5 }));
      both((l) => new Intl.RelativeTimeFormat(l).format(3, "day"));
      both((l) => new Intl.PluralRules(l).resolvedOptions().pluralCategories);
      both((l) => Array.from(new Intl.Segmenter(l, { granularity: "word" }).segment("ab 一丁"), (part) => part.segment));
      both((l) => ["ш", "b", "一", "丁", "č"].toSorted(new Intl.Collator(l).compare));
    });
  }

  test.runIf(isAvailable("zh-Hant-HK"))("Hong Kong takes traditional Chinese", () => {
    expect(new Intl.DisplayNames("zh-HK", { type: "region" }).of("NZ")).toBe("紐西蘭");
  });

  test.runIf(isAvailable("sr-Latn-ME"))("Montenegro takes Latin letters", () => {
    expect(new Intl.DateTimeFormat("sr-ME", { month: "long", timeZone: "UTC" }).format(0)).toBe("januar");
  });

  // ICU's own collator takes the Cyrillic order for sr-ME
  test.runIf(isAvailable("sr-Latn-ME"))("Montenegro sorts Latin letters before Cyrillic ones, Serbia after them", () => {
    expect(["ш", "b"].toSorted(new Intl.Collator("sr-ME").compare)).toEqual(["b", "ш"]);
    expect(["b", "ш"].toSorted(new Intl.Collator("sr-RS").compare)).toEqual(["ш", "b"]);
  });

  test.runIf(isAvailable("pa-Arab-PK"))("the default digits are those of the region's script", () => {
    expect(new Intl.NumberFormat("pa-PK").resolvedOptions().numberingSystem).toBe("arabext");
    expect(new Intl.NumberFormat("pa-IN").resolvedOptions().numberingSystem).toBe("latn");
  });
});
