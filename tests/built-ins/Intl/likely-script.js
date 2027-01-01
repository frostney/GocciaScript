/*---
description: A locale of a language and a region takes the data of its likely script (#4074)
features: [Intl]
---*/

const hasFullICU = typeof Intl !== "undefined" && new Intl.NumberFormat("en-US").format(NaN) === "NaN";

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
];

describe.runIf(hasFullICU)("A locale of a language and a region takes the data of its likely script", () => {
  test.each(LOCALES)("%s is written as %s", (locale, listed) => {
    const both = (format) => expect(format(locale)).toEqual(format(listed));
    both((l) => new Intl.DateTimeFormat(l, { dateStyle: "full", timeStyle: "short", timeZone: "UTC" }).format(0));
    both((l) => new Intl.NumberFormat(l, { style: "currency", currency: "USD", currencyDisplay: "name" }).format(1234.5));
    both((l) => new Intl.DisplayNames(l, { type: "region" }).of("NZ"));
    both((l) => new Intl.ListFormat(l).format(["a", "b", "c"]));
    both((l) => new Intl.DurationFormat(l, { style: "long" }).format({ hours: 2, minutes: 5 }));
    both((l) => new Intl.RelativeTimeFormat(l).format(3, "day"));
    both((l) => new Intl.PluralRules(l).resolvedOptions().pluralCategories);
    both((l) => ["ш", "b", "一", "丁", "č"].toSorted(new Intl.Collator(l).compare));
  });

  test("Hong Kong takes traditional Chinese and Montenegro Latin letters", () => {
    expect(new Intl.DisplayNames("zh-HK", { type: "region" }).of("NZ")).toBe("紐西蘭");
    expect(new Intl.DateTimeFormat("sr-ME", { month: "long", timeZone: "UTC" }).format(0)).toBe("januar");
  });

  test("the default digits are those of the region's script", () => {
    expect(new Intl.NumberFormat("pa-PK").resolvedOptions().numberingSystem).toBe("arabext");
    expect(new Intl.NumberFormat("pa-IN").resolvedOptions().numberingSystem).toBe("latn");
  });

  // ICU's own collator takes the Cyrillic order for sr-ME
  test("Montenegro sorts Latin letters before Cyrillic ones, Serbia after them", () => {
    expect(["ш", "b"].toSorted(new Intl.Collator("sr-ME").compare)).toEqual(["b", "ш"]);
    expect(["b", "ш"].toSorted(new Intl.Collator("sr-RS").compare)).toEqual(["ш", "b"]);
  });
});
