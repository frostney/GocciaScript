/*---
description: Intl.DurationFormat.prototype.format
features: [Intl]
---*/

const hasDurationFormat = typeof Intl !== "undefined" && typeof Intl.DurationFormat !== "undefined";

describe.runIf(hasDurationFormat)("Intl.DurationFormat.prototype.format", () => {
  const isAvailable = (locale) => new Intl.DurationFormat(locale).resolvedOptions().locale === locale;
  const duration = { days: 2, hours: 3, minutes: 4 };

  // these lists of units have no separator (#4126)
  for (const [locale, style, expected] of [
    ["zh", "long", "2天3小时4分钟"],
    ["zh", undefined, "2天3小时4分钟"],
    ["zh", "narrow", "2天3小时4分钟"],
  ]) {
    test.runIf(isAvailable(locale))(`${locale} ${style ?? "without a style"} shows every unit`, () => {
      expect(new Intl.DurationFormat(locale, { style }).format(duration)).toBe(expected);
    });
  }

  test.runIf(isAvailable("ja"))("ja narrow shows every unit", () => {
    const text = new Intl.DurationFormat("ja", { style: "narrow" }).format(duration);
    // Apple's ICU has Japanese names for narrow units
    expect(["2d3h4m", "2日3時間4分"]).toContain(text);
  });
});
