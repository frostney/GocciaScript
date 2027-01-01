/*---
description: Intl.DurationFormat.prototype.format
features: [Intl]
---*/

const hasDurationFormat = typeof Intl !== "undefined" && typeof Intl.DurationFormat !== "undefined";

describe.runIf(hasDurationFormat)("Intl.DurationFormat.prototype.format", () => {
  // these lists of units have no separator (#4126)
  test.each([["zh", "long", "2天3小时4分钟"], ["zh", "narrow", "2天3小时4分钟"], ["ja", "narrow", "2d3h4m"]])(
    "%s %s shows every unit",
    (locale, style, expected) => {
      const df = new Intl.DurationFormat(locale, { style });
      if (df.resolvedOptions().locale !== locale) return;
      const duration = { days: 2, hours: 3, minutes: 4 };
      expect(df.format(duration)).toBe(expected);
      const parts = df.formatToParts(duration);
      expect(parts.filter((part) => part.type === "integer").map((part) => [part.value, part.unit])).toEqual([
        ["2", "day"],
        ["3", "hour"],
        ["4", "minute"],
      ]);
    },
  );
});
