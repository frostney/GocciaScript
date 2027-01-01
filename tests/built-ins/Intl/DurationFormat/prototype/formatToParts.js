/*---
description: Intl.DurationFormat.prototype.formatToParts
features: [Intl]
---*/

const hasDurationFormat = typeof Intl !== "undefined" && typeof Intl.DurationFormat !== "undefined";

describe.runIf(hasDurationFormat)("Intl.DurationFormat.prototype.formatToParts", () => {
  const isAvailable = (locale) => new Intl.DurationFormat(locale).resolvedOptions().locale === locale;
  const duration = { days: 2, hours: 3, minutes: 4 };

  // Chinese lists of units have no separator (#4126)
  test.runIf(isAvailable("zh"))("gives every unit its parts where nothing is between them", () => {
    expect(new Intl.DurationFormat("zh").formatToParts(duration)).toEqual([
      { type: "integer", value: "2", unit: "day" },
      { type: "unit", value: "天", unit: "day" },
      { type: "integer", value: "3", unit: "hour" },
      { type: "unit", value: "小时", unit: "hour" },
      { type: "integer", value: "4", unit: "minute" },
      { type: "unit", value: "分钟", unit: "minute" },
    ]);
  });
});
