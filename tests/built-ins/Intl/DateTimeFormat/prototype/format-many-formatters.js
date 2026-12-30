/*---
description: Formatters of different locales and options give their own results when their calls interleave, also when there are more of them than the engine keeps open
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";

const partOf = (parts, type) => parts.find((part) => part.type === type)?.value;

describe.runIf(isIntl)("formatters of different options used in turn", () => {
  test("each time zone gives its own hour, in turn and past the formatters kept open", () => {
    // Etc/GMT-N is N hours ahead of UTC, so at the epoch it is N o'clock.
    const offsets = Array.from({ length: 12 }, (_, i) => i + 1);
    const formatters = offsets.map((offset) => new Intl.DateTimeFormat("en-US", {
      timeZone: `Etc/GMT-${offset}`,
      hour: "numeric",
      hourCycle: "h23",
    }));
    for (const _ of [1, 2, 3]) {
      offsets.forEach((offset, i) => {
        expect(Number(partOf(formatters[i].formatToParts(0), "hour"))).toBe(offset);
        expect(Number(formatters[i].format(0))).toBe(offset);
      });
    }
  });

  test("locales, calendars and field options do not share a formatter", () => {
    const english = new Intl.DateTimeFormat("en-US", { timeZone: "UTC", month: "long" });
    const german = new Intl.DateTimeFormat("de-DE", { timeZone: "UTC", month: "long" });
    const numeric = new Intl.DateTimeFormat("en-US", { timeZone: "UTC", month: "numeric" });
    const gregorian = new Intl.DateTimeFormat("en-US", { timeZone: "UTC", year: "numeric", calendar: "gregory" });
    const islamic = new Intl.DateTimeFormat("en-US", { timeZone: "UTC", year: "numeric", calendar: "islamic-civil" });
    for (const _ of [1, 2]) {
      expect(english.format(0)).toBe("January");
      expect(german.format(0)).toBe("Januar");
      expect(numeric.format(0)).toBe("1");
      expect(partOf(gregorian.formatToParts(0), "year")).toBe("1970");
      expect(partOf(islamic.formatToParts(0), "year")).toBe("1389");
    }
  });

  test("a formatter made again with the same options formats as the first", () => {
    const options = { timeZone: "Asia/Tokyo", year: "numeric", month: "2-digit", day: "2-digit", hour: "2-digit" };
    const first = new Intl.DateTimeFormat("en-US", options).format(86_400_000);
    for (const _ of [1, 2, 3]) {
      expect(new Intl.DateTimeFormat("en-US", options).format(86_400_000)).toBe(first);
    }
  });
});
