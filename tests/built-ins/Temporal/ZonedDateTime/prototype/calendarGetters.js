/*---
description: Temporal.ZonedDateTime.prototype calendar getters
features: [Temporal]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.ZonedDateTime.prototype calendar getters", () => {
  test("calendar getters", () => {
    const epochNs = 1710510330000n * 1000000n;
    const zdt = new Temporal.ZonedDateTime(epochNs, "UTC");
    expect(zdt.dayOfWeek).toBe(5); // Friday
    expect(zdt.dayOfYear).toBe(75);
    expect(zdt.daysInWeek).toBe(7);
    expect(zdt.daysInMonth).toBe(31);
    expect(zdt.daysInYear).toBe(366);
    expect(zdt.monthsInYear).toBe(12);
    expect(zdt.inLeapYear).toBe(true);
    expect(zdt.monthCode).toBe("M03");
  });

  test("each calendar getter is a configurable, not enumerable accessor without a setter, a function named get <key> with length 0 and native source", () => {
    const keys = [
      "calendarId", "era", "eraYear", "year", "month", "monthCode", "day", "dayOfWeek", "dayOfYear",
      "weekOfYear", "yearOfWeek", "daysInWeek", "daysInMonth", "daysInYear", "monthsInYear", "inLeapYear",
    ];
    const differ = keys.filter((key) => {
      const { get, set, enumerable, configurable } = Object.getOwnPropertyDescriptor(Temporal.ZonedDateTime.prototype, key);
      return set !== undefined || enumerable !== false || configurable !== true || get.name !== `get ${key}` ||
        get.length !== 0 || Function.prototype.toString.call(get) !== `function get ${key}() { [native code] }`;
    });
    expect(differ).toEqual([]);
  });
});
