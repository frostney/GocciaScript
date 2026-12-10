/*---
description: Temporal.PlainYearMonth.prototype calendar getters
features: [Temporal]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.PlainYearMonth.prototype calendar getters", () => {
  test("each calendar getter is a configurable, not enumerable accessor without a setter, a function named get <key> with length 0 and native source", () => {
    const keys = [
      "calendarId", "era", "eraYear", "year", "month", "monthCode", "daysInYear", "daysInMonth", "monthsInYear",
      "inLeapYear",
    ];
    const differ = keys.filter((key) => {
      const { get, set, enumerable, configurable } = Object.getOwnPropertyDescriptor(Temporal.PlainYearMonth.prototype, key);
      return set !== undefined || enumerable !== false || configurable !== true || get.name !== `get ${key}` ||
        get.length !== 0 || Function.prototype.toString.call(get) !== `function get ${key}() { [native code] }`;
    });
    expect(differ).toEqual([]);
  });
});
