/*---
description: The calendar getters of the Temporal date types are accessor properties of one shape
features: [Temporal]
---*/

const isTemporal = typeof Temporal !== "undefined";

// the keys whose property of proto is not a configurable, not enumerable accessor without a setter whose get
// function is named get <key> and has length 0 and native source text
const differing = (proto, keys) => keys.filter((key) => {
  const descriptor = Object.getOwnPropertyDescriptor(proto, key);
  if (descriptor === undefined || typeof descriptor.get !== "function") return true;
  const { get, set, enumerable, configurable } = descriptor;
  return set !== undefined || enumerable !== false || configurable !== true || get.name !== `get ${key}` ||
    get.length !== 0 || Function.prototype.toString.call(get) !== `function get ${key}() { [native code] }`;
});

describe.runIf(isTemporal)("the calendar getters of the Temporal date types", () => {
  test("each of Temporal.PlainDate.prototype is a configurable, not enumerable accessor without a setter, a function named get <key> with length 0 and native source", () => {
    expect(differing(Temporal.PlainDate.prototype, [
      "calendarId", "era", "eraYear", "year", "month", "monthCode", "day", "dayOfWeek", "dayOfYear",
      "weekOfYear", "yearOfWeek", "daysInWeek", "daysInMonth", "daysInYear", "monthsInYear", "inLeapYear",
    ])).toEqual([]);
  });

  test("each of Temporal.PlainDateTime.prototype is a configurable, not enumerable accessor without a setter, a function named get <key> with length 0 and native source", () => {
    expect(differing(Temporal.PlainDateTime.prototype, [
      "calendarId", "era", "eraYear", "year", "month", "monthCode", "day", "dayOfWeek", "dayOfYear",
      "weekOfYear", "yearOfWeek", "daysInWeek", "daysInMonth", "daysInYear", "monthsInYear", "inLeapYear",
    ])).toEqual([]);
  });

  test("each of Temporal.ZonedDateTime.prototype is a configurable, not enumerable accessor without a setter, a function named get <key> with length 0 and native source", () => {
    expect(differing(Temporal.ZonedDateTime.prototype, [
      "calendarId", "era", "eraYear", "year", "month", "monthCode", "day", "dayOfWeek", "dayOfYear",
      "weekOfYear", "yearOfWeek", "daysInWeek", "daysInMonth", "daysInYear", "monthsInYear", "inLeapYear",
    ])).toEqual([]);
  });

  test("each of Temporal.PlainYearMonth.prototype is a configurable, not enumerable accessor without a setter, a function named get <key> with length 0 and native source", () => {
    expect(differing(Temporal.PlainYearMonth.prototype, [
      "calendarId", "era", "eraYear", "year", "month", "monthCode", "daysInYear", "daysInMonth", "monthsInYear",
      "inLeapYear",
    ])).toEqual([]);
  });

  test("each of Temporal.PlainMonthDay.prototype is a configurable, not enumerable accessor without a setter, a function named get <key> with length 0 and native source", () => {
    expect(differing(Temporal.PlainMonthDay.prototype, [
      "calendarId", "monthCode", "day",
    ])).toEqual([]);
  });
});
