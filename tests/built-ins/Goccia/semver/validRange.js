/*---
description: semver.validRange normalizes semver ranges
features: [semver.validRange]
---*/

import * as semver from "goccia:semver";

describe("semver.validRange", () => {
  test("semver.validRange returns formatted ranges or null", () => {
    expect(semver.validRange("^1.2.3")).toBe(">=1.2.3 <2.0.0-0");
    expect(semver.validRange("1.x")).toBe(">=1.0.0 <2.0.0-0");
    expect(semver.validRange("")).toBe("*");
    expect(semver.validRange("invalid")).toBe(null);
  });

  test.each([
    ["1.2.3 - 2.3.4", ">=1.2.3 <=2.3.4"],
    ["1.2 - 2.3.4", ">=1.2.0 <=2.3.4"],
    ["1 - 2.3.4", ">=1.0.0 <=2.3.4"],
    ["1.2.3 - 2.3", ">=1.2.3 <2.4.0-0"],
    ["1.2.3 - 2", ">=1.2.3 <3.0.0-0"],
    ["1.x - 2.3.*", ">=1.0.0 <2.4.0-0"],
    ["1.x.3 - 2.x.5", ">=1.0.0 <3.0.0-0"],
    ["* - 2.3.4", "<=2.3.4"],
    ["1.2.3 - x", ">=1.2.3"],
    ["x - *", "*"],
    ["0.0.0 - 2.3.4", "<=2.3.4"],
    ["1.2.3-beta.2 - 2.3.4-rc.1", ">=1.2.3-beta.2 <=2.3.4-rc.1"],
    ["1.2.x-beta - 2.3.x-beta", ">=1.2.0 <2.4.0-0"],
    ["1.2.3+build - 2.3.4+build", ">=1.2.3 <=2.3.4"],
    ["v1.2.3 - v2.3.4", ">=1.2.3 <=2.3.4"],
    [" 1.2.3\t -\n 2.3.4 ", ">=1.2.3 <=2.3.4"],
    ["0.1 - 0.2 || 1.2.3 - 2", ">=0.1.0 <0.3.0-0||>=1.2.3 <3.0.0-0"],
  ])("the hyphen range %j is an interval", (range, expected) => {
    expect(semver.validRange(range)).toBe(expected);
  });

  test.each([
    ["1.2.3 - 2.3.4", ">=1.2.3-0 <2.3.5-0"],
    ["1.2 - 2.3", ">=1.2.0-0 <2.4.0-0"],
    ["1 - 2", ">=1.0.0-0 <3.0.0-0"],
    ["0.0.0 - 2.3.4", "<2.3.5-0"],
    ["1.2.3-beta.2 - 2.3.4-rc.1", ">=1.2.3-beta.2 <=2.3.4-rc.1"],
    ["1.2.3+build - 2.3.4+build", ">=1.2.3-0 <2.3.5-0"],
  ])("includePrerelease widens the ends of the hyphen range %j", (range, expected) => {
    expect(semver.validRange(range, { includePrerelease: true })).toBe(expected);
  });

  test("a hyphen range whose widened end has no next patch is invalid", () => {
    const range = "1.2.3 - 2.3.9007199254740991";
    expect(semver.validRange(range)).toBe(">=1.2.3 <=2.3.9007199254740991");
    expect(semver.validRange(range, { includePrerelease: true })).toBe(null);
  });

  test("a loose hyphen range accepts a prerelease without its hyphen", () => {
    expect(semver.validRange("1.2.3beta - 2.3.4rc1", { loose: true }))
      .toBe(">=1.2.3-beta <=2.3.4-rc1");
    expect(semver.validRange("1.2.3beta - 2.3.4rc1")).toBe(null);
  });

  test.each([
    ">1.2.3 - 2.3.4",
    "^1.2.3 - 2.3.4",
    "1.2.3 - <2.3.4",
    "1.2.3 - ~2",
    "1.2.3 - 2.3.4 <3",
    "1 - 2 - 3",
    "foo - 2",
    "1 - 9007199254740991",
  ])("the hyphen range %j is invalid", (range) => {
    expect(semver.validRange(range)).toBe(null);
  });
});
