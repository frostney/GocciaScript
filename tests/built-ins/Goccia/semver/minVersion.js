/*---
description: semver.minVersion returns the lowest version a range allows
features: [semver.minVersion]
---*/

import * as semver from "goccia:semver";

describe("semver.minVersion", () => {
  test.each([
    ["1.2.3 - 2.3.4", "1.2.3"],
    ["1.2 - 2", "1.2.0"],
    ["x - 2", "0.0.0"],
  ])("the lowest version of the hyphen range %j is its left end", (range, expected) => {
    expect(semver.minVersion(range).version).toBe(expected);
  });

  test("includePrerelease starts a hyphen range at the first prerelease of its left end", () => {
    const lowest = semver.minVersion("1.2.3 - 2.3.4", { includePrerelease: true });
    expect(lowest.version).toBe("1.2.3-0");
  });
});
