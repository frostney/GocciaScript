/*---
description: semver.minVersion returns the lowest version a range allows
features: [semver.minVersion]
---*/

import * as semver from "goccia:semver";

describe("semver.minVersion", () => {
  test("the lowest version of a hyphen range is its left end", () => {
    const options = { includePrerelease: true };
    expect(semver.minVersion("1.2.3 - 2.3.4").version).toBe("1.2.3");
    expect(semver.minVersion("1.2 - 2").version).toBe("1.2.0");
    expect(semver.minVersion("x - 2").version).toBe("0.0.0");
    expect(semver.minVersion("1.2.3 - 2.3.4", options).version).toBe("1.2.3-0");
  });
});
