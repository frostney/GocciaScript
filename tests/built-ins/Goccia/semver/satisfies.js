/*---
description: semver.satisfies matches versions against semver ranges
features: [semver.satisfies]
---*/

import * as semver from "goccia:semver";

describe("semver.satisfies", () => {
  test("semver.satisfies respects range and prerelease matching", () => {
    expect(semver.satisfies("1.5.0", "^1.2.3")).toBe(true);
    expect(semver.satisfies("2.0.0", "^1.2.3")).toBe(false);
    expect(semver.satisfies("1.2.3-alpha.1", "^1.2.3")).toBe(false);
    expect(semver.satisfies("1.2.3-alpha.2", ">=1.2.3-alpha.1 <1.2.3", {
      includePrerelease: true,
    })).toBe(true);
    expect(semver.satisfies("not-a-version", "^1.2.3")).toBe(false);
    expect(semver.satisfies("1.2.3", "invalid")).toBe(false);
  });

  test("a hyphen range matches every version between its ends", () => {
    const range = "1.2.3 - 2.3.4";
    expect(semver.satisfies("1.2.2", range)).toBe(false);
    expect(semver.satisfies("1.2.3", range)).toBe(true);
    expect(semver.satisfies("2.0.0", range)).toBe(true);
    expect(semver.satisfies("2.3.4", range)).toBe(true);
    expect(semver.satisfies("2.3.5", range)).toBe(false);
  });

  test("a partial upper end of a hyphen range covers the whole of it", () => {
    expect(semver.satisfies("2.3.9", "1.2.3 - 2.3")).toBe(true);
    expect(semver.satisfies("2.4.0", "1.2.3 - 2.3")).toBe(false);
    expect(semver.satisfies("2.9.9", "1.2.3 - 2")).toBe(true);
    expect(semver.satisfies("3.0.0", "1.2.3 - 2")).toBe(false);
  });

  test("a hyphen range does not match a prerelease of its left end", () => {
    expect(semver.satisfies("1.2.3-alpha", "1.2.3 - 2.3.4")).toBe(false);
  });

  test("a hyphen range matches the prereleases within it with includePrerelease", () => {
    const options = { includePrerelease: true };
    expect(semver.satisfies("1.2.3-alpha", "1.2.3 - 2.3.4", options)).toBe(true);
    expect(semver.satisfies("2.0.0-alpha", "1.2.3 - 2.3.4", options)).toBe(true);
    expect(semver.satisfies("2.3.5-alpha", "1.2.3 - 2.3.4", options)).toBe(false);
  });

  test("rejects lone surrogates in range strings", () => {
    expect(semver.satisfies("1.0.0", "1\uD800")).toBe(false);
  });
});
