/*---
description: semver.SemVer constructs semver objects with node-semver-like fields
features: [semver.SemVer]
---*/

import * as semver from "goccia:semver";

describe("semver.SemVer", () => {
  test("new semver.SemVer creates semver instances", () => {
    const version = new semver.SemVer("1.2.3-alpha.1+build.5");
    expect(version instanceof semver.SemVer).toBe(true);
    expect(version.version).toBe("1.2.3-alpha.1");
    expect(version.major).toBe(1);
    expect(version.minor).toBe(2);
    expect(version.patch).toBe(3);
    expect(version.prerelease[0]).toBe("alpha");
    expect(version.prerelease[1]).toBe(1);
    expect(version.build[0]).toBe("build");
    expect(version.build[1]).toBe("5");
  });

  test("new semver.SemVer handles edge and invalid versions", () => {
    const minimal = new semver.SemVer("0.0.0+meta");
    expect(minimal.version).toBe("0.0.0");
    expect(minimal.major).toBe(0);
    expect(minimal.minor).toBe(0);
    expect(minimal.patch).toBe(0);
    expect(minimal.build[0]).toBe("meta");
    expect(() => new semver.SemVer("invalid")).toThrow(TypeError);
  });

  test("comparisons and inc() read the fields a script set", () => {
    const version = semver.parse("1.2.3-beta");
    version.prerelease = [];
    version.format();
    expect(String(version)).toBe("1.2.3");
    expect(semver.eq(version, "1.2.3")).toBe(true);
    expect(version.compare("1.2.3-rc")).toBe(1);
    version.major = 2;
    expect(semver.gt(version, "1.9.9")).toBe(true);
    expect(semver.satisfies(version, ">=2")).toBe(true);
    expect(new semver.Range(">=2").test(version)).toBe(true);
    expect(semver.gtr(version, "<2")).toBe(true);
    expect(semver.maxSatisfying([version, "1.9.9"], "*")).toBe(version);
    expect(version.inc("minor").version).toBe("2.3.0");
  });

  test("parse() returns a SemVer as it is, whatever the options", () => {
    const version = new semver.SemVer("1.2.3+b");
    expect(semver.parse(version, { loose: true })).toBe(version);
  });

  test("inc() names the text a version was read from", () => {
    expect(() => new semver.SemVer("v1.2.3").inc("release")).toThrow("version v1.2.3 is not a prerelease");
  });

  test("a loose version of 256 characters still compares", () => {
    const text = "1.2.3" + "b".repeat(251);
    const version = new semver.SemVer(text, true);
    expect(version.compare(new semver.SemVer(text, true))).toBe(0);
  });

  test("invalid version error message preserves U+FFFF and U+FFFE", () => {
    let caught = null;
    try {
      new semver.SemVer("\uFFFF\uFFFE");
    } catch (error) {
      caught = error;
    }
    expect(caught instanceof TypeError).toBe(true);
    expect(caught.message).toBe("Invalid Version: \uFFFF\uFFFE");
  });
});
