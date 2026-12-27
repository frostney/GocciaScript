/*---
description: goccia:semver keeps the prerelease of a caret or tilde range as node-semver 7.8.6 does
features: [semver.validRange, semver.satisfies]
---*/

import * as semver from "goccia:semver";

// the answer of one call, as the table gives it: a value (a SemVer by version and raw, a Range by its range, a
// Comparator by its value) or the error's class and message
const project = (x) => {
  if (x instanceof semver.SemVer) return { version: x.version, raw: x.raw };
  if (x instanceof semver.Range) return { range: x.range };
  if (x instanceof semver.Comparator) return { value: x.value };
  if (typeof x === "symbol") return "ANY";
  if (Array.isArray(x)) return x.map(project);
  return x;
};
const callOf = (fn, args) => {
  if (fn.startsWith("new ")) return new semver[fn.slice(4)](...args);
  if (fn.includes("#")) {
    const [cls, method] = fn.split("#");
    return new semver[cls](...args[0])[method](...args[1]);
  }
  return semver[fn](...args);
};
const answer = (fn, args) => {
  try {
    return { value: project(callOf(fn, args)) };
  } catch (e) {
    return { error: e.name, message: e.message };
  }
};

describe("semver caret and tilde prereleases (#3498)", () => {
  // the rows of #3498: the lower bound of ^ and ~ on a full version is that version, its prerelease included
  test.each([
    ["validRange", ["^1.2.3-beta.2"], { value: ">=1.2.3-beta.2 <2.0.0-0" }],
    ["satisfies", ["1.2.3-beta.3", "^1.2.3-beta.2"], { value: true }],
    ["validRange", ["~1.2.3-beta.2"], { value: ">=1.2.3-beta.2 <1.3.0-0" }],
    ["validRange", ["^1.2.3", { includePrerelease: true }], { value: ">=1.2.3 <2.0.0-0" }],
    ["satisfies", ["1.2.3-alpha", "^1.2.3", { includePrerelease: true }], { value: false }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // node-semver 7.8.6, which changed after 7.7.2: with includePrerelease a partial version's bound takes -0, a full one does not
  test.each([
    ["validRange", ["^0.2.3", { includePrerelease: true }], { value: ">=0.2.3 <0.3.0-0" }],
    ["validRange", ["~1.2", { includePrerelease: true }], { value: ">=1.2.0-0 <1.3.0-0" }],
    ["validRange", ["^1.2", { includePrerelease: true }], { value: ">=1.2.0-0 <2.0.0-0" }],
    ["validRange", ["~1", { includePrerelease: true }], { value: ">=1.0.0-0 <2.0.0-0" }],
    ["validRange", ["^0", { includePrerelease: true }], { value: "<1.0.0-0" }],
    ["validRange", ["^0.0", { includePrerelease: true }], { value: "<0.1.0-0" }],
    ["validRange", ["^1.x", { includePrerelease: true }], { value: ">=1.0.0-0 <2.0.0-0" }],
    ["validRange", ["~1.2.x", { includePrerelease: true }], { value: ">=1.2.0-0 <1.3.0-0" }],
    ["validRange", [">1.2", { includePrerelease: true }], { value: ">=1.3.0-0" }],
    ["validRange", ["<=1.2", { includePrerelease: true }], { value: "<1.3.0-0" }],
    ["validRange", ["1.2.x", { includePrerelease: true }], { value: ">=1.2.0-0 <1.3.0-0" }],
    ["validRange", ["*", { includePrerelease: true }], { value: "*" }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // both operators on major version 0, with and without a prerelease, and with includePrerelease
  test.each([
    ["validRange", ["^0.2.3"], { value: ">=0.2.3 <0.3.0-0" }],
    ["validRange", ["^0.2.3", { includePrerelease: true }], { value: ">=0.2.3 <0.3.0-0" }],
    ["validRange", ["^0.0.3"], { value: ">=0.0.3 <0.0.4-0" }],
    ["validRange", ["^0.0.3", { includePrerelease: true }], { value: ">=0.0.3 <0.0.4-0" }],
    ["validRange", ["^0.0"], { value: "<0.1.0-0" }],
    ["validRange", ["^0.0", { includePrerelease: true }], { value: "<0.1.0-0" }],
    ["validRange", ["^0.0.3-beta"], { value: ">=0.0.3-beta <0.0.4-0" }],
    ["validRange", ["^0.0.3-beta", { includePrerelease: true }], { value: ">=0.0.3-beta <0.0.4-0" }],
    ["validRange", ["^0.2.3-rc.1"], { value: ">=0.2.3-rc.1 <0.3.0-0" }],
    ["validRange", ["^0.2.3-rc.1", { includePrerelease: true }], { value: ">=0.2.3-rc.1 <0.3.0-0" }],
    ["validRange", ["~0.2.3-rc.1"], { value: ">=0.2.3-rc.1 <0.3.0-0" }],
    ["validRange", ["~0.2.3-rc.1", { includePrerelease: true }], { value: ">=0.2.3-rc.1 <0.3.0-0" }],
    ["validRange", ["~0.0.3-beta.1"], { value: ">=0.0.3-beta.1 <0.1.0-0" }],
    ["validRange", ["~0.0.3-beta.1", { includePrerelease: true }], { value: ">=0.0.3-beta.1 <0.1.0-0" }],
    ["validRange", ["^0.0.0-0"], { value: ">=0.0.0-0 <0.0.1-0" }],
    ["validRange", ["^0.0.0-0", { includePrerelease: true }], { value: "<0.0.1-0" }],
    ["validRange", ["~0.2"], { value: ">=0.2.0 <0.3.0-0" }],
    ["validRange", ["~0.2", { includePrerelease: true }], { value: ">=0.2.0-0 <0.3.0-0" }],
    ["satisfies", ["0.2.3-rc.2", "^0.2.3-rc.1"], { value: true }],
    ["satisfies", ["0.2.4-rc.1", "^0.2.3-rc.1"], { value: false }],
    ["satisfies", ["0.2.4-rc.1", "^0.2.3-rc.1", { includePrerelease: true }], { value: true }],
    ["satisfies", ["0.0.3-beta.0", "^0.0.3-beta", { includePrerelease: true }], { value: true }],
    ["satisfies", ["1.2.3-beta.1", "~1.2.3-beta.2"], { value: false }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });
});
