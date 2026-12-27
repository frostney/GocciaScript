/*---
description: goccia:semver answers as node-semver 7.8.6 does in each class of difference a comparison over generated input found on main
features: [semver]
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

describe("semver as node-semver answers", () => {
  // an argument that is not text: the error node-semver's own code throws, after the arguments before it are read
  test.each([
    ["compare", ["1.2.3", undefined], { error: "TypeError", message: "Invalid version. Must be a string. Got type \"undefined\"." }],
    ["compare", ["bad", undefined], { error: "TypeError", message: "Invalid Version: bad" }],
    ["diff", ["1.2.3", undefined], { error: "TypeError", message: "Invalid version. Must be a string. Got type \"undefined\"." }],
    ["cmp", ["1.2.3", ">", 5], { error: "TypeError", message: "Invalid version. Must be a string. Got type \"number\"." }],
    ["new SemVer", [undefined], { error: "TypeError", message: "Invalid version. Must be a string. Got type \"undefined\"." }],
    ["new SemVer", [123], { error: "TypeError", message: "Invalid version. Must be a string. Got type \"number\"." }],
    ["new Range", [undefined], { error: "TypeError", message: "Cannot read properties of undefined (reading 'trim')" }],
    ["new Range", [null], { error: "TypeError", message: "Cannot read properties of null (reading 'trim')" }],
    ["new Range", [7], { error: "TypeError", message: "range.trim is not a function" }],
    ["new Comparator", [undefined], { error: "TypeError", message: "Cannot read properties of undefined (reading 'trim')" }],
    ["intersects", ["1.2.3", undefined], { error: "TypeError", message: "Cannot read properties of undefined (reading 'trim')" }],
    ["intersects", ["bad", undefined], { error: "TypeError", message: "Invalid comparator: bad" }],
    ["subset", [undefined, "1.2.3"], { error: "TypeError", message: "Cannot read properties of undefined (reading 'trim')" }],
    ["satisfies", [undefined, "1.2.3"], { value: false }],
    ["satisfies", ["1.2.3", undefined], { value: false }],
    ["valid", [undefined], { value: null }],
    ["parse", [null], { value: null }],
    ["inc", [undefined, "major"], { value: null }],
    ["SemVer#inc", [["1.2.3"], [undefined]], { error: "TypeError", message: "Cannot read properties of undefined (reading 'startsWith')" }],
    ["SemVer#compare", [["1.2.3"], [undefined]], { error: "TypeError", message: "Invalid version. Must be a string. Got type \"undefined\"." }],
    ["coerce", [42], { value: { version: "42.0.0", raw: "42.0.0" } }],
    ["coerce", [{}], { value: null }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // a version node-semver refuses or reads differently: its messages for each component above Number.MAX_SAFE_INTEGER, its raw text untrimmed
  test.each([
    ["major", ["= 2.11095999312100722.10", { loose: true }], { error: "TypeError", message: "Invalid minor version" }],
    ["minor", ["2.00.0", { loose: true }], { value: 0 }],
    ["patch", ["V2.0.3"], { error: "TypeError", message: "Invalid Version: V2.0.3" }],
    ["new SemVer", [" 1.0.17", { loose: true }], { value: { version: "1.0.17", raw: " 1.0.17" } }],
    ["parse", ["2.00.0", { loose: true }], { value: { version: "2.0.0", raw: "2.00.0" } }],
    ["clean", ["2.00.0", { loose: true }], { value: "2.0.0" }],
    ["prerelease", ["94236.4.5-", { loose: true }], { value: ["-"] }],
    ["compareLoose", ["8.007.7", "8.7.6"], { value: 1 }],
    ["compare", ["1.2.3-a.10", "1.2.3-a.9"], { value: 1 }],
    ["compare", ["1.2.3-10", "1.2.3-9"], { value: 1 }],
    ["eq", ["1.2.3+a", "1.2.3+b"], { value: true }],
    ["cmp", ["1.2.3", "===", "v1.2.3"], { value: false }],
    ["cmp", ["1.2.3", "x", "1.2.3"], { error: "TypeError", message: "Invalid operator: x" }],
    ["rcompare", ["1.2.3", "1.2.4"], { value: 1 }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // compareBuild, diff, sort and rsort: builds compare as identifiers, diff reads strictly whatever the options, undefined sorts last
  test.each([
    ["compareBuild", ["1.2.3+2", "1.2.3+10"], { value: -1 }],
    ["compareBuild", ["1.2.3+a", "1.2.3"], { value: 1 }],
    ["SemVer#compareBuild", [["2.3.2+1"], ["2.3.2+1"]], { value: 0 }],
    ["SemVer#compareBuild", [["2.3.2"], ["2.3.2+b"]], { value: -1 }],
    ["diff", ["1.2.3", "1.2.4-0"], { value: "prepatch" }],
    ["diff", ["1.2.3-1", "1.2.3"], { value: "patch" }],
    ["diff", ["v1.2.3", "=1.2.4"], { error: "TypeError", message: "Invalid Version: =1.2.4" }],
    ["diff", ["1.0.0-1", "2.0.0"], { value: "major" }],
    ["sort", [["1.2.3", "3.2.2", undefined]], { value: ["1.2.3", "3.2.2", undefined] }],
    ["rsort", [["3.2.2", "1.2.3", undefined]], { value: ["3.2.2", "1.2.3", undefined] }],
    ["sort", [["1.2.3", "1.2.3+a", "1.2.3+b"]], { value: ["1.2.3", "1.2.3+a", "1.2.3+b"] }],
    ["rsort", [["1.2.3", "0.0.0", "vv0.0.0"], { loose: true }], { value: ["1.2.3", "0.0.0", "vv0.0.0"] }],
    ["sort", [["2.2+build", "1.2.3", undefined]], { error: "TypeError", message: "Invalid Version: 2.2+build" }],
    ["SemVer#comparePre", [["1.2.3-alpha.1"], ["1.2.3-alpha.beta"]], { value: -1 }],
    ["SemVer#compareMain", [["1.2.3-x"], ["1.2.3"]], { value: 0 }],
    ["SemVer#format", [["v1.2.3-a+b"], []], { value: "1.2.3-a" }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // coerce, left to right and right to left, with and without includePrerelease
  test.each([
    ["coerce", ["2..3.0"], { value: { version: "2.0.0", raw: "2.0.0" } }],
    ["coerce", ["2..3.0", { includePrerelease: true }], { value: { version: "2.0.0", raw: "2.0.0" } }],
    ["coerce", ["2..3.0", { rtl: true }], { value: { version: "3.0.0", raw: "3.0.0" } }],
    ["coerce", ["2..3.0", { rtl: true, includePrerelease: true }], { value: { version: "3.0.0", raw: "3.0.0" } }],
    ["coerce", ["3.2.2"], { value: { version: "3.2.2", raw: "3.2.2" } }],
    ["coerce", ["3.2.2", { includePrerelease: true }], { value: { version: "3.2.2", raw: "3.2.2" } }],
    ["coerce", ["3.2.2", { rtl: true }], { value: { version: "3.2.2", raw: "3.2.2" } }],
    ["coerce", ["3.2.2", { rtl: true, includePrerelease: true }], { value: { version: "3.2.2", raw: "3.2.2" } }],
    ["coerce", ["1.2.3.4"], { value: { version: "1.2.3", raw: "1.2.3" } }],
    ["coerce", ["1.2.3.4", { includePrerelease: true }], { value: { version: "1.2.3", raw: "1.2.3" } }],
    ["coerce", ["1.2.3.4", { rtl: true }], { value: { version: "2.3.4", raw: "2.3.4" } }],
    ["coerce", ["1.2.3.4", { rtl: true, includePrerelease: true }], { value: { version: "2.3.4", raw: "2.3.4" } }],
    ["coerce", ["v1.2.3.4-rc.1+b"], { value: { version: "1.2.3", raw: "1.2.3" } }],
    ["coerce", ["v1.2.3.4-rc.1+b", { includePrerelease: true }], { value: { version: "1.2.3", raw: "1.2.3" } }],
    ["coerce", ["v1.2.3.4-rc.1+b", { rtl: true }], { value: { version: "1.0.0", raw: "1.0.0" } }],
    ["coerce", ["v1.2.3.4-rc.1+b", { rtl: true, includePrerelease: true }], { value: { version: "2.3.4-rc.1", raw: "2.3.4-rc.1+b" } }],
    ["coerce", ["a1b2c3"], { value: { version: "1.0.0", raw: "1.0.0" } }],
    ["coerce", ["a1b2c3", { includePrerelease: true }], { value: { version: "1.0.0", raw: "1.0.0" } }],
    ["coerce", ["a1b2c3", { rtl: true }], { value: { version: "3.0.0", raw: "3.0.0" } }],
    ["coerce", ["a1b2c3", { rtl: true, includePrerelease: true }], { value: { version: "3.0.0", raw: "3.0.0" } }],
    ["coerce", ["123456789012345678"], { value: null }],
    ["coerce", ["123456789012345678", { includePrerelease: true }], { value: null }],
    ["coerce", ["123456789012345678", { rtl: true }], { value: null }],
    ["coerce", ["123456789012345678", { rtl: true, includePrerelease: true }], { value: null }],
    ["coerce", ["x.1.2.3"], { value: { version: "1.2.3", raw: "1.2.3" } }],
    ["coerce", ["x.1.2.3", { includePrerelease: true }], { value: { version: "1.2.3", raw: "1.2.3" } }],
    ["coerce", ["x.1.2.3", { rtl: true }], { value: { version: "1.2.3", raw: "1.2.3" } }],
    ["coerce", ["x.1.2.3", { rtl: true, includePrerelease: true }], { value: { version: "1.2.3", raw: "1.2.3" } }],
    ["coerce", ["1.2.3-rc.1+build.5"], { value: { version: "1.2.3", raw: "1.2.3" } }],
    ["coerce", ["1.2.3-rc.1+build.5", { includePrerelease: true }], { value: { version: "1.2.3-rc.1", raw: "1.2.3-rc.1+build.5" } }],
    ["coerce", ["1.2.3-rc.1+build.5", { rtl: true }], { value: { version: "5.0.0", raw: "5.0.0" } }],
    ["coerce", ["1.2.3-rc.1+build.5", { rtl: true, includePrerelease: true }], { value: { version: "1.2.3-rc.1", raw: "1.2.3-rc.1+build.5" } }],
    ["coerce", ["99999999999999999.1"], { value: { version: "1.0.0", raw: "1.0.0" } }],
    ["coerce", ["99999999999999999.1", { includePrerelease: true }], { value: { version: "1.0.0", raw: "1.0.0" } }],
    ["coerce", ["99999999999999999.1", { rtl: true }], { value: { version: "1.0.0", raw: "1.0.0" } }],
    ["coerce", ["99999999999999999.1", { rtl: true, includePrerelease: true }], { value: { version: "1.0.0", raw: "1.0.0" } }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // inc: the identifier and identifierBase arguments, an identifier in the options' place, and the Error inc() throws
  test.each([
    ["inc", ["3.2.2", "prerelease", { loose: true }], { value: "3.2.3-0" }],
    ["inc", ["3.2.2", "prerelease", { loose: true }, undefined], { value: "3.2.3-0" }],
    ["inc", ["3.2.2", "prerelease", "beta"], { value: "3.2.3-beta.0" }],
    ["inc", ["1.2.3-beta.1", "prerelease", "beta", false], { value: "1.2.3-beta.2" }],
    ["inc", ["1.2.3-beta", "prerelease", "beta", false], { value: null }],
    ["inc", ["1.2.3", "premajor", "rc", "1"], { value: "2.0.0-rc.1" }],
    ["inc", ["1.2.3", "prepatch", "", false], { value: null }],
    ["inc", ["1.2.3", "preminor", "a b"], { value: null }],
    ["inc", ["1.2.3-1", "release"], { value: "1.2.3" }],
    ["inc", ["1.2.3", "release"], { value: null }],
    ["inc", ["1.2.3-alpha.1", "pre", "alpha"], { value: "1.2.3-alpha.2" }],
    ["inc", ["1.2.3-alpha.x", "prerelease", "alpha"], { value: "1.2.3-alpha.0" }],
    ["inc", ["1.2.3", "foo"], { value: null }],
    ["SemVer#inc", [["3.2.2"], ["foo"]], { error: "Error", message: "invalid increment argument: foo" }],
    ["SemVer#inc", [["1.2.3"], ["release"]], { error: "Error", message: "version 1.2.3 is not a prerelease" }],
    ["SemVer#inc", [["1.2.3+b"], ["patch"]], { value: { version: "1.2.4", raw: "1.2.4+b" } }],
    ["SemVer#inc", [["1.2.3-beta"], ["prerelease", "beta", false]], { error: "Error", message: "invalid increment argument: identifier already exists" }],
    ["SemVer#inc", [["1.2.3"], ["prepatch", "01"]], { error: "Error", message: "invalid identifier: 01" }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // comparators: an invalid one, test and intersects, and the version a range reads
  test.each([
    ["Comparator#test", [[""], ["version 3.9007199254740990.11.4.5"]], { value: true }],
    ["Comparator#test", [[">0.0.0"], ["bad"]], { value: false }],
    ["Comparator#test", [["<1.2.3", { loose: true }], ["=1.2.2"]], { value: true }],
    ["Comparator#test", [["=14.2.2" + "a".repeat(250), { loose: true }], ["1.2.3"]], { value: false }],
    ["Comparator#intersects", [[">2.3.0" + "a".repeat(250), { loose: true }], [">1.2.3"]], { error: "TypeError", message: "a Comparator is required" }],
    ["Comparator#intersects", [[">1.2.3"], ["<2"]], { error: "TypeError", message: "a Comparator is required" }],
    ["new Comparator", [">=1.2.3-0", { includePrerelease: true }], { value: { value: ">=1.2.3-0" } }],
    ["Range#test", [["^1.20.9", { loose: true }], ["4.2.3-" + "a".repeat(260)]], { value: false }],
    ["satisfies", ["24.2.0" + "a".repeat(260), "*", { loose: true }], { value: false }],
    ["maxSatisfying", [["1.2.3", "1.2.4", "v1.2.4"], "^1.2.3", { loose: true }], { value: "1.2.4" }],
    ["minSatisfying", [["1.2.4", "1.2.3", "v1.2.3"], "^1.2.3", { loose: true }], { value: "1.2.3" }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // the functions over ranges: invalid ranges throw node-semver's message, and hilo must be < or >
  test.each([
    ["minVersion", ["1.2.3 | 1.2.4"], { error: "TypeError", message: "Invalid comparator: |" }],
    ["minVersion", ["^ 23"], { value: { version: "23.0.0", raw: "23.0.0" } }],
    ["minVersion", [">=", { loose: true }], { error: "TypeError", message: "Invalid SemVer Range: >=" }],
    ["minVersion", [" ", { loose: true }], { value: { version: "0.0.0", raw: "0.0.0" } }],
    ["minVersion", [">1.2.3-beta"], { value: { version: "1.2.3-beta.0", raw: "1.2.3-beta.0" } }],
    ["minVersion", ["<1.2.3"], { value: { version: "0.0.0", raw: "0.0.0" } }],
    ["minVersion", [">=1.2.3 <1.2.3"], { value: null }],
    ["toComparators", ["1.2.3 | 1.2.4"], { error: "TypeError", message: "Invalid comparator: |" }],
    ["toComparators", [">=", { loose: true }], { error: "TypeError", message: "Invalid SemVer Range: >=" }],
    ["gtr", ["1.2.3", ">="], { error: "TypeError", message: "Invalid comparator: >=" }],
    ["gtr", ["3.0.0", "^1.2.3"], { value: true }],
    ["ltr", ["1.0.0", "^1.2.3"], { value: true }],
    ["ltr", ["1.0.0", "1.X.23"], { error: "TypeError", message: "Invalid comparator: 1.X.23" }],
    ["outside", ["1.0.0", "<*", "x"], { error: "TypeError", message: "Must provide a hilo val of \"<\" or \">\"" }],
    ["outside", ["1.0.0", "^1.2.3", "<"], { value: true }],
    ["outside", ["1.0.0", "<*", "<", { loose: true, includePrerelease: true }], { value: false }],
    ["intersects", [">=", "1.2.3"], { error: "TypeError", message: "Invalid comparator: >=" }],
    ["intersects", ["^1.2.3", ">=1.9 <1.10"], { value: true }],
    ["subset", [">=", "1.2.3"], { error: "TypeError", message: "Invalid comparator: >=" }],
    ["subset", ["^1.2.3", "^1"], { value: true }],
    ["subset", ["^1.2.3-beta", "^1", { includePrerelease: true }], { value: true }],
    ["subset", ["1.2.3 - 2", ">=1.0.0 <3"], { value: true }],
    ["simplifyRange", [["1.0.0", "1.1.0", "2.0.0"], ">=1.0.0 <2"], { value: "<=1.1.0" }],
    ["simplifyRange", [["1.0.0", "2.0.0", undefined], ">=2.0.0"], { value: "2.0.0" }],
    ["simplifyRange", [["1.0.0", "2.0.0"], "~>=v*"], { value: "*" }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });
});
