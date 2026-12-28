/*---
description: goccia:semver reduces a range as node-semver does: a set that matches nothing, a repeated comparator and any version
features: [semver.validRange, semver.satisfies, semver.Range]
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

describe("semver range reduction (#3500)", () => {
  // the rows of #3500
  test.each([
    ["validRange", [">*"], { value: "<0.0.0-0" }],
    ["validRange", ["<*"], { value: "<0.0.0-0" }],
    ["validRange", [">=0.0.0", { includePrerelease: true }], { value: ">=0.0.0" }],
    ["validRange", ["1.2.3 ||"], { value: "*" }],
    ["validRange", ["||"], { value: "*" }],
    ["validRange", ["1.2.3 1.2.3"], { value: "1.2.3" }],
    ["validRange", ["<0.0.0-0 1"], { value: "<0.0.0-0" }],
    ["satisfies", ["1.0.0", ">*"], { value: false }],
    ["satisfies", ["1.0.0", "<*"], { value: false }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // a star after each operator, a set that matches nothing beside others, and any version beside others
  test.each([
    ["validRange", [">*"], { value: "<0.0.0-0" }],
    ["validRange", [">*", { includePrerelease: true }], { value: "<0.0.0-0" }],
    ["validRange", [">=*"], { value: "*" }],
    ["validRange", [">=*", { includePrerelease: true }], { value: "*" }],
    ["validRange", ["<*"], { value: "<0.0.0-0" }],
    ["validRange", ["<*", { includePrerelease: true }], { value: "<0.0.0-0" }],
    ["validRange", ["<=*"], { value: "*" }],
    ["validRange", ["<=*", { includePrerelease: true }], { value: "*" }],
    ["validRange", ["=*"], { value: "*" }],
    ["validRange", ["=*", { includePrerelease: true }], { value: "*" }],
    ["validRange", [">x"], { value: "<0.0.0-0" }],
    ["validRange", [">x", { includePrerelease: true }], { value: "<0.0.0-0" }],
    ["validRange", ["<X"], { value: "<0.0.0-0" }],
    ["validRange", ["<X", { includePrerelease: true }], { value: "<0.0.0-0" }],
    ["validRange", [">=0.0.0"], { value: "*" }],
    ["validRange", [">=0.0.0", { includePrerelease: true }], { value: ">=0.0.0" }],
    ["validRange", ["<0.0.0"], { value: "<0.0.0" }],
    ["validRange", ["<0.0.0", { includePrerelease: true }], { value: "<0.0.0" }],
    ["validRange", ["<0.0.0-0"], { value: "<0.0.0-0" }],
    ["validRange", ["<0.0.0-0", { includePrerelease: true }], { value: "<0.0.0-0" }],
    ["validRange", ["<0.0.0-0 || 1.2.3"], { value: "1.2.3" }],
    ["validRange", ["<0.0.0-0 || <0.0.0-0"], { value: "<0.0.0-0" }],
    ["validRange", ["* || 1.2.3"], { value: "*" }],
    ["validRange", ["1.2.3 || *"], { value: "*" }],
    ["validRange", ["1.2.3 || 1.2.3"], { value: "1.2.3||1.2.3" }],
    ["validRange", [">=1.2.3 >=1.2.3 <2"], { value: ">=1.2.3 <2.0.0-0" }],
    ["validRange", ["x 1.2.3"], { value: "1.2.3" }],
    ["validRange", [">=0.0.0 1.2.3"], { value: "1.2.3" }],
    ["validRange", ["1.2.3 || ||"], { value: "*" }],
    ["toComparators", ["1.2.3 1.2.3 || *"], { value: [[""]] }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // the functions that read the same ranges answer from the reduced range
  test.each([
    ["intersects", [">*", "1.2.3"], { value: false }],
    ["intersects", ["<*", "*"], { value: true }],
    ["subset", [">*", "1.2.3"], { value: false }],
    ["subset", ["1.2.3", ">*"], { value: false }],
    ["subset", [" ", "1.2.3"], { value: false }],
    ["minVersion", [">*"], { value: null }],
    ["minVersion", ["<0.0.0-0 || 1.2.3"], { value: { version: "1.2.3", raw: "1.2.3" } }],
    ["maxSatisfying", [["1.0.0", "2.0.0"], "<*"], { value: null }],
    ["minSatisfying", [["1.0.0", "2.0.0"], ">*"], { value: null }],
    ["gtr", ["1.0.0", ">*"], { value: true }],
    ["ltr", ["1.0.0", "<*"], { value: false }],
    ["outside", ["1.0.0", "<*", ">"], { value: true }],
    ["simplifyRange", [["1.0.0", "2.0.0"], "<*"], { value: "" }],
    ["Range#test", [[">*"], ["1.0.0"]], { value: false }],
    ["Range#test", [["<*", { includePrerelease: true }], ["0.0.0-0"]], { value: false }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });
});
