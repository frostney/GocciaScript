/*---
description: goccia:semver reads versions and ranges with node-semver's grammar, strict and loose
features: [semver.valid, semver.validRange, semver.clean, semver.SemVer]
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

describe("semver grammar (#3499)", () => {
  // the rows of #3499: text that is no version or range gives null, and loose versions node-semver takes are read
  test.each([
    ["validRange", ["-2.3.4"], { value: null }],
    ["validRange", ["1.2.3 -2.3.4"], { value: null }],
    ["validRange", ["1."], { value: null }],
    ["validRange", ["1.2-beta"], { value: null }],
    ["valid", ["1.2.3-"], { value: null }],
    ["valid", ["1.2.3+"], { value: null }],
    ["valid", ["V1.2.3"], { value: null }],
    ["valid", ["=1.2.3"], { value: null }],
    ["validRange", [">==1.2.3"], { value: null }],
    ["valid", ["01.2.3", { loose: true }], { value: "1.2.3" }],
    ["valid", ["1.2.3beta.4", { loose: true }], { value: "1.2.3-beta.4" }],
    ["validRange", ["1.2.3 foo", { loose: true }], { value: "1.2.3" }],
    ["validRange", [">1.2.3 - 2.3.4", { loose: true }], { value: ">1.2.3 2.3.4" }],
    ["validRange", ["1.2.3\u00a0- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", ["1. - 2"], { value: null }],
    ["validRange", ["1.2.3 - =2.3.4"], { value: null }],
    ["satisfies", ["9.0.0", "-2.3.4"], { value: false }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // strict and loose versions: one v in strict mode, any run of v, = and spaces in loose mode, leading zeros only in loose mode
  test.each([
    ["valid", ["v1.2.3"], { value: "1.2.3" }],
    ["valid", ["v1.2.3", { loose: true }], { value: "1.2.3" }],
    ["valid", ["vv1.2.3"], { value: null }],
    ["valid", ["vv1.2.3", { loose: true }], { value: "1.2.3" }],
    ["valid", ["=v1.2.3"], { value: null }],
    ["valid", ["=v1.2.3", { loose: true }], { value: "1.2.3" }],
    ["valid", ["= 1.2.3"], { value: null }],
    ["valid", ["= 1.2.3", { loose: true }], { value: "1.2.3" }],
    ["valid", [" 1.2.3 "], { value: "1.2.3" }],
    ["valid", [" 1.2.3 ", { loose: true }], { value: "1.2.3" }],
    ["valid", ["1.02.3"], { value: null }],
    ["valid", ["1.02.3", { loose: true }], { value: "1.2.3" }],
    ["valid", ["1.2.03"], { value: null }],
    ["valid", ["1.2.03", { loose: true }], { value: "1.2.3" }],
    ["valid", ["1.2.3-01"], { value: null }],
    ["valid", ["1.2.3-01", { loose: true }], { value: "1.2.3-1" }],
    ["valid", ["1.2.3-0a"], { value: "1.2.3-0a" }],
    ["valid", ["1.2.3-0a", { loose: true }], { value: "1.2.3-0a" }],
    ["valid", ["1.2.3--"], { value: "1.2.3--" }],
    ["valid", ["1.2.3--", { loose: true }], { value: "1.2.3--" }],
    ["valid", ["1.2.3+01"], { value: "1.2.3" }],
    ["valid", ["1.2.3+01", { loose: true }], { value: "1.2.3" }],
    ["valid", ["1.2.3+a..b"], { value: null }],
    ["valid", ["1.2.3+a..b", { loose: true }], { value: null }],
    ["valid", ["1.2"], { value: null }],
    ["valid", ["1.2", { loose: true }], { value: null }],
    ["valid", ["1.2.3.4"], { value: null }],
    ["valid", ["1.2.3.4", { loose: true }], { value: null }],
    ["valid", ["1.2.3beta"], { value: null }],
    ["valid", ["1.2.3beta", { loose: true }], { value: "1.2.3-beta" }],
    ["valid", ["1.2.3-beta.01"], { value: null }],
    ["valid", ["1.2.3-beta.01", { loose: true }], { value: "1.2.3-beta.1" }],
    ["clean", [" =v1.2.3 "], { value: "1.2.3" }],
    ["clean", ["=v1.2.3", { loose: true }], { value: "1.2.3" }],
    ["clean", ["~1.2.3"], { value: null }],
    ["new SemVer", [" 1.2.3\u0009"], { value: { version: "1.2.3", raw: " 1.2.3\u0009" } }],
    ["new SemVer", ["=1.2.3", { loose: true }], { value: { version: "1.2.3", raw: "=1.2.3" } }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // numbers above Number.MAX_SAFE_INTEGER, prerelease numbers, and texts over 256 characters
  test.each([
    ["new SemVer", ["9007199254740991.0.0"], { value: { version: "9007199254740991.0.0", raw: "9007199254740991.0.0" } }],
    ["new SemVer", ["9007199254740992.0.0"], { error: "TypeError", message: "Invalid major version" }],
    ["new SemVer", ["1.9007199254740992.0"], { error: "TypeError", message: "Invalid minor version" }],
    ["new SemVer", ["1.2.9007199254740992"], { error: "TypeError", message: "Invalid patch version" }],
    ["prerelease", ["1.2.3-9007199254740991"], { value: ["9007199254740991"] }],
    ["prerelease", ["1.2.3-9007199254740990"], { value: [9007199254740990] }],
    ["new SemVer", ["1.2.3-" + "a".repeat(251)], { error: "TypeError", message: "version is longer than 256 characters" }],
    ["new SemVer", ["1.2.3-" + "a".repeat(250)], { value: { version: "1.2.3-" + "a".repeat(250), raw: "1.2.3-" + "a".repeat(250) } }],
    ["valid", ["1." + "1".repeat(257) + ".3"], { value: null }],
    ["validRange", ["^9007199254740991.0.0"], { value: null }],
    ["validRange", ["~1.9007199254740991"], { value: null }],
    ["inc", ["9007199254740991.0.0", "major"], { value: "9007199254740992.0.0" }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // every whitespace character JavaScript's \s takes separates comparators and the sides of a hyphen range
  test.each([
    ["validRange", ["1.2.3\u0009- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u0009<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u00091.2.3\u0009"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u000a- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u000a<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u000a1.2.3\u000a"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u000b- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u000b<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u000b1.2.3\u000b"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u000c- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u000c<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u000c1.2.3\u000c"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u000d- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u000d<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u000d1.2.3\u000d"], { value: "1.2.3" }],
    ["validRange", ["1.2.3 - 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3 <2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", [" 1.2.3 "], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u00a0- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u00a0<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u00a01.2.3\u00a0"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u1680- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u1680<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u16801.2.3\u1680"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u2000- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u2000<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u20001.2.3\u2000"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u200a- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u200a<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u200a1.2.3\u200a"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u2028- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u2028<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u20281.2.3\u2028"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u2029- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u2029<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u20291.2.3\u2029"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u202f- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u202f<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u202f1.2.3\u202f"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u205f- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u205f<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u205f1.2.3\u205f"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u3000- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\u3000<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\u30001.2.3\u3000"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\ufeff- 2.3.4"], { value: ">=1.2.3 <=2.3.4" }],
    ["validRange", [">1.2.3\ufeff<2"], { value: ">1.2.3 <2.0.0-0" }],
    ["valid", ["\ufeff1.2.3\ufeff"], { value: "1.2.3" }],
    ["validRange", ["1.2.3\u0085- 2.3.4"], { value: null }],
    ["validRange", ["1.2.3\u180e<2"], { value: null }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // characters outside ASCII and lone surrogates are read as node-semver reads them, and kept in its error messages
  test.each([
    ["new SemVer", ["1.2.3-\u00e4"], { error: "TypeError", message: "Invalid Version: 1.2.3-\u00e4" }],
    ["new SemVer", ["\ud8001.2.3"], { error: "TypeError", message: "Invalid Version: \ud8001.2.3" }],
    ["new Range", ["\udbff2.22.0"], { error: "TypeError", message: "Invalid comparator: \udbff2.22.0" }],
    ["new Range", ["1.2.3 \udc00"], { error: "TypeError", message: "Invalid comparator: \udc00" }],
    ["new Comparator", [">\ud800"], { error: "TypeError", message: "Invalid comparator: >\ud800" }],
    ["valid", ["\uff11.2.3"], { value: null }],
    ["validRange", ["^\uff11"], { value: null }],
    ["new Range", ["\uffff\ufffe"], { error: "TypeError", message: "Invalid comparator: \uffff\ufffe" }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // a comparator that is not one: a doubled operator, an operator alone, and loose mode dropping it from a set of others
  test.each([
    ["new Comparator", [">>1.2.3"], { error: "TypeError", message: "Invalid comparator: >>1.2.3" }],
    ["new Comparator", ["="], { error: "TypeError", message: "Invalid comparator: =" }],
    ["new Comparator", ["=", { loose: true }], { error: "TypeError", message: "Invalid comparator: =" }],
    ["new Comparator", ["^1.2.3"], { error: "TypeError", message: "Invalid comparator: ^1.2.3" }],
    ["new Range", ["1.2.3 | 1.2.4"], { error: "TypeError", message: "Invalid comparator: |" }],
    ["new Range", [">="], { error: "TypeError", message: "Invalid comparator: >=" }],
    ["new Range", [">=", { loose: true }], { error: "TypeError", message: "Invalid SemVer Range: >=" }],
    ["validRange", ["<=>1.2.3"], { value: null }],
    ["validRange", ["1.2.3 >> 2", { loose: true }], { value: "1.2.3" }],
    ["validRange", ["foo || 1.2.3", { loose: true }], { value: "1.2.3" }],
    ["validRange", ["foo", { loose: true }], { value: null }],
    ["validRange", ["~>~1.2"], { value: null }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });
});
