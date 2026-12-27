/*---
description: goccia:semver joins an operator to the version after it, with or without spaces, as node-semver does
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

describe("semver operator spacing (#3497)", () => {
  // the rows of #3497: an operator a space separates from its version still applies to it
  test.each([
    ["satisfies", ["1.2.3", "> 1.2.3"], { value: false }],
    ["satisfies", ["1.2.4", "> 1.2.3"], { value: true }],
    ["validRange", [">= 1.2.3 < 2.0.0"], { value: ">=1.2.3 <2.0.0" }],
    ["validRange", ["^ 1.2.3"], { value: ">=1.2.3 <2.0.0-0" }],
    ["validRange", ["~ 1.2.3"], { value: ">=1.2.3 <1.3.0-0" }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // each operator, with no space, one space, several, a tab and a no-break space before the version
  test.each([
    ["validRange", [">1.2.3"], { value: ">1.2.3" }],
    ["validRange", ["> 1.2.3"], { value: ">1.2.3" }],
    ["validRange", [">   1.2.3"], { value: ">1.2.3" }],
    ["validRange", [">\u00091.2.3"], { value: ">1.2.3" }],
    ["validRange", [">\u00a01.2.3"], { value: ">1.2.3" }],
    ["validRange", [">=1.2.3"], { value: ">=1.2.3" }],
    ["validRange", [">= 1.2.3"], { value: ">=1.2.3" }],
    ["validRange", [">=   1.2.3"], { value: ">=1.2.3" }],
    ["validRange", [">=\u00091.2.3"], { value: ">=1.2.3" }],
    ["validRange", [">=\u00a01.2.3"], { value: ">=1.2.3" }],
    ["validRange", ["<1.2.3"], { value: "<1.2.3" }],
    ["validRange", ["< 1.2.3"], { value: "<1.2.3" }],
    ["validRange", ["<   1.2.3"], { value: "<1.2.3" }],
    ["validRange", ["<\u00091.2.3"], { value: "<1.2.3" }],
    ["validRange", ["<\u00a01.2.3"], { value: "<1.2.3" }],
    ["validRange", ["<=1.2.3"], { value: "<=1.2.3" }],
    ["validRange", ["<= 1.2.3"], { value: "<=1.2.3" }],
    ["validRange", ["<=   1.2.3"], { value: "<=1.2.3" }],
    ["validRange", ["<=\u00091.2.3"], { value: "<=1.2.3" }],
    ["validRange", ["<=\u00a01.2.3"], { value: "<=1.2.3" }],
    ["validRange", ["=1.2.3"], { value: "1.2.3" }],
    ["validRange", ["= 1.2.3"], { value: "1.2.3" }],
    ["validRange", ["=   1.2.3"], { value: "1.2.3" }],
    ["validRange", ["=\u00091.2.3"], { value: "1.2.3" }],
    ["validRange", ["=\u00a01.2.3"], { value: "1.2.3" }],
    ["validRange", ["~1.2.3"], { value: ">=1.2.3 <1.3.0-0" }],
    ["validRange", ["~ 1.2.3"], { value: ">=1.2.3 <1.3.0-0" }],
    ["validRange", ["~   1.2.3"], { value: ">=1.2.3 <1.3.0-0" }],
    ["validRange", ["~\u00091.2.3"], { value: ">=1.2.3 <1.3.0-0" }],
    ["validRange", ["~\u00a01.2.3"], { value: ">=1.2.3 <1.3.0-0" }],
    ["validRange", ["~>1.2.3"], { value: ">=1.2.3 <1.3.0-0" }],
    ["validRange", ["~> 1.2.3"], { value: ">=1.2.3 <1.3.0-0" }],
    ["validRange", ["~>   1.2.3"], { value: ">=1.2.3 <1.3.0-0" }],
    ["validRange", ["~>\u00091.2.3"], { value: ">=1.2.3 <1.3.0-0" }],
    ["validRange", ["~>\u00a01.2.3"], { value: ">=1.2.3 <1.3.0-0" }],
    ["validRange", ["^1.2.3"], { value: ">=1.2.3 <2.0.0-0" }],
    ["validRange", ["^ 1.2.3"], { value: ">=1.2.3 <2.0.0-0" }],
    ["validRange", ["^   1.2.3"], { value: ">=1.2.3 <2.0.0-0" }],
    ["validRange", ["^\u00091.2.3"], { value: ">=1.2.3 <2.0.0-0" }],
    ["validRange", ["^\u00a01.2.3"], { value: ">=1.2.3 <2.0.0-0" }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });

  // two comparators, a partial version after the operator, an alternative, and loose mode
  test.each([
    ["validRange", ["> 1.2.3 < 1.2.5"], { value: ">1.2.3 <1.2.5" }],
    ["satisfies", ["1.2.4", "> 1.2.3 < 1.2.5"], { value: true }],
    ["satisfies", ["1.2.5", "> 1.2.3 < 1.2.5"], { value: false }],
    ["validRange", ["^ 1.2"], { value: ">=1.2.0 <2.0.0-0" }],
    ["validRange", ["~> 1"], { value: ">=1.0.0 <2.0.0-0" }],
    ["validRange", [">= 1.x"], { value: ">=1.0.0" }],
    ["validRange", ["< 2 || > 3"], { value: "<2.0.0-0||>=4.0.0" }],
    ["validRange", ["~ 1.2.3 ^ 1.2.4"], { value: ">=1.2.3 <1.3.0-0 >=1.2.4 <2.0.0-0" }],
    ["validRange", ["> = 1.2.3"], { value: null }],
    ["validRange", [">= v1.2.3", { loose: true }], { value: ">=1.2.3" }],
    ["validRange", ["< =1.2.3", { loose: true }], { value: "<=1.2.3" }],
    ["toComparators", ["> 1.2.3 <= 2"], { value: [[">1.2.3", "<3.0.0-0"]] }],
    ["new Comparator", ["> 1.2.3"], { value: { value: ">1.2.3" } }],
  ])("%s(%j)", (fn, args, expected) => {
    expect(answer(fn, args)).toEqual(expected);
  });
});
