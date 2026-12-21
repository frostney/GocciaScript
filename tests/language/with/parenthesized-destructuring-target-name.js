/*---
description: Parenthesized destructuring targets inside a with scope do not infer names for anonymous defaults
features: [with, destructuring, Function.name, compat-non-strict-mode]
---*/

describe("parenthesized destructuring targets inside a with scope", () => {
  test("array destructuring target leaves default unnamed", () => {
    const scope = { x: null };
    with (scope) {
      [(x) = () => {}] = [];
    }

    expect(scope.x.name).toBe("");
  });

  test("object property destructuring target leaves default unnamed", () => {
    const scope = { x: null };
    with (scope) {
      ({ p: (x) = () => {} } = {});
    }

    expect(scope.x.name).toBe("");
  });

  test("for-of destructuring target leaves default unnamed", () => {
    const scope = { x: null };
    with (scope) {
      for ([(x) = () => {}] of [[]]) {}
    }

    expect(scope.x.name).toBe("");
  });

  test("unparenthesized destructuring target inside with still infers name", () => {
    const scope = { x: null };
    with (scope) {
      [x = () => {}] = [];
    }

    expect(scope.x.name).toBe("x");
  });

  test("named class default on an unparenthesized target keeps its own name inside with", () => {
    const scope = { x: null };
    with (scope) {
      [x = class Named {}] = [];
    }

    expect(scope.x.name).toBe("Named");
  });

  test("class default with a static name member keeps that member inside with", () => {
    const scope = { x: null };
    with (scope) {
      [x = class { static name = "S"; }] = [];
    }

    expect(scope.x.name).toBe("S");
  });
});
