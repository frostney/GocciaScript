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

  test("plain parenthesized assignment inside with leaves function unnamed", () => {
    const scope = { x: null };
    with (scope) {
      (x) = () => {};
    }

    expect(scope.x.name).toBe("");
  });

  test("parenthesized nullish coalescing assignment inside with leaves function unnamed", () => {
    const scope = { x: null };
    with (scope) {
      (x) ??= () => {};
    }

    expect(scope.x.name).toBe("");
  });
});
