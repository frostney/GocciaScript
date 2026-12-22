/*---
description: Strict types check the return type of function declarations, function expressions and default exports, and leave generators, constructors and overload signatures alone
features: [types-as-comments, strict-type-enforcement, compat-function]
---*/

import checkedDefault from "./helpers/default-function-return-type.js";

function declared(value): number { return value; }
function overloaded(value: string): string;
function overloaded(value: number): number;
function overloaded(value): any { return value; }
function* values(): object { yield 1; return 2; }
async function later(): object { return 1; }

describe("function declarations and expressions", () => {
  test("a declaration", () => {
    expect(declared(1)).toBe(1);
    expect(() => declared("s")).toThrow(TypeError);
  });

  test("a hoisted declaration called before it stands", () => {
    expect(() => hoisted()).toThrow(TypeError);
    function hoisted(): number { return "s"; }
  });

  test("named and anonymous expressions", () => {
    const anonymous = function (value): number { return value; };
    const named = function self(value): number { return value > 0 ? self(value - 1) : "s"; };
    expect(anonymous(1)).toBe(1);
    expect(() => anonymous("s")).toThrow(TypeError);
    expect(() => named(3)).toThrow(TypeError);
  });

  test("a default export is checked in its own file's settings", () => {
    expect(checkedDefault(1)).toBe(1);
    expect(() => checkedDefault("s")).toThrow(TypeError);
  });

  test("only the implementation's return type counts, not an overload's", () => {
    expect(overloaded(true)).toBe(true);
  });

  test("generators and async functions return what their annotation does not describe", async () => {
    const it = values();
    expect([it.next().value, it.next().value]).toEqual([1, 2]);
    expect(await later()).toBe(1);
  });

  test("a function called with new is checked on what its body returns", () => {
    function Made(): number { this.x = 1; return this.x; }
    expect(new Made().x).toBe(1);
    expect(Made.call({})).toBe(1);
    function Empty(): object { this.x = 1; }
    expect(() => new Empty()).toThrow(TypeError);
    function Plain(): void { this.x = 1; }
    expect(new Plain().x).toBe(1);
  });
});
