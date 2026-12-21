/*---
description: >
  Function.prototype.toString() preserves raw U+FFFF and U+FFFE in function
  declarations, function expressions, async functions, and generators.
  This file holds both noncharacters as raw UTF-8 bytes, not as escapes.
features: [Function.prototype.toString, compat-function]
---*/

describe("Function.prototype.toString with raw noncharacters", () => {
  test("function declaration preserves raw U+FFFF and U+FFFE", () => {
    function fn() { return "￿￾"; }
    expect(fn.toString()).toBe(`function fn() { return "${String.fromCharCode(0xffff, 0xfffe)}"; }`);
  });

  test("function expression preserves raw U+FFFF and U+FFFE", () => {
    const fn = function () { return "￿￾"; };
    expect(fn.toString()).toBe(`function () { return "${String.fromCharCode(0xffff, 0xfffe)}"; }`);
  });

  test("async function declaration preserves raw U+FFFF and U+FFFE", () => {
    async function fn() { return "￿￾"; }
    expect(fn.toString()).toBe(`async function fn() { return "${String.fromCharCode(0xffff, 0xfffe)}"; }`);
  });

  test("generator function declaration preserves raw U+FFFF and U+FFFE", () => {
    function* fn() { yield "￿￾"; }
    expect(fn.toString()).toBe(`function* fn() { yield "${String.fromCharCode(0xffff, 0xfffe)}"; }`);
  });

  test("async generator function declaration preserves raw U+FFFF and U+FFFE", () => {
    async function* fn() { yield "￿￾"; }
    expect(fn.toString()).toBe(`async function* fn() { yield "${String.fromCharCode(0xffff, 0xfffe)}"; }`);
  });

  test("function declaration preserves accented and astral characters", () => {
    function fn() { return "é😀"; }
    expect(fn.toString()).toBe(`function fn() { return "é😀"; }`);
  });
});
