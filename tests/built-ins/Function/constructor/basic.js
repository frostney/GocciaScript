/*---
description: Function constructor basic usage
features: [Function, unsafe-function-constructor]
---*/

describe("Function constructor", () => {
  test("no arguments creates empty function", () => {
    const f = new Function();
    expect(typeof f).toBe("function");
    expect(f()).toBe(undefined);
  });

  test("body-only argument", () => {
    const f = new Function("return 42");
    expect(f()).toBe(42);
  });

  test("single parameter and body", () => {
    const f = new Function("a", "return a");
    expect(f(5)).toBe(5);
  });

  test("two parameters and body", () => {
    const f = new Function("a", "b", "return a + b");
    expect(f(2, 3)).toBe(5);
  });

  test("multiple parameters and body", () => {
    const f = new Function("a", "b", "c", "return a + b + c");
    expect(f(1, 2, 3)).toBe(6);
  });

  test("comma-separated params in single string", () => {
    const f = new Function("a, b", "return a + b");
    expect(f(10, 20)).toBe(30);
  });

  test("Function() without new is equivalent", () => {
    const f = Function("a", "return a * 2");
    expect(f(5)).toBe(10);
  });

  test("body with multiple statements", () => {
    const f = new Function("a", "const x = a * 2; return x + 1");
    expect(f(10)).toBe(21);
  });

  test("dynamic source preserves lone surrogate code units", () => {
    const surrogate = String.fromCharCode(0xD800);
    const body = "return /" + surrogate + "/.source.charCodeAt(0)";
    expect(Function(body)()).toBe(0xD800);
  });

  test("dynamic body preserves U+FFFF", () => {
    const fn = new Function('return "\uFFFF"');
    const result = fn();
    expect(result.length).toBe(1);
    expect(result.charCodeAt(0)).toBe(0xffff);
    expect(fn.toString().includes("\uFFFF")).toBe(true);
  });

  test("dynamic body preserves U+FFFE", () => {
    const fn = new Function('return "\uFFFE"');
    const result = fn();
    expect(result.length).toBe(1);
    expect(result.charCodeAt(0)).toBe(0xfffe);
    expect(fn.toString().includes("\uFFFE")).toBe(true);
  });

  test("dynamic parameter default and body preserve U+FFFF and U+FFFE", () => {
    const fn = new Function('prefix = "\uFFFF"', 'return prefix + "\uFFFE"');
    const result = fn();
    expect(result).toBe("\uFFFF\uFFFE");
    expect(fn.toString().includes('prefix = "\uFFFF"')).toBe(true);
  });

  test("dynamic body preserves lone surrogate in its source text", () => {
    const surrogate = String.fromCharCode(0xd800);
    const fn = new Function('return "' + surrogate + '"');
    expect(fn().charCodeAt(0)).toBe(0xd800);
    expect(fn.toString().includes(surrogate)).toBe(true);
  });

  test("dynamic body call error preserves lone surrogate in callee text", () => {
    const surrogate = String.fromCharCode(0xd800);
    const fn = new Function('const o = {}; o["' + surrogate + '"]();');
    let caught = null;
    try {
      fn();
    } catch (error) {
      caught = error;
    }
    expect(caught instanceof TypeError).toBe(true);
    expect(caught.message).toBe(`o["${surrogate}"] is not a function`);
  });

  test("dynamic body preserves accented and astral characters", () => {
    const fn = new Function('return "\u00e9\u{1F600}"');
    expect(fn()).toBe("\u00e9\u{1F600}");
    expect(fn.toString().includes("\u00e9\u{1F600}")).toBe(true);
  });

  test("dynamic body still rejects a closing brace that escapes the FunctionBody", () => {
    expect(() => new Function("return 1; } function extra() {")).toThrow(SyntaxError);
  });
});
