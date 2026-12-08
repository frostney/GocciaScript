/*---
description: >
  Unsupported features (for, while, do...while, var, function, with, ==, !=,
  labels) are parsed as warnings/no-ops when warning-unsupported-features is
  enabled. Code after skipped statements must still execute correctly, even
  when the unsupported statement contains nested parentheses or complex
  expressions.
features: [parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("unsupported features are skipped in warning mode", () => {
  test("code after skipped for loop executes", () => {
    let x = 1;
    for (let i = 0; i < 10; i++) { x = 99; }
    expect(x).toBe(1);
  });

  test("code after skipped for-in loop executes", () => {
    let x = 1;
    for (const key in { a: 1 }) { x = 99; }
    expect(x).toBe(1);
  });

  test("code after skipped for-in assignment target loop executes", () => {
    let x = 1;
    let key;
    for (key in { a: 1 }) { x = 99; }
    expect(x).toBe(1);
    expect(key).toBe(undefined);
  });

  test("for loop with nested parentheses is skipped correctly", () => {
    let x = 1;
    for (let i = Math.max(0, 1); i < Math.min(10, 20); i++) { x = 99; }
    expect(x).toBe(1);
  });

  test("for loop with function call in condition is skipped", () => {
    let x = 1;
    const arr = [1, 2, 3];
    for (let i = 0; i < arr.indexOf(2); i++) { x = 99; }
    expect(x).toBe(1);
  });

  test("for loop with interpolated template literal in block body is skipped", () => {
    const obj = {};
    for (let level = 0; level < 2; level++) {
      obj[`u${level}`] = level;
    }
    expect(Object.keys(obj).length).toBe(0);
  });

  test("for loop with interpolated template literal in non-block body is skipped", () => {
    const obj = {};
    for (let i = 0; i < 2; i++) obj[`u${i}`] = i;
    expect(Object.keys(obj).length).toBe(0);
  });

  test("for loop with interpolated template literal in its header is skipped", () => {
    let x = 1;
    for (let i = `s${0}`.length; i < 2; i++) { x = 99; }
    expect(x).toBe(1);
  });

  test("for loop with nested interpolated template literals is skipped", () => {
    const parts = [];
    for (let i = 0; i < 2; i++) { parts.push(`a${`b${i}c`}d`); }
    expect(parts.length).toBe(0);
  });

  test("code after skipped while loop executes", () => {
    let x = 1;
    while (x < 10) { x = 99; }
    expect(x).toBe(1);
  });

  test("while loop with nested parentheses is skipped correctly", () => {
    let x = 1;
    while (Math.max(x, 0) < 10) { x = 99; }
    expect(x).toBe(1);
  });

  test("while loop with non-block if-else body is skipped correctly", () => {
    let x = 1;
    while (x < 10) if (x === 1) x = 99; else x = 100;
    x = 2;
    expect(x).toBe(2);
  });

  test("code after skipped do...while executes", () => {
    let x = 1;
    do { x = 99; } while (x < 10);
    expect(x).toBe(1);
  });

  test("do...while with nested parentheses is skipped correctly", () => {
    let x = 1;
    do { x = 99; } while (Math.max(x, 0) < 10);
    expect(x).toBe(1);
  });

  test("do...while with non-block if-else body is skipped correctly", () => {
    let x = 1;
    do if (x === 1) x = 99; else x = 100; while (x < 10);
    x = 2;
    expect(x).toBe(2);
  });

  test("code after skipped var declaration executes", () => {
    let x = 1;
    var y = 42;
    expect(x).toBe(1);
    expect(typeof y).toBe("undefined");
  });

  test("code after skipped var with non-null division executes", () => {
    const o = { n: 8 };
    let x = 1;
    var a = o.n! / 2;
    x = 2;
    expect(x).toBe(2);
  });

  test("skipped var with non-null division without semicolon skips to the next semicolon", () => {
    const o = { n: 8 };
    let x = 1;
    var a = o.n! / 2
    x = 2;
    expect(x).toBe(1);
  });

  test("multiple unsupported statements in sequence", () => {
    let x = 1;
    for (let i = 0; i < 10; i++) { x = 99; }
    while (x < 10) { x = 99; }
    do { x = 99; } while (x < 10);
    with ({ x: 99 }) { x = 99; }
    var z = 42;
    expect(x).toBe(1);
  });

  test("with statement is skipped without compat-non-strict-mode", () => {
    let x = 1;
    let called = false;
    const source = () => {
      called = true;
      return { x: 99 };
    };
    with (source()) { x = 99; }
    expect(called).toBe(false);
    expect(x).toBe(1);
  });

  test("function declaration is skipped", () => {
    let x = 1;
    function foo() { x = 99; }
    expect(x).toBe(1);
    expect(typeof foo).toBe("undefined");
  });

  test("named function declaration with parameters is skipped", () => {
    let x = 1;
    function add(a, b) { return a + b; }
    expect(x).toBe(1);
    expect(typeof add).toBe("undefined");
  });

  test("function expression evaluates to undefined", () => {
    const fn = function() { return 42; };
    expect(fn).toBe(undefined);
  });

  test("named function expression evaluates to undefined", () => {
    const fn = function myFunc(a, b) { return a + b; };
    expect(fn).toBe(undefined);
  });

  test("generator function declaration is skipped", () => {
    let x = 1;
    function* gen() { x = 99; }
    expect(x).toBe(1);
    expect(typeof gen).toBe("undefined");
  });

  test("generator function expression evaluates to undefined", () => {
    const fn = function*() { yield 1; };
    expect(fn).toBe(undefined);
  });

  test("code after function declaration continues correctly", () => {
    let x = 1;
    function ignored() { x = 99; }
    x = 2;
    expect(x).toBe(2);
  });

  test("== (loose equality) evaluates to undefined", () => {
    const a = 1;
    const b = 1;
    const result = a == b;
    expect(result).toBe(undefined);
  });

  test("!= (loose inequality) evaluates to undefined", () => {
    const a = 1;
    const b = 2;
    const result = a != b;
    expect(result).toBe(undefined);
  });

  test("== in if condition is falsy", () => {
    let x = 1;
    if (1 == 1) { x = 99; }
    expect(x).toBe(1);
  });

  test("!= in if condition is falsy", () => {
    let x = 1;
    if (1 != 2) { x = 99; }
    expect(x).toBe(1);
  });

  test("multiple unsupported features together", () => {
    let x = 1;
    function ignored() { x = 99; }
    for (let i = 0; i < 10; i++) { x = 99; }
    var z = 42;
    x = 2;
    expect(x).toBe(2);
  });

  test("labeled statement skips the label but executes the statement", () => {
    let x = 1;
    myLabel: x = 2;
    expect(x).toBe(2);
  });

  test("label on a skipped for loop", () => {
    let x = 1;
    outer: for (let i = 0; i < 10; i++) { x = 99; }
    expect(x).toBe(1);
  });

  test("label on a block statement", () => {
    let x = 1;
    myLabel: {
      x = 2;
    }
    expect(x).toBe(2);
  });

  test("code after labeled statement continues correctly", () => {
    let x = 1;
    myLabel: x = 2;
    const y = x + 1;
    expect(y).toBe(3);
  });
});
