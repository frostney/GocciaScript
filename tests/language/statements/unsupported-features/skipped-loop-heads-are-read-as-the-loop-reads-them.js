/*---
description: >
  Warning mode reads a loop's head as the loop options and --compat-var read
  it, and then skips a loop of a kind that is off, or one whose head declares
  with `var`, as a whole: whatever its head's first token, and whether it
  declares with `var`, `let`, `const` or `using`, or starts with a target or
  an expression. Its body does not run, and the code after it does.
features: [parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("a skipped loop's head is read as the loop reads it", () => {
  test("a for(;;) loop whose head declares with var", () => {
    let ran = 0;
    for (var i = 0; i < 2; i++) ran++;
    for (var j = 8 / 2, k = /;/.source; j < 9; j++) { ran++; }
    const after = 4 / 2;
    expect(ran).toBe(0);
    expect(after).toBe(2);
  });

  test("a for-of loop whose head declares with var", () => {
    let ran = 0;
    for (var x of [1, 2]) ran++;
    for (var [y] of [[1]]) { ran++; }
    for (var { z } of [{ z: 1 }]) ran += z;
    expect(ran).toBe(0);
    expect(typeof x).toBe("undefined");
  });

  test("a for-in loop whose head declares with var", () => {
    let ran = 0;
    for (var k in { a: 1 }) ran++;
    for (var [m] in { b: 2 }) { ran++; }
    expect(ran).toBe(0);
  });

  test("a for(;;) loop whose head starts with a prefix operator", () => {
    let x = 0;
    let ran = 0;
    for (++x; x < 2; x++) ran++;
    for (!x; x < 2; x++) ran++;
    for (-x; x < 2; x++) ran++;
    for (typeof x; x < 2; x++) ran++;
    for (!/;/.test(";"); ran < 1; ran++) {}
    expect(x).toBe(0);
    expect(ran).toBe(0);
  });

  test("a for(;;) loop whose head declares a binding named of with using", () => {
    let ran = 0;
    for (using of = null; ran < 1; ) { ran++; }
    expect(ran).toBe(0);
  });

  test("an asynchronous for(;;) head and a for await of loop with a var head", async () => {
    let ran = 0;
    for (await 1; ran < 1; ) ran++;
    for await (var v of [1]) ran++;
    expect(ran).toBe(0);
  });

  test("a labelled loop with a var head, and loops nested in a skipped head", () => {
    let ran = 0;
    outer: for (var i = 0; i < 2; i++) { ran++; continue outer; }
    for (let f = () => { for (var q of [1]) ran++; return 1; }; f() < 0; ) {}
    expect(ran).toBe(0);
  });

  test("code after each skipped loop runs, a regular expression and a division included", () => {
    let ran = 0;
    for (var a = 0; a < 1; a++) ran++;
    /;/.test(";") && ran--;
    for (var b of [1]) ran++;
    const after = [ran][0] / 2;
    expect(after).toBe(-0.5);
  });
});
