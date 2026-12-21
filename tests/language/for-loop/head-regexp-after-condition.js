/*---
description: A for-of loop, a for await loop and a for(init; test; update) loop run when a function in the head holds a regular expression directly after the condition of an if statement, whatever closing brackets or semicolon that regular expression holds (ES2026 §14.7.4, §14.7.5). The for-of loop whose target holds the semicolon was a SyntaxError before #3067; the other tests are guards: their loops ran before, and they hold in place that such a regular expression gets no loop refused or read as another kind of loop
features: [compat-traditional-for-loop, for-of, async-iteration]
---*/

describe("a for head holding a regular expression after an if condition", () => {
  test("a for-of target whose expression holds a closing bracket", () => {
    const o = [0];
    for (o[(() => { if (true) /]/.test(""); return 0; })()] of [7]) {}
    expect(o[0]).toBe(7);
  });

  test("a for-of target whose expression holds a closing brace", () => {
    const o = [0];
    for (o[(() => { if (true) /}/.test(""); return 0; })()] of [8]) {}
    expect(o[0]).toBe(8);
  });

  test("a for-of target whose expression holds a semicolon", () => {
    const o = [0];
    for (o[(() => { if (true) /;/.test(""); return 0; })()] of [9]) {}
    expect(o[0]).toBe(9);
  });

  test("a for await target whose expression holds closing brackets and a semicolon", async () => {
    const o = [0];
    for await (o[{ get k() { if (true) /]}};/.test(""); return 0; } }.k] of [6]) {}
    expect(o[0]).toBe(6);
  });

  test("a counted loop whose expression holds a closing bracket", () => {
    let n = 0;
    for (let f = () => { if (true) /]/.test(""); return 1; }, i = 0; i < f(); i++) n++;
    expect(n).toBe(1);
  });

  test("a counted loop whose expression holds a closing parenthesis", () => {
    let n = 0;
    for (let f = () => { if (true) /[)]/.test(""); return 1; }, i = 0; i < f(); i++) n++;
    expect(n).toBe(1);
  });

  test("a counted loop whose expression holds two closing braces", () => {
    let n = 0;
    for (let f = () => { if (true) /}}/.test(""); return 1; }, i = 0; i < f(); i++) n++;
    expect(n).toBe(1);
  });

  test("a counted loop whose expression holds a semicolon", () => {
    let n = 0;
    for (let f = () => { if (true) /;/.test(""); return 1; }, i = 0; i < f(); i++) n++;
    expect(n).toBe(1);
  });

  test("a loop that assigns its counter from such a function", () => {
    let n = 0;
    let i;
    for (i = (() => { if (true) /]/.test(""); return 0; })(); i < 1; i++) n++;
    expect(n).toBe(1);
  });
});
