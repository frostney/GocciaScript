/*---
description: Arrow functions whose parameter defaults and patterns hold further parenthesized groups, arrows, patterns and literals
features: [arrow-function, default-parameters, destructuring-binding, template-literals, regexp]
---*/

// At each '(' the parser looks ahead to decide whether it opens an arrow
// function's parameters. The look-ahead of an outer group passes every group
// nested in it, and a later look-ahead at an inner '(' may step over a group
// it has passed before. These check that every inner group still reads the
// way it does on its own.

describe("arrow defaults that hold arrow defaults", () => {
  test("an arrow default holds an arrow with a default of its own", () => {
    const f = (a = (b = 2) => b * 10) => a();
    expect(f()).toBe(20);
  });

  test("three arrow defaults nest inside one another", () => {
    const f = (a = (b = (c = 3) => c + 1) => b() * 2) => a();
    expect(f()).toBe(8);
  });

  test("a later parameter follows a nested arrow default", () => {
    const f = (a = (b = 1) => b, c = 5) => a() + c;
    expect(f()).toBe(6);
  });

  test("an async arrow default holds an arrow default", async () => {
    const f = async (a = async (b = 4) => b) => (await a()) + 1;
    expect(await f()).toBe(5);
  });
});

describe("parenthesized groups in a default that are not arrows", () => {
  test("a parenthesized comma expression stays an expression", () => {
    const f = (a = (1, 2)) => a;
    expect(f()).toBe(2);
  });

  test("a parenthesized assignment stays an assignment", () => {
    let b = 0;
    const f = (a = (b = 3)) => a + b;
    expect(f()).toBe(6);
  });

  test("a group that reads like parameters until its last token stays an expression", () => {
    const b = 1;
    let c = 0;
    const f = (a = (b, c = 2) + 1) => [a, c];
    expect(f()).toEqual([3, 2]);
  });

  test("a call of a nested arrow divided after its closing parenthesis", () => {
    const f = (a = ((b = 8) => b)() / 2) => a;
    expect(f()).toBe(4);
  });

  test("a parenthesized group divided inside a nested default", () => {
    const f = (a = (b = (6) / 3) => b) => a();
    expect(f()).toBe(2);
  });
});

describe("patterns and literals in nested defaults", () => {
  test("an object pattern default holds an arrow with a default", () => {
    const f = ({ a = (b = 7) => b } = {}) => a();
    expect(f()).toBe(7);
  });

  test("an array pattern default holds an arrow with a pattern parameter", () => {
    const f = ([a = ([b = 9]) => b] = []) => a([]);
    expect(f()).toBe(9);
  });

  test("an object literal in a default holds a parenthesized arrow", () => {
    const f = (a = { g: (b = 2) => b + 1 }) => a.g();
    expect(f()).toBe(3);
  });

  test("an object literal in a default holds a parenthesized value", () => {
    const f = (a = { b: (4) }) => a.b;
    expect(f()).toBe(4);
  });

  test("an array literal in a default holds a parenthesized arrow", () => {
    const f = (a = [((b = 5) => b)]) => a[0]();
    expect(f()).toBe(5);
  });

  test("a parenthesized object literal used as an assignment target in a default", () => {
    let x = 0;
    const f = (a = ({ b: x } = { b: 6 })) => [a.b, x];
    expect(f()).toEqual([6, 6]);
  });
});

describe("regular expressions and templates in nested defaults", () => {
  test("a regular expression with a parenthesis inside a nested default", () => {
    const f = (a = (b = /[)]/) => b.source) => a();
    expect(f()).toBe("[)]");
  });

  test("a template substitution holding an arrow inside a nested default", () => {
    const f = (a = (b = `${((c = 2) => c)()}`) => b) => a();
    expect(f()).toBe("2");
  });

  test("a template with no substitution beside a nested arrow default", () => {
    const f = (a = (b = `)`) => b + "(") => a();
    expect(f()).toBe(")(");
  });
});
