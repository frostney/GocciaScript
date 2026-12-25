/*---
description: >
  In a function body that warning mode skips, a `/` divides after an operand
  and begins a regular expression after a token that ends none: an operator,
  the `}` of a block, the `)` of a statement's head and keywords such as
  `typeof`. After the `}` of a function expression it divides, and after a
  function declaration's it begins one. A property named `debugger` is no
  statement. The code after the body runs.
features: [parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("a skipped body reads a slash by the token before it", () => {
  test("a division ends the body on its line", () => {
    function f() { const a = 4 / 2 }
    const after = 2 / 2;
    expect(after).toBe(1);
  });

  test("a regular expression after a block and after a statement's head", () => {
    function f(s) {
      if (s) {} /}/.test(s);
      if (s) /}/.test(s);
      return 4 / 2;
    }
    const after = "}";
    expect(after).toBe("}");
  });

  test("a regular expression after keywords that take an operand", () => {
    function f(s) {
      const t = typeof /}/;
      void /}/;
      const n = !/}/.test(s);
      switch (s) { case /}/: break; }
      return 4 / 2;
    }
    const after = 6 / 3;
    expect(after).toBe(2);
  });

  test("a division after each kind of operand", () => {
    function f(a, o) {
      const x = {} / 2;
      const y = [a][0] / 2;
      const z = o.m() / 2;
      const w = `t` / 2;
      const v = a++ / 2;
      const u = this / 2;
      const t = "}" / 2;
      return x + y + z + w + v + u + t;
    }
    const after = 9 / 3;
    expect(after).toBe(3);
  });

  test("nested functions, arrows and a class", () => {
    function f() {
      const g = (x) => x / 2;
      function h() { return 8 / 4 }
      class C { #a = 1 / 2; m() { return /}/.source } static { this.b = 2 / 1 } }
      return g(4) / h();
    }
    const after = 14 / 7;
    expect(after).toBe(2);
  });

  test("the } of a function expression ends an operand, and a declaration's a statement", () => {
    function f(x) {
      const g = function () {} / 2;
      const h = [async function () {} / 2, function* () {} / 2];
      function k() {}
      /}/.test(x);
      return g;
    }
    const after = 16 / 8;
    expect(after).toBe(2);
  });

  test("a property named debugger divides", () => {
    const o = { debugger: 4 };
    let n = 0;
    while (o.debugger / 2 > 3) { n++; }
    function f() { return o.debugger / 2 + o?.debugger / 2; }
    const after = 18 / 9;
    expect(n).toBe(0);
    expect(after).toBe(2);
  });
});
