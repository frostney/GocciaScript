/*---
description: >
  Warning mode reads a statement of a kind that is off as the parser reads it
  with the options of the kinds it skips on, and drops it: the statement ends
  where that parse ends it, so none of its text runs and the code after it
  does. A regular expression after the `)` of a head or the `}` of a block in
  a parameter's default, in a skipped `var`, `function`, loop or `with`
  statement, is read as one, and so is a division.
features: [parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("a skipped statement is read as the parser reads it", () => {
  test("a regular expression after a block in a skipped function's default", () => {
    function f(p = () => { if (p) {} /[/]/.test("x"); }) {}
    function g(p = () => { if (p) {} /}/.test("x"); }) {}
    function h(p = () => { function k() {} /=/.test("x"); }) {}
    const after = 4 / 2;
    expect(after).toBe(2);
  });

  test("a regular expression after an if head in a skipped var", () => {
    const hits = [];
    const H = () => { hits.push("HIT"); };
    const collect = (...c) => c;
    const r = collect(() => { var g = () => { if (1) /}}, H(), () => {{1/ - 1; }; });
    expect(r.length).toBe(1);
    expect(hits).toEqual([]);
  });

  test("the heads of loops in a skipped var", () => {
    const hits = [];
    const H = () => { hits.push("HIT"); };
    var a = () => { while (1) /}/; for (;;) /}/; for (const k in {}) /}/; with ({}) /}/; };
    H();
    expect(hits).toEqual(["HIT"]);
  });

  test("divisions and regular expressions in skipped loops", () => {
    let a = 8;
    const seen = [];
    for (let i = a / 2; i < 0; i++) { seen.push(/}/.source); }
    for (const k in { x: a / 2 }) { seen.push(`${a / 2}}`); }
    while (a / 2 > 100) { seen.push(/{/); }
    do { seen.push(a /= 2); } while (false);
    seen.push(a);
    expect(seen).toEqual([8]);
  });

  test("nested functions and classes in a skipped function", () => {
    function outer() {
      class C { m() { return /}/ } static { var s = 1 / 2; } }
      const k = class extends C { n() { return 2 / 1 } } / 2;
      function* g() { yield /}/; }
      async function h() { await /}/; }
      return () => { if (1) /}/ };
    }
    const after = 6 / 2;
    expect(after).toBe(3);
  });

  test("a skipped async function and function expression", () => {
    async function f() { await /}/; }
    const g = function () { if (1) /}/ };
    const k = async function () { return await /}/ };
    expect(g).toBeUndefined();
    expect(k).toBeUndefined();
  });

  test("a skipped statement after a template and comments", () => {
    const t = `${"}"}`;
    var v = /* } */ `}${`${"}"}`}` // }
      / 2;
    expect(t).toBe("}");
  });
});
