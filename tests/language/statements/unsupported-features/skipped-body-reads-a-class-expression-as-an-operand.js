/*---
description: >
  In a body that warning mode skips, the `}` of a class expression ends an
  operand, so a `/` after it divides, whatever its `extends` clause holds:
  a name, a member, a call, an object literal, a template, a function or
  another class, and whatever operator comes before it, `void`, `/`, a shift,
  `await` and `yield` among them. After a class declaration's `}` a `/` begins
  a regular expression. The code after the body runs.
features: [parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("a skipped body reads a class expression as an operand", () => {
  test("a division after a class expression ends the body on its line", () => {
    function f() { const C = class {} / 2 }
    const after = 2 / 2;
    expect(after).toBe(1);
  });

  test("a division after a class expression after each operator and bracket", () => {
    function f(B) {
      const a = [class A extends B {} / 2, (class {}) / 2];
      const b = f(class {} / 2, ...class {} / 2);
      const c = a ? class {} / 2 : class {} / 2;
      const d = { k: class {} / 2 };
      const e = `${class {} / 2}`;
      return new class {} / 2;
    }
    const after = 4 / 2;
    expect(after).toBe(2);
  });

  test("a division after a class expression after void, a division, a comparison, a shift, await and yield", () => {
    function f(a) {
      const b = void class {} / 2;
      const c = a / class {} / 2;
      const d = a > class {} / 2;
      const e = a >> class {} / 2;
      const g = a >>> class {} / 2;
      return b + c + d + e + g;
    }
    async function h() { return await class {} / 2; }
    function* k() { yield class {} / 2; }
    const after = 12 / 2;
    expect(after).toBe(6);
  });

  test("a division after a class expression with each kind of extends clause", () => {
    function f(B, mk, ns) {
      const a = class extends B {} / 2;
      const b = class extends ns.B {} / 2;
      const c = class extends ns["B"] {} / 2;
      const d = class extends mk() {} / 2;
      const e = class extends mk({ k: 1 }, [2], () => { return /}/; }) {} / 2;
      const g = class extends {}.constructor {} / 2;
      const h = class extends mk`t${1 / 2}` {} / 2;
      const i = class extends function () { return /}/; } {} / 2;
      const j = class extends class extends class {} {} {} / 2;
      const k = class extends (class { m() { return 1 / 2 } }) { n() { return /}/ } } / 2;
      return a + b + c + d + e + g + h + i + j + k;
    }
    const after = 6 / 2;
    expect(after).toBe(3);
  });

  test("a regular expression after a class declaration", () => {
    function f(s) {
      class A {} /}/.test(s);
      class B extends A { m() {} }
      /}/.test(s);
      return 8 / 2;
    }
    function* g(s) {
      yield
      class D {} /}/.test(s);
    }
    const after = 8 / 2;
    expect(after).toBe(4);
  });

  test("a class named or keyed class is no class's head", () => {
    function f(o) {
      const a = { class: 1 }.class / 2;
      const b = o.class / 2;
      class C { class() { return 1 / 2 } static class = 2 / 1 }
      return a + b;
    }
    const after = 10 / 2;
    expect(after).toBe(5);
  });

  test("a skipped loop whose body holds class expressions", () => {
    let ran = 0;
    for (let i = 0; i < 1; i++) { const C = class extends Object {} / 2; ran++; }
    const after = ran / 2;
    expect(after).toBe(0);
  });
});
