/*---
description: >
  A function, method or arrow inside a function body that warning mode skips
  has a kind of its own: in its body `await` and `yield` are operators or
  names by that kind, as they are in a body that is parsed, so a `/` after
  one begins a regular expression or divides by it. The code after the body
  runs.
features: [parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("a skipped body reads await and yield by each function's kind", () => {
  test("a generator or async function inside a plain one", () => {
    function f() {
      function* g() { yield /{/; }
      const h = function* () { yield /{/ };
      async function i() { await /{/; }
      const j = async function () { await /{/ };
      return 4 / 2;
    }
    const after = 8 / 4;
    expect(after).toBe(2);
  });

  test("generator and async methods inside a plain function", () => {
    function f() {
      const o = { *g() { yield /{/ }, async h() { await /{/ }, async *[Symbol.iterator]() { yield /{/; await /{/ } };
      class C {
        async m() { await /{/ }
        static async *n() { yield /{/; await /{/ }
        async #p() { await /{/ }
        *[Symbol.iterator]() { yield /{/ }
      }
      return 4 / 2;
    }
    const after = 6 / 3;
    expect(after).toBe(2);
  });

  test("async arrows inside a plain function", () => {
    function f() {
      const a = async () => { await /{/ };
      const b = async x => await /{/;
      const c = async (x) => await /{/, d = 4 / 2;
      return [a, b, c].map(async (g) => await g(/{/));
    }
    const after = 10 / 5;
    expect(after).toBe(2);
  });

  test("a plain function or arrow inside an async one reads await as a name", () => {
    async function f() {
      function g() {
        let await = 6;
        return await / 2;
      }
      const h = () => {
        let await = 6;
        return await / 3;
      };
      return g() + h();
    }
    const after = 12 / 6;
    expect(after).toBe(2);
  });

  test("an arrow's expression body ends where its expression ends", () => {
    async function f(c) {
      const r = c ? () => 1 : await /}/;
      const s = c ? (x) => x ? 1 : 2 : await /}/;
      const t = a < b, g = async x => await /}/;
      return [r, s, t, g];
    }
    const after = 9 / 3;
    expect(after).toBe(3);
  });

  test("a template's substitutions read by the function around them", () => {
    async function f(x) {
      return `${ await /\// } and ${ (() => { if (x) {} return /}/.test(x) })() } and ${ x / 2 }`;
    }
    function* g() { yield `${ yield /\// }`; }
    const after = 12 / 4;
    expect(after).toBe(3);
  });

  test("the kind around a nested function comes back after its body", () => {
    async function f() {
      function g() { return 1 }
      const h = () => 2, i = await /{/;
      const o = { get x() { return 1 }, set x(v) {} };
      await /{/;
    }
    function* k() {
      const o = { get x() { return 1 }, m() {} };
      const a = (x) => x / 2;
      yield /{/;
    }
    const after = 14 / 7;
    expect(after).toBe(2);
  });
});
