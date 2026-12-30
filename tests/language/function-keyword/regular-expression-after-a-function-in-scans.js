/*---
description: A scan ahead of the parse reads a regular expression after a function declaration's body and a division after a function expression's
features: [regexp, arrow-function, default-parameters, generators, async-functions]
---*/

const Q = "})],{(\"'x,y`";

describe("a function's body inside an arrow function's parameter default, a template or a conditional", () => {
  test("a regular expression after a function declaration's body", () => {
    const f = (a = () => {
      let n = 0;
      function g() {} /[}]/.test(Q) && n++;
      function h() { return 1; } !/[)]/.test(Q) || n++;
      async function k() {} /[\]]/.test(Q) && n++;
      function* m() {} /[,]/.test(Q) && n++;
      return n;
    }) => a;
    expect(f()()).toBe(4);
  });

  test("a division after a function expression's body", () => {
    const f = (a = () => {
      var v = function () { return 8; } / 8;
      return [isNaN(v), function () { return 8; } / 8 ? 0 : 1];
    }) => a;
    expect(f()()).toEqual([true, 1]);
  });

  test("a regular expression after yield in a generator declared with function", () => {
    const f = (a = () => {
      function* g() { yield /[)]/; }
      function* h() { yield { valueOf() { return 8; } } / 8; }
      return [g().next().value.test(Q), h().next().value];
    }) => a;
    expect(f()()).toEqual([true, 1]);
  });

  test("a regular expression after await in an async function declared with function", async () => {
    const f = (a = () => {
      async function g() { return await /[}]/; }
      return g();
    }) => a;
    expect((await f()()).source).toBe("[}]");
  });

  test("a regular expression after await and yield in an async generator", async () => {
    const f = (a = () => {
      async function* g() { yield await /[)}]/.source; const h = (x) => x; yield /[}]/.source; }
      return g();
    }) => a;
    const g = f()();
    expect([(await g.next()).value, (await g.next()).value]).toEqual(["[)}]", "[}]"]);
  });

  test("a regular expression after the of of a for-of head whose target starts with function", () => {
    const f = (a = () => {
      let n = 0;
      for (function () {}.x of /[)]/.source) n++;
      for (function of() {}.x of /[)]/.source) n++;
      for (function* of() {}.x of /[)]/.source) n++;
      return n;
    }) => a;
    expect(f()()).toBe(9);
  });

  test("in a template substitution and a conditional's branch", () => {
    const t = (a = `${(() => { let n = 0; function g() {} /[}]/.test(Q) && n++; return n; })()}`) => a;
    const c = 1;
    const v = c ? (p) => { let n = 0; function g() {} /[)]/.test(Q) && n++; return n; } : 0;
    expect(t()).toBe("1");
    expect(v()).toBe(1);
  });
});
