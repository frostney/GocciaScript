/*---
description: The parameters of a plain function or method inside an async function read await as a name in a scan ahead, and let may name a function
features: [compat-non-strict-mode, async-functions, arrow-function, default-parameters]
---*/

describe("a parameter list inside an async arrow function's parameter default", () => {
  test("a setter, a method and a class's methods", () => {
    let await = 8;
    const g = async (o = {
      set x(a = await / 2) { this.y = a; },
      m(a = await / 2) { return a; },
      "s"(a = await / 2) { return a; },
    }) => { o.x = undefined; return [o.y, o.m(), o.s()]; };
    const h = async (C = class {
      static m(a = 1) { return a; }
      static set x(a) { this.y = a / 2; }
    }) => { C.x = C.m(); return C.y; };

    return Promise.all([g(), h()]).then((r) => { expect(r).toEqual([[4, 4, 4], 0.5]); });
  });

  test("a function", () => {
    let await = 8;
    const g = async (f = function (a = await / 2) { return a; }) => f();

    return g().then((r) => { expect(r).toBe(4); });
  });

  test("a call in a property's value keeps await an operator", async () => {
    const f = (g = async (h) => ({ a: h(await /[)}]/.source), b: `${h(await /[)}]/.source)}` })) => g;

    expect(await f()((x) => x)).toEqual({ a: "[)}]", b: "[)}]" });
  });
});

test("a function named let before a division", () => {
  const f = (a = () => { const g = function let() { return 1; } / 2; return g; }) => a;

  expect(f()()).toBeNaN();
});
