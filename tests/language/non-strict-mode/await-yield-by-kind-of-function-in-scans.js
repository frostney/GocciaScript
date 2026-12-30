/*---
description: A scan ahead of the parse reads await and yield with the kind of function, method or arrow function around them, so a / after them starts a regular expression where they are operators and divides where they are names
features: [arrow-function, default-parameters, async-functions, generators]
---*/

describe("await and yield by the kind of function around them, inside an arrow function's parameter default", () => {
  test("await is a name in a method of an object inside an async function", async () => {
    const g = async () => {
      const f = (a = { m() { let await = 8; return await / 2; } }.m()) => a;
      return f();
    };
    expect(await g()).toBe(4);
  });

  test("await is an operator in an async method inside a plain function", async () => {
    function g() {
      const f = (a = { async m() { return await /[)]/.source; } }.m()) => a;
      return f();
    }
    expect(await g()).toBe("[)]");
  });

  test("await is an operator in an async arrow function inside a plain function", async () => {
    function g() {
      const f = (a = async () => await /[)]/.source) => a;
      return f()();
    }
    expect(await g()).toBe("[)]");
  });

  test("await is an operator in the block body of an async arrow function", async () => {
    function g() {
      const f = (a = async () => { const s = await /[)]/.source; return s; }) => a;
      return f()();
    }
    expect(await g()).toBe("[)]");
  });

  test("await is an operator in brackets of the concise body of an async arrow function", async () => {
    function g() {
      const f = (a = async () => [(await /[)]/.source), { s: await /[)]/.source }]) => a;
      return f()();
    }
    const [p, o] = await g();
    expect(p + o.s).toBe("[)][)]");
  });

  test("await is an operator after an object literal in the concise body of an async arrow function", async () => {
    function g() {
      const f = (a = async (c) => c ? {} : await /[)]/.source) => a;
      return f()(false);
    }
    expect(await g()).toBe("[)]");
  });

  test("yield is a name in brackets of the concise body of an arrow function inside a generator", () => {
    let yield = 8;
    function* g() {
      const f = (a = () => [(yield / 2)]) => a;
      yield f()()[0];
    }
    expect(g().next().value).toBe(4);
  });

  test("yield is an operator in a generator method inside a plain function", () => {
    function g() {
      const f = (a = { *m() { yield /[)]/.source; } }.m().next().value) => a;
      return f();
    }
    expect(g()).toBe("[)]");
  });

  test("yield is a name in an arrow function inside a generator", () => {
    function* g() {
      const f = (a = () => { let yield = 8; return yield / 2; }) => a;
      yield f()();
    }
    expect(g().next().value).toBe(4);
  });

  test("yield is an operator in a generator method of a class", () => {
    function g() {
      const f = (a = new (class { *m() { yield /[)]/.source; } })().m().next().value) => a;
      return f();
    }
    expect(g()).toBe("[)]");
  });

  test("await is a name in a function nested in an async arrow function", async () => {
    const f = (a = async () => { function h() { let await = 8; return await / 2; } return h(); }) => a;
    expect(await f()()).toBe(4);
  });

  test("await is a name in a method named async and after a conditional's async arrow function", () => {
    let await = 8;
    const c = 0;
    const f = (a = { async() { return await / 2; } }) => a;
    const g = (a = c ? async (x) => x : await / 2) => a;
    expect(f().async()).toBe(4);
    expect(g()).toBe(4);
  });
});
