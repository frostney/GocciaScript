/*---
description: A scan ahead of the parse reads await in a class field's initializer as a name, whatever function is around the class, and as the operator again in an async function there and after the initializer
features: [compat-non-strict-mode, async-functions, async-iteration, arrow-function, default-parameters, class-fields-public, class-fields-private, class-static-fields-public, class-static-block]
---*/

describe("a class with fields in an arrow function's parameter default inside an async function", () => {
  test("an instance, a static, a private and a computed field", async () => {
    const g = () => {
      let await = 8;
      return async () => {
        const f = (C = class {
          a = await / 2;
          static b = await / 4;
          #c = await / 8;
          ["d"] = await / 16;
          c() { return this.#c; }
        }) => [new C().a, C.b, new C().c(), new C().d];
        return f();
      };
    };

    expect(await g()()).toEqual([4, 2, 1, 0.5]);
  });

  test("brackets, a template literal and a conditional in the initializer", async () => {
    const g = () => {
      let await = 8;
      return async (c) => {
        const f = (C = class {
          a = [(await / 2), { v: await / 4 }];
          b = `${await / 2}-${`${[await / 4]}`}`;
          d = c ? await / 2 : 1;
          e = c ? 1 : await / 4;
          h = /[)}]/.source + await / 2;
        }) => new C();
        return f();
      };
    };
    const o = await g()(false);
    const p = await g()(true);

    expect([o.a[0], o.a[1].v, o.b, p.d, o.e, o.h]).toEqual([4, 2, "4-2", 4, 2, "[)}]4"]);
  });

  test("a plain function and an arrow function in the initializer", async () => {
    const g = () => {
      let await = 8;
      return async () => {
        const f = (C = class {
          a = () => await / 2;
          b = () => { return [await / 2]; };
          c = function () { return await / 2; };
          d = { m() { return await / 2; } };
        }) => new C();
        return f();
      };
    };
    const o = await g()();

    expect([o.a(), o.b()[0], o.c(), o.d.m()]).toEqual([4, 4, 4, 4]);
  });

  test("await is the operator in an async function in the initializer", async () => {
    const g = async () => {
      const f = (C = class {
        a = async () => await /[)}]/.source;
        b = async () => [`${await /[)}]/.source}`];
        c = async function () { return await /[)}]/.source; };
        d = { async m() { return await /[)}]/.source; } };
      }) => new C();
      return f();
    };
    const o = await g();

    expect([await o.a(), (await o.b())[0], await o.c(), await o.d.m()]).toEqual(["[)}]", "[)}]", "[)}]", "[)}]"]);
  });

  test("await is the operator again after the initializer", async () => {
    const g = async () => {
      const f = (C = class {
        a = 1;
        async m() { return await /[)}]/.source; }
        b = [3];
        async n() { return await /[)}]/.source; }
      }, s = "s") => [new C().m(), new C().n(), s];
      const h = (a = async () => class { a = [1]; static [await /[)}]/.source] = 2; }) => a();
      return [...f(), await h()];
    };
    const [m, n, s, D] = await g();

    expect([await m, await n, s, D["[)}]"]]).toEqual(["[)}]", "[)}]", "s", 2]);
  });

  test("a class in the initializer, and one that extends a class with fields", async () => {
    const g = () => {
      let await = 8;
      return async () => {
        const f = (C = class extends class { a = await / 2; } {
          b = class { static c = await / 2; };
          d = await / 4;
        }) => new C();
        return f();
      };
    };
    const o = await g()();

    expect([o.a, o.b.c, o.d]).toEqual([4, 4, 2]);
  });

  test("a comma in a template substitution of an arrow function in the initializer", async () => {
    const g = () => {
      let await = 8;
      return async () => {
        const f = (C = class {
          a = async (n) => `${n, await /[)}]/.source}`;
          b = [async (n) => `${n}${n, await /[)}]/.source, await /[(]/.source}`];
          c = (n) => `${n, await / 2}`;
        }) => new C();
        return f();
      };
    };
    const o = await g()();

    expect([await o.a(1), await o.b[0](1), o.c(1)]).toEqual(["[)}]", "1[(]", "4"]);
  });

  test("a field named like a declaration", async () => {
    const g = () => {
      let await = 8;
      return async () => {
        const f = (C = class {
          let = await / 2;
          const = await / 2;
          var = await / 2;
          type = await / 2;
          interface = await / 2;
          static static = await / 2;
        }) => [new C(), C.static];
        return f();
      };
    };
    const [o, s] = await g()();

    expect([o.let, o.const, o.var, o.type, o.interface, s]).toEqual([4, 4, 4, 4, 4, 4]);
  });
});

test("a class with fields in a head in an async generator, a static block and a for head", async () => {
  const g = () => {
    let await = 8;
    async function* a() { yield ((C = class { a = await / 2; }) => new C().a)(); }
    const b = [];
    class S {
      static { const f = (C = class { a = await / 2; }) => new C().a; b.push(f()); }
    }
    const h = async () => {
      for (const f of [(C = class { a = await / 2; }) => new C(), (C = class { a = `${await / 4}`; }) => new C()]) b.push(f().a);
      return b;
    };
    return [a(), h()];
  };
  const [a, h] = g();

  expect([(await a.next()).value, await h]).toEqual([4, [4, 4, "2"]]);
});
