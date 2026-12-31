/*---
description: A scan ahead of the parse reads await in the initializer of a class field with a type as a name, inside an async function, also after a type argument list there
features: [compat-non-strict-mode, async-functions, arrow-function, default-parameters, class-fields-public, class-static-block, types-as-comments]
---*/

test("typed and accessor fields in an arrow function's parameter default inside an async function", async () => {
  const g = () => {
    let await = 8;
    const id = (x) => x;
    return async () => {
      const f = (C = class {
        a: number = await / 2;
        b?: Map<string, number>= await / 2;
        c: { d: number } = { d: await / 2 };
        e = id<string, number>(await / 2);
        f = await! / 2;
        g = await / 2 as number;
        accessor h: number = await / 2;
      }): any => new C();
      return f();
    };
  };
  const o = await g()();

  expect([o.a, o.b, o.c.d, o.e, o.f, o.g, o.h]).toEqual([4, 4, 4, 4, 4, 4, 4]);
});

test("in a static block, the branches after a conditional's async arrow function", async () => {
  const g = () => {
    let await = 8;
    let read: any = null;
    class A {
      static {
        read = (on: boolean, C = class {
          p = true ? on ? async (b): Promise<string> => (await /[)]/).source : await / 2 : 3;
        }) => new C().p;
      }
    }
    return read;
  };
  const read = g();

  expect([await read(true)(1), read(false)]).toEqual(["[)]", 4]);
});
