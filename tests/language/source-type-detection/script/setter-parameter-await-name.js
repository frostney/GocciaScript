/*---
description: >
  In a detected Script, a setter's parameter is the setter's own code
  (ES2026 §15.4 PropertySetParameterList takes no [Await]), so await is a name
  in it, as in a method's parameters, whatever async code is around the setter.
features: [async-await, class-static-block]
---*/

globalThis.await = 7;

const seen = [];

describe("await as a name in a setter's parameter in async code", () => {
  beforeEach(() => {
    seen.length = 0;
  });

  test("in an object literal", async () => {
    const target = { set x(a = await) { seen.push(a); } };
    target.x = undefined;
    target.x = 1;
    expect(seen).toEqual([7, 1]);
  });

  test("in a class, instance and static", async () => {
    class Target {
      set x(a = await) { seen.push(a); }
      static set y({ b = await }) { seen.push(b); }
    }
    new Target().x = undefined;
    Target.y = {};
    expect(seen).toEqual([7, 7]);
  });

  test("in a class static block", () => {
    class Target {
      static {
        ({ set x(a = await) { seen.push(a); } }).x = undefined;
      }
    }
    expect(seen).toEqual([7]);
  });

  test("the setter's parameter leaves await the operator after it", async () => {
    const target = { set x(a = await) { seen.push(a); }, y: await Promise.resolve(2) };
    target.x = undefined;
    expect(seen).toEqual([7]);
    expect(target.y).toBe(2);
  });

  test("an async function in the default has its own await", async () => {
    const target = { set x(a = async () => await Promise.resolve(3)) { seen.push(a); } };
    target.x = undefined;
    expect(await seen[0]()).toBe(3);
  });
});
