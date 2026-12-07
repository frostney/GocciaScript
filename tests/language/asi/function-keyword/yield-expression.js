/*---
description: ASI for bare yield before unary + or - in function* declarations and expressions
features: [automatic-semicolon-insertion, generators, compat-function]
---*/

describe("ASI bare yield in function* declarations and expressions", () => {
  test("generator declaration bare yield before unary plus starts a new statement", () => {
    let executed = 0
    function* gen() {
      yield
      +(executed = 5)
      yield 9
    }
    expect([...gen()]).toEqual([undefined, 9]);
    expect(executed).toBe(5);
  });

  test("generator expression bare yield before unary minus starts a new statement", () => {
    let executed = 0
    const gen = function*() {
      yield
      -(executed = 5)
      yield 9
    }
    expect([...gen()]).toEqual([undefined, 9]);
    expect(executed).toBe(5);
  });

  test("async generator declaration bare yield before unary minus resolves to undefined", async () => {
    let executed = 0
    async function* gen() {
      yield
      -(executed = 5)
    }
    const iter = gen()
    expect(await iter.next()).toEqual({ value: undefined, done: false });
    expect(await iter.next()).toEqual({ value: undefined, done: true });
    expect(executed).toBe(5);
  });
});
