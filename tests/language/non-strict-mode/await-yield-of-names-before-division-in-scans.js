/*---
description: In a scan ahead of the parse, await and yield used as names and a variable named of end an operand, so a / after them divides
features: [arrow-function, default-parameters]
---*/

describe("await, yield and of as names inside an arrow function's parameter default", () => {
  test("await as a name in a parameter default", () => {
    let await = 8;
    const f = (a = await / 2) => a;
    expect(f()).toBe(4);
  });

  test("yield as a name in a parameter default", () => {
    let yield = 8;
    const f = (a = yield / 2) => a;
    expect(f()).toBe(4);
  });

  test("a variable named of in a parameter default", () => {
    let of = 8;
    const f = (a = of / 2, b = () => { let n = of / 4; return n; }) => a + b();
    expect(f()).toBe(6);
  });

  test("await as a name inside an arrow function in a parameter default", () => {
    const f = (a = () => { let await = 8; return await / 2; }) => a;
    expect(f()()).toBe(4);
  });

  test("await and yield as names after a comma in a template substitution of an arrow function", () => {
    const g = () => {
      let await = 8, yield = 6;
      return [
        async () => ((x = (n) => `${n, await / 2}`) => x)(),
        function* () { return ((x = (n) => `${n, yield / 2}`) => x)(); },
      ];
    };
    const [a, b] = g();

    return a().then((f) => {
      expect([f(1), b().next().value(1)]).toEqual(["4", "3"]);
    });
  });
});
