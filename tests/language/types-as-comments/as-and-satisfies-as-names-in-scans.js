/*---
description: as and satisfies used as names start no assertion in a scan ahead, so a / after them is read as after any other name
features: [arrow-function, async-functions, default-parameters, for-of]
---*/

describe("inside an arrow function's parameter default", () => {
  test("the parameter of an async arrow function", async () => {
    const f = (a = [async as => await /[)]/, async satisfies => await /[)]/]) => a;
    const [g, h] = f();

    expect([(await g()).source, (await h()).source]).toEqual(["[)]", "[)]"]);
  });

  test("the binding of a for-of head", () => {
    const f = (a = () => {
      const seen = [];
      for (const as of /[)]/.source) { seen.push(as); }
      for (let satisfies of /[)]/.source) { seen.push(satisfies); }
      return seen.join("");
    }) => a;

    expect(f()()).toBe("[)][)]");
  });

  test("an operand before a division", () => {
    const f = (a = () => {
      let as = 8, satisfies = 4;
      const { as: b } = { as: as / 2 };
      return [as / 2, satisfies / 2, b, as / 2 / satisfies];
    }) => a;

    expect(f()()).toEqual([4, 2, 4, 1]);
  });
});
