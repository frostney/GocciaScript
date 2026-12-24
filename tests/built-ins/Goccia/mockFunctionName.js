/*---
description: A mock function is named Mock and a spy after the function it replaces
features: [Goccia]
---*/

// The names are Vitest 4.1.10's; its failure message cuts the sample.
describe("the name of a mock function", () => {
  test("is Mock, whatever implementation it was made with", () => {
    const named = () => 1;
    expect(mock().name).toBe("Mock");
    expect(mock(named).name).toBe("Mock");
  });

  test("is not changed by mockName, which names the mock in a snapshot", () => {
    const f = mock().mockName("save");
    expect(f.name).toBe("Mock");
    expect(f).toMatchInlineSnapshot(`[MockFunction save]`);
  });

  test("of a spy is the name of the method it replaces", () => {
    const store = { save() {} };
    expect(spyOn(store, "save").name).toBe("save");
  });

  test("of a spy on a getter is the getter's name", () => {
    const store = {
      get size() {
        return 1;
      },
    };
    expect(spyOn(store, "size", "get").name).toBe("get size");
  });

  test("of a spy on a function without a name is Mock", () => {
    const store = { save: (() => () => 1)() };
    expect(spyOn(store, "save").name).toBe("Mock");
  });

  test("stands in a failure message that prints the mock in a matcher's sample", () => {
    const failed = () => expect({}).toEqual(expect.objectContaining({ save: mock() }));
    expect(failed).toThrow('ObjectContaining {"save": [Function Mock]}');
  });
});
