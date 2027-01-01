/*---
description: A mock function is named Mock and a spy after the function it replaces
features: [Goccia]
---*/

// The names are Vitest 4.1.10's, except a mock's own mock name, which Vitest calls vi.fn(); its failure message cuts
// the sample.
const messageOf = (f) => {
  try {
    f();
  } catch (e) {
    return e.message;
  }
  throw new Error("the assertion passed");
};

describe("the name of a mock function", () => {
  test("is Mock", () => {
    expect(mock().name).toBe("Mock");
  });

  test("is Mock when it was made with a named function", () => {
    const named = () => 1;
    expect(mock(named).name).toBe("Mock");
  });

  test("is not changed by mockName", () => {
    expect(mock().mockName("save").name).toBe("Mock");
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

  test.each([[0], [null], [undefined], [""]])("of a spy on a function whose name is %s is Mock", (name) => {
    const store = { save: Object.defineProperty(() => 1, "name", { value: name }) };
    expect(spyOn(store, "save").name).toBe("Mock");
  });

  test("stands in a failure message that prints the mock in a matcher's sample", () => {
    expect(messageOf(() => expect({}).toEqual(expect.objectContaining({ save: mock() })))).toBe(
      'Expected {} to equal ObjectContaining {"save": [Function Mock]}'
    );
  });

  test("stands in what a toBeOneOf matcher prints as in Vitest", () => {
    expect(expect.toBeOneOf([mock()]).toAsymmetricMatcher()).toContain("[Function Mock]");
  });
});

describe("the mock name of a spy", () => {
  const spyNamed = (name) => spyOn({ save: Object.defineProperty(() => 1, "name", { value: name }) }, "save");

  test.each([
    ["save", "save"],
    ["mock", "mock"],
    ["", "Mock"],
  ])("on a function named %j is %s", (name, mockName) => {
    expect(spyNamed(name).getMockName()).toBe(mockName);
  });

  test("on a getter is the getter's name", () => {
    const store = {
      get size() {
        return 1;
      },
    };
    expect(spyOn(store, "size", "get").getMockName()).toBe("get size");
  });

  test("is Mock on a getter or setter that the property does not have", () => {
    expect(spyOn({ size: 1 }, "size", "get").getMockName()).toBe("Mock");
    expect(spyOn({ size: 1 }, "size", "set").getMockName()).toBe("Mock");
  });

  test.each([
    ["mockClear", "stored"],
    ["mockReset", "save"],
    ["mockRestore", "save"],
  ])("given by mockName is, after %s, %s", (method, mockName) => {
    expect(spyNamed("save").mockName("stored")[method]().getMockName()).toBe(mockName);
  });

  test("names it in a snapshot", () => {
    expect(spyNamed("save")).toMatchInlineSnapshot(`[MockFunction save]`);
  });

  test("names it in a snapshot when the function is named mock", () => {
    expect(spyNamed("mock")).toMatchInlineSnapshot(`[MockFunction mock]`);
  });
});

describe("the mock name of a mock function", () => {
  test("names it in a snapshot", () => {
    expect(mock().mockName("save")).toMatchInlineSnapshot(`[MockFunction save]`);
  });

  test("is left out of a snapshot when it was not given one", () => {
    expect(mock()).toMatchInlineSnapshot(`[MockFunction]`);
  });

  test("is its first one again after mockReset", () => {
    expect(mock().mockName("save").mockReset().getMockName()).toBe("mock");
  });

  test("is its first one again after an empty name", () => {
    expect(mock().mockName("save").mockName("").getMockName()).toBe("mock");
  });
});
