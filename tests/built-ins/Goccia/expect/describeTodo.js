/*---
description: describe.todo calls its function while the file is collected, and every test in it, at any depth, is todo and never runs, nor do its hooks; test.todo keeps a function it never calls, as Vitest 4.1.10's collector does
features: [Goccia]
---*/

const log = [];

describe.todo("todo suite", () => {
  log.push("collected");
  beforeAll(() => log.push("beforeAll ran"));
  beforeEach(() => log.push("beforeEach ran"));
  afterEach(() => log.push("afterEach ran"));
  afterAll(() => log.push("afterAll ran"));
  test("inner", () => log.push("inner ran"));
  it("inner it", () => log.push("inner it ran"));
  test.todo("inner todo", () => log.push("inner todo ran"));
  describe("nested", () => {
    log.push("nested collected");
    test("deep", () => log.push("deep ran"));
  });
  describe.skip("skipped inside", () => {
    log.push("skipped inside collected");
    test("skipped deep", () => log.push("skipped deep ran"));
  });
});

describe.todo.each([[1], [2]])("todo each %i", (n) => {
  log.push(`each ${n} collected`);
  test("in each", () => log.push(`each ${n} ran`));
});

describe.skip("skipped suite", () => {
  log.push("skipped suite collected");
  beforeAll(() => log.push("skipped beforeAll ran"));
  test.todo("todo in a skipped suite", () => log.push("todo in a skipped suite ran"));
  describe.todo("todo in a skipped suite", () => {
    log.push("todo in skipped collected");
    test("deeper", () => log.push("deeper ran"));
  });
});

describe.todo("no function");
describe.todo("returns a value", () => {
  log.push("returns collected");
  return 5;
});
test.todo("with a function", () => log.push("todo function ran"));
it.todo("it with a function", () => log.push("it todo function ran"));
test.todo.each([[1]])("todo each test %i", () => log.push("todo each test ran"));

// Vitest's other shapes: a timeout after the function, options before it, a class named by its name, the factory
// given test; and no function, which leaves an empty todo suite
describe.todo("with a timeout", () => log.push("timeout collected"), 1000);
describe.todo("with options", { timeout: 5 }, () => log.push("options collected"));
class Named {}
describe.todo(Named, (registerTest) => {
  log.push(`class collected, given ${typeof registerTest}`);
  registerTest("from the argument", () => log.push("from the argument ran"));
});
describe.todo("not a function", 5);
describe.todo.each([1])("each not a function %i", 5);

describe("describe.todo", () => {
  test("collects each todo suite and runs nothing it registers", () => {
    expect(log).toEqual([
      "collected",
      "nested collected",
      "skipped inside collected",
      "each 1 collected",
      "each 2 collected",
      "skipped suite collected",
      "todo in skipped collected",
      "returns collected",
      "timeout collected",
      "options collected",
      "class collected, given function",
    ]);
  });
});
