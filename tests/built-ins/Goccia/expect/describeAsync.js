/*---
description: an async describe function keeps what it registers after an await in its own suite; the suites are collected once the file's own code has run, each function awaited before the next and a nested suite's after its parent's, and the tests run in registration order, as Vitest 4.1.10's collector does (#3673)
features: [Goccia]
---*/

const log = [];
const tick = () => new Promise((resolve) => setTimeout(resolve, 1));

log.push("top 1");
describe("A", async () => {
  log.push("A 1");
  test("a1", () => log.push("run a1"));
  await tick();
  log.push("A 2");
  // a hook registered after the await applies to every test of the suite, those before it included
  beforeEach(() => log.push("A beforeEach"));
  test("a2", () => log.push("run a2"));
  describe("A inner", async () => {
    log.push("A inner 1");
    await null;
    test("ai", () => log.push("run ai"));
    log.push("A inner 2");
  });
  test("a3", () => log.push("run a3"));
});
log.push("top 2");
describe("B", async () => {
  log.push("B 1");
  await tick();
  test("b1", () => log.push("run b1"));
  afterAll(() => log.push("B afterAll"));
});
describe.skip("skipped", async () => {
  log.push("skipped 1");
  await null;
  test("sk", () => log.push("run sk"));
});
describe.todo("todo", async () => {
  log.push("todo 1");
  await null;
  test("td", () => log.push("run td"));
});
describe.each([1, 2])("each %i", async (n) => {
  log.push(`each ${n}`);
  await tick();
  test(`e${n}`, () => log.push(`run e${n}`));
});
describe.for([3])("for %i", async (n) => {
  await null;
  test(`f${n}`, () => log.push(`run f${n}`));
});
test("top test", () => log.push("run top test"));
log.push("top 3");

describe("an async describe", () => {
  test("collects and runs in Vitest's order", () => {
    // the log Vitest 4.1.10 printed for this file, with this suite's own entries after it
    expect(log).toEqual([
      "top 1", "top 2", "top 3",
      "A 1", "A 2", "A inner 1", "A inner 2", "B 1", "skipped 1", "todo 1", "each 1", "each 2",
      "A beforeEach", "run a1", "A beforeEach", "run a2", "A beforeEach", "run ai", "A beforeEach", "run a3",
      "run b1", "B afterAll", "run e1", "run e2", "run f3", "run top test",
    ]);
  });
});
