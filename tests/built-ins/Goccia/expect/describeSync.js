/*---
description: a describe function is called once the file's own code and the jobs it queued have run, a nested suite's once its parent's has finished, and the timers a function starts fire before the first test, as Vitest 4.1.10's collector orders them (#3673)
features: [Goccia]
---*/

const log = [];
Promise.resolve().then(() => log.push("job"));
describe("S1", () => {
  log.push("S1");
  setTimeout(() => log.push("S1 timer"), 0);
  describe("S1a", () => {
    log.push("S1a");
    test("s1a", () => {});
  });
  test("s1", () => {});
});
log.push("top");
describe("S2", () => {
  log.push("S2");
  test("s2", () => {});
});

test("collects after the file's own code", () => {
  expect(log).toEqual(["top", "job", "S1", "S1a", "S2", "S1 timer"]);
});

// a describe function may use what the file declares after it, as a Vitest file may
describe("late binding", () => {
  const value = declaredLater;
  test("reads it", () => expect(value).toBe(7));
});
const declaredLater = 7;
