/*---
description: The vitest shim is made, and its vi drives mocks, stubs and fake timers, without looking up anything a script can replace
features: [vitest]
---*/

import { expectClean, installTripwire } from "./helpers/tripwire.js";

const OwnDate = Date;
const getTime = Date.prototype.getTime;
const wire = installTripwire();
afterAll(() => wire.uninstall());

const { vi, vitest, mock } = expectClean(await wire.watchAsync(() => import("vitest")));

test("the namespace under both names, and the members that do nothing at run time", () => {
  expect(vitest).toBe(vi);
  expect(expectClean(wire.watch(() => vi.mocked(mock)))).toBe(mock);
  // called through a computed name: the test runner hoists a written-out vi.mock
  for (const name of ["mock", "unmock"])
    expect(expectClean(wire.watch(() => vi[name]("./helpers/tripwire.js")))).toBe(undefined);
});

test.each([
  "doMock", "doUnmock", "resetModules", "importActual", "importMock", "hoisted", "advanceTimersToNextFrame",
  "runAllTicks", "setTimerTickMode", "waitFor", "waitUntil", "setConfig", "resetConfig",
])("vi.%s refuses by name", (name) => {
  const refused = wire.watch(() => vi[name]());
  expect(refused.hits).toEqual([]);
  expect(refused.error.message).toContain(`vi.${name} is not supported`);
});

test("vi.fn, vi.spyOn and the members that drain them", () => {
  const target = { twice: (n) => 2 * n };
  const twice = target.twice;
  const fn = expectClean(wire.watch(() => vi.fn((n) => n + 1)));
  const spy = expectClean(wire.watch(() => vi.spyOn(target, "twice")));
  expect([fn(1), target.twice(4)]).toEqual([2, 8]);
  expect(expectClean(wire.watch(() => vi.clearAllMocks()))).toBe(vi);
  expect([fn.mock.calls.length, spy.mock.calls.length]).toEqual([0, 0]);
  expect(expectClean(wire.watch(() => vi.resetAllMocks()))).toBe(vi);
  expect(expectClean(wire.watch(() => vi.restoreAllMocks()))).toBe(vi);
  expect(target.twice).toBe(twice);
  // a spy on an inherited method leaves no own property behind
  const inheriting = { __proto__: target };
  expectClean(wire.watch(() => vi.spyOn(inheriting, "twice")));
  expectClean(wire.watch(() => vi.restoreAllMocks()));
  expect(Object.keys(inheriting)).toEqual([]);
});

test("vi.stubGlobal and vi.stubEnv", () => {
  expectClean(wire.watch(() => vi.stubGlobal("added", 1)));
  expect(globalThis.added).toBe(1);
  expectClean(wire.watch(() => vi.unstubAllGlobals()));
  expect("added" in globalThis).toBe(false);
  // the environment is the host's global, read when a member needs it
  globalThis.process = { env: { SET: "before" } };
  expectClean(wire.watch(() => vi.stubEnv("SET", 7)));
  expectClean(wire.watch(() => vi.stubEnv("ADDED", "x")));
  expect(globalThis.process.env).toEqual({ SET: "7", ADDED: "x" });
  expectClean(wire.watch(() => vi.unstubAllEnvs()));
  expect(globalThis.process.env).toEqual({ SET: "before" });
  delete globalThis.process;
  const missing = wire.watch(() => vi.stubEnv("SET", 1));
  expect(missing.hits).toEqual([]);
  expect(missing.error.message).toContain("vi.stubEnv needs a process.env");
});

test("vi's clock from a number, a string and a Date", () => {
  const at = () => wire.call(getTime, expectClean(wire.watch(() => vi.getMockedSystemTime())));
  const date = new OwnDate(3);
  expectClean(wire.watch(() => vi.useFakeTimers({ now: 5 })));
  expect(at()).toBe(5);
  expectClean(wire.watch(() => vi.setSystemTime("1970-01-01T00:00:00.007Z")));
  expect(at()).toBe(7);
  expectClean(wire.watch(() => vi.setSystemTime(date)));
  expect(at()).toBe(3);
  expectClean(wire.watch(() => vi.useRealTimers()));
  expectClean(wire.watch(() => vi.useFakeTimers({ now: date })));
  expect(at()).toBe(3);
  expectClean(wire.watch(() => vi.useRealTimers()));
  expect(expectClean(wire.watch(() => vi.getMockedSystemTime()))).toBe(null);
});

test("vi's timers", async () => {
  let fired = 0;
  const schedule = () => { setTimeout(() => { fired++; }, 10); };
  expect(expectClean(wire.watch(() => vi.isFakeTimers()))).toBe(false);
  expectClean(wire.watch(() => vi.useFakeTimers()));
  expect(expectClean(wire.watch(() => vi.isFakeTimers()))).toBe(true);
  expect(expectClean(wire.watch(() => vi.getRealSystemTime()))).toBeGreaterThan(0);
  schedule();
  expect(expectClean(wire.watch(() => vi.getTimerCount()))).toBe(1);
  expectClean(wire.watch(() => vi.advanceTimersByTime(10)));
  for (const name of ["advanceTimersToNextTimer", "runAllTimers", "runOnlyPendingTimers"]) {
    schedule();
    expect(expectClean(wire.watch(() => vi[name]()))).toBe(vi);
  }
  expect(fired).toBe(4);
  for (const name of ["advanceTimersByTimeAsync", "advanceTimersToNextTimerAsync", "runAllTimersAsync",
    "runOnlyPendingTimersAsync"]) {
    schedule();
    // an await of a promise looks up its constructor, as the specification has it
    expectClean(await wire.watchAsync(() => vi[name](10)), ["Promise.prototype.constructor"]);
  }
  expect(fired).toBe(8);
  schedule();
  expectClean(wire.watch(() => vi.clearAllTimers()));
  expectClean(wire.watch(() => vi.setTimerTickMode("manual")));
  expectClean(wire.watch(() => vi.useRealTimers()));
  expect(fired).toBe(8);
});
