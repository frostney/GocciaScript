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

test("the namespace under both names, and a member it refuses", () => {
  expect(vitest).toBe(vi);
  const refused = wire.watch(() => vi.resetModules());
  expect(refused.hits).toEqual([]);
  expect(refused.error.message).toContain("vi.resetModules is not supported");
  expect(expectClean(wire.watch(() => vi.mocked(mock)))).toBe(mock);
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
  expectClean(wire.watch(() => vi.useFakeTimers()));
  setTimeout(() => { fired++; }, 10);
  expect(expectClean(wire.watch(() => vi.getTimerCount()))).toBe(1);
  expectClean(wire.watch(() => vi.advanceTimersByTime(10)));
  setTimeout(() => { fired++; }, 10);
  // an await of a promise looks up its constructor, as the specification has it
  expectClean(await wire.watchAsync(() => vi.advanceTimersByTimeAsync(10)), ["Promise.prototype.constructor"]);
  setTimeout(() => { fired++; }, 10);
  expectClean(wire.watch(() => vi.runAllTimers()));
  setTimeout(() => { fired++; }, 10);
  expectClean(wire.watch(() => vi.clearAllTimers()));
  expectClean(wire.watch(() => vi.setTimerTickMode("manual")));
  expectClean(wire.watch(() => vi.useRealTimers()));
  expect(fired).toBe(3);
});
