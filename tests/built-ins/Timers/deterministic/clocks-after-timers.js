/*---
description: the deterministic profile's clocks stay fixed after a timer has run and after fake timers
features: [Timers, Temporal, performance, Event]
---*/

import {
  advanceTimersByTime,
  getRealSystemTime,
  setSystemTime,
  useFakeTimers,
  useRealTimers,
} from "goccia:timers";

const clocks = () => [
  Date.now(),
  Temporal.Now.instant().toString(),
  performance.now(),
  new Event("x").timeStamp,
];
const profile = [0, "1970-01-01T00:00:00Z", 0, 0];

describe("clocks of a deterministic run", () => {
  afterEach(() => {
    useRealTimers();
  });

  test("stay fixed in a timer's callback and after it", async () => {
    const inside = await new Promise((resolve) => {
      setTimeout(() => resolve(clocks()), 50);
    });

    expect(inside).toEqual(profile);
    expect(clocks()).toEqual(profile);
  });

  test("stay fixed after AbortSignal.timeout aborts", async () => {
    const signal = AbortSignal.timeout(50);
    const inside = await new Promise((resolve) => {
      signal.addEventListener("abort", () => resolve(clocks()));
    });

    expect(inside).toEqual(profile);
    expect(clocks()).toEqual(profile);
  });

  test("fake timers start at the profile's time and give it back", () => {
    useFakeTimers();
    expect(clocks()).toEqual(profile);

    advanceTimersByTime(1500);
    expect(clocks()).toEqual([1500, "1970-01-01T00:00:01.5Z", 1500, 1500]);
    expect(getRealSystemTime()).toBe(0);

    useRealTimers();
    expect(clocks()).toEqual(profile);
  });

  test("a set system time leaves the monotonic clock fixed", () => {
    setSystemTime(86400000);
    expect(clocks()).toEqual([86400000, "1970-01-02T00:00:00Z", 0, 0]);

    useRealTimers();
    expect(clocks()).toEqual(profile);
  });
});
