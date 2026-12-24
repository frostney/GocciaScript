/*---
description: an event's timeStamp is the time it was created, on performance.now()'s scale
features: [Event, CustomEvent, AbortSignal, performance, Timers]
---*/

import {
  advanceTimersByTime,
  setSystemTime,
  useFakeTimers,
  useRealTimers,
} from "goccia:timers";

describe("Event.prototype.timeStamp", () => {
  afterEach(() => {
    useRealTimers();
  });

  test("lies between the reads of performance.now() around the event's creation", () => {
    const before = performance.now();
    const events = [new Event("x"), new CustomEvent("x")];
    const after = performance.now();

    events.forEach((event) => {
      expect(event.timeStamp).toBeGreaterThanOrEqual(before);
      expect(event.timeStamp).toBeLessThanOrEqual(after);
    });
  });

  test("of an event the engine fires is when it fired", () => {
    const controller = new AbortController();
    let fired;
    controller.signal.addEventListener("abort", (event) => {
      fired = event;
    });

    const before = performance.now();
    controller.abort();
    const after = performance.now();

    expect(fired.timeStamp).toBeGreaterThanOrEqual(before);
    expect(fired.timeStamp).toBeLessThanOrEqual(after);
  });

  test("does not change when the event is dispatched or initialized again", () => {
    useFakeTimers();
    advanceTimersByTime(20);
    const event = new Event("x");
    advanceTimersByTime(30);
    new EventTarget().dispatchEvent(event);

    expect(event.timeStamp).toBe(20);
    event.initEvent("y");
    expect(event.timeStamp).toBe(20);
  });

  test("follows the mocked monotonic clock and not the system time", () => {
    useFakeTimers();
    advanceTimersByTime(1500);
    setSystemTime(86400000);

    expect(new Event("x").timeStamp).toBe(1500);
    expect(performance.now()).toBe(1500);
  });
});
