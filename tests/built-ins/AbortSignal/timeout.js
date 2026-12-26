/*---
description: AbortSignal.timeout construction, validation and its timer task
features: [AbortSignal, Timers]
---*/

import {
  useFakeTimers,
  useRealTimers,
  advanceTimersByTime,
  runAllTimers,
  getTimerCount,
} from "goccia:timers";

// a task after every timer due now: the timer queue runs in due order, then registration order
const nextTask = () => new Promise((resolve) => setTimeout(resolve, 0));
const aborted = (signal) => new Promise((resolve) => signal.addEventListener("abort", resolve));

describe("AbortSignal.timeout", () => {
  test("is an enumerable, writable, configurable static method", () => {
    const desc = Object.getOwnPropertyDescriptor(AbortSignal, "timeout");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("timeout");
    expect(desc.value.length).toBe(1);
  });

  test("returns a live AbortSignal for a future deadline", () => {
    const signal = AbortSignal.timeout(60000);
    expect(signal instanceof AbortSignal).toBe(true);
    expect(signal.aborted).toBe(false);
    expect(signal.reason).toBe(undefined);
  });

  test("requires a timeout argument", () => {
    expect(() => AbortSignal.timeout()).toThrow(TypeError);
  });

  // DOM § 3.2: the signal aborts on a timer task, never before the code that
  // created it yields, whatever its delay (ADR 0258)
  test("a zero timeout is not aborted until its timer task runs", async () => {
    const signal = AbortSignal.timeout(0);
    let calls = 0;
    let reasonDuringDispatch = null;
    signal.addEventListener("abort", (event) => {
      calls += 1;
      reasonDuringDispatch = event.target.reason.name;
    });

    expect(signal.aborted).toBe(false);
    expect(signal.reason).toBe(undefined);
    expect(() => signal.throwIfAborted()).not.toThrow();
    expect(calls).toBe(0);

    await nextTask();
    expect(signal.aborted).toBe(true);
    expect(signal.reason instanceof DOMException).toBe(true);
    expect(signal.reason.name).toBe("TimeoutError");
    expect(calls).toBe(1);
    expect(reasonDuringDispatch).toBe("TimeoutError");
    expect(() => signal.throwIfAborted()).toThrow(DOMException);
  });

  test("a listener added after the abort never runs", async () => {
    const signal = AbortSignal.timeout(0);
    await aborted(signal);

    let fired = false;
    signal.addEventListener("abort", () => {
      fired = true;
    });
    await nextTask();
    expect(fired).toBe(false);
  });

  test("timeouts abort in due order, then in the order they were created", async () => {
    const order = [];
    const late = AbortSignal.timeout(10);
    late.onabort = () => order.push("10");
    for (const name of ["5a", "5b", "5c"]) {
      AbortSignal.timeout(5).onabort = () => order.push(name);
    }
    await aborted(late);
    expect(order).toEqual(["5a", "5b", "5c", "10"]);
  });

  test("a timeout and a setTimeout with the same delay run in the order they were started", async () => {
    const order = [];
    setTimeout(() => order.push("setTimeout"), 5);
    const signal = AbortSignal.timeout(5);
    signal.onabort = () => order.push("timeout");
    await aborted(signal);
    await nextTask();
    expect(order).toEqual(["setTimeout", "timeout"]);
  });

  test("rejects invalid unsigned long long values", () => {
    expect(() => AbortSignal.timeout(NaN)).toThrow(TypeError);
    expect(() => AbortSignal.timeout(-1)).toThrow(TypeError);
    expect(() => AbortSignal.timeout(Infinity)).toThrow(TypeError);
    expect(() => AbortSignal.timeout(1e20)).toThrow(TypeError);
  });

  test("converts its argument as Web IDL's [EnforceRange] unsigned long long", () => {
    // ToNumber: a BigInt and a Symbol are a TypeError, never a number
    expect(() => AbortSignal.timeout(1n)).toThrow(TypeError);
    expect(() => AbortSignal.timeout(Symbol())).toThrow(TypeError);
    // the value is truncated before the range check, so -0.5 is 0 and 1.9 is 1
    expect(AbortSignal.timeout(-0.5).aborted).toBe(false);
    expect(AbortSignal.timeout(1.9).aborted).toBe(false);
    expect(() => AbortSignal.timeout(-1)).toThrow(TypeError);
    expect(() => AbortSignal.timeout(2 ** 53)).toThrow(TypeError);
    // converted once
    let reads = 0;
    AbortSignal.timeout({ valueOf() { reads++; return 5; } });
    expect(reads).toBe(1);
  });
});

// AbortSignal.timeout is not one of the timers fake timers replace, as in
// Vitest: its timer stays on the real timers' clock (ADR 0258)
describe("AbortSignal.timeout under fake timers", () => {
  afterEach(() => {
    useRealTimers();
  });

  test("advancing the fake clock does not abort it, and it is not a fake timer", () => {
    useFakeTimers();
    const signal = AbortSignal.timeout(10);
    expect(getTimerCount()).toBe(0);
    advanceTimersByTime(1000);
    runAllTimers();
    expect(signal.aborted).toBe(false);
  });

  test("it aborts once the run has nothing else to do", async () => {
    useFakeTimers();
    const signal = AbortSignal.timeout(10);
    await aborted(signal);
    expect(signal.reason.name).toBe("TimeoutError");
  });

  test("a timeout started before fake timers were installed still aborts", async () => {
    const signal = AbortSignal.timeout(10);
    useFakeTimers();
    await aborted(signal);
    expect(signal.aborted).toBe(true);
  });

  test("a timeout started under fake timers aborts after they are removed", async () => {
    useFakeTimers();
    const signal = AbortSignal.timeout(10);
    useRealTimers();
    await aborted(signal);
    expect(signal.aborted).toBe(true);
  });

  test("the fake timers still run in their own order around it", () => {
    useFakeTimers();
    const log = [];
    AbortSignal.timeout(0).onabort = () => log.push("timeout");
    setTimeout(() => log.push("fake"), 5);
    advanceTimersByTime(5);
    expect(log).toEqual(["fake"]);
  });
});

// The host's timer for AbortSignal.timeout keeps the whole unsigned long long range, capped at the virtual clock's
// range so that the clock keeps its millisecond steps after it runs
describe("AbortSignal.timeout past the timers' 32-bit range", () => {
  test("a timeout of 2^31 milliseconds or more is not cut short", async () => {
    const signal = AbortSignal.timeout(2 ** 31);
    await new Promise((resolve) => setTimeout(resolve, 10));
    expect(signal.aborted).toBe(false);
  });

  // setup for the next test, which needs it to run first: this test ends with the timer pending, and the runner
  // fires a test's pending timers when it ends, so the virtual clock moves to the largest timeout
  test("the largest timeout starts unaborted, and its timer runs when this test ends", () => {
    expect(AbortSignal.timeout(Number.MAX_SAFE_INTEGER).aborted).toBe(false);
  });

  test("timers started after the largest timeout ran still come due a millisecond at a time", async () => {
    let fired = false;
    setTimeout(() => { fired = true; }, 20);
    const poll = async (polls) => {
      if (fired) return polls;
      await new Promise((resolve) => setTimeout(resolve, 1));
      return poll(polls + 1);
    };
    expect(await poll(0)).toBe(20);
  });
});
