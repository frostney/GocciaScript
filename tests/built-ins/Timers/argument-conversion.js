/*---
description: setTimeout, setInterval and their clears convert their arguments as Web IDL does (a TimerHandler, then a long)
features: [Timers]
---*/

import { useFakeTimers, useRealTimers, advanceTimersByTime, getTimerCount } from "goccia:timers";

describe("timer argument conversion", () => {
  afterEach(() => {
    useRealTimers();
  });

  test("a timeout converts as a long: ToNumber, so a BigInt or a Symbol is a TypeError", () => {
    useFakeTimers();
    expect(() => setTimeout(() => {}, 1n)).toThrow(TypeError);
    expect(() => setInterval(() => {}, 1n)).toThrow(TypeError);
    expect(() => setTimeout(() => {}, Symbol())).toThrow(TypeError);
    expect(getTimerCount()).toBe(0);
  });

  test("a timeout converts once, an interval's too", () => {
    useFakeTimers();
    let reads = 0;
    clearTimeout(setTimeout(() => {}, { valueOf() { reads++; return 5; } }));
    expect(reads).toBe(1);
    reads = 0;
    const log = [];
    const id = setInterval(() => log.push("tick"), { valueOf() { reads++; return 5; } });
    expect(reads).toBe(1);
    advanceTimersByTime(10);
    expect(log).toEqual(["tick", "tick"]);
    expect(reads).toBe(1);
    clearInterval(id);
  });

  test("a timeout is truncated, a negative one is 0, and one past 2^31 - 1 is 1, as in Node and Vitest", () => {
    // HTML's long would wrap a timeout past 2^31 - 1 modulo 2^32; GocciaScript keeps Node's and Vitest's 1 (ADR 0384)
    useFakeTimers();
    const log = [];
    setTimeout(() => log.push("past the range"), 2 ** 32 + 5);
    setTimeout(() => log.push("negative"), -5);
    setTimeout(() => log.push("truncated to 2"), 2.9);
    advanceTimersByTime(0);
    expect(log).toEqual(["negative"]);
    advanceTimersByTime(2);
    expect(log).toEqual(["negative", "past the range", "truncated to 2"]);
  });

  test("2^31 - 1 is a timeout of its own, and every timeout past it, Infinity included, is 1", () => {
    // HTML would run 2 ** 31 and Infinity at once and 2 ** 32 + 5 after 5ms; Vitest's fake clock runs Infinity at
    // once too (ADR 0384)
    useFakeTimers();
    const log = [];
    setTimeout(() => log.push("2**31 - 1"), 2 ** 31 - 1);
    setTimeout(() => log.push("2**31"), 2 ** 31);
    setTimeout(() => log.push("2**32 + 5"), 2 ** 32 + 5);
    setTimeout(() => log.push("Infinity"), Infinity);
    setTimeout(() => log.push("3"), 3);
    advanceTimersByTime(0);
    expect(log).toEqual([]);
    advanceTimersByTime(1);
    expect(log).toEqual(["2**31", "2**32 + 5", "Infinity"]);
    advanceTimersByTime(2);
    expect(log).toEqual(["2**31", "2**32 + 5", "Infinity", "3"]);
    expect(getTimerCount()).toBe(1);
  });

  test("an interval past 2^31 - 1 repeats every 1ms", () => {
    useFakeTimers();
    let past = 0;
    let infinite = 0;
    const a = setInterval(() => { past++; }, 2 ** 32 + 5);
    const b = setInterval(() => { infinite++; }, Infinity);
    advanceTimersByTime(10);
    expect(past).toBe(10);
    expect(infinite).toBe(10);
    clearInterval(a);
    clearInterval(b);
  });

  test("real timers follow the same rule", async () => {
    const log = [];
    await new Promise((resolve) => {
      setTimeout(() => log.push("2**32 + 5"), 2 ** 32 + 5);
      setTimeout(() => log.push("2**31"), 2 ** 31);
      setTimeout(() => log.push("Infinity"), Infinity);
      setTimeout(() => log.push("3"), 3);
      setTimeout(resolve, 4);
    });
    expect(log).toEqual(["2**32 + 5", "2**31", "Infinity", "3"]);
  });

  test("a real interval past 2^31 - 1 repeats every 1ms", async () => {
    const counts = [];
    for (const period of [2 ** 32 + 5, Infinity]) {
      let ticks = 0;
      const id = setInterval(() => { ticks++; }, period);
      await new Promise((resolve) => setTimeout(resolve, 0));
      const atStart = ticks;
      await new Promise((resolve) => setTimeout(resolve, 6));
      counts.push([atStart, ticks]);
      clearInterval(id);
    }
    expect(counts).toEqual([[0, 5], [0, 5]]);
  });

  test("a handler that is not a function converts as a DOMString, then the timeout, then it is refused", () => {
    useFakeTimers();
    const log = [];
    const handler = { toString() { log.push("handler"); return "code"; } };
    const timeout = { valueOf() { log.push("timeout"); return 1; } };
    expect(() => setTimeout(handler, timeout)).toThrow(TypeError);
    expect(log).toEqual(["handler", "timeout"]);
    // a Symbol handler fails its own conversion, before the timeout is read
    log.length = 0;
    expect(() => setTimeout(Symbol(), timeout)).toThrow(TypeError);
    expect(log).toEqual([]);
    expect(getTimerCount()).toBe(0);
  });

  test("a cleared id converts as a long", () => {
    useFakeTimers();
    const ids = [setTimeout(() => {}, 5), setTimeout(() => {}, 5), setTimeout(() => {}, 5), setInterval(() => {}, 5)];
    clearTimeout(String(ids[0]));
    clearTimeout({ valueOf: () => ids[1] });
    clearTimeout(ids[2] + 0.5);
    clearInterval({ [Symbol.toPrimitive]: () => ids[3] });
    expect(getTimerCount()).toBe(0);
    expect(() => clearTimeout(Symbol())).toThrow(TypeError);
    expect(() => clearTimeout(1n)).toThrow(TypeError);
    expect(() => clearInterval(1n)).toThrow(TypeError);
  });
});
