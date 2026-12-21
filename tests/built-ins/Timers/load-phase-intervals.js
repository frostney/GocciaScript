/*---
description: intervals a test file starts while it loads run with its other timers, and HTML's nesting clamp (#2599)
features: [Timers]
---*/

import { useFakeTimers, useRealTimers, getTimerCount } from "goccia:timers";

// Started while the file loads, as web-platform-tests' async tests start
// theirs. The load-phase drain runs every timer in due order, the intervals
// too while a timer that is not an interval is still pending (ADR 0259).
const log = [];
let ticks = 0;
const twice = setInterval(() => {
  log.push(`i${ticks}`);
  if (++ticks === 2) clearInterval(twice);
});

// Never cleared: it runs while the timeout at 100 is pending, then stops.
let unclearedRuns = 0;
const uncleared = setInterval(() => {
  unclearedRuns += 1;
}, 30);

// A zero-period interval nested more than 5 timers deep waits 4ms per tick
// (HTML timer initialization steps), so the clock still reaches 100.
let zeroRuns = 0;
const zero = setInterval(() => {
  zeroRuns += 1;
}, 0);

setTimeout(() => {
  log.push("t100");
}, 100);

// A zero-delay chain: the sixth level and those below it run at once, each
// level after that 4ms after the one before, so a timeout due at 10 runs
// between the levels due at 8 and 12.
const chain = [];
const nest = (level) => {
  chain.push(level);
  if (level < 9) setTimeout(() => nest(level + 1), 0);
};
setTimeout(() => nest(1), 0);
setTimeout(() => chain.push("t10"), 10);

describe("timers a test file starts while it loads", () => {
  test("an interval runs in due order with the timeouts", () => {
    expect(log).toEqual(["i0", "i1", "t100"]);
  });

  test("an uncleared interval stops once no other timer is pending", () => {
    expect(unclearedRuns).toBe(3);
    clearInterval(uncleared);
  });

  test("a zero-period interval is clamped once nested, so it does not starve later timers", () => {
    // 6 ticks at 0, then one every 4ms up to 96; at 100 the timeout, started
    // first, runs ahead of the tick, and then no other timer is pending
    expect(zeroRuns).toBe(6 + 24);
    clearInterval(zero);
  });

  test("a nested zero-delay chain is clamped to 4ms past the sixth level", () => {
    expect(chain).toEqual([1, 2, 3, 4, 5, 6, 7, 8, "t10", 9]);
  });
});

describe("timers a test body leaves when it returns", () => {
  const order = [];
  test("starts an interval and a timeout and returns", () => {
    let n = 0;
    const id = setInterval(() => {
      order.push(`i${n}`);
      if (++n === 3) clearInterval(id);
    }, 10);
    setTimeout(() => order.push("t25"), 25);
    expect(order).toEqual([]);
  });

  test("the drain after it ran the interval with the timeout, and stopped once only the interval was left", () => {
    expect(order).toEqual(["i0", "i1", "t25"]);
  });
});

describe("a callback that installs fake timers during the drain after a test", () => {
  let runs = 0;
  test("leaves a real timeout that installs them", () => {
    setTimeout(() => {
      useFakeTimers(0);
      setInterval(() => { runs += 1; }, 1);
      setTimeout(() => { runs += 1; }, 10);
    }, 0);
  });

  test("leaves their timers to the fake timers' API", () => {
    expect(runs).toBe(0);
    expect(getTimerCount()).toBe(2);
    useRealTimers();
  });
});

// a timer task nested 6 deep: the timers it starts are clamped, but only those
const nestedSix = (work) => {
  const nest = (level) => {
    if (level < 6) setTimeout(() => nest(level + 1), 0);
    else work();
  };
  setTimeout(() => nest(1), 0);
};

describe("the nesting clamp", () => {
  test("does not delay an AbortSignal.timeout started from a nested timer", async () => {
    const order = [];
    await new Promise((resolve) => {
      setTimeout(() => order.push("t2"), 2);
      nestedSix(() => {
        AbortSignal.timeout(1).addEventListener("abort", () => order.push("abort"));
        setTimeout(() => order.push("t-clamped"), 1);
      });
      setTimeout(resolve, 10);
    });
    expect(order).toEqual(["abort", "t2", "t-clamped"]);
  });

  test("does not reach a timer started from a host task after a nested timer's", async () => {
    const order = [];
    const registry = new FinalizationRegistry(() => {
      order.push("cleanup");
      setTimeout(() => order.push("fresh"), 0);
    });
    await new Promise((resolve) => {
      setTimeout(() => order.push("t2"), 2);
      nestedSix(() => {
        queueMicrotask(() => {
          let target = {};
          registry.register(target, "held");
          target = null;
        });
        queueMicrotask(() => Goccia.gc());
        queueMicrotask(() => Goccia.gc());
      });
      setTimeout(resolve, 10);
    });
    expect(order).toEqual(["cleanup", "fresh", "t2"]);
    expect(registry).toBeDefined();
  });

  test("does not reach a timer started from a microtask a nested timer queued", async () => {
    const order = [];
    await new Promise((resolve) => {
      setTimeout(() => order.push("t2"), 2);
      nestedSix(() => {
        queueMicrotask(() => setTimeout(() => order.push("fresh"), 0));
      });
      setTimeout(resolve, 10);
    });
    expect(order).toEqual(["fresh", "t2"]);
  });

  test("ends with a nested timer's callback that installs fake timers", async () => {
    const order = [];
    const registry = new FinalizationRegistry(() => {
      useRealTimers();
      order.push("cleanup");
      setTimeout(() => order.push("fresh"), 0);
    });
    try {
      await new Promise((resolve) => {
        AbortSignal.timeout(2).addEventListener("abort", () => order.push("host2"));
        AbortSignal.timeout(10).addEventListener("abort", resolve);
        nestedSix(() => {
          useFakeTimers();
          queueMicrotask(() => {
            let target = {};
            registry.register(target, "held");
            target = null;
          });
          queueMicrotask(() => Goccia.gc());
          queueMicrotask(() => Goccia.gc());
        });
      });
    } finally {
      useRealTimers();
    }
    expect(order).toEqual(["cleanup", "fresh", "host2"]);
    expect(registry).toBeDefined();
  });
});

describe("timers a test body starts", () => {
  test("its interval runs with its timeouts at the end of the test", async () => {
    const order = [];
    let n = 0;
    const id = setInterval(() => {
      order.push(`i${n}`);
      if (++n === 3) clearInterval(id);
    }, 10);
    setTimeout(() => order.push("t25"), 25);
    await new Promise((resolve) => setTimeout(resolve, 40));
    expect(order).toEqual(["i0", "i1", "t25", "i2"]);
  });
});
