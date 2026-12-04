/*---
description: intervals a test file starts while it loads run with its other timers (#2599)
features: [Timers]
---*/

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

  test("a nested zero-delay chain is clamped to 4ms past the fifth level", () => {
    expect(chain).toEqual([1, 2, 3, 4, 5, 6, 7, 8, "t10", 9]);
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
