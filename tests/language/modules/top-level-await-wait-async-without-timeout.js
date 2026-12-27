/*---
description: an Atomics.waitAsync wait without a timeout does not hold up the timer that notifies it
features: [top-level-await, Atomics, Timers]
---*/

// Nothing but the timer ends this wait. The event loop used to wait for the
// notify before it came to the timers, so the run never ended.
let outcome = "the body never resumed";

describe("top-level await on a wait that a timer notifies", () => {
  test("the timer fires and the wait ends", () => {
    expect(outcome).toBe("ok");
  });
});

const view = new Int32Array(new SharedArrayBuffer(4));
setTimeout(() => Atomics.notify(view, 0), 10);
outcome = await Atomics.waitAsync(view, 0, 0).value;
