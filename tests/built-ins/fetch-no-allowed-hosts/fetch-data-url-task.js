/*---
description: fetch delivers a data: URL's response in a fetch task (WHATWG Fetch, queue a fetch task), after the microtasks and before the timers
features: [fetch, AbortController, Promise, Atomics, SharedArrayBuffer]
---*/

describe("the task a data: URL's response comes in", () => {
  test("rejects with the reason of a signal aborted after an await that follows the call", async () => {
    const controller = new AbortController();
    const reason = new Error("stop");
    const pending = fetch("data:,a", { signal: controller.signal });
    await null;
    controller.abort(reason);
    await expect(pending).rejects.toBe(reason);
  });

  test("rejects with the reason of a signal aborted after many awaits", async () => {
    const controller = new AbortController();
    const reason = new Error("stop");
    const pending = fetch("data:,a", { signal: controller.signal });
    for (const _ of Array.from({ length: 50 })) await Promise.resolve();
    controller.abort(reason);
    await expect(pending).rejects.toBe(reason);
  });

  test("comes after every microtask, those the microtasks queue included", async () => {
    const events = [];
    const request = fetch("data:,a").then(() => { events.push("fetch"); });
    let chain = Promise.resolve();
    for (const _ of Array.from({ length: 20 })) chain = chain.then(() => { events.push("microtask"); });
    queueMicrotask(() => queueMicrotask(() => events.push("nested")));
    await request;
    expect(events.length).toBe(22);
    expect(events[21]).toBe("fetch");
    expect(events.indexOf("nested")).toBeLessThan(21);
  });

  test("runs each response in a task of its own, the microtasks of one before the next", async () => {
    const events = [];
    const first = fetch("data:,a").then(() => {
      events.push("first");
      queueMicrotask(() => events.push("first's microtask"));
    });
    const second = fetch("data:,b").then(() => { events.push("second"); });
    await Promise.all([first, second]);
    expect(events).toEqual(["first", "first's microtask", "second"]);
  });

  test("comes before a zero-delay timer started before the call", async () => {
    const events = [];
    setTimeout(() => events.push("timer"), 0);
    await fetch("data:,a").then(() => { events.push("fetch"); });
    expect(events).toEqual(["fetch"]);
    await new Promise((resolve) => setTimeout(resolve, 0));
    expect(events).toEqual(["fetch", "timer"]);
  });

  test("a fetch made in a timer's callback is answered before the next timer due at the same time", async () => {
    const events = [];
    await new Promise((resolve) => {
      setTimeout(() => {
        events.push("first timer");
        fetch("data:,a").then(() => { events.push("fetch"); });
      }, 0);
      setTimeout(() => {
        events.push("second timer");
        resolve();
      }, 0);
    });
    expect(events).toEqual(["first timer", "fetch", "second timer"]);
  });

  test("a fetch made while an Atomics.waitAsync wait is pending is answered without waiting for it", async () => {
    const cell = new Int32Array(new SharedArrayBuffer(4));
    const events = [];
    // the first wait times out at once; its reaction fetches, and the response wakes the second wait, which would
    // otherwise time out after two seconds
    const first = Atomics.waitAsync(cell, 0, 0, 1).value.then(() =>
      fetch("data:,a").then(() => {
        events.push("fetch");
        Atomics.notify(cell, 0);
      }));
    const second = Atomics.waitAsync(cell, 0, 0, 2000).value.then((outcome) => { events.push(outcome); });
    await Promise.all([first, second]);
    expect(events).toEqual(["fetch", "ok"]);
  });
});
