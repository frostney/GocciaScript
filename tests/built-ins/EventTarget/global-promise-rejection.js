/*---
description: the global object fires unhandledrejection and rejectionhandled as HTML's "notify about rejected promises" has it (ADR 0282)
features: [EventTarget, PromiseRejectionEvent, ErrorEvent, Timers]
---*/

// the listeners a test added to the global object, removed after it whether
// it passed or not, with the handler attributes reset, so a failure stays in
// its own test
const added = [];
const on = (type, listener) => {
  addEventListener(type, listener);
  added.push([type, listener]);
};
afterEach(() => {
  for (const [type, listener] of added.splice(0)) removeEventListener(type, listener);
  onunhandledrejection = null;
  onrejectionhandled = null;
});

// records the global's promise rejection events while it listens; cancels
// each unhandledrejection unless told not to, so the rejection is handled
const listen = ({ cancel = true } = {}) => {
  const events = [];
  let listening = true;
  on("unhandledrejection", (event) => {
    if (!listening) return;
    events.push(["unhandledrejection", event]);
    if (cancel) event.preventDefault();
  });
  on("rejectionhandled", (event) => {
    if (listening) events.push(["rejectionhandled", event]);
  });
  return {
    events,
    types: () => events.map(([type]) => type),
    stop: () => {
      listening = false;
    },
  };
};
const nextTask = () => new Promise((resolve) => setTimeout(resolve, 0));

describe("unhandledrejection", () => {
  test("fires at the global object for a promise left rejected, once the microtask checkpoint is over", async () => {
    const l = listen();
    const reason = new Error("left");
    const p = Promise.reject(reason);
    await null;
    expect(l.events.length).toBe(0);
    await nextTask();
    l.stop();
    expect(l.types()).toEqual(["unhandledrejection"]);
    const event = l.events[0][1];
    expect(event instanceof PromiseRejectionEvent).toBe(true);
    expect(event.type).toBe("unhandledrejection");
    expect(event.promise).toBe(p);
    expect(event.reason).toBe(reason);
    expect(event.cancelable).toBe(true);
    expect(event.bubbles).toBe(false);
    expect(event.isTrusted).toBe(true);
    expect(event.target).toBe(globalThis);
    expect(event.defaultPrevented).toBe(true);
  });

  test("does not fire for a promise that gets a handler before the checkpoint ends", async () => {
    const l = listen();
    const p = Promise.reject(new Error("caught in a microtask"));
    queueMicrotask(() => p.catch(() => {}));
    const q = Promise.reject(new Error("caught at once"));
    q.catch(() => {});
    await nextTask();
    l.stop();
    expect(l.events.length).toBe(0);
  });

  test("fires for each promise in the order they were rejected", async () => {
    const l = listen();
    const a = Promise.reject("a");
    const b = Promise.reject("b");
    const c = Promise.reject("c");
    await nextTask();
    l.stop();
    expect(l.events.map(([, e]) => e.promise)).toEqual([a, b, c]);
    expect(l.events.map(([, e]) => e.reason)).toEqual(["a", "b", "c"]);
  });

  test("fires for each of many promises in order, and for none that was handled before its turn", async () => {
    // enough for the engine's list to take several segments
    const seen = [];
    const handledLate = [];
    const promises = Array.from({ length: 1400 }, (_, i) => Promise.reject(i));
    const handle = (i) => promises[i].catch(() => {});
    const before = (i) => i % 3 === 0 || i < 10 || i > 1390;
    promises.forEach((_, i) => { if (before(i)) handle(i); });
    on("unhandledrejection", (event) => {
      event.preventDefault();
      seen.push(event.reason);
      // one that has not had its turn, and one that has
      if (event.reason % 7 === 1 && event.reason + 4 < 1400) handle(event.reason + 4);
      if (event.reason % 50 === 2) handle(event.reason);
    });
    on("rejectionhandled", (event) => handledLate.push(event.reason));
    await nextTask();
    await nextTask();
    // the same over a plain list
    const handled = new Set(promises.map((_, i) => i).filter(before));
    const expected = [];
    promises.forEach((_, i) => {
      if (handled.has(i)) return;
      expected.push(i);
      if (i % 7 === 1) handled.add(i + 4);
    });
    expect(seen).toEqual(expected);
    // handled in its own listener's call, a promise is not outstanding yet (HTML 8.1.6.4)
    expect(handledLate).toEqual([]);
    const late = [expected[600], expected[3], expected[700]];
    late.forEach(handle);
    await nextTask();
    expect(handledLate).toEqual(late);
  });

  test("fires for a rejection an async function leaves", async () => {
    const l = listen();
    const fail = async () => {
      throw new TypeError("async throw");
    };
    const p = fail();
    await nextTask();
    l.stop();
    expect(l.events.length).toBe(1);
    expect(l.events[0][1].promise).toBe(p);
    expect(l.events[0][1].reason instanceof TypeError).toBe(true);
  });

  test("a listener that attaches a handler handles the rejection, and no rejectionhandled follows", async () => {
    const events = [];
    on("unhandledrejection", (event) => {
      events.push("unhandledrejection");
      event.promise.catch(() => {});
    });
    on("rejectionhandled", () => events.push("rejectionhandled"));
    Promise.reject(new Error("handled in its listener"));
    await nextTask();
    await nextTask();
    expect(events).toEqual(["unhandledrejection"]);
  });

  test("passes over a promise of the same notification that an earlier listener call handled", async () => {
    const seen = [];
    const a = Promise.reject("a");
    const b = Promise.reject("b");
    on("unhandledrejection", (event) => {
      seen.push(event.promise);
      event.preventDefault();
      if (event.promise === a) b.catch(() => {});
    });
    await nextTask();
    expect(seen).toEqual([a]);
  });

  test("a listener's exception is reported to the error event", async () => {
    const errors = [];
    const onError = (event) => {
      errors.push(event.error);
      event.preventDefault();
    };
    const thrown = new Error("from the listener");
    const unhandled = (event) => {
      event.preventDefault();
      throw thrown;
    };
    on("error", onError);
    on("unhandledrejection", unhandled);
    Promise.reject(new Error("rejected"));
    await nextTask();
    expect(errors).toEqual([thrown]);
  });
});

describe("rejectionhandled", () => {
  test("fires when a promise already reported gets a handler", async () => {
    const l = listen();
    const reason = new Error("handled later");
    const p = Promise.reject(reason);
    await nextTask();
    expect(l.types()).toEqual(["unhandledrejection"]);
    p.catch(() => {});
    await null;
    // a task fires it, not the microtask that attached the handler
    expect(l.types()).toEqual(["unhandledrejection"]);
    await nextTask();
    l.stop();
    expect(l.types()).toEqual(["unhandledrejection", "rejectionhandled"]);
    const event = l.events[1][1];
    expect(event instanceof PromiseRejectionEvent).toBe(true);
    expect(event.promise).toBe(p);
    expect(event.reason).toBe(reason);
    expect(event.cancelable).toBe(false);
    expect(event.isTrusted).toBe(true);
  });

  test("fires once, for the first handler", async () => {
    const l = listen();
    const p = Promise.reject(new Error("twice"));
    await nextTask();
    p.catch(() => {});
    p.then(undefined, () => {});
    await nextTask();
    p.catch(() => {});
    await nextTask();
    l.stop();
    expect(l.types()).toEqual(["unhandledrejection", "rejectionhandled"]);
  });

  test("fires for a promise whose unhandledrejection was not canceled, once it is handled", async () => {
    const l = listen({ cancel: false });
    const p = Promise.reject(new Error("seen, then handled"));
    await nextTask();
    p.catch(() => {});
    await nextTask();
    l.stop();
    expect(l.types()).toEqual(["unhandledrejection", "rejectionhandled"]);
    expect(l.events[0][1].defaultPrevented).toBe(false);
  });
});

describe("onunhandledrejection and onrejectionhandled", () => {
  test("are null event handler attributes of the global object, enumerable as Web IDL defines them", () => {
    for (const name of ["onunhandledrejection", "onrejectionhandled"]) {
      const d = Object.getOwnPropertyDescriptor(globalThis, name);
      expect(typeof d.get).toBe("function");
      expect(typeof d.set).toBe("function");
      expect(d.configurable).toBe(true);
      expect(d.enumerable).toBe(true);
      expect(globalThis[name]).toBe(null);
      expect(Object.keys(globalThis).includes(name)).toBe(true);
    }
  });

  test("call the handler with the event", async () => {
    const seen = [];
    onunhandledrejection = (event) => {
      seen.push(["unhandled", event.reason]);
      event.preventDefault();
    };
    onrejectionhandled = (event) => {
      seen.push(["handled", event.reason]);
    };
    expect(typeof onunhandledrejection).toBe("function");
    const p = Promise.reject("by handler");
    await nextTask();
    p.catch(() => {});
    await nextTask();
    expect(seen).toEqual([["unhandled", "by handler"], ["handled", "by handler"]]);
  });

  test("a return value of false from onunhandledrejection cancels the event", async () => {
    // a listener added after the handler sees whether the handler canceled the event
    onunhandledrejection = () => false;
    const canceled = [];
    on("unhandledrejection", (event) => canceled.push(event.defaultPrevented));
    Promise.reject("canceled by its handler");
    await nextTask();
    expect(canceled).toEqual([true]);
  });

  test("any other return value leaves the event as it is", async () => {
    onunhandledrejection = () => true;
    const canceled = [];
    on("unhandledrejection", (event) => {
      canceled.push(event.defaultPrevented);
      event.preventDefault();
    });
    Promise.reject("not canceled by its handler");
    await nextTask();
    expect(canceled).toEqual([false]);
  });

  test("setting null removes the handler", () => {
    onunhandledrejection = () => {};
    onunhandledrejection = null;
    expect(onunhandledrejection).toBe(null);
  });

  test("a handler set to null no longer runs", async () => {
    const l = listen();
    let calls = 0;
    onunhandledrejection = () => {
      calls += 1;
    };
    onunhandledrejection = null;
    Promise.reject("not to the handler");
    await nextTask();
    expect(calls).toBe(0);
    expect(l.events.length).toBe(1);
  });

  test("refuse a this other than the global object", () => {
    const { get, set } = Object.getOwnPropertyDescriptor(globalThis, "onunhandledrejection");
    expect(() => get.call({})).toThrow(TypeError);
    expect(() => set.call({}, () => {})).toThrow(TypeError);
    expect(get.call(undefined)).toBe(null);
  });
});
