/*---
description: the global object fires unhandledrejection and rejectionhandled as HTML's "notify about rejected promises" has it (ADR 0282)
features: [EventTarget, PromiseRejectionEvent, ErrorEvent, Timers]
---*/

// records the global's promise rejection events while it listens; cancels
// each unhandledrejection unless told not to, so the rejection is handled
const listen = ({ cancel = true } = {}) => {
  const events = [];
  const unhandled = (event) => {
    events.push(["unhandledrejection", event]);
    if (cancel) event.preventDefault();
  };
  const handled = (event) => {
    events.push(["rejectionhandled", event]);
  };
  addEventListener("unhandledrejection", unhandled);
  addEventListener("rejectionhandled", handled);
  return {
    events,
    types: () => events.map(([type]) => type),
    stop: () => {
      removeEventListener("unhandledrejection", unhandled);
      removeEventListener("rejectionhandled", handled);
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

  test("keeps a rejection a listener cancels from failing the test", () => {
    const l = listen();
    Promise.reject(new Error("canceled at the test's end"));
    // the test ends with the rejection left: the runner notifies about it, and
    // the canceled event handles it
    globalThis.__rejectionListener = l;
  });

  test("was fired at the end of the test before", () => {
    const l = globalThis.__rejectionListener;
    delete globalThis.__rejectionListener;
    l.stop();
    expect(l.types()).toEqual(["unhandledrejection"]);
    expect(l.events[0][1].reason.message).toBe("canceled at the test's end");
  });

  test("a listener that attaches a handler handles the rejection, and no rejectionhandled follows", async () => {
    const events = [];
    const unhandled = (event) => {
      events.push("unhandledrejection");
      event.promise.catch(() => {});
    };
    const handled = () => events.push("rejectionhandled");
    addEventListener("unhandledrejection", unhandled);
    addEventListener("rejectionhandled", handled);
    Promise.reject(new Error("handled in its listener"));
    await nextTask();
    await nextTask();
    removeEventListener("unhandledrejection", unhandled);
    removeEventListener("rejectionhandled", handled);
    expect(events).toEqual(["unhandledrejection"]);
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
    addEventListener("error", onError);
    addEventListener("unhandledrejection", unhandled);
    Promise.reject(new Error("rejected"));
    await nextTask();
    removeEventListener("unhandledrejection", unhandled);
    removeEventListener("error", onError);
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
  test("are null event handler attributes of the global object", () => {
    for (const name of ["onunhandledrejection", "onrejectionhandled"]) {
      const d = Object.getOwnPropertyDescriptor(globalThis, name);
      expect(typeof d.get).toBe("function");
      expect(typeof d.set).toBe("function");
      expect(d.configurable).toBe(true);
      expect(globalThis[name]).toBe(null);
    }
  });

  test("call the handler with the event, and a return value of false cancels it", async () => {
    const seen = [];
    onunhandledrejection = (event) => {
      seen.push(["unhandled", event.reason]);
      return false;
    };
    onrejectionhandled = (event) => {
      seen.push(["handled", event.reason]);
    };
    expect(typeof onunhandledrejection).toBe("function");
    const p = Promise.reject("by handler");
    await nextTask();
    p.catch(() => {});
    await nextTask();
    onunhandledrejection = null;
    onrejectionhandled = null;
    expect(seen).toEqual([["unhandled", "by handler"], ["handled", "by handler"]]);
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
    l.stop();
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
