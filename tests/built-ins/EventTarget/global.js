/*---
description: the global object is an EventTarget, and callbacks' exceptions are reported to its error event (ADR 0260)
features: [EventTarget, ErrorEvent, Timers]
---*/

// collects what reaches the global error event while it is listened to, and
// cancels each event, so the exception is handled
const listen = () => {
  const events = [];
  const listener = (event) => {
    events.push(event);
    event.preventDefault();
  };
  globalThis.addEventListener("error", listener);
  return { events, stop: () => globalThis.removeEventListener("error", listener) };
};
const nextTask = () => new Promise((resolve) => setTimeout(resolve, 0));

describe("the global object", () => {
  test("is an EventTarget", () => {
    expect(globalThis instanceof EventTarget).toBe(true);
    expect(Object.getPrototypeOf(globalThis)).toBe(EventTarget.prototype);
    expect(globalThis.addEventListener).toBe(EventTarget.prototype.addEventListener);
    expect(typeof removeEventListener).toBe("function");
    expect(typeof dispatchEvent).toBe("function");
  });

  test("keeps one listener list for the realm", () => {
    let calls = 0;
    const listener = (event) => {
      calls += 1;
      expect(event.target).toBe(globalThis);
      expect(event.currentTarget).toBe(globalThis);
    };
    addEventListener("ping", listener);
    expect(globalThis.dispatchEvent(new Event("ping"))).toBe(true);
    removeEventListener("ping", listener);
    dispatchEvent(new Event("ping"));
    expect(calls).toBe(1);
  });

  test("removes a null listener without complaint", () => {
    expect(globalThis.removeEventListener("x", null, false)).toBe(undefined);
    expect(globalThis.removeEventListener("x", null)).toBe(undefined);
  });

  test("its listeners are not shared with another EventTarget", () => {
    let calls = 0;
    const listener = () => {
      calls += 1;
    };
    addEventListener("ping", listener);
    new EventTarget().dispatchEvent(new Event("ping"));
    removeEventListener("ping", listener);
    expect(calls).toBe(0);
  });

  test("takes an undefined or null this as the global object, as Web IDL's operations do", () => {
    const { addEventListener: add, removeEventListener: remove, dispatchEvent: fire } = EventTarget.prototype;
    const targets = [];
    const listener = (event) => {
      targets.push(event.currentTarget === globalThis);
    };
    add.call(undefined, "pong", listener);
    expect(fire.call(null, new Event("pong"))).toBe(true);
    remove.call(null, "pong", listener);
    globalThis.dispatchEvent(new Event("pong"));
    expect(targets).toEqual([true]);
  });

  test("still refuses a this that is not an EventTarget", () => {
    expect(() => EventTarget.prototype.addEventListener.call({}, "x", () => {})).toThrow(TypeError);
    expect(() => EventTarget.prototype.dispatchEvent.call(1, new Event("x"))).toThrow(TypeError);
  });
});

describe("ErrorEvent", () => {
  test("carries its init dictionary", () => {
    const error = new Error("boom");
    const event = new ErrorEvent("error", {
      message: "m",
      filename: "f.js",
      lineno: 3,
      colno: 4,
      error,
      cancelable: true,
    });
    expect(event instanceof Event).toBe(true);
    expect(event.message).toBe("m");
    expect(event.filename).toBe("f.js");
    expect(event.lineno).toBe(3);
    expect(event.colno).toBe(4);
    expect(event.error).toBe(error);
    expect(event.cancelable).toBe(true);
    expect(Object.prototype.toString.call(event)).toBe("[object ErrorEvent]");
  });

  test("defaults its members", () => {
    const event = new ErrorEvent("error");
    expect(event.message).toBe("");
    expect(event.filename).toBe("");
    expect(event.lineno).toBe(0);
    expect(event.colno).toBe(0);
    expect(event.error).toBe(undefined);
  });

  test("needs a type", () => {
    expect(() => new ErrorEvent()).toThrow(TypeError);
  });
});

describe("reporting an exception", () => {
  test("a listener's exception reaches the global error event, located where it was thrown", () => {
    const { events, stop } = listen();
    const error = new TypeError("from a listener");
    const target = new EventTarget();
    target.addEventListener("ping", () => {
      throw error;
    });
    try {
      expect(target.dispatchEvent(new Event("ping"))).toBe(true);
    } finally {
      stop();
    }
    expect(events.length).toBe(1);
    const event = events[0];
    expect(event instanceof ErrorEvent).toBe(true);
    expect(event.type).toBe("error");
    expect(event.isTrusted).toBe(true);
    expect(event.cancelable).toBe(true);
    expect(event.error).toBe(error);
    expect(event.message).toBe("Uncaught TypeError: from a listener");
    expect(event.filename.endsWith("global.js")).toBe(true);
    expect(event.lineno > 0).toBe(true);
  });

  test("reportError reports its argument", () => {
    const { events, stop } = listen();
    try {
      reportError("plain");
    } finally {
      stop();
    }
    expect(events.length).toBe(1);
    expect(events[0].error).toBe("plain");
    expect(events[0].message).toBe("Uncaught plain");
    expect(() => reportError()).toThrow(TypeError);
  });

  test("a queued callback's exception is reported, and the callbacks after it run", async () => {
    const { events, stop } = listen();
    const error = new Error("from a microtask");
    const order = [];
    queueMicrotask(() => {
      throw error;
    });
    queueMicrotask(() => order.push("after"));
    await nextTask();
    stop();
    expect(events.map((event) => event.error)).toEqual([error]);
    expect(order).toEqual(["after"]);
  });

  test("a timer callback's exception is reported", async () => {
    const { events, stop } = listen();
    const error = new Error("from a timer");
    setTimeout(() => {
      throw error;
    }, 0);
    await nextTask();
    await nextTask();
    stop();
    expect(events.map((event) => event.error)).toEqual([error]);
  });
});

describe("onerror", () => {
  afterEach(() => {
    globalThis.onerror = null;
  });

  test("is null until set, and takes a function", () => {
    expect(globalThis.onerror).toBe(null);
    const handler = () => true;
    globalThis.onerror = handler;
    expect(globalThis.onerror).toBe(handler);
    globalThis.onerror = 5;
    expect(globalThis.onerror).toBe(null);
  });

  test("is called with the message, location and error, and returning true handles it", () => {
    const error = new RangeError("handled by onerror");
    const calls = [];
    globalThis.onerror = (message, source, lineno, colno, err) => {
      calls.push({ message, source, lineno, colno, err });
      return true;
    };
    let canceled = false;
    const after = (event) => {
      canceled = event.defaultPrevented;
    };
    addEventListener("error", after);
    try {
      reportError(error);
    } finally {
      removeEventListener("error", after);
    }
    expect(calls.length).toBe(1);
    expect(calls[0].message).toBe("Uncaught RangeError: handled by onerror");
    expect(calls[0].err).toBe(error);
    expect(typeof calls[0].source).toBe("string");
    expect(canceled).toBe(true);
  });

  test("a handler that does not return true leaves the event to the other listeners", () => {
    globalThis.onerror = () => undefined;
    const { events, stop } = listen();
    try {
      reportError(new Error("x"));
    } finally {
      stop();
    }
    expect(events.length).toBe(1);
  });
});
