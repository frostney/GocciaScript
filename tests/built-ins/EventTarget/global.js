/*---
description: the global object is an EventTarget, and callbacks' exceptions are reported to its error event (ADR 0260)
features: [EventTarget, ErrorEvent, reportError, Timers]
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

  test("a DOMException thrown by a listener is reported with its name and message", () => {
    const { events, stop } = listen();
    const target = new EventTarget();
    target.addEventListener("ping", () => {
      throw new DOMException("from a listener", "DataCloneError");
    });
    try {
      target.dispatchEvent(new Event("ping"));
    } finally {
      stop();
    }
    expect(events.length).toBe(1);
    expect(events[0].message).toBe("Uncaught DataCloneError: from a listener");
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

  test("is an enumerable, configurable own accessor of the global object", () => {
    const descriptor = Object.getOwnPropertyDescriptor(globalThis, "onerror");
    expect(typeof descriptor.get).toBe("function");
    expect(typeof descriptor.set).toBe("function");
    expect(descriptor.enumerable).toBe(true);
    expect(descriptor.configurable).toBe(true);
    expect(Object.keys(globalThis).includes("onerror")).toBe(true);
  });

  test("is null until set, and takes a function", () => {
    expect(globalThis.onerror).toBe(null);
    const handler = () => true;
    globalThis.onerror = handler;
    expect(globalThis.onerror).toBe(handler);
    globalThis.onerror = 5;
    expect(globalThis.onerror).toBe(null);
  });

  test("its accessors take an undefined or null this as the global object, and refuse any other", () => {
    const { get, set } = Object.getOwnPropertyDescriptor(globalThis, "onerror");
    const handler = () => true;
    set.call(undefined, handler);
    expect(get.call(null)).toBe(handler);
    expect(() => set.call({}, () => false)).toThrow(TypeError);
    expect(() => get.call(new EventTarget())).toThrow(TypeError);
    expect(globalThis.onerror).toBe(handler);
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

  test("set to null removes its listener, so a handler set again runs after the listeners added meanwhile", () => {
    const order = [];
    globalThis.onerror = () => {
      order.push("first handler");
      return true;
    };
    globalThis.onerror = null;
    const listener = (event) => {
      order.push("listener");
      event.preventDefault();
    };
    addEventListener("error", listener);
    globalThis.onerror = () => {
      order.push("handler");
      return true;
    };
    try {
      reportError(new Error("order"));
    } finally {
      removeEventListener("error", listener);
    }
    expect(order).toEqual(["listener", "handler"]);
  });

  test("cancels the event through the event itself, whatever Event.prototype.preventDefault has become", () => {
    const preventDefault = Event.prototype.preventDefault;
    let canceled = false;
    const after = (event) => {
      canceled = event.defaultPrevented;
    };
    globalThis.onerror = () => true;
    addEventListener("error", after);
    Event.prototype.preventDefault = () => {};
    try {
      reportError(new Error("x"));
    } finally {
      Event.prototype.preventDefault = preventDefault;
      removeEventListener("error", after);
    }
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
