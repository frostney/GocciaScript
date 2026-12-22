/*---
description: reportError reports its argument to the global object's error event (HTML § 8.1.7.3, ADR 0260)
features: [reportError, ErrorEvent, EventTarget]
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
const report = (value) => {
  const { events, stop } = listen();
  try {
    reportError(value);
  } finally {
    stop();
  }
  return events;
};

describe("reportError", () => {
  test("is a writable, enumerable, configurable property of the global object, a function named reportError with length 1 and native source", () => {
    const descriptor = Object.getOwnPropertyDescriptor(globalThis, "reportError");
    expect(descriptor.value).toBe(reportError);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.enumerable).toBe(true);
    expect(descriptor.configurable).toBe(true);
    expect(Object.keys(globalThis).includes("reportError")).toBe(true);
    expect(reportError.name).toBe("reportError");
    expect(reportError.length).toBe(1);
    expect(Function.prototype.toString.call(reportError)).toBe("function reportError() { [native code] }");
  });

  test("reports its argument", () => {
    const events = report("plain");
    expect(events.length).toBe(1);
    expect(events[0].error).toBe("plain");
    expect(events[0].message).toBe("Uncaught plain");
  });

  test("needs an argument", () => {
    expect(() => reportError()).toThrow(TypeError);
  });

  test("takes an undefined or null this as the global object, and refuses any other before reporting", () => {
    const { events, stop } = listen();
    try {
      reportError.call(undefined, "a");
      reportError.call(null, "b");
      expect(() => reportError.call({}, "c")).toThrow(TypeError);
      expect(() => reportError.call(new EventTarget(), "d")).toThrow(TypeError);
    } finally {
      stop();
    }
    expect(events.map((e) => e.error)).toEqual(["a", "b"]);
  });

  test("is not a constructor, and reports nothing when called with new", () => {
    const { events, stop } = listen();
    try {
      expect(() => new reportError(new Error("x"))).toThrow(TypeError);
    } finally {
      stop();
    }
    expect(events.length).toBe(0);
    expect(reportError.length).toBe(1);
    expect(reportError.name).toBe("reportError");
  });

  test("reports a value whose prototype chain never ends, with the default message", () => {
    let proxy;
    proxy = new Proxy({}, { getPrototypeOf: () => proxy });
    const events = report(proxy);
    expect(events.length).toBe(1);
    expect(events[0].error).toBe(proxy);
    expect(events[0].message).toBe("Uncaught Error");
  });

  test("reads an error's name and message from its data properties only, and no getter of Object.prototype", () => {
    let reads = 0;
    // the error's accessors are defined first: a descriptor would inherit the getter's value below
    const error = {};
    Object.defineProperty(error, "message", { get: () => "from a getter" });
    Object.defineProperty(error, "stack", { get: () => "Error\n    at f (file.js:1:2)" });
    Object.defineProperty(Object.prototype, "value", {
      get() {
        reads += 1;
        return "from Object.prototype";
      },
      configurable: true,
    });
    let events;
    try {
      events = report(error);
    } finally {
      delete Object.prototype.value;
    }
    expect(reads).toBe(0);
    expect(events[0].message).toBe("Uncaught Error");
    expect(events[0].filename).toBe("");
  });

  test("reports a DOMException with the name and message it was made with", () => {
    // a DOMException's name and message are getters on its prototype, not data properties
    const events = report(new DOMException("boom", "AbortError"));
    expect(events.length).toBe(1);
    expect(events[0].message).toBe("Uncaught AbortError: boom");
  });

  test("reports a DOMException the engine made with its name and message", () => {
    const reason = AbortSignal.abort().reason;
    const events = report(reason);
    expect(events[0].message).toBe(`Uncaught ${reason.name}: ${reason.message}`);
    expect(reason.name).toBe("AbortError");
    expect(reason.message === "").toBe(false);
  });

  test("reports a DOMException with an empty message as its name alone", () => {
    const events = report(new DOMException("", "AbortError"));
    expect(events[0].message).toBe("Uncaught AbortError");
  });

  test("reports an own string data property of a DOMException before the name it was made with", () => {
    const exception = new DOMException("boom", "AbortError");
    Object.defineProperty(exception, "name", { value: "Own" });
    expect(report(exception)[0].message).toBe("Uncaught Own: boom");
  });

  test("runs no getter a script put on DOMException.prototype in place of name", () => {
    let reads = 0;
    const exception = new DOMException("boom", "AbortError");
    const original = Object.getOwnPropertyDescriptor(DOMException.prototype, "name");
    Object.defineProperty(DOMException.prototype, "name", {
      get() {
        reads += 1;
        return "FromPrototype";
      },
      configurable: true,
    });
    let events;
    try {
      events = report(exception);
    } finally {
      Object.defineProperty(DOMException.prototype, "name", original);
    }
    expect(reads).toBe(0);
    expect(events[0].message).toBe("Uncaught AbortError: boom");
  });

  test("runs no getter a script put on a DOMException instance in place of message", () => {
    let reads = 0;
    const exception = new DOMException("boom", "AbortError");
    Object.defineProperty(exception, "message", {
      get() {
        reads += 1;
        return "from the instance";
      },
    });
    const events = report(exception);
    expect(reads).toBe(0);
    expect(events[0].message).toBe("Uncaught AbortError: boom");
  });

  test("locates an error whose stack has empty lines, reading no index of String.prototype", () => {
    let reads = 0;
    Object.defineProperty(String.prototype, "-1", {
      get() {
        reads += 1;
        return ")";
      },
      configurable: true,
    });
    const error = new Error("located");
    Object.defineProperty(error, "stack", { value: "Error: located\n\n    at f (file.js:3:4)\n" });
    let events;
    try {
      events = report(error);
    } finally {
      delete String.prototype["-1"];
    }
    expect(reads).toBe(0);
    expect(events[0].filename).toBe("file.js");
    expect(events[0].lineno).toBe(3);
    expect(events[0].colno).toBe(4);
  });
});
