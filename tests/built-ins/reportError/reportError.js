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
