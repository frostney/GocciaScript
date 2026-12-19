/*---
description: the PromiseRejectionEvent constructor and its init dictionary (HTML § 8.1.4.7)
features: [PromiseRejectionEvent, Event]
---*/

describe("PromiseRejectionEvent", () => {
  test("carries its promise and reason", () => {
    const promise = Promise.resolve(1);
    const reason = new Error("boom");
    const event = new PromiseRejectionEvent("unhandledrejection", { promise, reason, cancelable: true });
    expect(event instanceof Event).toBe(true);
    expect(event instanceof PromiseRejectionEvent).toBe(true);
    expect(event.type).toBe("unhandledrejection");
    expect(event.promise).toBe(promise);
    expect(event.reason).toBe(reason);
    expect(event.cancelable).toBe(true);
    expect(event.bubbles).toBe(false);
    expect(event.isTrusted).toBe(false);
    expect(Object.prototype.toString.call(event)).toBe("[object PromiseRejectionEvent]");
  });

  test("leaves reason undefined when it is not given", () => {
    const event = new PromiseRejectionEvent("x", { promise: Promise.resolve() });
    expect(event.reason).toBe(undefined);
    expect(event.cancelable).toBe(false);
  });

  test("takes any object as its promise, as the attribute's type is object", () => {
    const thenable = { then() {} };
    expect(new PromiseRejectionEvent("x", { promise: thenable }).promise).toBe(thenable);
  });

  test("needs a type and an init dictionary", () => {
    expect(() => new PromiseRejectionEvent()).toThrow(TypeError);
    expect(() => new PromiseRejectionEvent("x")).toThrow(TypeError);
  });

  test("needs an init dictionary that is an object, undefined or null", () => {
    expect(() => new PromiseRejectionEvent("x", 1)).toThrow(TypeError);
  });

  test("needs a promise: an empty, undefined or null init dictionary has none", () => {
    expect(() => new PromiseRejectionEvent("x", {})).toThrow(TypeError);
    expect(() => new PromiseRejectionEvent("x", undefined)).toThrow(TypeError);
    expect(() => new PromiseRejectionEvent("x", null)).toThrow(TypeError);
  });

  test("needs a promise that is an object", () => {
    expect(() => new PromiseRejectionEvent("x", { promise: null })).toThrow(TypeError);
    expect(() => new PromiseRejectionEvent("x", { promise: 1 })).toThrow(TypeError);
    expect(() => new PromiseRejectionEvent("x", { promise: "p" })).toThrow(TypeError);
  });

  test("takes a function as its promise, which is an object", () => {
    const f = () => {};
    expect(new PromiseRejectionEvent("x", { promise: f }).promise).toBe(f);
  });

  test("does not read reason once promise has failed its conversion", () => {
    let read = false;
    const init = {
      promise: 1,
      get reason() {
        read = true;
        return "r";
      },
    };
    expect(() => new PromiseRejectionEvent("x", init)).toThrow(TypeError);
    expect(read).toBe(false);
  });

  test("reads EventInit's members, then promise and reason, each once", () => {
    const read = [];
    const promise = Promise.resolve();
    const init = {};
    for (const key of ["reason", "promise", "composed", "cancelable", "bubbles"]) {
      Object.defineProperty(init, key, {
        get() {
          read.push(key);
          return key === "promise" ? promise : key === "reason" ? "r" : true;
        },
      });
    }
    const event = new PromiseRejectionEvent("x", init);
    expect(read).toEqual(["bubbles", "cancelable", "composed", "promise", "reason"]);
    expect(event.reason).toBe("r");
  });

  test("makes its object from new.target's prototype", () => {
    class Sub extends PromiseRejectionEvent {}
    const event = new Sub("x", { promise: Promise.resolve() });
    expect(Object.getPrototypeOf(event)).toBe(Sub.prototype);
    expect(event.promise instanceof Promise).toBe(true);
  });

  test("inherits from Event and takes two arguments", () => {
    expect(Object.getPrototypeOf(PromiseRejectionEvent)).toBe(Event);
    expect(Object.getPrototypeOf(PromiseRejectionEvent.prototype)).toBe(Event.prototype);
    expect(PromiseRejectionEvent.length).toBe(2);
  });
});
