/*---
description: EventTarget.prototype.dispatchEvent dispatch semantics
features: [EventTarget, Event, DOMException]
---*/

describe("EventTarget.prototype.dispatchEvent", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(EventTarget.prototype, "dispatchEvent");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("dispatchEvent");
    expect(desc.value.length).toBe(1);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(new EventTarget(), "dispatchEvent")).toBe(false);
  });

  test("delivers the same event object to the listener", () => {
    const target = new EventTarget();
    let received = null;
    target.addEventListener("ping", (event) => {
      received = event;
    });

    const event = new Event("ping");
    expect(target.dispatchEvent(event)).toBe(true);
    expect(received).toBe(event);
    expect(received.type).toBe("ping");
  });

  test("sets target for the dispatch and clears currentTarget after it", () => {
    const target = new EventTarget();
    let currentDuringDispatch = null;
    target.addEventListener("ping", (event) => {
      currentDuringDispatch = event.currentTarget;
    });

    const event = new Event("ping");
    expect(event.target).toBe(null);
    target.dispatchEvent(event);
    expect(currentDuringDispatch).toBe(target);
    expect(event.target).toBe(target);
    expect(event.currentTarget).toBe(null);
  });

  test("returns false when a cancelable event is canceled", () => {
    const target = new EventTarget();
    target.addEventListener("ping", (event) => event.preventDefault());

    expect(target.dispatchEvent(new Event("ping", { cancelable: true }))).toBe(
      false
    );
    expect(target.dispatchEvent(new Event("ping"))).toBe(true);
  });

  test("returns true when no listener is registered", () => {
    const target = new EventTarget();
    expect(target.dispatchEvent(new Event("ping"))).toBe(true);
  });

  test("throws InvalidStateError while the event is being dispatched", () => {
    const target = new EventTarget();
    let thrown = null;
    target.addEventListener("ping", (event) => {
      try {
        target.dispatchEvent(event);
      } catch (error) {
        thrown = error;
      }
    });

    target.dispatchEvent(new Event("ping"));
    expect(thrown instanceof DOMException).toBe(true);
    expect(thrown.name).toBe("InvalidStateError");
    expect(thrown.code).toBe(11);
  });

  test("allows the same event object to be dispatched again afterwards", () => {
    const target = new EventTarget();
    let calls = 0;
    target.addEventListener("ping", () => {
      calls += 1;
    });

    const event = new Event("ping");
    target.dispatchEvent(event);
    target.dispatchEvent(event);
    expect(calls).toBe(2);
  });

  test("supports nested dispatch of a different event type", () => {
    const target = new EventTarget();
    const order = [];
    target.addEventListener("outer", () => {
      order.push("outer");
      target.dispatchEvent(new Event("inner"));
      order.push("outer-end");
    });
    target.addEventListener("inner", () => order.push("inner"));

    target.dispatchEvent(new Event("outer"));
    expect(order).toEqual(["outer", "inner", "outer-end"]);
  });

  test("supports nested dispatch of the same event type", () => {
    const target = new EventTarget();
    const order = [];
    let depth = 0;
    target.addEventListener("ping", () => {
      depth += 1;
      order.push("enter" + depth);
      // A distinct Event object: re-dispatching the in-flight one is an error.
      if (depth === 1) target.dispatchEvent(new Event("ping"));
      order.push("exit" + depth);
      depth -= 1;
    });

    target.dispatchEvent(new Event("ping"));
    expect(order).toEqual(["enter1", "enter2", "exit2", "exit1"]);
  });

  // DOM § 2.9 inner invoke reports a listener's exception (HTML "report an
  // exception"): it goes to the global error event, never out of
  // dispatchEvent (ADR 0260)
  const reported = (fn) => {
    const errors = [];
    const listener = (event) => {
      errors.push(event.error);
      event.preventDefault();
    };
    globalThis.addEventListener("error", listener);
    try {
      fn();
    } finally {
      globalThis.removeEventListener("error", listener);
    }
    return errors;
  };

  test("still removes a once listener that throws", () => {
    const target = new EventTarget();
    let calls = 0;
    target.addEventListener(
      "boom",
      () => {
        calls += 1;
        throw new RangeError("listener failed");
      },
      { once: true }
    );

    const errors = reported(() => {
      expect(target.dispatchEvent(new Event("boom"))).toBe(true);
    });
    expect(errors.length).toBe(1);
    expect(errors[0] instanceof RangeError).toBe(true);
    expect(calls).toBe(1);
    // The once listener was removed before it ran, so it is gone despite the throw.
    target.dispatchEvent(new Event("boom"));
    expect(calls).toBe(1);
  });

  test("reports an exception thrown by a listener and runs the listeners after it", () => {
    const target = new EventTarget();
    const error = new RangeError("listener failed");
    const order = [];
    target.addEventListener("boom", () => {
      order.push("first");
      throw error;
    });
    target.addEventListener("boom", () => {
      order.push("second");
    });

    const errors = reported(() => {
      expect(() => target.dispatchEvent(new Event("boom"))).not.toThrow();
    });
    expect(errors).toEqual([error]);
    expect(order).toEqual(["first", "second"]);
  });

  test("unwinds dispatch state when a listener throws", () => {
    const target = new EventTarget();
    target.addEventListener("boom", () => {
      throw new RangeError("listener failed");
    });

    const event = new Event("boom");
    const errors = reported(() => {
      target.dispatchEvent(event);
      expect(event.currentTarget).toBe(null);
      // The dispatch flag was cleared, so the event is still reusable.
      target.dispatchEvent(event);
    });
    expect(errors.length).toBe(2);
  });

  test("rejects arguments that are not events", () => {
    const target = new EventTarget();
    expect(() => target.dispatchEvent()).toThrow(TypeError);
    expect(() => target.dispatchEvent({})).toThrow(TypeError);
    expect(() => target.dispatchEvent("ping")).toThrow(TypeError);
  });

  test("rejects incompatible receivers", () => {
    expect(() =>
      EventTarget.prototype.dispatchEvent.call({}, new Event("ping"))
    ).toThrow(TypeError);
  });
});
