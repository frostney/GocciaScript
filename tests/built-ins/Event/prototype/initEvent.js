/*---
description: Event.prototype.initEvent, the legacy way to set an event's type and flags
features: [Event, EventTarget]
---*/

describe("Event.prototype.initEvent", () => {
  test("sets the type, bubbles and cancelable", () => {
    const event = new Event("ping");
    event.initEvent("pong", true, true);
    expect(event.type).toBe("pong");
    expect(event.bubbles).toBe(true);
    expect(event.cancelable).toBe(true);
  });

  test("defaults bubbles and cancelable to false", () => {
    const event = new Event("ping", { bubbles: true, cancelable: true });
    event.initEvent("pong");
    expect(event.bubbles).toBe(false);
    expect(event.cancelable).toBe(false);
  });

  test("clears the canceled flag", () => {
    const event = new Event("ping", { cancelable: true });
    event.preventDefault();
    event.initEvent("ping", false, true);
    expect(event.defaultPrevented).toBe(false);
  });

  test("clears the stop propagation flag", () => {
    const event = new Event("ping");
    event.stopPropagation();
    event.initEvent("ping");
    expect(event.cancelBubble).toBe(false);
  });

  test("does nothing while the event is being dispatched", () => {
    const target = new EventTarget();
    const event = new Event("ping");
    target.addEventListener("ping", () => { event.initEvent("pong", true, true); });
    target.dispatchEvent(event);
    expect(event.type).toBe("ping");
    expect(event.bubbles).toBe(false);
  });

  test("requires a type argument", () => {
    expect(() => new Event("ping").initEvent()).toThrow(TypeError);
  });

  test("rejects a symbol type", () => {
    const event = new Event("x");
    expect(() => event.initEvent(Symbol("y"))).toThrow(TypeError);
    expect(event.type).toBe("x");
  });

  test("rejects a receiver that is not an event", () => {
    expect(() => Event.prototype.initEvent.call({}, "ping")).toThrow(TypeError);
  });
});
