/*---
description: CustomEvent.prototype.initCustomEvent, the legacy way to set a custom event's type, flags and detail
features: [CustomEvent, Event, EventTarget]
---*/

describe("CustomEvent.prototype.initCustomEvent", () => {
  test("sets the type, flags and detail", () => {
    const event = new CustomEvent("ping");
    event.initCustomEvent("pong", true, true, 7);
    expect(event.type).toBe("pong");
    expect(event.bubbles).toBe(true);
    expect(event.cancelable).toBe(true);
    expect(event.detail).toBe(7);
  });

  test("defaults detail to null", () => {
    const event = new CustomEvent("ping", { detail: 1 });
    event.initCustomEvent("ping");
    expect(event.detail).toBe(null);
  });

  test("does nothing while the event is being dispatched", () => {
    const target = new EventTarget();
    const event = new CustomEvent("ping", { detail: 1 });
    target.addEventListener("ping", () => { event.initCustomEvent("pong", true, true, 2); });
    target.dispatchEvent(event);
    expect(event.type).toBe("ping");
    expect(event.detail).toBe(1);
  });

  test("requires a type argument", () => {
    expect(() => new CustomEvent("ping").initCustomEvent()).toThrow(TypeError);
  });

  test("rejects a symbol type", () => {
    const event = new CustomEvent("x", { detail: 1 });
    expect(() => event.initCustomEvent(Symbol("y"))).toThrow(TypeError);
    expect(event.type).toBe("x");
    expect(event.detail).toBe(1);
  });

  test("rejects a plain Event as its receiver", () => {
    expect(() => CustomEvent.prototype.initCustomEvent.call(new Event("ping"), "pong")).toThrow(TypeError);
  });
});
