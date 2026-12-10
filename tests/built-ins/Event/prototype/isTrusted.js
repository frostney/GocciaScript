/*---
description: Event's isTrusted, an own unforgeable accessor that is true only for events the engine fires
features: [Event, EventTarget, AbortController]
---*/

describe("Event isTrusted", () => {
  test("is an own enumerable non-configurable accessor on each event", () => {
    const descriptor = Object.getOwnPropertyDescriptor(new Event("ping"), "isTrusted");
    expect(typeof descriptor.get).toBe("function");
    expect(descriptor.set).toBe(undefined);
    expect(descriptor.configurable).toBe(false);
    expect(descriptor.enumerable).toBe(true);
  });

  test("is the one own enumerable key of an event", () => {
    expect(Object.keys(new Event("ping"))).toEqual(["isTrusted"]);
    expect(Object.keys(new CustomEvent("ping", { detail: 1 }))).toEqual(["isTrusted"]);
  });

  test("is copied by a spread", () => {
    expect({ ...new Event("ping") }).toEqual({ isTrusted: false });
  });

  test("is serialized by JSON.stringify", () => {
    expect(JSON.stringify(new Event("ping"))).toBe('{"isTrusted":false}');
  });

  test("has one getter for every event", () => {
    const first = Object.getOwnPropertyDescriptor(new Event("a"), "isTrusted").get;
    const second = Object.getOwnPropertyDescriptor(new CustomEvent("b"), "isTrusted").get;
    expect(first).toBe(second);
  });

  test("is not on Event.prototype", () => {
    expect(Object.getOwnPropertyDescriptor(Event.prototype, "isTrusted")).toBe(undefined);
  });

  test("is false for an event a script constructs", () => {
    expect(new Event("ping").isTrusted).toBe(false);
  });

  test("is false while a script dispatches the event", () => {
    const target = new EventTarget();
    let seen;
    target.addEventListener("ping", (event) => { seen = event.isTrusted; });
    target.dispatchEvent(new Event("ping"));
    expect(seen).toBe(false);
  });

  test("is true for the abort event an AbortSignal fires", () => {
    const controller = new AbortController();
    let seen;
    controller.signal.addEventListener("abort", (event) => { seen = event.isTrusted; });
    controller.abort();
    expect(seen).toBe(true);
  });

  test("becomes false when a script dispatches a trusted event again", () => {
    const controller = new AbortController();
    let abortEvent;
    controller.signal.addEventListener("abort", (event) => { abortEvent = event; });
    controller.abort();
    new EventTarget().dispatchEvent(abortEvent);
    expect(abortEvent.isTrusted).toBe(false);
  });

  test("its getter rejects a receiver that is not an event", () => {
    const getter = Object.getOwnPropertyDescriptor(new Event("ping"), "isTrusted").get;
    expect(() => getter.call({})).toThrow(TypeError);
  });
});
