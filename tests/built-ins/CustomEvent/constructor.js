/*---
description: CustomEvent, an Event that carries a detail value
features: [CustomEvent, Event, EventTarget]
---*/

describe("CustomEvent constructor", () => {
  test("is exposed as a runtime global", () => {
    expect(typeof CustomEvent).toBe("function");
    expect(Goccia.runtimeGlobals.includes("CustomEvent")).toBe(true);
  });

  test("creates an Event subclass", () => {
    const event = new CustomEvent("ping");
    expect(event instanceof CustomEvent).toBe(true);
    expect(event instanceof Event).toBe(true);
    expect(Object.getPrototypeOf(CustomEvent)).toBe(Event);
    expect(Object.prototype.toString.call(event)).toBe("[object CustomEvent]");
  });

  test("defaults detail to null", () => {
    expect(new CustomEvent("ping").detail).toBe(null);
    expect(new CustomEvent("ping", {}).detail).toBe(null);
    expect(new CustomEvent("ping", { detail: undefined }).detail).toBe(null);
  });

  test("reads detail and the EventInit members from the init dictionary", () => {
    const detail = { value: 54 };
    const event = new CustomEvent("$", { detail, cancelable: true, sweet: "x" });
    expect(event.detail).toBe(detail);
    expect(event.cancelable).toBe(true);
    expect(event.bubbles).toBe(false);
    expect(event.sweet).toBe(undefined);
  });

  test("reads each init member once, EventInit's before detail", () => {
    const order = [];
    const init = {};
    for (const name of ["bubbles", "cancelable", "composed", "detail"]) {
      Object.defineProperty(init, name, { get() { order.push(name); return name === "detail" ? 1 : false; } });
    }
    new CustomEvent("ping", init);
    expect(order).toEqual(["bubbles", "cancelable", "composed", "detail"]);
  });

  test("carries its detail to a listener", () => {
    const target = new EventTarget();
    let received;
    target.addEventListener("ping", (event) => { received = event.detail; });
    target.dispatchEvent(new CustomEvent("ping", { detail: "hello" }));
    expect(received).toBe("hello");
  });

  test("requires a type argument", () => {
    expect(() => new CustomEvent()).toThrow(TypeError);
  });

  test("rejects a non-object init dictionary", () => {
    expect(() => new CustomEvent("ping", 42)).toThrow(TypeError);
  });

  test("requires construction with new", () => {
    expect(() => CustomEvent("ping")).toThrow(TypeError);
  });

  test("its detail getter rejects a plain Event", () => {
    const getter = Object.getOwnPropertyDescriptor(CustomEvent.prototype, "detail").get;
    expect(() => getter.call(new Event("ping"))).toThrow(TypeError);
  });
});
