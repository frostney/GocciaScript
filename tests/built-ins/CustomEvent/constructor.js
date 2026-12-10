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

  test("rejects a symbol type", () => {
    expect(() => new CustomEvent(Symbol("x"))).toThrow(TypeError);
  });

  test("falls back to CustomEvent.prototype when new.target has no prototype object", () => {
    // a bound class is a constructor with no "prototype" property
    const newTarget = (class {}).bind(null);
    expect(newTarget.prototype).toBe(undefined);
    const event = Reflect.construct(CustomEvent, ["x", { detail: 7 }], newTarget);
    expect(Object.getPrototypeOf(event)).toBe(CustomEvent.prototype);
    expect(event.type).toBe("x");
    expect(event.detail).toBe(7);
  });

  test("uses new.target's prototype when it is an object", () => {
    class NewTarget extends CustomEvent {}
    const event = Reflect.construct(CustomEvent, ["x"], NewTarget);
    expect(Object.getPrototypeOf(event)).toBe(NewTarget.prototype);
    expect(event.type).toBe("x");
  });

  test("does not call the constructor's current parent", () => {
    let called = false;
    class Replacement { constructor() { called = true; } }
    Object.setPrototypeOf(CustomEvent, Replacement);
    try {
      const event = new CustomEvent("x", { detail: 1 });
      expect(called).toBe(false);
      expect(event.type).toBe("x");
      expect(event.detail).toBe(1);
    } finally {
      Object.setPrototypeOf(CustomEvent, Event);
    }
  });

  test("supports subclassing with class syntax", () => {
    class Ping extends CustomEvent {
      extra = "yes";
      constructor(detail) { super("ping", { detail }); }
    }
    const event = new Ping(3);
    expect(event instanceof Ping).toBe(true);
    expect(event.type).toBe("ping");
    expect(event.detail).toBe(3);
    expect(event.extra).toBe("yes");
  });

  test("its detail getter rejects a plain Event", () => {
    const getter = Object.getOwnPropertyDescriptor(CustomEvent.prototype, "detail").get;
    expect(() => getter.call(new Event("ping"))).toThrow(TypeError);
  });
});

describe("CustomEvent's operations, as Web IDL defines them", () => {
  test.each([
    ["initCustomEvent", 1],
  ])("CustomEvent.prototype.%s is an enumerable, writable, configurable method", (key, length) => {
    const desc = Object.getOwnPropertyDescriptor(CustomEvent.prototype, key);
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe(key);
    expect(desc.value.length).toBe(length);
  });

  test.each([
    ["initCustomEvent"],
  ])("an instance has no own %s", (key) => {
    expect(Object.hasOwn(new CustomEvent("ping"), key)).toBe(false);
  });

  test("constructor and its symbol-keyed members stay not enumerable", () => {
    expect(CustomEvent.prototype.propertyIsEnumerable("constructor")).toBe(false);
    expect(CustomEvent.prototype.propertyIsEnumerable(Symbol.toStringTag)).toBe(false);
  });

  // The `detail` accessor stays not enumerable (ADR 0104), so the operation
  // is the only key.
  test("Object.keys lists the prototype's members in the order they are defined", () => {
    expect(Object.keys(CustomEvent.prototype)).toEqual(["initCustomEvent"]);
  });
});
