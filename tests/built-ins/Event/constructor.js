/*---
description: Event constructor and instance state
features: [Event, EventTarget]
---*/

describe("Event constructor", () => {
  test("is exposed as a runtime global", () => {
    expect(typeof Event).toBe("function");
    expect(Goccia.runtimeGlobals.includes("Event")).toBe(true);
  });

  test("creates an Event with the supplied type", () => {
    const event = new Event("ping");
    expect(event instanceof Event).toBe(true);
    expect(event.type).toBe("ping");
    expect(Object.prototype.toString.call(event)).toBe("[object Event]");
  });

  test("defaults bubbles, cancelable and defaultPrevented to false", () => {
    const event = new Event("ping");
    expect(event.bubbles).toBe(false);
    expect(event.cancelable).toBe(false);
    expect(event.defaultPrevented).toBe(false);
  });

  test("reads bubbles and cancelable from the init dictionary", () => {
    const event = new Event("ping", { bubbles: true, cancelable: true });
    expect(event.bubbles).toBe(true);
    expect(event.cancelable).toBe(true);
  });

  test("starts with a null target and currentTarget", () => {
    const event = new Event("ping");
    expect(event.target).toBe(null);
    expect(event.currentTarget).toBe(null);
  });

  test("coerces the type argument to a string", () => {
    expect(new Event(42).type).toBe("42");
  });

  test("rejects a symbol type", () => {
    expect(() => new Event(Symbol("x"))).toThrow(TypeError);
  });

  test("falls back to Event.prototype when new.target has no prototype object", () => {
    // a bound class is a constructor with no "prototype" property
    const newTarget = (class {}).bind(null);
    expect(newTarget.prototype).toBe(undefined);
    const event = Reflect.construct(Event, ["x", { cancelable: true }], newTarget);
    expect(Object.getPrototypeOf(event)).toBe(Event.prototype);
    expect(event.type).toBe("x");
    expect(event.cancelable).toBe(true);
  });

  test("requires a type argument", () => {
    expect(() => new Event()).toThrow(TypeError);
  });

  test("treats null and undefined init as an absent dictionary", () => {
    expect(new Event("ping", null).bubbles).toBe(false);
    expect(new Event("ping", undefined).bubbles).toBe(false);
  });

  test("rejects a non-object init dictionary", () => {
    expect(() => new Event("ping", 42)).toThrow(TypeError);
    expect(() => new Event("ping", "init")).toThrow(TypeError);
  });

  test("requires construction with new", () => {
    expect(() => Event("ping")).toThrow(TypeError);
  });

  test("supports subclassing with class syntax", () => {
    class ReadyEvent extends Event {
      constructor(type) {
        super(type);
        this.detail = "ready";
      }
    }

    const target = new EventTarget();
    let received = null;
    target.addEventListener("ready", (event) => {
      received = event;
    });

    const event = new ReadyEvent("ready");
    target.dispatchEvent(event);
    expect(received).toBe(event);
    expect(received instanceof ReadyEvent).toBe(true);
    expect(received instanceof Event).toBe(true);
    expect(received.type).toBe("ready");
    expect(received.detail).toBe("ready");
  });

  test("has the eventPhase constants on the interface and its prototype", () => {
    const phases = [["NONE", 0], ["CAPTURING_PHASE", 1], ["AT_TARGET", 2], ["BUBBLING_PHASE", 3]];
    for (const [name, value] of phases) {
      for (const holder of [Event, Event.prototype]) {
        const descriptor = Object.getOwnPropertyDescriptor(holder, name);
        expect(descriptor.value).toBe(value);
        expect(descriptor.writable).toBe(false);
        expect(descriptor.enumerable).toBe(true);
        expect(descriptor.configurable).toBe(false);
      }
    }
  });

  test("starts with eventPhase NONE", () => {
    expect(new Event("ping").eventPhase).toBe(Event.NONE);
  });

  test("converts the type before it reads the init dictionary", () => {
    const order = [];
    new Event({ toString() { order.push("type"); return "ping"; } }, {
      get bubbles() { order.push("bubbles"); return false; },
    });
    expect(order).toEqual(["type", "bubbles"]);
  });

  test("rejects incompatible receivers on its accessors", () => {
    const descriptor = Object.getOwnPropertyDescriptor(
      Event.prototype,
      "type"
    );
    expect(() => descriptor.get.call({})).toThrow(TypeError);
  });

  // Deliberate deviation from WebIDL, recorded in ADR 0104: this runtime's
  // accessors are non-enumerable, matching the pre-existing AbortSignal
  // `aborted` and `reason` accessors rather than WebIDL's enumerable
  // interface attributes. Its operations and constants are enumerable, as
  // WebIDL defines them, so they are the only keys.
  test("exposes its accessors as non-enumerable, unlike WebIDL", () => {
    expect(Object.keys(Event.prototype)).toEqual([
      "composedPath", "stopPropagation", "stopImmediatePropagation", "preventDefault", "initEvent",
      "NONE", "CAPTURING_PHASE", "AT_TARGET", "BUBBLING_PHASE",
    ]);

    for (const name of ["type", "bubbles", "cancelable", "defaultPrevented"]) {
      const descriptor = Object.getOwnPropertyDescriptor(Event.prototype, name);
      expect(typeof descriptor.get).toBe("function");
      expect(descriptor.enumerable).toBe(false);
      expect(descriptor.configurable).toBe(true);
    }
  });
});

describe("Event's operations, as Web IDL defines them", () => {
  test.each([
    ["composedPath", 0],
    ["stopPropagation", 0],
    ["stopImmediatePropagation", 0],
    ["preventDefault", 0],
    ["initEvent", 1],
  ])("Event.prototype.%s is an enumerable, writable, configurable method", (key, length) => {
    const desc = Object.getOwnPropertyDescriptor(Event.prototype, key);
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe(key);
    expect(desc.value.length).toBe(length);
  });

  test.each([
    ["composedPath"],
    ["stopPropagation"],
    ["stopImmediatePropagation"],
    ["preventDefault"],
    ["initEvent"],
  ])("an instance has no own %s", (key) => {
    expect(Object.hasOwn(new Event("ping"), key)).toBe(false);
  });

  test("constructor and its symbol-keyed members stay not enumerable", () => {
    expect(Event.prototype.propertyIsEnumerable("constructor")).toBe(false);
    expect(Event.prototype.propertyIsEnumerable(Symbol.toStringTag)).toBe(false);
  });
});
