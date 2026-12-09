/*---
description: AbortSignal's interface object, and the signals it makes after a script replaces its parent
features: [AbortSignal, AbortController, structuredClone]
---*/

// AbortSignal has no public constructor: AbortSignal.abort, timeout and any
// and the AbortController constructor make each signal. Making one never calls
// AbortSignal's parent, which a script can replace, so a constructor the script
// puts there cannot hand back an object of its own to become the signal.

const withParent = (parent, body) => {
  const saved = Object.getPrototypeOf(AbortSignal);
  Object.setPrototypeOf(AbortSignal, parent);
  try {
    return body();
  } finally {
    Object.setPrototypeOf(AbortSignal, saved);
  }
};
const parentReturning = (object) => class {
  constructor() {
    return object;
  }
};
const isSignal = (value) => {
  try {
    Object.getOwnPropertyDescriptor(AbortSignal.prototype, "aborted").get.call(value);
    return true;
  } catch {
    return false;
  }
};

describe("the interface object", () => {
  test("inherits from EventTarget", () => {
    expect(Object.getPrototypeOf(AbortSignal)).toBe(EventTarget);
    expect(Object.getPrototypeOf(AbortSignal.prototype)).toBe(EventTarget.prototype);
  });

  test("a signal is an EventTarget whose listeners hear its abort event", () => {
    const controller = new AbortController();
    let heard = 0;
    controller.signal.addEventListener("abort", () => { heard++; });
    controller.abort();
    expect(controller.signal instanceof EventTarget).toBe(true);
    expect(heard).toBe(1);
  });

  test("an instance of a script class that extends AbortSignal cannot be made", () => {
    expect(() => new (class S extends AbortSignal {})()).toThrow(TypeError);
  });
});

describe("after a script replaces AbortSignal's parent with a constructor that returns its own object", () => {
  test("AbortSignal.abort returns a signal of its own", () => {
    const object = { x: 1 };
    const signal = withParent(parentReturning(object), () => AbortSignal.abort("why"));
    expect(signal).not.toBe(object);
    expect(signal.aborted).toBe(true);
    expect(signal.reason).toBe("why");
    expect(isSignal(object)).toBe(false);
  });

  test("AbortSignal.timeout returns a signal of its own", () => {
    const object = { x: 1 };
    const signal = withParent(parentReturning(object), () => AbortSignal.timeout(0));
    expect(signal).not.toBe(object);
    expect(signal.aborted).toBe(false);
    expect(isSignal(object)).toBe(false);
  });

  test("AbortSignal.any returns a signal of its own", () => {
    const object = { x: 1 };
    const signal = withParent(parentReturning(object), () => AbortSignal.any([AbortSignal.abort("why")]));
    expect(signal).not.toBe(object);
    expect(signal.reason).toBe("why");
    expect(isSignal(object)).toBe(false);
  });

  test("an AbortController's signal is a signal of its own", () => {
    const object = { x: 1 };
    const controller = withParent(parentReturning(object), () => new AbortController());
    expect(controller.signal).not.toBe(object);
    controller.abort("why");
    expect(controller.signal.reason).toBe("why");
    expect(isSignal(object)).toBe(false);
  });

  test("the script's object still clones as its own data", () => {
    const object = { x: 1 };
    withParent(parentReturning(object), () => {
      AbortSignal.abort();
      new AbortController();
    });
    expect(structuredClone(object)).toEqual({ x: 1 });
  });

  test("a signal made then still throws DataCloneError", () => {
    const signal = withParent(parentReturning({ x: 1 }), () => AbortSignal.abort());
    expect(() => structuredClone(signal)).toThrow(expect.objectContaining({ name: "DataCloneError", code: 25 }));
  });
});
