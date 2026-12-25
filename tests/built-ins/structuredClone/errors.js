/*---
description: structuredClone throws on non-cloneable values
features: [structuredClone]
---*/

test("throws DOMException with DataCloneError on function", () => {
  try {
    structuredClone(() => {});
  } catch (e) {
    expect(e instanceof DOMException).toBe(true);
    expect(e.name).toBe("DataCloneError");
    expect(e.code).toBe(25);
    expect(e.message.includes("could not be cloned")).toBe(true);
    return;
  }
  expect(true).toBe(false);
});

test("throws DOMException with DataCloneError on symbol", () => {
  try {
    structuredClone(Symbol("test"));
  } catch (e) {
    expect(e instanceof DOMException).toBe(true);
    expect(e.name).toBe("DataCloneError");
    expect(e.code).toBe(25);
    return;
  }
  expect(true).toBe(false);
});

test("throws when no arguments provided", () => {
  expect(() => structuredClone()).toThrow(TypeError);
});

test("throws DOMException with DataCloneError on object containing a function", () => {
  try {
    structuredClone({ fn: () => {} });
  } catch (e) {
    expect(e instanceof DOMException).toBe(true);
    expect(e.name).toBe("DataCloneError");
    expect(e.code).toBe(25);
    return;
  }
  expect(true).toBe(false);
});

test("clones object with accessor property by reading getter value", () => {
  const obj = {};
  Object.defineProperty(obj, "value", {
    get() {
      return 42;
    },
    enumerable: true,
    configurable: true,
  });
  const clone = structuredClone(obj);
  expect(clone.value).toBe(42);
  expect(clone !== obj).toBe(true);
});

test("second argument (options) with an empty transfer list clones as without one", () => {
  const original = { a: 1 };
  const clone = structuredClone(original, { transfer: [] });
  expect(clone.a).toBe(1);
  expect(clone !== original).toBe(true);
});

test("second argument with arbitrary value does not throw", () => {
  expect(structuredClone(42, undefined)).toBe(42);
  expect(structuredClone("hello", null)).toBe("hello");
  expect(structuredClone(true, {})).toBe(true);
});

// DOMException is a serializable platform object: its name and message
// survive, and the clone is a DOMException of the current realm.
test("clones a DOMException as a DOMException", () => {
  const original = new DOMException("msg", "AbortError");
  original.extra = 1;
  const clone = structuredClone(original);
  expect(clone instanceof DOMException).toBe(true);
  expect(clone).not.toBe(original);
  expect(clone.name).toBe("AbortError");
  expect(clone.message).toBe("msg");
  expect(clone.code).toBe(20);
  expect(clone.extra).toBeUndefined();
});

test("clones a DOMException with the default name", () => {
  const clone = structuredClone(new DOMException("x"));
  expect(clone.name).toBe("Error");
  expect(clone.message).toBe("x");
  expect(clone.code).toBe(0);
});

test("clones a DOMException named InUseAttributeError with its legacy code", () => {
  const clone = structuredClone(new DOMException("m", "InUseAttributeError"));
  expect(clone.name).toBe("InUseAttributeError");
  expect(clone.message).toBe("m");
  expect(clone.code).toBe(10);
});

test("one DOMException cloned twice is one clone", () => {
  const exception = new DOMException("x");
  const [first, second] = structuredClone([exception, exception]);
  expect(first).toBe(second);
});

test("a DOMException clone keeps the original's stack", () => {
  const exception = new DOMException("x", "AbortError");
  const clone = structuredClone(exception);
  expect(typeof clone.stack).toBe("string");
  expect(clone.stack).toBe(exception.stack);
});

// the stack is the one the engine wrote (HTML: a string that represents the
// exception's [[Stack]]), read from its own data property: a getter a script
// put in its place is not called
test("a DOMException clone does not call a stack getter", () => {
  const exception = new DOMException("x", "AbortError");
  let calls = 0;
  Object.defineProperty(exception, "stack", { get() { calls++; throw new Error("the getter ran"); }, configurable: true });
  const clone = structuredClone(exception);
  expect(calls).toBe(0);
  expect(clone.name).toBe("AbortError");
  expect(clone.stack).toBe("");
});

test("a DOMException with its stack deleted clones with an empty stack", () => {
  const exception = new DOMException("x", "AbortError");
  delete exception.stack;
  expect(structuredClone(exception).stack).toBe("");
});

test("a DOMException clone has no own name, message or code", () => {
  const clone = structuredClone(new DOMException("m", "DataCloneError"));
  expect(Object.keys(clone)).toEqual([]);
  expect([clone.name, clone.message, clone.code]).toEqual(["DataCloneError", "m", 25]);
});

// a DOMException's name and message are getters on DOMException.prototype with no setter, so a test replaces one with an
// own data property that shadows it
const shadow = (e, key, value) => {
  Object.defineProperty(e, key, { value, writable: true, enumerable: true, configurable: true });
};

test("clones a DOMException whose message was replaced with a Symbol", () => {
  const original = new DOMException("orig", "AbortError");
  shadow(original, "message", Symbol("s"));
  const clone = structuredClone(original);
  expect(clone instanceof DOMException).toBe(true);
  expect(clone.message).toBe("orig");
  expect(clone.name).toBe("AbortError");
  expect(clone.code).toBe(20);
});

test("clones a DOMException whose name was replaced with a Symbol", () => {
  const original = new DOMException("orig", "AbortError");
  shadow(original, "name", Symbol("n"));
  const clone = structuredClone(original);
  expect(clone instanceof DOMException).toBe(true);
  expect(clone.message).toBe("orig");
  expect(clone.name).toBe("AbortError");
  expect(clone.code).toBe(20);
});

test("clones a DOMException without converting a replaced message object", () => {
  const original = new DOMException("orig", "AbortError");
  let calls = 0;
  shadow(original, "message", { toString() { calls++; return "other"; } });
  const clone = structuredClone(original);
  expect(calls).toBe(0);
  expect(clone.message).toBe("orig");
  expect(clone.name).toBe("AbortError");
  expect(clone.code).toBe(20);
});

test("clones a DOMException without converting a replaced name object", () => {
  const original = new DOMException("orig", "AbortError");
  let calls = 0;
  shadow(original, "name", { toString() { calls++; return "NotFoundError"; } });
  const clone = structuredClone(original);
  expect(calls).toBe(0);
  expect(clone.message).toBe("orig");
  expect(clone.name).toBe("AbortError");
  expect(clone.code).toBe(20);
});

test("clones a DOMException without invoking Symbol.toPrimitive on a replaced message", () => {
  const original = new DOMException("orig", "AbortError");
  let calls = 0;
  shadow(original, "message", { [Symbol.toPrimitive]() { calls++; return "prim"; } });
  const clone = structuredClone(original);
  expect(calls).toBe(0);
  expect(clone.message).toBe("orig");
  expect(clone.name).toBe("AbortError");
  expect(clone.code).toBe(20);
});

test("clones a DOMException without invoking a message accessor", () => {
  const original = new DOMException("orig", "AbortError");
  let calls = 0;
  Object.defineProperty(original, "message", {
    get() { calls++; throw new RangeError("boom"); },
    configurable: true,
  });
  const clone = structuredClone(original);
  expect(calls).toBe(0);
  expect(clone.message).toBe("orig");
  expect(clone.name).toBe("AbortError");
  expect(clone.code).toBe(20);
});

test("clones a DOMException without invoking a name accessor", () => {
  const original = new DOMException("orig", "AbortError");
  let calls = 0;
  Object.defineProperty(original, "name", {
    get() { calls++; throw new RangeError("boom"); },
    configurable: true,
  });
  const clone = structuredClone(original);
  expect(calls).toBe(0);
  expect(clone.message).toBe("orig");
  expect(clone.name).toBe("AbortError");
  expect(clone.code).toBe(20);
});

test("clones a DOMException from the strings its arguments converted to", () => {
  let messageCalls = 0;
  let nameCalls = 0;
  const original = new DOMException(
    { toString() { messageCalls++; return "M" + messageCalls; } },
    { toString() { nameCalls++; return "AbortError"; } },
  );
  const clone = structuredClone(original);
  expect(messageCalls).toBe(1);
  expect(nameCalls).toBe(1);
  expect(clone.message).toBe("M1");
  expect(clone.name).toBe("AbortError");
  expect(clone.code).toBe(20);
});

test("clones a DOMException with the message and name it was constructed with after own properties replace both", () => {
  const original = new DOMException("orig", "AbortError");
  shadow(original, "message", "changed");
  shadow(original, "name", "NotFoundError");
  const clone = structuredClone(original);
  expect(clone.message).toBe("orig");
  expect(clone.name).toBe("AbortError");
  expect(clone.code).toBe(20);
});

test("clones a DOMException into an object with Error.isError true", () => {
  const original = new DOMException("msg", "AbortError");
  const clone = structuredClone(original);
  expect(clone instanceof DOMException).toBe(true);
  expect(Error.isError(clone)).toBe(true);
});

// an ordinary object that only inherits from DOMException.prototype has no
// [[ErrorData]] and none of a DOMException's slots: HTML's last step copies it
test("clones Object.create(DOMException.prototype) as an empty plain object", () => {
  const clone = structuredClone(Object.create(DOMException.prototype));
  expect(clone instanceof DOMException).toBe(false);
  expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
  expect(clone).toEqual({});
});
