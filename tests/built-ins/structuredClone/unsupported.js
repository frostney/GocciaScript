/*---
description: structuredClone throws DataCloneError for objects it has no serialization for
features: [structuredClone]
---*/

// StructuredSerializeInternal throws for an object with an internal slot it
// has no branch for and for a platform object that is not serializable,
// instead of copying its properties into a plain object. A Proxy throws too,
// even around an array, which the spec's IsArray step would see through: this
// follows V8 and SpiderMonkey.
const expectDataCloneError = (value, message) => {
  let error;
  try {
    structuredClone(value);
  } catch (e) {
    error = e;
  }
  expect(error instanceof DOMException).toBe(true);
  expect(error.name).toBe("DataCloneError");
  if (message !== undefined) expect(error.message).toBe(message);
};

describe("values with no serialization", () => {
  test("a Proxy", () => {
    expectDataCloneError(new Proxy({}, {}));
    expectDataCloneError(new Proxy([], {}));
  });

  test("a Symbol object", () => {
    expectDataCloneError(Object(Symbol("s")));
  });

  test("a Promise", () => {
    expectDataCloneError(Promise.resolve(1));
  });

  test("iterators and generators", () => {
    expectDataCloneError([1].values());
    expectDataCloneError(new Map().entries());
    expectDataCloneError("a".matchAll(/a/g));
    expectDataCloneError([1].values().map((x) => x));
    const generator = { *items() {} }.items();
    expectDataCloneError(generator);
  });

  test("a DisposableStack", () => {
    expectDataCloneError(new DisposableStack());
  });

  test("a Temporal object", () => {
    expectDataCloneError(Temporal.Duration.from({ days: 1 }));
  });

  test("platform objects that are not serializable", () => {
    expectDataCloneError(new URL("http://example.com/"));
    expectDataCloneError(new Headers());
  });

  test("the events' objects", () => {
    expectDataCloneError(new Event("x"));
    expectDataCloneError(new CustomEvent("x", { detail: 1 }));
    expectDataCloneError(new ErrorEvent("error"));
    expectDataCloneError(new AbortController());
    expectDataCloneError(new AbortController().signal);
  });

  test("the encoding classes", () => {
    expectDataCloneError(new TextEncoder());
    expectDataCloneError(new TextDecoder());
  });

  test("URLSearchParams and Response", () => {
    expectDataCloneError(new URLSearchParams("a=1"));
    expectDataCloneError(new Response("x"));
  });

  test("the message names the object by the string Symbol.toStringTag it has or inherits", () => {
    expectDataCloneError(new WeakMap(), "WeakMap object could not be cloned.");
    const tagged = Object.defineProperty(new WeakMap(), Symbol.toStringTag, { value: "Custom" });
    expectDataCloneError(tagged, "Custom object could not be cloned.");
  });

  test("is refused without running a Symbol.toStringTag getter", () => {
    const value = new WeakMap();
    let reads = 0;
    Object.defineProperty(value, Symbol.toStringTag, {
      get() {
        reads++;
        throw new Error("the getter ran");
      },
    });
    expectDataCloneError(value, "Object object could not be cloned.");
    expect(reads).toBe(0);
  });

  test("a Proxy that cannot be called is refused without running a trap, also once it is revoked", () => {
    let calls = 0;
    const trap = () => {
      calls++;
      throw new Error("a trap ran");
    };
    const handler = new Proxy({}, { get: () => trap });
    expectDataCloneError(new Proxy([], handler), "Proxy object could not be cloned.");
    expect(calls).toBe(0);
    const revocable = Proxy.revocable({}, {});
    revocable.revoke();
    expectDataCloneError(revocable.proxy, "Proxy object could not be cloned.");
  });

  test("inside another value", () => {
    expectDataCloneError({ nested: Promise.resolve() });
    expectDataCloneError([new Proxy({}, {})]);
  });
});

describe("values that still clone through the property walk", () => {
  test("a class instance and a null-prototype object", () => {
    class Point {
      constructor() {
        this.x = 1;
      }
    }
    expect(structuredClone(new Point())).toEqual({ x: 1 });
    const bare = Object.create(null);
    bare.y = 2;
    expect(structuredClone(bare).y).toBe(2);
  });

  // A DisposableStack is recognized by its class, not by looking its address
  // up in the stacks' side table, which still lists stacks that have been
  // collected.
  test("a plain object allocated after DisposableStacks were collected", () => {
    const makeStacks = () => Array.from({ length: 50 }, () => new DisposableStack()).length;
    makeStacks();
    Goccia.gc();
    const objects = Array.from({ length: 100 }, (_, i) => {
      const bare = Object.create(null);
      bare.i = i;
      return bare;
    });
    expect(structuredClone(objects).map((o) => o.i)).toEqual(objects.map((o) => o.i));
  });

  test("the object Proxy.revocable returns, once its functions are gone", () => {
    const revocable = Proxy.revocable({}, {});
    delete revocable.proxy;
    delete revocable.revoke;
    revocable.x = 1;
    expect(structuredClone(revocable)).toEqual({ x: 1 });
  });

  test("namespace objects without internal slots", () => {
    expect(structuredClone(Math)).toEqual({});
    expect(structuredClone(JSON)).toEqual({});
  });

  // neither has a Blob's bytes: HTML's last step copies each as any other
  // ordinary object
  test("an object that only inherits from Blob.prototype", () => {
    const clone = structuredClone(Object.create(Blob.prototype));
    expect(clone instanceof Blob).toBe(false);
    expect(clone).toEqual({});
  });

  test("an object that only inherits from File.prototype", () => {
    const clone = structuredClone(Object.create(File.prototype));
    expect(clone instanceof File).toBe(false);
    expect(clone).toEqual({});
  });
});

// An interface's prototype object is an ordinary object: the property walk
// reads its own enumerable properties in order, and its members are
// enumerable (Web IDL). A prototype whose first member is an operation reaches
// a function, which has no serialization (DataCloneError); one whose first
// member is an attribute calls its getter on the prototype object, which is not
// a platform object, and the getter's TypeError propagates.
describe("an interface prototype object, whose members are enumerable", () => {
  test("EventTarget.prototype throws DataCloneError", () => {
    expectDataCloneError(EventTarget.prototype);
  });

  test("Event.prototype throws the TypeError of its first attribute's getter", () => {
    expect(() => structuredClone(Event.prototype)).toThrow(TypeError);
  });

  test("AbortSignal.prototype throws the TypeError of its first attribute's getter", () => {
    expect(() => structuredClone(AbortSignal.prototype)).toThrow(TypeError);
  });
});
