/*---
description: structuredClone recognizes an instance of a built-in by the internal slots its constructor installed, not by its prototype
features: [structuredClone]
---*/

// A built-in written in a prelude keeps its internal slots in private fields.
// Those fields are what makes an object an instance: a real instance still
// throws DataCloneError (or clones as a DOMException, Blob or File) when a
// script has changed its prototype, an instance of a script class that extends
// the built-in is still one, and an object that only inherits from the
// prototype is not one (tests/built-ins/structuredClone/inherited-prototypes.js).

const expectDataCloneError = (make) => {
  expect(() => structuredClone(make())).toThrow(DOMException);
  expect(() => structuredClone(make())).toThrow(expect.objectContaining({ name: "DataCloneError", code: 25 }));
};
const url = () => new URL("https://a.example/");

describe("a prelude class that keeps its state in private fields", () => {
  test("a URL throws DataCloneError", () => {
    expectDataCloneError(url);
  });

  test("an instance of a script class that extends URL throws DataCloneError", () => {
    expectDataCloneError(() => new (class U extends URL {})("https://a.example/"));
  });

  test("a URL whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(url(), null));
  });

  test("a URL whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(url(), Object.prototype));
  });

  test("a frozen URL whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.freeze(Object.setPrototypeOf(url(), null)));
  });

  test("an Event whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new Event("x"), null));
  });

  test("an instance of a script class that extends Event throws DataCloneError", () => {
    expectDataCloneError(() => new (class E extends Event {})("x"));
  });

  test("a WeakMap whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new WeakMap(), Object.prototype));
  });

  test("a DisposableStack whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new DisposableStack(), null));
  });

  test("an instance of a script class with private fields named like a built-in's still clones as its fields", () => {
    const value = new (class { #list = [1]; #bytes = 2; x = 1; })();
    expect(structuredClone(value)).toEqual({ x: 1 });
  });
});

describe("a host class", () => {
  test("Headers throws DataCloneError", () => {
    expectDataCloneError(() => new Headers());
  });

  test("an instance of a script class that extends Headers throws DataCloneError", () => {
    expectDataCloneError(() => new (class H extends Headers {})());
  });

  test("Headers whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new Headers(), null));
  });

  test("a Response whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new Response("x"), Object.prototype));
  });

  test("performance throws DataCloneError", () => {
    expectDataCloneError(() => performance);
  });

  test("performance with its prototype set to null throws DataCloneError", () => {
    const prototype = Object.getPrototypeOf(performance);
    try {
      expectDataCloneError(() => Object.setPrototypeOf(performance, null));
    } finally {
      Object.setPrototypeOf(performance, prototype);
    }
  });
});

describe("a namespace's class", () => {
  test("a Temporal.Duration throws DataCloneError", () => {
    expectDataCloneError(() => Temporal.Duration.from({ days: 1 }));
  });

  test("an instance of a script class that extends Temporal.Duration throws DataCloneError", () => {
    expectDataCloneError(() => new (class D extends Temporal.Duration {})(0, 0, 0, 1));
  });

  test("a Temporal.Duration whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(Temporal.Duration.from({ days: 1 }), null));
  });

  test("an Intl.NumberFormat whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new Intl.NumberFormat("en"), Object.prototype));
  });

  test("an instance of a script class that extends Intl.NumberFormat throws DataCloneError", () => {
    expectDataCloneError(() => new (class N extends Intl.NumberFormat {})("en"));
  });

  test("the segments Intl.Segmenter.prototype.segment returns throw DataCloneError", () => {
    expectDataCloneError(() => new Intl.Segmenter("en").segment("ab"));
  });
});

describe("iterators and generators", () => {
  test("an array iterator whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf([1].values(), null));
  });

  test("an iterator helper whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf([1].values().map((x) => x), null));
  });

  test("an iterator Iterator.from wraps whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(Iterator.from({ next: () => ({ done: true }) }), null));
  });

  test("a Headers iterator whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new Headers().entries(), null));
  });

  test("a URLSearchParams iterator throws DataCloneError", () => {
    expectDataCloneError(() => new URLSearchParams("a=1").entries());
  });

  test("a URLSearchParams iterator whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new URLSearchParams("a=1").entries(), null));
  });

  test("a URLSearchParams iterator still iterates its pairs", () => {
    expect([...new URLSearchParams("a=1&b=2").entries()]).toEqual([["a", "1"], ["b", "2"]]);
  });

  test("a generator object whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf({ *items() {} }.items(), null));
  });

  // the Iterator constructor makes an ordinary object with no internal slot
  test("an instance of a script class that extends Iterator clones as its own data", () => {
    const value = new (class I extends Iterator {})();
    value.a = 1;
    const clone = structuredClone(value);
    expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
    expect(clone).toEqual({ a: 1 });
  });
});

describe("a serializable platform object", () => {
  test("a DOMException whose prototype was set to null clones as a DOMException", () => {
    const clone = structuredClone(Object.setPrototypeOf(new DOMException("m", "AbortError"), null));
    expect(clone instanceof DOMException).toBe(true);
    expect(clone.name).toBe("AbortError");
    expect(clone.message).toBe("m");
  });

  test("a Blob whose prototype was set to null clones as a Blob", async () => {
    const clone = structuredClone(Object.setPrototypeOf(new Blob(["ab"]), null));
    expect(clone instanceof Blob).toBe(true);
    expect(await clone.text()).toBe("ab");
  });

  test("a File whose prototype was set to Object.prototype clones as a File", () => {
    const clone = structuredClone(Object.setPrototypeOf(new File(["ab"], "f.txt"), Object.prototype));
    expect(clone instanceof File).toBe(true);
    expect(clone.name).toBe("f.txt");
  });
});

describe("a native class", () => {
  test("a Map whose prototype was set to null still clones as a Map", () => {
    const clone = structuredClone(Object.setPrototypeOf(new Map([[1, 2]]), null));
    expect(clone instanceof Map).toBe(true);
    expect(clone.get(1)).toBe(2);
  });

  test("a Promise whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(Promise.resolve(1), null));
  });

  test("a SuppressedError clones as an Error", () => {
    const clone = structuredClone(new SuppressedError(1, 2, "m"));
    expect(clone instanceof Error).toBe(true);
    expect(clone.message).toBe("m");
  });
});
