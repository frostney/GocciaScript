/*---
description: structuredClone recognizes an instance of a built-in by the internal slots its constructor installed, not by its prototype
features: [structuredClone]
---*/

// A real instance of a built-in with no serialization still throws
// DataCloneError (and a DOMException, Blob or File still clones as one) when
// a script has changed its prototype, an instance of a script class that
// extends the built-in is still one, and an object that only inherits from the
// built-in's prototype is not one (inherited-prototypes.js). Making a plain
// URL, Headers or Temporal.Duration throw is unsupported.js's.

const expectDataCloneError = (make, message) => {
  const fields = message === undefined ? { name: "DataCloneError", code: 25 } : { name: "DataCloneError", code: 25, message };
  expect(() => structuredClone(make())).toThrow(DOMException);
  expect(() => structuredClone(make())).toThrow(expect.objectContaining(fields));
};
const url = () => new URL("https://a.example/");

describe("an instance whose prototype a script set to null or Object.prototype", () => {
  test("a URL whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(url(), null));
  });

  test("a URL whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(url(), Object.prototype));
  });

  test("a frozen URL whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.freeze(Object.setPrototypeOf(url(), null)));
  });

  test("a sealed URL whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(() => Object.seal(Object.setPrototypeOf(url(), Object.prototype)));
  });

  test("Headers whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new Headers(), null));
  });

  test("a Response whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new Response("x"), Object.prototype));
  });

  test("a TextEncoder whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new TextEncoder(), null));
  });

  test("an Event whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new Event("x"), null));
  });

  test("an EventTarget whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new EventTarget(), null));
  });

  test("an AbortSignal whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(AbortSignal.abort(), Object.prototype));
  });

  test("performance with its prototype set to null throws DataCloneError", () => {
    const prototype = Object.getPrototypeOf(performance);
    try {
      expectDataCloneError(() => Object.setPrototypeOf(performance, null));
    } finally {
      Object.setPrototypeOf(performance, prototype);
    }
  });

  test("a WeakMap whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new WeakMap(), Object.prototype));
  });

  test("a DisposableStack whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new DisposableStack(), null));
  });

  test("a Promise whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(Promise.resolve(1), null));
  });

  test("an Intl.NumberFormat whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf(new Intl.NumberFormat("en"), Object.prototype));
  });

  test.each([
    ["Temporal.Duration", () => Temporal.Duration.from({ days: 1 })],
    ["Temporal.PlainDate", () => Temporal.PlainDate.from("2020-01-02")],
    ["Temporal.PlainTime", () => Temporal.PlainTime.from("12:30")],
    ["Temporal.PlainDateTime", () => Temporal.PlainDateTime.from("2020-01-02T12:30")],
    ["Temporal.PlainYearMonth", () => Temporal.PlainYearMonth.from("2020-01")],
    ["Temporal.PlainMonthDay", () => Temporal.PlainMonthDay.from("01-02")],
    ["Temporal.Instant", () => Temporal.Instant.from("2020-01-02T00:00Z")],
    ["Temporal.ZonedDateTime", () => Temporal.ZonedDateTime.from("2020-01-02T00:00[UTC]")],
  ])("a %s whose prototype was set to null throws DataCloneError", (name, make) => {
    expectDataCloneError(() => Object.setPrototypeOf(make(), null));
  });

  test("a Map whose prototype was set to null still clones as a Map", () => {
    const clone = structuredClone(Object.setPrototypeOf(new Map([[1, 2]]), null));
    expect(clone instanceof Map).toBe(true);
    expect(clone.get(1)).toBe(2);
  });
});

describe("an instance of a script class that extends a built-in", () => {
  test("an instance of a class that extends URL throws DataCloneError", () => {
    expectDataCloneError(() => new (class U extends URL {})("https://a.example/"));
  });

  test("an instance of a class that extends Headers throws DataCloneError", () => {
    expectDataCloneError(() => new (class H extends Headers {})());
  });

  test("an instance of a class that extends Event throws DataCloneError", () => {
    expectDataCloneError(() => new (class E extends Event {})("x"));
  });

  test("an instance of a class that extends EventTarget throws DataCloneError", () => {
    expectDataCloneError(() => new (class T extends EventTarget {})());
  });

  test("an instance of a class that extends Temporal.Duration throws DataCloneError", () => {
    expectDataCloneError(() => new (class D extends Temporal.Duration {})(0, 0, 0, 1));
  });

  test("an instance of a class that extends Intl.NumberFormat throws DataCloneError", () => {
    expectDataCloneError(() => new (class N extends Intl.NumberFormat {})("en"));
  });

  // the Iterator constructor makes an ordinary object with no internal slot
  test("an instance of a class that extends Iterator clones as its own data", () => {
    const value = new (class I extends Iterator {})();
    value.a = 1;
    const clone = structuredClone(value);
    expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
    expect(clone).toEqual({ a: 1 });
  });

  test("an instance of a script class with private fields clones as its public fields", () => {
    const value = new (class { #list = [1]; #bytes = 2; x = 1; })();
    expect(structuredClone(value)).toEqual({ x: 1 });
  });
});

describe("an instance made with another new.target", () => {
  test("Reflect.construct(URL, args, Object) makes a URL that throws DataCloneError", () => {
    expectDataCloneError(() => Reflect.construct(URL, ["https://a.example/"], Object));
  });
});

describe("an object a built-in hands out", () => {
  test("performance throws DataCloneError", () => {
    expectDataCloneError(() => performance);
  });

  test("the segments Intl.Segmenter.prototype.segment returns throw DataCloneError", () => {
    expectDataCloneError(() => new Intl.Segmenter("en").segment("ab"));
  });

  test("the host module source throws DataCloneError", async () => {
    const hostSource = await import.source("<module source>");
    expectDataCloneError(() => hostSource, "Object object could not be cloned.");
  });

  test("the host module source whose prototype was set to null throws DataCloneError", async () => {
    const hostSource = await import.source("<module source>");
    const prototype = Object.getPrototypeOf(hostSource);
    try {
      expectDataCloneError(() => Object.setPrototypeOf(hostSource, null), "Object object could not be cloned.");
    } finally {
      Object.setPrototypeOf(hostSource, prototype);
    }
  });

  test("the host module source whose prototype was set to Object.prototype throws DataCloneError", async () => {
    const hostSource = await import.source("<module source>");
    const prototype = Object.getPrototypeOf(hostSource);
    try {
      expectDataCloneError(() => Object.setPrototypeOf(hostSource, Object.prototype), "Object object could not be cloned.");
    } finally {
      Object.setPrototypeOf(hostSource, prototype);
    }
  });

  test("the options resolvedOptions returns clone as their data", () => {
    const options = new Intl.NumberFormat("en").resolvedOptions();
    const clone = structuredClone(options);
    expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
    expect(clone).toEqual(options);
  });

  test("an iterator result clones as its value and done", () => {
    const clone = structuredClone(new URLSearchParams("a=1").entries().next());
    expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
    expect(clone).toEqual({ value: ["a", "1"], done: false });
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

  test("a generator object whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(() => Object.setPrototypeOf({ *items() {} }.items(), null));
  });
});

describe("a serializable platform object whose prototype a script changed", () => {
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

describe("an error", () => {
  test("a SuppressedError clones as an Error", () => {
    const clone = structuredClone(new SuppressedError(1, 2, "m"));
    expect(clone instanceof Error).toBe(true);
    expect(clone.message).toBe("m");
  });
});
