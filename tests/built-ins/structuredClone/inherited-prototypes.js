/*---
description: structuredClone copies an ordinary object that only inherits from a built-in's prototype as a plain object
features: [structuredClone]
---*/

// HTML StructuredSerializeInternal refuses a platform object, a callable, a
// value with an internal slot other than [[Prototype]], [[Extensible]] or
// [[PrivateElements]], and an exotic object. An object made with
// Object.create(URL.prototype) is none of these: the last step copies its own
// enumerable properties, and the copy is a new Object, whose prototype is
// Object.prototype.

const expectPlainCopy = (clone, expected) => {
  expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
  expect(clone).toEqual(expected);
};

describe("an object that only inherits from a web platform interface's prototype", () => {
  test("Object.create(URL.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(URL.prototype)), {});
  });

  test("an object with its own data and URL.prototype as its prototype clones as that data", () => {
    expectPlainCopy(structuredClone(Object.setPrototypeOf({ a: 1 }, URL.prototype)), { a: 1 });
  });

  test("an object two levels below Headers.prototype clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(Object.create(Headers.prototype))), {});
  });

  test("Object.create(Event.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(Event.prototype)), {});
  });

  test("Object.create(EventTarget.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(EventTarget.prototype)), {});
  });

  test("Object.create(AbortSignal.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(AbortSignal.prototype)), {});
  });

  test("Object.create(TextEncoder.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(TextEncoder.prototype)), {});
  });

  test("Object.create(Response.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(Response.prototype)), {});
  });

  test("Object.create(Performance.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(Performance.prototype)), {});
  });

  test("Reflect.construct(Object, [], URL) makes an object of URL.prototype that clones as an empty object", () => {
    const value = Reflect.construct(Object, [], URL);
    expect(Object.getPrototypeOf(value)).toBe(URL.prototype);
    expectPlainCopy(structuredClone(value), {});
  });
});

describe("an object that only inherits from an ECMAScript built-in's prototype", () => {
  test("Object.create(WeakMap.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(WeakMap.prototype)), {});
  });

  test("Object.create(DisposableStack.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(DisposableStack.prototype)), {});
  });

  test.each([
    ["Temporal.Duration", () => Temporal.Duration],
    ["Temporal.PlainDate", () => Temporal.PlainDate],
    ["Temporal.PlainTime", () => Temporal.PlainTime],
    ["Temporal.PlainDateTime", () => Temporal.PlainDateTime],
    ["Temporal.PlainYearMonth", () => Temporal.PlainYearMonth],
    ["Temporal.PlainMonthDay", () => Temporal.PlainMonthDay],
    ["Temporal.Instant", () => Temporal.Instant],
    ["Temporal.ZonedDateTime", () => Temporal.ZonedDateTime],
  ])("Object.create(%s.prototype) clones as an empty object", (name, constructor) => {
    expectPlainCopy(structuredClone(Object.create(constructor().prototype)), {});
  });

  test("Object.create(Intl.NumberFormat.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(Intl.NumberFormat.prototype)), {});
  });

  test("Object.create(Map.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(Map.prototype)), {});
  });

  test("Object.create(Promise.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(Promise.prototype)), {});
  });

  test("Object.create of the host module source's prototype clones as an empty object", async () => {
    const hostSource = await import.source("<module source>");
    expectPlainCopy(structuredClone(Object.create(Object.getPrototypeOf(hostSource))), {});
  });

  test("an object whose prototype is the host module source clones as an empty object", async () => {
    const hostSource = await import.source("<module source>");
    expectPlainCopy(structuredClone(Object.create(hostSource)), {});
  });
});

describe("an object that only inherits from an iterator or generator prototype", () => {
  test("Object.create(Iterator.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(Iterator.prototype)), {});
  });

  test("an object that inherits from the array iterator prototype clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(Object.getPrototypeOf([].values()))), {});
  });

  test("an object that inherits from the iterator helper prototype clones as an empty object", () => {
    const helperPrototype = Object.getPrototypeOf([].values().map((x) => x));
    expectPlainCopy(structuredClone(Object.create(helperPrototype)), {});
  });

  test("an object that inherits from the generator prototype clones as an empty object", () => {
    const generatorPrototype = Object.getPrototypeOf({ *items() {} }.items());
    expectPlainCopy(structuredClone(Object.create(generatorPrototype)), {});
  });
});

describe("an object that only inherits from an error's prototype", () => {
  test("Object.create(SuppressedError.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(SuppressedError.prototype)), {});
  });

  test("Object.create(Error.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(Error.prototype)), {});
  });
});

describe("the copy", () => {
  test("an instance of a script class with a field clones as its fields", () => {
    expectPlainCopy(structuredClone(new (class K { a = 1 })()), { a: 1 });
  });

  test("holds only the own enumerable string-keyed properties", () => {
    const source = Object.create(URL.prototype);
    source.a = 1;
    Object.defineProperty(source, "hidden", { value: 2, enumerable: false });
    source[Symbol("s")] = 3;
    const clone = structuredClone(source);
    expect(Object.getOwnPropertyNames(clone)).toEqual(["a"]);
    expect(Object.getOwnPropertySymbols(clone)).toEqual([]);
  });

  test("keeps the source's property order", () => {
    const source = Object.create(URL.prototype);
    source.b = 1;
    source.a = 2;
    source.c = 3;
    expect(Object.keys(structuredClone(source))).toEqual(["b", "a", "c"]);
  });

  test("clones the property values deeply", () => {
    const source = Object.setPrototypeOf({ list: [1, { x: 2 }] }, URL.prototype);
    const clone = structuredClone(source);
    expect(clone.list).toEqual([1, { x: 2 }]);
    expect(clone.list).not.toBe(source.list);
  });

  test("reads each own getter once, in property order", () => {
    const reads = [];
    const source = Object.create(URL.prototype, {
      first: { get: () => { reads.push("first"); return 1; }, enumerable: true },
      second: { get: () => { reads.push("second"); return 2; }, enumerable: true },
    });
    expect(structuredClone(source)).toEqual({ first: 1, second: 2 });
    expect(reads).toEqual(["first", "second"]);
  });

  test("does not run a getter that its prototype chain supplies", () => {
    let calls = 0;
    const middle = Object.create(URL.prototype, {
      probe: { get: () => { calls++; return 1; }, enumerable: true },
    });
    const source = Object.create(middle);
    source.own = 1;
    expect(structuredClone(source)).toEqual({ own: 1 });
    expect(calls).toBe(0);
  });

  test("does not run URL.prototype's href getter", () => {
    const descriptor = Object.getOwnPropertyDescriptor(URL.prototype, "href");
    let calls = 0;
    Object.defineProperty(URL.prototype, "href", {
      get: () => { calls++; return "https://a.example/"; },
      enumerable: true,
      configurable: true,
    });
    try {
      expect(structuredClone(Object.create(URL.prototype))).toEqual({});
      expect(calls).toBe(0);
    } finally {
      Object.defineProperty(URL.prototype, "href", descriptor);
    }
  });

  test("an object that inherits from URL.prototype is one copy wherever it appears", () => {
    const shared = Object.create(URL.prototype);
    const [first, second] = structuredClone([shared, shared]);
    expect(first).toBe(second);
  });
});
