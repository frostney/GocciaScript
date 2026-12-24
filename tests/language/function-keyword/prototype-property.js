/*---
description: Function declarations and expressions own a `prototype` data property per ES2026 §10.2.5 MakeConstructor
features: [compat-function]
---*/

test("function declaration has own prototype property", () => {
  function f() {}
  expect(typeof f.prototype).toBe("object");
  expect(f.prototype).not.toBeNull();
});

test("function declaration prototype.constructor back-references the function", () => {
  function f() {}
  expect(f.prototype.constructor).toBe(f);
});

test("function expression has own prototype property", () => {
  const f = function () {};
  expect(typeof f.prototype).toBe("object");
  expect(f.prototype.constructor).toBe(f);
});

test("named function expression has own prototype property", () => {
  const f = function named() {};
  expect(typeof f.prototype).toBe("object");
  expect(f.prototype.constructor).toBe(f);
});

test("each function has its own distinct prototype object", () => {
  function f() {}
  function g() {}
  expect(f.prototype).not.toBe(g.prototype);
});

test("prototype identity is stable across reads", () => {
  function f() {}
  expect(f.prototype).toBe(f.prototype);
});

test("function prototype property descriptor", () => {
  function f() {}
  const desc = Object.getOwnPropertyDescriptor(f, "prototype");
  expect(desc.writable).toBe(true);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(false);
});

test("function prototype.constructor property descriptor", () => {
  function f() {}
  const desc = Object.getOwnPropertyDescriptor(f.prototype, "constructor");
  expect(desc.writable).toBe(true);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(true);
});

test("function prototype is writable: reassignment sticks", () => {
  function f() {}
  const replacement = { custom: 42 };
  f.prototype = replacement;
  expect(f.prototype).toBe(replacement);
  expect(f.prototype.custom).toBe(42);
});

test("hasOwnProperty('prototype') is true on function declarations", () => {
  function f() {}
  expect(Object.prototype.hasOwnProperty.call(f, "prototype")).toBe(true);
});

test("function superclass constructor runs once from explicit super", () => {
  let calls = 0;
  function Base(value) {
    calls += 1;
    this.value = value;
  }

  class Derived extends Base {
    constructor(value) {
      super("super-" + value);
      this.done = true;
    }
  }

  const derived = new Derived("arg");
  expect(calls).toBe(1);
  expect(derived.value).toBe("super-arg");
  expect(derived.done).toBe(true);

  class ImplicitDerived extends Base {}
  const implicit = new ImplicitDerived("implicit");
  expect(calls).toBe(2);
  expect(implicit.value).toBe("implicit");
});

test("function superclass returned object becomes the constructed receiver", () => {
  let calls = 0;
  function Base(value) {
    calls += 1;
    return { value, fromBase: true };
  }

  class ExplicitDerived extends Base {
    constructor(value) {
      const returned = super("explicit-" + value);
      this.superReturnedThis = returned === this;
      this.afterSuper = true;
      return this;
    }
  }

  const explicit = new ExplicitDerived("arg");
  expect(explicit.value).toBe("explicit-arg");
  expect(explicit.fromBase).toBe(true);
  expect(explicit.superReturnedThis).toBe(true);
  expect(explicit.afterSuper).toBe(true);

  class ImplicitDerived extends Base {
    field = "field";
  }
  const implicit = new ImplicitDerived("implicit");
  expect(implicit.value).toBe("implicit");
  expect(implicit.fromBase).toBe(true);
  expect(implicit.field).toBe("field");
  expect(calls).toBe(2);
});

test("function superclass replacement receives private fields", () => {
  let derivedPrototype;

  function Base() {
    const replacement = Object.create(derivedPrototype);
    replacement.fromBase = true;
    return replacement;
  }

  class Derived extends Base {
    #value = 42;

    getValue() {
      return this.#value;
    }
  }

  derivedPrototype = Derived.prototype;
  const derived = new Derived();
  expect(derived.fromBase).toBe(true);
  expect(derived.getValue()).toBe(42);
});

test("function.prototype's [[Prototype]] is Object.prototype", () => {
  function f() {}
  expect(Object.getPrototypeOf(f.prototype)).toBe(Object.prototype);
});

test("async function object's [[Prototype]] is non-callable AsyncFunction.prototype", () => {
  async function f() {}
  const asyncFunctionPrototype = Object.getPrototypeOf(f);
  expect(typeof asyncFunctionPrototype).toBe("object");
  expect(asyncFunctionPrototype).not.toBe(Function.prototype);
  expect(Object.getPrototypeOf(asyncFunctionPrototype)).toBe(Function.prototype);
  expect(Object.prototype.hasOwnProperty.call(asyncFunctionPrototype, "length")).toBe(false);
  expect(Object.prototype.hasOwnProperty.call(asyncFunctionPrototype, "name")).toBe(false);
  expect(() => asyncFunctionPrototype()).toThrow(TypeError);
});

test("generator function object's [[Prototype]] is non-callable GeneratorFunction.prototype", () => {
  function* g() {}
  const generatorFunctionPrototype = Object.getPrototypeOf(g);
  expect(typeof generatorFunctionPrototype).toBe("object");
  expect(generatorFunctionPrototype).not.toBe(Function.prototype);
  expect(Object.getPrototypeOf(generatorFunctionPrototype)).toBe(Function.prototype);
  expect(Object.prototype.hasOwnProperty.call(generatorFunctionPrototype, "length")).toBe(false);
  expect(Object.prototype.hasOwnProperty.call(generatorFunctionPrototype, "name")).toBe(false);
  expect(() => generatorFunctionPrototype()).toThrow(TypeError);
});

test("async generator function object's [[Prototype]] is non-callable AsyncGeneratorFunction.prototype", () => {
  async function* g() {}
  const asyncGeneratorFunctionPrototype = Object.getPrototypeOf(g);
  expect(typeof asyncGeneratorFunctionPrototype).toBe("object");
  expect(asyncGeneratorFunctionPrototype).not.toBe(Function.prototype);
  expect(Object.getPrototypeOf(asyncGeneratorFunctionPrototype)).toBe(Function.prototype);
  expect(Object.prototype.hasOwnProperty.call(asyncGeneratorFunctionPrototype, "length")).toBe(false);
  expect(Object.prototype.hasOwnProperty.call(asyncGeneratorFunctionPrototype, "name")).toBe(false);
  expect(() => asyncGeneratorFunctionPrototype()).toThrow(TypeError);
});

test("async and generator function prototype constructors are their own intrinsics", () => {
  async function af() {}
  function* gf() {}
  async function* agf() {}

  const asyncFunctionPrototype = Object.getPrototypeOf(af);
  const generatorFunctionPrototype = Object.getPrototypeOf(gf);
  const asyncGeneratorFunctionPrototype = Object.getPrototypeOf(agf);

  const asyncFunctionConstructor = asyncFunctionPrototype.constructor;
  const generatorFunctionConstructor = generatorFunctionPrototype.constructor;
  const asyncGeneratorFunctionConstructor = asyncGeneratorFunctionPrototype.constructor;

  expect(asyncFunctionConstructor).not.toBe(Function);
  expect(generatorFunctionConstructor).not.toBe(Function);
  expect(asyncGeneratorFunctionConstructor).not.toBe(Function);

  expect(typeof asyncFunctionConstructor).toBe("function");
  expect(typeof generatorFunctionConstructor).toBe("function");
  expect(typeof asyncGeneratorFunctionConstructor).toBe("function");

  expect(asyncFunctionConstructor.name).toBe("AsyncFunction");
  expect(generatorFunctionConstructor.name).toBe("GeneratorFunction");
  expect(asyncGeneratorFunctionConstructor.name).toBe("AsyncGeneratorFunction");

  expect(asyncFunctionConstructor.length).toBe(1);
  expect(generatorFunctionConstructor.length).toBe(1);
  expect(asyncGeneratorFunctionConstructor.length).toBe(1);

  expect(asyncFunctionConstructor.prototype).toBe(asyncFunctionPrototype);
  expect(generatorFunctionConstructor.prototype).toBe(generatorFunctionPrototype);
  expect(asyncGeneratorFunctionConstructor.prototype).toBe(asyncGeneratorFunctionPrototype);

  expect(Object.getPrototypeOf(asyncFunctionConstructor)).toBe(Function);
  expect(Object.getPrototypeOf(generatorFunctionConstructor)).toBe(Function);
  expect(Object.getPrototypeOf(asyncGeneratorFunctionConstructor)).toBe(Function);
});

test("generator function.prototype's [[Prototype]] is GeneratorFunction.prototype.prototype", () => {
  function* g() {}
  const generatorFunctionPrototype = Object.getPrototypeOf(g);
  expect(Object.getPrototypeOf(g.prototype)).toBe(generatorFunctionPrototype.prototype);
  expect(Object.getPrototypeOf(generatorFunctionPrototype.prototype)).toBe(
    Object.getPrototypeOf(Object.getPrototypeOf([][Symbol.iterator]()))
  );
});

test("async generator function.prototype's [[Prototype]] is AsyncGeneratorFunction.prototype.prototype", () => {
  async function* g() {}
  const asyncGeneratorFunctionPrototype = Object.getPrototypeOf(g);
  const asyncGenerator = g();
  expect(Object.getPrototypeOf(g.prototype)).toBe(asyncGeneratorFunctionPrototype.prototype);
  expect(Object.getPrototypeOf(asyncGenerator)).toBe(g.prototype);
  expect(Object.getPrototypeOf(Object.getPrototypeOf(asyncGenerator))).toBe(
    asyncGeneratorFunctionPrototype.prototype
  );
});

test("methods added to prototype are visible to instances via [[Prototype]] chain", () => {
  function Animal() {}
  Animal.prototype.speak = function () {
    return "generic sound";
  };

  const dog = new Animal();
  expect(dog.speak()).toBe("generic sound");
  expect(Object.getPrototypeOf(dog)).toBe(Animal.prototype);
});

test("constructor return primitives are ignored for ordinary functions", () => {
  function Box(value) {
    this.value = value;
    return 42;
  }

  const box = new Box("ok");
  expect(box.value).toBe("ok");
  expect(Object.getPrototypeOf(box)).toBe(Box.prototype);
});

test("constructor return objects replace the default instance", () => {
  const replacement = { value: "replacement" };
  function Box() {
    this.value = "ignored";
    return replacement;
  }

  expect(new Box()).toBe(replacement);
  expect(replacement.value).toBe("replacement");
});

test("bound ordinary functions remain constructable", () => {
  function Pair(a, b) {
    this.a = a;
    this.b = b;
    this.boundThisIgnored = this.ignored;
  }

  const BoundPair = Pair.bind({ ignored: true }, 1);
  const pair = new BoundPair(2);

  expect(pair.a).toBe(1);
  expect(pair.b).toBe(2);
  expect(pair.boundThisIgnored).toBeUndefined();
  expect(Object.getPrototypeOf(pair)).toBe(Pair.prototype);
});

test("generator function declaration has own prototype property", () => {
  function* g() {
    yield 1;
  }
  expect(typeof g.prototype).toBe("object");
  expect(g.prototype).not.toBeNull();
});

test("generator function expression has own prototype property", () => {
  const g = function* () {
    yield 1;
  };
  expect(typeof g.prototype).toBe("object");
});

// Per ES2026 §27.5.1.1, a generator's `prototype.constructor` is INHERITED from
// %Generator% and points at %GeneratorFunction.prototype%, not the specific
// generator function.  The own prototype object itself has no `constructor` and
// must not back-reference the function.
test("generator prototype has no own constructor and does not point back at the function", () => {
  function* g() {}
  expect(Object.prototype.hasOwnProperty.call(g.prototype, "constructor")).toBe(false);
  expect(g.prototype.constructor).not.toBe(g);
});

test("generator function expression: prototype has no own constructor back-reference", () => {
  const g = function* () {};
  expect(Object.prototype.hasOwnProperty.call(g.prototype, "constructor")).toBe(false);
  expect(g.prototype.constructor).not.toBe(g);
});

test("generator function prototype is writable and non-configurable", () => {
  function* g() {}
  const desc = Object.getOwnPropertyDescriptor(g, "prototype");
  expect(desc.writable).toBe(true);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(false);
});

test("generator prototype assignment updates the own prototype property", () => {
  function* g() {}
  const replacement = {};
  g.prototype = replacement;
  expect(g.prototype).toBe(replacement);
});

test("async function declaration does NOT have own prototype property", () => {
  async function f() {}
  expect(f.prototype).toBeUndefined();
  expect(Object.prototype.hasOwnProperty.call(f, "prototype")).toBe(false);
});

test("async function expression does NOT have own prototype property", () => {
  const f = async function () {};
  expect(f.prototype).toBeUndefined();
  expect(Object.prototype.hasOwnProperty.call(f, "prototype")).toBe(false);
});

test("async generator declaration has own prototype property", () => {
  async function* g() {
    yield 1;
  }
  expect(typeof g.prototype).toBe("object");
  expect(g.prototype).not.toBeNull();
});

test("async generator expression has own prototype property", () => {
  const g = async function* () {
    yield 1;
  };
  expect(typeof g.prototype).toBe("object");
});

// Same MakeConstructor exclusion as generators: §15.6 async generators inherit
// `constructor` from %AsyncGeneratorFunction.prototype.prototype% rather than
// owning a back-reference to the specific function.
test("async generator prototype has no own constructor and does not point back at the function", () => {
  async function* g() {}
  expect(Object.prototype.hasOwnProperty.call(g.prototype, "constructor")).toBe(false);
  expect(g.prototype.constructor).not.toBe(g);
});

test("async generator expression: prototype has no own constructor back-reference", () => {
  const g = async function* () {};
  expect(Object.prototype.hasOwnProperty.call(g.prototype, "constructor")).toBe(false);
  expect(g.prototype.constructor).not.toBe(g);
});

test("async generator declaration prototype descriptor matches generator (writable, non-configurable)", () => {
  async function* g() {}
  const desc = Object.getOwnPropertyDescriptor(g, "prototype");
  expect(typeof desc.value).toBe("object");
  expect(desc.value).not.toBeNull();
  expect(desc.writable).toBe(true);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(false);
});

test("async generator expression prototype descriptor matches generator (writable, non-configurable)", () => {
  const g = async function* () {};
  const desc = Object.getOwnPropertyDescriptor(g, "prototype");
  expect(typeof desc.value).toBe("object");
  expect(desc.value).not.toBeNull();
  expect(desc.writable).toBe(true);
  expect(desc.enumerable).toBe(false);
  expect(desc.configurable).toBe(false);
});

test("async generator prototype assignment updates the own prototype property", () => {
  async function* g() {}
  const replacement = {};
  g.prototype = replacement;
  expect(g.prototype).toBe(replacement);
});

const expectWritableNonEnumerableConfigurableMethod = (descriptor) => {
  expect(descriptor).toBeDefined();
  if (descriptor !== undefined) {
    expect(typeof descriptor.value).toBe("function");
    expect(descriptor.writable).toBe(true);
    expect(descriptor.enumerable).toBe(false);
    expect(descriptor.configurable).toBe(true);
  }
};

test("generator prototype exposes inherited next return and throw methods", () => {
  function* values() {
    yield 1;
  }

  const iterator = values();
  const generatorPrototype = Object.getPrototypeOf(values.prototype);
  expect(Object.getPrototypeOf(Object.getPrototypeOf(iterator))).toBe(generatorPrototype);
  expect(Object.getOwnPropertyDescriptor(iterator, "next")).toBeUndefined();
  expect(Object.getOwnPropertyDescriptor(Object.getPrototypeOf(iterator), "next")).toBeUndefined();

  expectWritableNonEnumerableConfigurableMethod(
    Object.getOwnPropertyDescriptor(generatorPrototype, "next"),
  );
  expectWritableNonEnumerableConfigurableMethod(
    Object.getOwnPropertyDescriptor(generatorPrototype, "return"),
  );
  expectWritableNonEnumerableConfigurableMethod(
    Object.getOwnPropertyDescriptor(generatorPrototype, "throw"),
  );
});

test("generator next and return create ordinary iterator result objects", () => {
  function* values() {
    yield 1;
  }

  const iterator = values();
  const nextResult = iterator.next();
  const returnResult = iterator.return(2);

  expect(Object.getPrototypeOf(nextResult)).toBe(Object.prototype);
  expect(Object.getOwnPropertyDescriptor(nextResult, "value")).toEqual({
    value: 1,
    writable: true,
    enumerable: true,
    configurable: true,
  });
  expect(Object.getOwnPropertyDescriptor(nextResult, "done")).toEqual({
    value: false,
    writable: true,
    enumerable: true,
    configurable: true,
  });

  expect(Object.getPrototypeOf(returnResult)).toBe(Object.prototype);
  expect(Object.getOwnPropertyDescriptor(returnResult, "value")).toEqual({
    value: 2,
    writable: true,
    enumerable: true,
    configurable: true,
  });
  expect(Object.getOwnPropertyDescriptor(returnResult, "done")).toEqual({
    value: true,
    writable: true,
    enumerable: true,
    configurable: true,
  });
});

test("async generator prototype exposes inherited next return and throw methods", () => {
  async function* values() {
    yield 1;
  }

  const iterator = values();
  const asyncGeneratorPrototype = Object.getPrototypeOf(values.prototype);
  expect(Object.getPrototypeOf(Object.getPrototypeOf(iterator))).toBe(asyncGeneratorPrototype);
  expect(Object.getOwnPropertyDescriptor(iterator, "next")).toBeUndefined();
  expect(Object.getOwnPropertyDescriptor(Object.getPrototypeOf(iterator), "next")).toBeUndefined();

  expectWritableNonEnumerableConfigurableMethod(
    Object.getOwnPropertyDescriptor(asyncGeneratorPrototype, "next"),
  );
  expectWritableNonEnumerableConfigurableMethod(
    Object.getOwnPropertyDescriptor(asyncGeneratorPrototype, "return"),
  );
  expectWritableNonEnumerableConfigurableMethod(
    Object.getOwnPropertyDescriptor(asyncGeneratorPrototype, "throw"),
  );
});

test("async generator next and return create ordinary iterator result objects", async () => {
  async function* values() {
    yield 1;
  }

  const iterator = values();
  const nextResult = await iterator.next();
  const returnResult = await iterator.return(2);

  expect(Object.getPrototypeOf(nextResult)).toBe(Object.prototype);
  expect(Object.getOwnPropertyDescriptor(nextResult, "value")).toEqual({
    value: 1,
    writable: true,
    enumerable: true,
    configurable: true,
  });
  expect(Object.getOwnPropertyDescriptor(nextResult, "done")).toEqual({
    value: false,
    writable: true,
    enumerable: true,
    configurable: true,
  });

  expect(Object.getPrototypeOf(returnResult)).toBe(Object.prototype);
  expect(Object.getOwnPropertyDescriptor(returnResult, "value")).toEqual({
    value: 2,
    writable: true,
    enumerable: true,
    configurable: true,
  });
  expect(Object.getOwnPropertyDescriptor(returnResult, "done")).toEqual({
    value: true,
    enumerable: true,
    writable: true,
    configurable: true,
  });
});

test("async generator return awaits fulfilled and rejected promise values", async () => {
  async function* empty() {}
  async function* values() {
    yield 1;
  }

  await expect(empty().return(Promise.resolve("done"))).resolves.toEqual({
    value: "done",
    done: true,
  });
  await expect(empty().return(Promise.reject("boom"))).rejects.toBe("boom");

  const iterator = values();
  await expect(iterator.next()).resolves.toEqual({ value: 1, done: false });
  await expect(iterator.return(Promise.resolve(2))).resolves.toEqual({
    value: 2,
    done: true,
  });
});

test("async generator return resolves promised value once before finally", async () => {
  const events = [];
  const returnedValue = Promise.resolve("done");
  Object.defineProperty(returnedValue, "constructor", {
    get() {
      events.push("constructor");
      return Promise;
    },
  });

  async function* values() {
    try {
      yield 1;
    } finally {
      events.push("finally");
    }
  }

  const iterator = values();
  await iterator.next();
  await expect(iterator.return(returnedValue)).resolves.toEqual({
    value: "done",
    done: true,
  });
  expect(events).toEqual(["constructor", "finally"]);
});

test("async generator queued requests wait behind awaited return fulfillment", async () => {
  const events = [];
  async function* values() {
    yield 1;
  }

  const iterator = values();
  await iterator.next();
  const returnValue = Promise.resolve().then(() => {
    events.push("return value");
    return 2;
  });
  const returned = iterator.return(returnValue).then((result) => {
    events.push("return:" + result.value + ":" + result.done);
  });
  const nexted = iterator.next().then((result) => {
    events.push("next:" + result.value + ":" + result.done);
  });

  const tick = Promise.resolve().then(() => events.push("tick"));
  await Promise.all([returned, nexted, tick]);
  expect(events).toEqual([
    "return value",
    "tick",
    "return:2:true",
    "next:undefined:true",
  ]);
});

test("async generator queued requests drain after awaited return rejection", async () => {
  const events = [];
  async function* values() {
    yield 1;
  }

  const iterator = values();
  await iterator.next();
  const returned = iterator.return(Promise.reject("boom")).then(
    () => events.push("return fulfilled"),
    (reason) => events.push("return rejected:" + reason),
  );
  const nexted = iterator.next().then((result) => {
    events.push("next:" + result.value + ":" + result.done);
  });

  await Promise.all([returned, nexted]);
  expect(events).toEqual([
    "return rejected:boom",
    "next:undefined:true",
  ]);
});

test("arrow function does NOT have own prototype property", () => {
  const f = () => 42;
  expect(f.prototype).toBeUndefined();
  expect(Object.prototype.hasOwnProperty.call(f, "prototype")).toBe(false);
});

test("async arrow function does NOT have own prototype property", () => {
  const f = async () => 42;
  expect(f.prototype).toBeUndefined();
  expect(Object.prototype.hasOwnProperty.call(f, "prototype")).toBe(false);
});

// ES2026 method definitions are not constructable, but generator and async
// generator methods still receive the generator function `prototype` data
// property used by yielded generator objects.

test("object method shorthand: concise method does NOT have prototype", () => {
  const obj = {
    method() {
      return 1;
    },
  };
  expect(obj.method.prototype).toBeUndefined();
  expect(Object.prototype.hasOwnProperty.call(obj.method, "prototype")).toBe(false);
});

test("object method shorthand: generator method has generator prototype", () => {
  const obj = {
    *gen() {
      yield 1;
    },
  };
  expect(Object.prototype.hasOwnProperty.call(obj.gen, "prototype")).toBe(true);
  expect(Object.getPrototypeOf(obj.gen.prototype)).toBe(Object.getPrototypeOf(function* () {}).prototype);
});

test("object method shorthand: async method does NOT have prototype", () => {
  const obj = {
    async method() {
      return 1;
    },
  };
  expect(obj.method.prototype).toBeUndefined();
  expect(Object.prototype.hasOwnProperty.call(obj.method, "prototype")).toBe(false);
});

test("object method shorthand: async generator method has async generator prototype", () => {
  const obj = {
    async *gen() {
      yield 1;
    },
  };
  expect(Object.prototype.hasOwnProperty.call(obj.gen, "prototype")).toBe(true);
  expect(Object.getPrototypeOf(obj.gen.prototype)).toBe(Object.getPrototypeOf(async function* () {}).prototype);
});

test("object method shorthand: getter does NOT have prototype", () => {
  const obj = {
    get value() {
      return 1;
    },
  };
  const desc = Object.getOwnPropertyDescriptor(obj, "value");
  expect(desc.get.prototype).toBeUndefined();
});

test("object method shorthand: setter does NOT have prototype", () => {
  const obj = {
    set value(v) {},
  };
  const desc = Object.getOwnPropertyDescriptor(obj, "value");
  expect(desc.set.prototype).toBeUndefined();
});

test("class instance method: concise method does NOT have prototype", () => {
  class C {
    method() {}
  }
  expect(C.prototype.method.prototype).toBeUndefined();
});

test("class instance method: generator method has generator prototype", () => {
  class C {
    *gen() {
      yield 1;
    }
  }
  expect(Object.prototype.hasOwnProperty.call(C.prototype.gen, "prototype")).toBe(true);
  expect(Object.getPrototypeOf(C.prototype.gen.prototype)).toBe(Object.getPrototypeOf(function* () {}).prototype);
});

test("class instance method: async method does NOT have prototype", () => {
  class C {
    async method() {}
  }
  expect(C.prototype.method.prototype).toBeUndefined();
});

test("class instance method: async generator method has async generator prototype", () => {
  class C {
    async *gen() {
      yield 1;
    }
  }
  expect(Object.prototype.hasOwnProperty.call(C.prototype.gen, "prototype")).toBe(true);
  expect(Object.getPrototypeOf(C.prototype.gen.prototype)).toBe(Object.getPrototypeOf(async function* () {}).prototype);
});

test("class static method: concise method does NOT have prototype", () => {
  class C {
    static method() {}
  }
  expect(C.method.prototype).toBeUndefined();
});

test("class static method: generator method has generator prototype", () => {
  class C {
    static *gen() {
      yield 1;
    }
  }
  expect(Object.prototype.hasOwnProperty.call(C.gen, "prototype")).toBe(true);
  expect(Object.getPrototypeOf(C.gen.prototype)).toBe(Object.getPrototypeOf(function* () {}).prototype);
});

test("class static method: async method does NOT have prototype", () => {
  class C {
    static async method() {}
  }
  expect(C.method.prototype).toBeUndefined();
});

test("class static method: async generator method has async generator prototype", () => {
  class C {
    static async *gen() {
      yield 1;
    }
  }
  expect(Object.prototype.hasOwnProperty.call(C.gen, "prototype")).toBe(true);
  expect(Object.getPrototypeOf(C.gen.prototype)).toBe(Object.getPrototypeOf(async function* () {}).prototype);
});

test("in and Reflect.has see prototype before it is read on every function kind that owns one", () => {
  const expectHasBeforeAndAfter = (makeFn) => {
    const f = makeFn();
    expect("prototype" in f).toBe(true);
    expect(Reflect.has(f, "prototype")).toBe(true);
    expect("prototype" in Object.create(f)).toBe(true);
    expect(Reflect.has(Object.create(f), "prototype")).toBe(true);
    expect(Object.hasOwn(f, "prototype")).toBe(true);
    expect(Object.prototype.hasOwnProperty.call(f, "prototype")).toBe(true);

    const proto = f.prototype;
    expect(typeof proto).toBe("object");
    expect(proto).not.toBeNull();
    expect("prototype" in f).toBe(true);
    expect(Reflect.has(f, "prototype")).toBe(true);
    expect("prototype" in Object.create(f)).toBe(true);
    expect(Object.hasOwn(f, "prototype")).toBe(true);
  };

  expectHasBeforeAndAfter(() => function () {});
  expectHasBeforeAndAfter(() => {
    function decl() {}
    return decl;
  });
  expectHasBeforeAndAfter(() => function named() {});
  expectHasBeforeAndAfter(() => function* () {});
  expectHasBeforeAndAfter(() => async function* () {});
  expectHasBeforeAndAfter(() => class C {});
  expectHasBeforeAndAfter(() => ({ *m() {} }).m);
  expectHasBeforeAndAfter(() => ({ async *m() {} }).m);
  expectHasBeforeAndAfter(() => {
    class C {
      *m() {}
    }
    return C.prototype.m;
  });
  expectHasBeforeAndAfter(() => {
    class C {
      static async *m() {}
    }
    return C.m;
  });
});

test("in and Reflect.has see prototype on generators whose prototype chain is null before any read", () => {
  const factories = [
    () => function* () {},
    () => async function* () {},
    () => ({ *m() {} }).m,
    () => ({ async *m() {} }).m,
    () => {
      class C {
        *m() {}
      }
      return C.prototype.m;
    },
    () => {
      class C {
        async *m() {}
      }
      return C.prototype.m;
    },
  ];

  for (const makeFn of factories) {
    const g = makeFn();
    Object.setPrototypeOf(g, null);
    expect("prototype" in g).toBe(true);
    expect(Reflect.has(g, "prototype")).toBe(true);
    expect("prototype" in Object.create(g)).toBe(true);
    expect(Reflect.has(Object.create(g), "prototype")).toBe(true);
    expect(Object.hasOwn(g, "prototype")).toBe(true);
    expect(typeof g.prototype).toBe("object");
  }
});

test("in and Reflect.has stay false for callables that do not own prototype", () => {
  const factories = [
    () => () => {},
    () => async () => {},
    () => ({ m() {} }).m,
    () => async function () {},
    () => {
      async function decl() {}
      return decl;
    },
    () => ({ async m() {} }).m,
    () => Object.getOwnPropertyDescriptor({ get x() {} }, "x").get,
    () => Object.getOwnPropertyDescriptor({ set x(_v) {} }, "x").set,
    () => {
      class C {
        m() {}
      }
      return C.prototype.m;
    },
    () => {
      class C {
        static m() {}
      }
      return C.m;
    },
    () => (function () {}).bind(null),
  ];

  for (const makeFn of factories) {
    const f = makeFn();
    expect("prototype" in f).toBe(false);
    expect(Reflect.has(f, "prototype")).toBe(false);
    expect("prototype" in Object.create(f)).toBe(false);
    expect(Object.hasOwn(f, "prototype")).toBe(false);

    expect(f.prototype).toBeUndefined();
    expect("prototype" in f).toBe(false);
    expect(Reflect.has(f, "prototype")).toBe(false);
    expect("prototype" in Object.create(f)).toBe(false);
    expect(Object.hasOwn(f, "prototype")).toBe(false);
  }
});

test("in and Reflect.has handle dynamic string keys and symbol keys for prototype", () => {
  const f = function () {};
  const key = "proto" + "type";
  expect(key in f).toBe(true);
  expect(Reflect.has(f, { toString: () => "prototype" })).toBe(true);
  expect(Symbol("prototype") in f).toBe(false);
  expect(Reflect.has(f, Symbol("prototype"))).toBe(false);
});

test("in and Reflect.has handle proxies targeting or inheriting from an unread function", () => {
  const f1 = function () {};
  const proxy = new Proxy(f1, {});
  expect("prototype" in proxy).toBe(true);
  expect(Reflect.has(proxy, "prototype")).toBe(true);

  const f2 = function () {};
  const childProxy = new Proxy(Object.create(f2), {});
  expect("prototype" in childProxy).toBe(true);
  expect(Reflect.has(childProxy, "prototype")).toBe(true);

  const f3 = function () {};
  const rejectingProxy = new Proxy(f3, {
    has() {
      return false;
    },
  });
  expect(() => "prototype" in rejectingProxy).toThrow(TypeError);
  expect(() => Reflect.has(rejectingProxy, "prototype")).toThrow(TypeError);

  const f4 = function () {};
  const forwardingTrapProxy = new Proxy(f4, {
    has(target, prop) {
      return Reflect.has(target, prop);
    },
  });
  expect("prototype" in forwardingTrapProxy).toBe(true);
  expect(Reflect.has(forwardingTrapProxy, "prototype")).toBe(true);
});

test("in and Reflect.has see prototype on a non-extensible unread function", () => {
  const f = function () {};
  Object.preventExtensions(f);
  expect("prototype" in f).toBe(true);
  expect(Reflect.has(f, "prototype")).toBe(true);
  expect(typeof f.prototype).toBe("object");
  expect(Object.isExtensible(f)).toBe(false);
});

test("in and Reflect.has handle overwritten prototype and preserve prototype constructor after in", () => {
  const f1 = function () {};
  f1.prototype = undefined;
  expect("prototype" in f1).toBe(true);
  expect(Reflect.has(f1, "prototype")).toBe(true);
  expect(f1.prototype).toBeUndefined();

  const f2 = function () {};
  expect("prototype" in f2).toBe(true);
  expect(f2.prototype.constructor).toBe(f2);
});

test("global scope lookup reads prototype on an unread function on globalThis prototype chain", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    const f = function () {};
    Object.setPrototypeOf(globalThis, f);
    expect(typeof prototype).toBe("object");
    expect(prototype).toBe(f.prototype);
  } finally {
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("global scope lookup reads prototype on a null-prototype generator on globalThis prototype chain", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    const g = function* () {};
    Object.setPrototypeOf(g, null);
    Object.setPrototypeOf(globalThis, g);
    expect(typeof prototype).toBe("object");
    expect(prototype).toBe(g.prototype);
  } finally {
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("global scope typeof stays undefined for prototype when globalThis inherits from an arrow function", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    const arrow = () => {};
    Object.setPrototypeOf(globalThis, arrow);
    expect(typeof prototype).toBe("undefined");
  } finally {
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("strict global assignment resolves prototype when globalThis inherits from an unread function", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    const fAssign = function () {};
    Object.setPrototypeOf(globalThis, fAssign);
    const replacement = { tag: "global-assign" };
    prototype = replacement;
    expect(Object.hasOwn(globalThis, "prototype")).toBe(true);
    expect(globalThis.prototype).toBe(replacement);
  } finally {
    delete globalThis.prototype;
    Object.setPrototypeOf(globalThis, originalProto);
  }

  try {
    const fImpure = function () {};
    Object.setPrototypeOf(globalThis, fImpure);
    prototype = (() => ({ tag: "impure-rhs" }))();
    expect(Object.hasOwn(globalThis, "prototype")).toBe(true);
    expect(globalThis.prototype.tag).toBe("impure-rhs");
  } finally {
    delete globalThis.prototype;
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("an unread function's prototype decides an inheriting object's assignment before a class farther up", () => {
  // ES2026 §10.1.9.2 OrdinarySetWithOwnDescriptor step 2: the first owner on the prototype chain decides.
  // A function owns a writable prototype before it is read; a class's prototype is read-only.
  class Base {}
  const owners = [Object.setPrototypeOf(function () {}, Base), Object.setPrototypeOf(function* () {}, Base)];
  for (const owner of owners) {
    const child = Object.create(owner);
    const replacement = {};
    child.prototype = replacement;
    expect(Object.hasOwn(child, "prototype")).toBe(true);
    expect(child.prototype).toBe(replacement);
    expect(Reflect.set(Object.create(owner), "prototype", replacement)).toBe(true);
  }
  const nonOwners = [
    Object.setPrototypeOf(() => {}, Base),
    Object.setPrototypeOf(async function () {}, Base),
    Object.setPrototypeOf([], Base),
  ];
  for (const nonOwner of nonOwners) {
    const child = Object.create(nonOwner);
    expect(() => {
      child.prototype = {};
    }).toThrow(TypeError);
    expect(Object.hasOwn(child, "prototype")).toBe(false);
    expect(Reflect.set(child, "prototype", {})).toBe(false);
  }
});

test("a function's read-only prototype refuses an inheriting object's assignment", () => {
  // ES2026 §10.1.9.2 OrdinarySetWithOwnDescriptor step 2.a: an inherited data property that is not writable refuses.
  // Once created, a function's prototype keeps the attributes it was given.
  const readOnly = (f) => Object.defineProperty(f, "prototype", { writable: false });
  const afterRead = function () {};
  afterRead.prototype;
  const owners = [
    readOnly(function () {}),
    readOnly(afterRead),
    readOnly(function* () {}),
    Object.freeze(function () {}),
    Object.create(readOnly(function () {})),
    Object.setPrototypeOf(readOnly(function () {}), class Base {}),
  ];
  for (const owner of owners) {
    const child = Object.create(owner);
    expect(() => {
      child.prototype = {};
    }).toThrow(TypeError);
    expect(Object.hasOwn(child, "prototype")).toBe(false);
    expect(Reflect.set(child, "prototype", {})).toBe(false);
  }
  const writable = [
    Object.seal(function () {}),
    Object.defineProperty(function () {}, "prototype", { value: 1 }),
    Object.setPrototypeOf(function () {}, readOnly(function () {})),
  ];
  for (const owner of writable) {
    const child = Object.create(owner);
    child.prototype = 7;
    expect(Object.hasOwn(child, "prototype")).toBe(true);
    expect(child.prototype).toBe(7);
  }
});

// ES2026 §10.1.8.1 OrdinaryGet: callables without an own `prototype` property
// must walk their prototype chain when reading `prototype` (#3155).

const nonPrototypeCallableFactories = [
  ["arrow", () => () => {}],
  ["asyncArrow", () => async () => {}],
  ["method", () => ({ m() {} }).m],
  ["asyncFn", () => async function () {}],
  [
    "asyncDecl",
    () => {
      async function decl() {}
      return decl;
    },
  ],
  ["asyncMethod", () => ({ async m() {} }).m],
  ["getter", () => Object.getOwnPropertyDescriptor({ get x() {} }, "x").get],
  ["setter", () => Object.getOwnPropertyDescriptor({ set x(_v) {} }, "x").set],
  [
    "classInstanceMethod",
    () => {
      class C {
        m() {}
      }
      return C.prototype.m;
    },
  ],
  [
    "classStaticMethod",
    () => {
      class C {
        static m() {}
      }
      return C.m;
    },
  ],
  [
    "classGetter",
    () => {
      class C {
        get x() {
          return 1;
        }
      }
      return Object.getOwnPropertyDescriptor(C.prototype, "x").get;
    },
  ],
  [
    "classSetter",
    () => {
      class C {
        set x(_v) {}
      }
      return Object.getOwnPropertyDescriptor(C.prototype, "x").set;
    },
  ],
  ["bound", () => (function () {}).bind(null)],
];

test.each(nonPrototypeCallableFactories)("%s inherits a data prototype property from its prototype chain", (_name, makeFn) => {
  const fn = makeFn();
  Object.setPrototypeOf(fn, { prototype: 42 });
  expect("prototype" in fn).toBe(true);
  expect(Reflect.has(fn, "prototype")).toBe(true);
  expect(fn.prototype).toBe(42);
  expect(fn["prototype"]).toBe(42);
  expect(fn?.prototype).toBe(42);
  const { prototype } = fn;
  expect(prototype).toBe(42);
  expect(Reflect.get(fn, "prototype")).toBe(42);
  expect(Reflect.get(fn, "prototype", { other: true })).toBe(42);
  expect(Object.hasOwn(fn, "prototype")).toBe(false);

  const child = Object.create(fn);
  expect(child.prototype).toBe(42);
  expect(child["prototype"]).toBe(42);
  expect(Reflect.get(child, "prototype")).toBe(42);
});

test.each(nonPrototypeCallableFactories)("%s calls an inherited prototype getter with the proper receiver", (_name, makeFn) => {
  const fn = makeFn();
  fn.tag = "callable-self";
  let seenThis;
  const proto = {
    get prototype() {
      seenThis = this;
      return this.tag;
    },
  };
  Object.setPrototypeOf(fn, proto);

  expect(fn.prototype).toBe("callable-self");
  expect(seenThis).toBe(fn);
  seenThis = undefined;
  expect(fn["prototype"]).toBe("callable-self");
  expect(seenThis).toBe(fn);

  const customReceiver = { tag: "custom-receiver" };
  seenThis = undefined;
  expect(Reflect.get(fn, "prototype", customReceiver)).toBe("custom-receiver");
  expect(seenThis).toBe(customReceiver);

  const child = Object.create(fn);
  child.tag = "child-receiver";
  seenThis = undefined;
  expect(child.prototype).toBe("child-receiver");
  expect(seenThis).toBe(child);
});

test.each(nonPrototypeCallableFactories)("%s reads prototype through a Proxy on its prototype chain", (_name, makeFn) => {
  const fn = makeFn();
  const log = [];
  const proxyProto = new Proxy(
    { prototype: "proxied" },
    {
      get(target, key, receiver) {
        log.push([key, receiver === fn]);
        return target[key];
      },
    },
  );
  Object.setPrototypeOf(fn, proxyProto);
  expect(fn.prototype).toBe("proxied");
  expect(fn["prototype"]).toBe("proxied");
  expect(log).toEqual([
    ["prototype", true],
    ["prototype", true],
  ]);
});

test.each(nonPrototypeCallableFactories)("%s inherits the prototype an ordinary function has not created yet", (_name, makeFn) => {
  const fn = makeFn();
  const base = function () {};
  Object.setPrototypeOf(fn, base);
  const inherited = fn.prototype;
  expect(typeof inherited).toBe("object");
  expect(inherited).not.toBeNull();
  expect(inherited).toBe(base.prototype);

  const fn2 = makeFn();
  const base2 = function () {};
  Object.setPrototypeOf(fn2, base2);
  expect(Object.create(fn2).prototype).toBe(base2.prototype);
});

test("super.prototype reads a prototype an arrow function inherits", () => {
  const arrow = () => {};
  let getterThis;
  Object.setPrototypeOf(arrow, {
    get prototype() {
      getterThis = this;
      return this.marker;
    },
  });

  const obj = {
    marker: "from-super",
    readSuperDot() {
      return super.prototype;
    },
    readSuperComputed() {
      return super["prototype"];
    },
  };
  Object.setPrototypeOf(obj, arrow);
  expect(obj.readSuperDot()).toBe("from-super");
  expect(getterThis).toBe(obj);
  getterThis = undefined;
  expect(obj.readSuperComputed()).toBe("from-super");
  expect(getterThis).toBe(obj);
});

// A bound function hands instanceof to its target (ES2026 §7.3.21).
test.each(nonPrototypeCallableFactories.filter(([name]) => name !== "bound"))("instanceof reads the prototype %s inherits", (_name, makeFn) => {
  const markerProto = {};
  const instance = Object.create(markerProto);
  const fn = makeFn();
  Object.setPrototypeOf(fn, { prototype: markerProto });
  expect(instance instanceof fn).toBe(true);
  expect(({}) instanceof fn).toBe(false);

  Object.setPrototypeOf(fn, { prototype: 123 });
  expect(() => instance instanceof fn).toThrow(TypeError);
});

test("hot loops and inline caches handle inherited prototype and shape/prototype changes", () => {
  const readDot = (x) => x.prototype;
  const readKeyed = (x, k) => x[k];

  const arrow = () => {};
  const proto1 = { prototype: 10 };
  const proto2 = { prototype: 20 };
  Object.setPrototypeOf(arrow, proto1);

  const range = (n) => Array.from({ length: n }, (_, i) => i);
  let sum = 0;
  for (const _ of range(3000)) {
    sum += readDot(arrow) + readKeyed(arrow, "prototype");
  }
  expect(sum).toBe(60000);

  proto1.prototype = 11;
  expect(readDot(arrow)).toBe(11);
  expect(readKeyed(arrow, "prototype")).toBe(11);

  Object.setPrototypeOf(arrow, proto2);
  expect(readDot(arrow)).toBe(20);
  expect(readKeyed(arrow, "prototype")).toBe(20);

  arrow.prototype = 99;
  expect(readDot(arrow)).toBe(99);
  expect(readKeyed(arrow, "prototype")).toBe(99);

  delete arrow.prototype;
  expect(readDot(arrow)).toBe(20);
  expect(readKeyed(arrow, "prototype")).toBe(20);

  Object.setPrototypeOf(arrow, Function.prototype);
  expect(readDot(arrow)).toBeUndefined();
  expect(readKeyed(arrow, "prototype")).toBeUndefined();
});

test("hot reads of prototype on non-prototype callables do not poison inline or megamorphic caches for ordinary functions", () => {
  const readDotAbsent = (x) => x.prototype;
  const readKeyedAbsent = (x, k) => x[k];
  const arrow = () => {};
  const method = ({ m() {} }).m;

  const range = (n) => Array.from({ length: n }, (_, i) => i);
  // Absent prototype on Function.prototype: warm IC and megamorphic cache on arrow/method,
  // then pass fresh unread ordinary functions that share FunctionShape and okFunction.
  for (const _ of range(3000)) {
    expect(readDotAbsent(arrow)).toBeUndefined();
    expect(readKeyedAbsent(method, "prototype")).toBeUndefined();
  }
  const freshFn1 = function () {};
  const freshFn2 = function () {};
  expect(typeof readDotAbsent(freshFn1)).toBe("object");
  expect(readDotAbsent(freshFn1).constructor).toBe(freshFn1);
  expect(typeof readKeyedAbsent(freshFn2, "prototype")).toBe("object");
  expect(readKeyedAbsent(freshFn2, "prototype").constructor).toBe(freshFn2);

  // Inherited data property on Function.prototype
  const readDotData = (x) => x.prototype;
  const readKeyedData = (x, k) => x[k];
  try {
    Function.prototype.prototype = 42;
    for (const _ of range(3000)) {
      expect(readDotData(arrow)).toBe(42);
      expect(readKeyedData(method, "prototype")).toBe(42);
    }
    const freshFn3 = function () {};
    const freshFn4 = function () {};
    expect(typeof readDotData(freshFn3)).toBe("object");
    expect(readDotData(freshFn3).constructor).toBe(freshFn3);
    expect(typeof readKeyedData(freshFn4, "prototype")).toBe("object");
    expect(readKeyedData(freshFn4, "prototype").constructor).toBe(freshFn4);
  } finally {
    delete Function.prototype.prototype;
  }

  // Inherited getter on Function.prototype
  const readDotGetter = (x) => x.prototype;
  let getterCalls = 0;
  try {
    Object.defineProperty(Function.prototype, "prototype", {
      get() {
        getterCalls += 1;
        return 77;
      },
      configurable: true,
    });
    for (const _ of range(200)) {
      expect(readDotGetter(arrow)).toBe(77);
    }
    const callsBefore = getterCalls;
    const freshFn5 = function () {};
    const ownProto = readDotGetter(freshFn5);
    expect(typeof ownProto).toBe("object");
    expect(ownProto.constructor).toBe(freshFn5);
    expect(getterCalls).toBe(callsBefore);
  } finally {
    delete Function.prototype.prototype;
  }
});

test.each([
  ["a function", () => function () {}],
  ["a generator function", () => function* () {}],
  ["an async generator function", () => async function* () {}],
  ["a generator method", () => ({ *m() {} }).m],
  ["an async generator method", () => ({ async *m() {} }).m],
  ["a class", () => class C {}],
])("%s reads its own prototype when its prototype chain has one too", (_name, makeFn) => {
  const f = makeFn();
  Object.setPrototypeOf(f, { prototype: 42 });
  expect(typeof f.prototype).toBe("object");
  expect(f["prototype"]).toBe(f.prototype);
});

// ES2026 §10.2.5 MakeConstructor & §10.1.11.1 OrdinaryOwnPropertyKeys:
// a lazily created own `prototype` property stays immediately after `length` and `name` (#3156).

test.each([
  ["an anonymous function", () => function () {}],
  [
    "a function declaration",
    () => {
      function decl() {}
      return decl;
    },
  ],
  ["a named function", () => function named() {}],
  ["a generator function", () => function* () {}],
  ["an async generator function", () => async function* () {}],
  ["a generator method", () => ({ *m() {} }).m],
  ["an async generator method", () => ({ async *m() {} }).m],
  [
    "a class generator method",
    () => {
      class C {
        *m() {}
      }
      return C.prototype.m;
    },
  ],
  [
    "a static async generator method",
    () => {
      class C {
        static async *m() {}
      }
      return C.m;
    },
  ],
  ["a class", () => class C {}],
])("%s lists prototype before a property added before its first use", (_name, makeFn) => {
  const expected = ["length", "name", "prototype", "foo"];
  const withFoo = () => Object.assign(makeFn(), { foo: 1 });
  expect(Object.getOwnPropertyNames(withFoo())).toEqual(expected);
  expect(Reflect.ownKeys(withFoo())).toEqual(expected);
  expect(Object.keys(Object.getOwnPropertyDescriptors(withFoo()))).toEqual(expected);
});

test.each([
  ["a read", (f) => expect(typeof f.prototype).toBe("object")],
  [
    "an assignment",
    (f) => {
      const replacement = {};
      f.prototype = replacement;
      expect(f.prototype).toBe(replacement);
    },
  ],
  [
    "Object.defineProperty",
    (f) => {
      const value = {};
      Object.defineProperty(f, "prototype", { value, writable: false });
      expect(Object.getOwnPropertyDescriptor(f, "prototype")).toEqual({
        value,
        writable: false,
        enumerable: false,
        configurable: false,
      });
    },
  ],
  ["new", (f) => expect(Object.getPrototypeOf(new f())).toBe(f.prototype)],
  ["instanceof", (f) => expect(({}) instanceof f).toBe(false)],
  [
    "Object.freeze",
    (f) => {
      Object.freeze(f);
      expect(Object.isFrozen(f)).toBe(true);
      expect(Object.getOwnPropertyDescriptor(f, "prototype").writable).toBe(false);
    },
  ],
  [
    "Object.seal",
    (f) => {
      Object.seal(f);
      expect(Object.isSealed(f)).toBe(true);
      expect(Object.getOwnPropertyDescriptor(f, "prototype").writable).toBe(true);
    },
  ],
  [
    "a key listing after Object.preventExtensions",
    (f) => {
      Object.preventExtensions(f);
      expect(Reflect.ownKeys(f)).toContain("prototype");
      expect(() => {
        f.bar = 1;
      }).toThrow(TypeError);
    },
  ],
  [
    "a key listing after Object.setPrototypeOf",
    (f) => {
      const proto = { inherited: 7 };
      Object.setPrototypeOf(f, proto);
      expect(Reflect.ownKeys(f)).toContain("prototype");
      expect(Object.getPrototypeOf(f)).toBe(proto);
      expect(f.inherited).toBe(7);
    },
  ],
])("prototype keeps its creation-time place when its first use is %s", (_name, use) => {
  const f = function () {};
  f.foo = 1;
  use(f);
  expect(Reflect.ownKeys(f)).toEqual(["length", "name", "prototype", "foo"]);
  expect(f.foo).toBe(1);
});

test("prototype keeps its place among indices, symbols and accessors", () => {
  const s1 = Symbol("s1");
  const s2 = Symbol("s2");
  const f = function () {};
  f[2] = "two";
  f[s1] = "sym1";
  Object.defineProperty(f, "acc", {
    get() {
      return "getter-val";
    },
    enumerable: true,
    configurable: true,
  });
  f.foo = "foo-val";
  f[0] = "zero";
  f[s2] = "sym2";

  expect(Reflect.ownKeys(f)).toEqual(["0", "2", "length", "name", "prototype", "acc", "foo", s1, s2]);
  expect(Object.getOwnPropertyNames(f)).toEqual(["0", "2", "length", "name", "prototype", "acc", "foo"]);
  expect(f[0]).toBe("zero");
  expect(f[2]).toBe("two");
  expect(f.acc).toBe("getter-val");
  expect(f.foo).toBe("foo-val");
  expect(f[s1]).toBe("sym1");
  expect(f[s2]).toBe("sym2");
});

// An object with more than 64 properties keeps them in a dictionary: 62 properties and prototype cross that limit.
test.each([62, 80])("prototype keeps its place ahead of %d properties", (count) => {
  const f = function () {};
  const expected = ["length", "name", "prototype"];
  for (const i of Array.from({ length: count }, (_, i) => i)) {
    f["k" + i] = i;
    expected.push("k" + i);
  }
  expect(Object.getOwnPropertyNames(f)).toEqual(expected);
  expect(f.k0).toBe(0);
  expect(f["k" + (count - 1)]).toBe(count - 1);
  expect(f.prototype.constructor).toBe(f);
});

const redefineOwn = (f, key, value) => Object.defineProperty(f, key, { value, configurable: true });

test.each([
  [
    "length is deleted",
    (f) => {
      delete f.length;
      f.foo = 1;
    },
    ["name", "prototype", "foo"],
  ],
  [
    "name is deleted",
    (f) => {
      delete f.name;
      f.foo = 1;
    },
    ["length", "prototype", "foo"],
  ],
  [
    "length is deleted and added again",
    (f) => {
      delete f.length;
      redefineOwn(f, "length", 99);
    },
    ["name", "prototype", "length"],
  ],
  [
    "name is deleted and added again",
    (f) => {
      delete f.name;
      redefineOwn(f, "name", "again");
    },
    ["length", "prototype", "name"],
  ],
  [
    "name is deleted and added again after another property",
    (f) => {
      delete f.name;
      f.foo = 1;
      redefineOwn(f, "name", "again");
    },
    ["length", "prototype", "foo", "name"],
  ],
  [
    "both are deleted and added again, name first",
    (f) => {
      delete f.length;
      delete f.name;
      redefineOwn(f, "name", "n");
      redefineOwn(f, "length", 0);
    },
    ["prototype", "name", "length"],
  ],
  [
    "both are deleted and added again, length first",
    (f) => {
      delete f.length;
      delete f.name;
      redefineOwn(f, "length", 0);
      redefineOwn(f, "name", "n");
    },
    ["prototype", "length", "name"],
  ],
  [
    "name is redefined without a delete",
    (f) => {
      f.foo = 1;
      redefineOwn(f, "name", "renamed");
    },
    ["length", "name", "prototype", "foo"],
  ],
])("prototype keeps its creation-time place when %s", (_name, change, expected) => {
  const f = function () {};
  change(f);
  expect(Reflect.ownKeys(f)).toEqual(expected);
  expect(f.prototype.constructor).toBe(f);
});

test.each([
  ["an arrow function", () => () => {}],
  ["a method", () => ({ m() {} }).m],
  ["an async function", () => async function () {}],
])("%s lists a prototype property added to it in insertion order", (_name, makeFn) => {
  const fn = makeFn();
  fn.foo = 1;
  fn.prototype = 2;
  expect(Reflect.ownKeys(fn)).toEqual(["length", "name", "foo", "prototype"]);
});

test("materializing prototype after hot reads of existing properties keeps shifted slots accurate", () => {
  const readFoo = (x) => x.foo;
  const f = function () {};
  f.foo = { value: 123 };
  f.bar = { value: 456 };
  const child = Object.create(f);

  const range = (n) => Array.from({ length: n }, (_, i) => i);
  for (const _ of range(3000)) {
    expect(readFoo(f).value).toBe(123);
    expect(readFoo(child).value).toBe(123);
  }

  expect(typeof f.prototype).toBe("object");
  expect(Reflect.ownKeys(f)).toEqual(["length", "name", "prototype", "foo", "bar"]);
  if (typeof Goccia !== "undefined" && typeof Goccia.gc === "function") {
    Goccia.gc();
  }
  expect(readFoo(f).value).toBe(123);
  expect(readFoo(child).value).toBe(123);
  expect(f.bar.value).toBe(456);
});
