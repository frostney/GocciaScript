/*---
description: A failure message prints a function or a class by its name, as Vitest's message does
features: [Goccia]
---*/

// The printed forms are Vitest 4.1.10's (its message, after "expected"), unless a test says otherwise.
const messageOf = (f) => {
  try {
    f();
  } catch (e) {
    return e.message;
  }
  throw new Error("the assertion passed");
};

const save = { save() {} }.save;
const load = { load() {} }.load;
const unnamed = [() => 1][0];

describe("a failure message prints a function by its name", () => {
  test("an arrow function without a name", () => {
    expect(messageOf(() => expect(unnamed).toBe(1))).toBe("Expected [Function] to be 1");
  });

  test("a named function beside an unnamed one", () => {
    expect(messageOf(() => expect(save).toBe(unnamed))).toBe("Expected [Function save] to be [Function]");
  });

  test("a function inside an object", () => {
    expect(messageOf(() => expect({ a: save }).toEqual(1))).toBe("Expected { a: [Function save] } to equal 1");
  });

  test("a function inside an array", () => {
    expect(messageOf(() => expect([Math.max]).toEqual([1]))).toBe("Expected [ [Function max] ] to equal [ 1 ]");
  });

  test("a function as a Map's key and value and as a Set's member", () => {
    expect(messageOf(() => expect(new Map([[save, load]])).toEqual(1)))
      .toBe("Expected Map(1) { [Function save] => [Function load] } to equal 1");
    expect(messageOf(() => expect(new Set([save])).toEqual(1))).toBe("Expected Set(1) { [Function save] } to equal 1");
  });

  test("two functions under toEqual and toStrictEqual", () => {
    expect(messageOf(() => expect(save).toEqual(load))).toBe("Expected [Function save] to equal [Function load]");
    expect(messageOf(() => expect({ a: save }).toStrictEqual({ a: load })))
      .toBe("Expected { a: [Function save] } to strictly equal { a: [Function load] }");
  });

  test("a class, named, unnamed and derived", () => {
    expect(messageOf(() => expect(class Foo {}).toBe(1))).toBe("Expected [Function Foo] to be 1");
    expect(messageOf(() => expect([class {}][0]).toBe(1))).toBe("Expected [Function] to be 1");
    expect(messageOf(() => expect(class Bar extends Array {}).toBe(1))).toBe("Expected [Function Bar] to be 1");
  });

  test("an async, a generator and an async generator function by their kind", () => {
    expect(messageOf(() => expect({ async af() {} }.af).toBe(1))).toBe("Expected [AsyncFunction af] to be 1");
    expect(messageOf(() => expect([async () => {}][0]).toBe(1))).toBe("Expected [AsyncFunction] to be 1");
    expect(messageOf(() => expect({ *g() {} }.g).toBe(1))).toBe("Expected [GeneratorFunction g] to be 1");
    expect(messageOf(() => expect({ async *ag() {} }.ag).toBe(1))).toBe("Expected [AsyncGeneratorFunction ag] to be 1");
  });

  test("a bound function", () => {
    expect(messageOf(() => expect(save.bind(null)).toBe(1))).toBe("Expected [Function bound save] to be 1");
  });

  test("without its own properties, as equality compares a function by identity", () => {
    const f = Object.assign([() => 1][0], { x: 1 });
    f[Symbol("s")] = 2;
    expect(messageOf(() => expect(f).toBe(1))).toBe("Expected [Function] to be 1");
  });

  test("a mock on one short line", () => {
    const m = mock();
    m(1);
    expect(messageOf(() => expect(m).toBe(1))).toBe("Expected [Function Mock] to be 1");
    expect(messageOf(() => expect({ m: mock(save).mockName("named") }).toEqual(1)))
      .toBe("Expected { m: [Function Mock] } to equal 1");
  });

  test("a spy by the name of the function it replaces", () => {
    const o = { save };
    spyOn(o, "save");
    expect(messageOf(() => expect(o.save).toBe(1))).toBe("Expected [Function save] to be 1");
  });

  test("toBeInstanceOf's subject without a constructor name in front", () => {
    expect(messageOf(() => expect(save).toBeInstanceOf(Array)))
      .toBe("Expected [Function save] to be an instance of Array");
  });

  // Vitest prints [Function gn], calling the getter once (measured), and [Function sv]
  test("toBeInstanceOf's subject by its own name, not as an error's name and message", () => {
    let calls = 0;
    const f = Object.defineProperty([() => 1][0], "name", { get() { calls++; return "gn"; } });
    f.message = "hi";
    expect(messageOf(() => expect(f).toBeInstanceOf(Array))).toBe("Expected [Function] to be an instance of Array");
    expect(calls).toBe(1);
    const sv = Object.assign({ sv() {} }.sv, { message: "hi" });
    expect(messageOf(() => expect(sv).toBeInstanceOf(Array))).toBe("Expected [Function sv] to be an instance of Array");
  });

  // Vitest's message names no thrown value: expected error to be instance of TypeError
  test("a thrown function by its own name, not as an error's name and message", () => {
    const sv = Object.assign({ sv() {} }.sv, { message: "hi" });
    expect(messageOf(() => expect(() => { throw sv; }).toThrow(TypeError)))
      .toBe("Expected the function to throw TypeError but it threw: [Function sv]");
  });

  test("toHaveProperty's expected value", () => {
    expect(messageOf(() => expect({}).toHaveProperty("a", save)))
      .toBe("Expected {} to have property a with value [Function save] but received undefined");
  });

  test("toContain's search", () => {
    expect(messageOf(() => expect([1]).toContain(save))).toBe("Expected [ 1 ] to contain [Function save]");
  });
});

describe("a matcher's sample prints a function as the rest of the message does", () => {
  // Vitest prints a sample with pretty-format, as [Function anonymous] and [Function af]: one form here
  test("a named function", () => {
    expect(messageOf(() => expect({ a: save }).toEqual(expect.objectContaining({ a: load }))))
      .toBe('Expected { a: [Function save] } to equal ObjectContaining {"a": [Function load]}');
  });

  test("an unnamed and an async function", () => {
    expect(messageOf(() => expect({ a: 1 }).toEqual(expect.objectContaining({ a: unnamed }))))
      .toBe('Expected { a: 1 } to equal ObjectContaining {"a": [Function]}');
    expect(messageOf(() => expect([1]).toEqual(expect.arrayContaining([{ async af() {} }.af]))))
      .toBe("Expected [ 1 ] to equal ArrayContaining [[AsyncFunction af]]");
  });

  // a guard: main printed this sample the same way
  test("a mock", () => {
    expect(messageOf(() => expect(1).toEqual(expect.arrayContaining([mock()]))))
      .toBe("Expected 1 to equal ArrayContaining [[Function Mock]]");
  });
});

describe("printing a function's name never raises an error nor calls a getter", () => {
  const withName = (descriptor) => Object.defineProperty([() => 1][0], "name", { configurable: true, ...descriptor });

  // Vitest calls the getter once (measured), and prints [Function gn]; the text here calls none
  test("a name getter is called as Vitest's message calls it, and not printed", () => {
    let calls = 0;
    const f = withName({ get() { calls++; return "gn"; } });
    expect(messageOf(() => expect(f).toBe(1))).toBe("Expected [Function] to be 1");
    expect(calls).toBe(1);
  });

  // Vitest raises the getter's error
  test("a name getter that throws", () => {
    const f = withName({ get() { throw new Error("boom"); } });
    expect(messageOf(() => expect(f).toBe(1))).toBe("boom");
  });

  // Vitest prints [Function 42] and [Function name() {}], and raises read for a name whose toString throws, as the
  // matcher does here; the text counts a name that is not a string as none
  test("a name that is not a string", () => {
    expect(messageOf(() => expect(withName({ value: 42 })).toBe(1))).toBe("Expected [Function] to be 1");
    expect(messageOf(() => expect(withName({ value: { toString() { throw new Error("read"); } } })).toBe(1)))
      .toBe("read");
    expect(messageOf(() => expect(class K { static name() {} }).toBe(1))).toBe("Expected [Function] to be 1");
  });

  // Vitest prints the long name as [Function: xx…x], with a colon, as its message does a text past chai's limit
  test("a long name and one with a line break, printed as they are", () => {
    const long = "x".repeat(300);
    expect(messageOf(() => expect(withName({ value: long })).toBe(1))).toBe(`Expected [Function ${long}] to be 1`);
    expect(messageOf(() => expect(withName({ value: "a\nb" })).toBe(1))).toBe("Expected [Function a\nb] to be 1");
  });

  // Vitest calls the getter three times, and prints [AsyncFunction]; the text here is the function's kind
  test("a Symbol.toStringTag getter is called as often as Vitest's message calls it, and not printed", () => {
    let calls = 0;
    const f = [() => 1][0];
    Object.defineProperty(f, Symbol.toStringTag, { get() { calls++; return "AsyncFunction"; } });
    expect(messageOf(() => expect(f).toBe(1))).toBe("Expected [Function] to be 1");
    expect(calls).toBe(3);
  });

  test("a proxy around a function, and a revoked one, which ends the assertion with a TypeError as in Vitest", () => {
    expect(messageOf(() => expect(new Proxy(save, {})).toBe(1))).toBe("Expected [Function save] to be 1");
    const { proxy, revoke } = Proxy.revocable(save, {});
    revoke();
    expect(() => expect(proxy).toBe(1)).toThrow(TypeError);
    expect(() => expect({ p: proxy }).toEqual(1)).toThrow(TypeError);
  });

  // the traps are Vitest 4.1.10's, measured: its equality reads the constructor (toBe's toStrictEqual check), walks
  // the prototype chain (instanceof URL) and reads the tag, and its message reads the tag and name, then the tag;
  // the text is the target's
  test("a proxied function prints as its target, and its traps run as Vitest's message runs them", () => {
    const traps = [];
    const log = (target) => new Proxy(target, {
      get(t, k, r) { traps.push("get:" + String(k)); return Reflect.get(t, k, r); },
      getOwnPropertyDescriptor(t, k) { traps.push("gopd:" + String(k)); return Reflect.getOwnPropertyDescriptor(t, k); },
      getPrototypeOf(t) { traps.push("gpo"); return Reflect.getPrototypeOf(t); },
      ownKeys(t) { traps.push("ownKeys"); return Reflect.ownKeys(t); },
      has(t, k) { traps.push("has:" + String(k)); return Reflect.has(t, k); },
    });
    const tag = "get:Symbol(Symbol.toStringTag)";
    const p = log(save);
    expect(messageOf(() => expect(p).toBe(1))).toBe("Expected [Function save] to be 1");
    expect(traps.splice(0)).toEqual(["get:constructor", "gpo", tag, tag, "get:name", tag]);
    const g = log(async () => 1);
    expect(messageOf(() => expect(g).toBe(1))).toBe("Expected [AsyncFunction] to be 1");
    expect(traps.splice(0)).toEqual(["get:constructor", "gpo", tag, tag, "get:name", tag]);
    const inner = [() => 1][0];
    Object.setPrototypeOf(inner, log(Function.prototype));
    expect(messageOf(() => expect(inner).toBe(1))).toBe("Expected [Function] to be 1");
    expect(traps.splice(0)).toEqual(["get:constructor", "gpo", tag, tag, tag]);
  });

  // Vitest raises the trap's error
  test("a proxy whose traps throw", () => {
    const p = new Proxy(save, {
      getOwnPropertyDescriptor() { throw new Error("descriptor trap"); },
      getPrototypeOf() { throw new Error("prototype trap"); },
    });
    expect(messageOf(() => expect(p).toBe(1))).toBe("prototype trap");
  });
});
