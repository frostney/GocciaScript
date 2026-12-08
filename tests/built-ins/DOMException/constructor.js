/*---
description: DOMException constructor behavior
features: [DOMException]
---*/

describe("DOMException constructor", () => {
  test("creates instance with default name 'Error' and code 0", () => {
    const e = new DOMException("something failed");
    expect(e instanceof DOMException).toBe(true);
    expect(e instanceof Error).toBe(true);
    expect(e.message).toBe("something failed");
    expect(e.name).toBe("Error");
    expect(e.code).toBe(0);
  });

  test("creates instance with custom name", () => {
    const e = new DOMException("bad data", "DataCloneError");
    expect(e.name).toBe("DataCloneError");
    expect(e.code).toBe(25);
    expect(e.message).toBe("bad data");
  });

  test("defaults message to empty string when not provided", () => {
    const e = new DOMException();
    expect(e.message).toBe("");
    expect(e.name).toBe("Error");
    expect(e.code).toBe(0);
  });

  test("unknown name gets code 0", () => {
    const e = new DOMException("msg", "CustomError");
    expect(e.name).toBe("CustomError");
    expect(e.code).toBe(0);
  });

  test("has stack property", () => {
    const e = new DOMException("test");
    expect(typeof e.stack).toBe("string");
  });

  test("prototype chain is correct", () => {
    const e = new DOMException("test");
    expect(e instanceof DOMException).toBe(true);
    expect(e instanceof Error).toBe(true);
  });

  test("converts message before name", () => {
    const order = [];
    const e = new DOMException(
      { toString() { order.push("message"); return "msg"; } },
      { toString() { order.push("name"); return "NotFoundError"; } },
    );
    expect(order).toEqual(["message", "name"]);
    expect(e.message).toBe("msg");
    expect(e.name).toBe("NotFoundError");
    expect(e.code).toBe(8);
  });

  test("converts message and name once and uses the converted message in stack", () => {
    let messageCalls = 0;
    let nameCalls = 0;
    const e = new DOMException(
      { toString() { messageCalls++; return "M" + messageCalls; } },
      { toString() { nameCalls++; return "NotFoundError"; } },
    );
    expect(messageCalls).toBe(1);
    expect(nameCalls).toBe(1);
    expect(e.message).toBe("M1");
    expect(e.name).toBe("NotFoundError");
    expect(e.stack.split("\n")[0]).toContain("M1");
  });

  test("converts message and name with the string hint", () => {
    const e = new DOMException(
      { toString() { return "from toString"; }, valueOf() { return "from valueOf"; } },
      { toString() { return "NotFoundError"; }, valueOf() { return "AbortError"; } },
    );
    expect(e.message).toBe("from toString");
    expect(e.name).toBe("NotFoundError");
    expect(e.code).toBe(8);
  });

  test("throws message conversion error without converting name when both throw", () => {
    const order = [];
    let caught;
    try {
      new DOMException(
        { toString() { order.push("message"); throw new RangeError("bad message"); } },
        { toString() { order.push("name"); throw new TypeError("bad name"); } },
      );
    } catch (err) {
      caught = err;
    }
    expect(caught instanceof RangeError).toBe(true);
    expect(caught.message).toBe("bad message");
    expect(order).toEqual(["message"]);
  });

  test("throws name conversion error after converting message", () => {
    const order = [];
    let caught;
    try {
      new DOMException(
        { toString() { order.push("message"); return "ok"; } },
        { toString() { order.push("name"); throw new RangeError("bad name"); } },
      );
    } catch (err) {
      caught = err;
    }
    expect(caught instanceof RangeError).toBe(true);
    expect(caught.message).toBe("bad name");
    expect(order).toEqual(["message", "name"]);
  });

  test("throws TypeError when message is a Symbol without converting name", () => {
    let nameConverted = false;
    expect(() => {
      new DOMException(
        Symbol("m"),
        { toString() { nameConverted = true; return "NotFoundError"; } },
      );
    }).toThrow(TypeError);
    expect(nameConverted).toBe(false);
  });

  test("throws TypeError when name is a Symbol after converting message", () => {
    let messageConverted = false;
    expect(() => {
      new DOMException(
        { toString() { messageConverted = true; return "m"; } },
        Symbol("n"),
      );
    }).toThrow(TypeError);
    expect(messageConverted).toBe(true);
  });

  test("uses default empty string when message is undefined", () => {
    const e = new DOMException(undefined, "AbortError");
    expect(e.message).toBe("");
    expect(e.name).toBe("AbortError");
    expect(e.code).toBe(20);
  });

  test("uses default 'Error' when name is undefined", () => {
    const e = new DOMException("boom", undefined);
    expect(e.message).toBe("boom");
    expect(e.name).toBe("Error");
    expect(e.code).toBe(0);
  });

  test("converts null message to 'null'", () => {
    const e = new DOMException(null, "NotFoundError");
    expect(e.message).toBe("null");
    expect(e.name).toBe("NotFoundError");
    expect(e.code).toBe(8);
  });

  test("converts null name to 'null'", () => {
    const e = new DOMException("msg", null);
    expect(e.message).toBe("msg");
    expect(e.name).toBe("null");
    expect(e.code).toBe(0);
  });

  test("converts number arguments to strings", () => {
    const e = new DOMException(42, 0);
    expect(e.message).toBe("42");
    expect(e.name).toBe("0");
    expect(e.code).toBe(0);
  });

  test("sets legacy code from converted name", () => {
    const e = new DOMException("bad", { toString() { return "DataCloneError"; } });
    expect(e.name).toBe("DataCloneError");
    expect(e.code).toBe(25);
    expect(e.message).toBe("bad");
  });

  test("keeps name, message, and code as own enumerable properties", () => {
    const e = new DOMException("msg", "TimeoutError");
    expect(Object.keys(e)).toEqual(["name", "message", "code"]);
    for (const key of ["name", "message", "code"]) {
      const desc = Object.getOwnPropertyDescriptor(e, key);
      expect(desc.enumerable).toBe(true);
      expect(desc.writable).toBe(true);
      expect(desc.configurable).toBe(true);
    }
    expect(e.name).toBe("TimeoutError");
    expect(e.message).toBe("msg");
    expect(e.code).toBe(23);
  });

  test("throws TypeError when called without new", () => {
    expect(() => DOMException("m")).toThrow(TypeError);
  });

  test("renders as a named native function via Function.prototype.toString", () => {
    expect(String(DOMException)).toBe("function DOMException() { [native code] }");
    expect(Function.prototype.toString.call(DOMException)).toBe("function DOMException() { [native code] }");
  });

  test("does not invoke a name getter when converted to string", () => {
    const origDesc = Object.getOwnPropertyDescriptor(DOMException, "name");
    let getterCalls = 0;
    Object.defineProperty(DOMException, "name", {
      get() {
        getterCalls++;
        return "Mutated";
      },
      configurable: true,
    });
    try {
      expect(Function.prototype.toString.call(DOMException)).toBe("function DOMException() { [native code] }");
      expect(getterCalls).toBe(0);
    } finally {
      Object.defineProperty(DOMException, "name", origDesc);
    }
  });

  test("starts stack with the exception name and message", () => {
    const abort = new DOMException("m", "AbortError");
    expect(abort.stack.split("\n")[0]).toBe("AbortError: m");
  });

  test("starts stack with default Error name and message when name is omitted", () => {
    const fallback = new DOMException("m");
    expect(fallback.stack.split("\n")[0]).toBe("Error: m");
  });

  test("starts stack with name alone when message is empty", () => {
    const abort = new DOMException("", "AbortError");
    expect(abort.stack.split("\n")[0]).toBe("AbortError");
  });

  test("starts stack with Error alone when called with no arguments", () => {
    const fallback = new DOMException();
    expect(fallback.stack.split("\n")[0]).toBe("Error");
  });

  test("starts stack with message alone when name is empty", () => {
    const namedEmpty = new DOMException("m", "");
    expect(namedEmpty.stack.split("\n")[0]).toBe("m");
  });

  test("starts stack with an empty first line when both name and message are empty", () => {
    const bothEmpty = new DOMException("", "");
    expect(bothEmpty.stack.split("\n")[0]).toBe("");
  });

  test("starts stack with the name passed to super in a subclass", () => {
    class SubDOMException extends DOMException {
      constructor(message) {
        super(message, "SubError");
      }
    }
    const sub = new SubDOMException("m");
    expect(sub.stack.split("\n")[0]).toBe("SubError: m");
  });

  test("ignores a data name property on DOMException.prototype when building stack", () => {
    const origDesc = Object.getOwnPropertyDescriptor(DOMException.prototype, "name");
    Object.defineProperty(DOMException.prototype, "name", {
      value: "Q\n    at hack",
      configurable: true,
    });
    try {
      const e = new DOMException("m", "N");
      const lines = e.stack.split("\n");
      expect(lines[0]).toBe("N: m");
      expect(e.stack.includes("at hack")).toBe(false);
    } finally {
      Object.defineProperty(DOMException.prototype, "name", origDesc);
    }
  });

  test("ignores a mutated Error.prototype.name when building stack", () => {
    const origName = Error.prototype.name;
    Error.prototype.name = "Q\n    at hack";
    try {
      const e = new DOMException("m", "AbortError");
      const lines = e.stack.split("\n");
      expect(lines[0]).toBe("AbortError: m");
      expect(e.stack.includes("at hack")).toBe(false);
    } finally {
      Error.prototype.name = origName;
    }
  });

  test("converts message and name before reading new.target.prototype", () => {
    const order = [];
    class Target {}
    const newTarget = new Proxy(Target, {
      get(target, key, receiver) {
        if (key === "prototype") order.push("prototype");
        return Reflect.get(target, key, receiver);
      },
    });
    Reflect.construct(
      DOMException,
      [
        { toString() { order.push("message"); return "x"; } },
        { toString() { order.push("name"); return "AbortError"; } },
      ],
      newTarget,
    );
    expect(order).toEqual(["message", "name", "prototype"]);
  });

  test("uses new.target.prototype when constructed via Reflect.construct", () => {
    class Target {}
    const instance = Reflect.construct(DOMException, ["x", "AbortError"], Target);
    expect(Object.getPrototypeOf(instance)).toBe(Target.prototype);
    expect(instance.name).toBe("AbortError");
    expect(instance.message).toBe("x");
    expect(instance.code).toBe(20);
  });

  test("throws message conversion error before reading new.target.prototype", () => {
    let prototypeRead = false;
    class Target {}
    const newTarget = new Proxy(Target, {
      get(target, key, receiver) {
        if (key === "prototype") prototypeRead = true;
        return Reflect.get(target, key, receiver);
      },
    });
    expect(() => {
      Reflect.construct(
        DOMException,
        [{ toString() { throw new RangeError("bad message"); } }],
        newTarget,
      );
    }).toThrow(RangeError);
    expect(prototypeRead).toBe(false);
  });

  test("throws name conversion error before reading new.target.prototype", () => {
    let prototypeRead = false;
    class Target {}
    const newTarget = new Proxy(Target, {
      get(target, key, receiver) {
        if (key === "prototype") prototypeRead = true;
        return Reflect.get(target, key, receiver);
      },
    });
    expect(() => {
      Reflect.construct(
        DOMException,
        ["ok", { toString() { throw new RangeError("bad name"); } }],
        newTarget,
      );
    }).toThrow(RangeError);
    expect(prototypeRead).toBe(false);
  });

  test("falls back to DOMException.prototype when new.target.prototype is not an object", () => {
    const newTarget = new Proxy(Error.bind(), {
      get(target, key, receiver) {
        if (key === "prototype") return null;
        return Reflect.get(target, key, receiver);
      },
    });
    const instance = Reflect.construct(DOMException, ["m", "AbortError"], newTarget);
    expect(Object.getPrototypeOf(instance) === DOMException.prototype).toBe(true);
  });
});
