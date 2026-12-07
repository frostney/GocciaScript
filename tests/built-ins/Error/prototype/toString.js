/*---
description: Error.prototype.toString (ES2026 §20.5.3.4)
features: [Error]
---*/

test("Error.prototype.toString returns name: message", () => {
  expect(new Error("hi").toString()).toBe("Error: hi");
});

test("TypeError.prototype.toString returns name: message", () => {
  expect(new TypeError("nope").toString()).toBe("TypeError: nope");
});

test("RangeError.prototype.toString returns name: message", () => {
  expect(new RangeError("out").toString()).toBe("RangeError: out");
});

test("ReferenceError.prototype.toString returns name: message", () => {
  expect(new ReferenceError("x").toString()).toBe("ReferenceError: x");
});

test("SyntaxError.prototype.toString returns name: message", () => {
  expect(new SyntaxError("bad").toString()).toBe("SyntaxError: bad");
});

test("URIError.prototype.toString returns name: message", () => {
  expect(new URIError("uri").toString()).toBe("URIError: uri");
});

test("Error.prototype.toString returns just name when message is empty", () => {
  expect(new Error().toString()).toBe("Error");
  expect(new Error("").toString()).toBe("Error");
});

test("Error.prototype.toString returns just message when name is empty", () => {
  const e = new Error("foo");
  e.name = "";
  expect(e.toString()).toBe("foo");
});

test("Error.prototype.toString returns empty string when both are empty", () => {
  const e = new Error();
  e.name = "";
  expect(e.toString()).toBe("");
});

test("Error.prototype.toString uses undefined name as 'Error'", () => {
  const e = new Error("test");
  e.name = undefined;
  expect(e.toString()).toBe("Error: test");
});

test("user class extending Error inherits prototype.toString", () => {
  class MyErr extends Error {}
  expect(new MyErr("x").toString()).toBe("Error: x");
});

test("String(error) uses prototype.toString", () => {
  expect(String(new Error("hi"))).toBe("Error: hi");
  expect(String(new TypeError("t"))).toBe("TypeError: t");
});

test("template literal uses prototype.toString", () => {
  const e = new Error("hello");
  expect(`${e}`).toBe("Error: hello");
});

test("Error.prototype.toString is inherited, not per-subclass", () => {
  const desc = Object.getOwnPropertyDescriptor(TypeError.prototype, "toString");
  expect(desc).toBe(undefined);
  expect(typeof Object.getOwnPropertyDescriptor(Error.prototype, "toString")).toBe("object");
});

test("Error.prototype.toString throws on non-object this", () => {
  const fn = Error.prototype.toString;
  expect(() => fn.call(null)).toThrow(TypeError);
  expect(() => fn.call(undefined)).toThrow(TypeError);
  expect(() => fn.call(42)).toThrow(TypeError);
  expect(() => fn.call("string")).toThrow(TypeError);
});

test("Error.prototype.toString is not a constructor", () => {
  const fn = Error.prototype.toString;
  expect(() => new fn()).toThrow(TypeError);
  expect(() => Reflect.construct(Object, [], fn)).toThrow(TypeError);
});

test("Error.prototype.toString preserves coerced name when message coercion creates many objects", () => {
  const errorLike = {
    name: {
      toString() {
        return "Custom" + "Name";
      },
    },
    message: {
      toString() {
        const allocated = [];
        for (const i of Array(500).keys()) {
          allocated.push({ i, text: "item-" + i });
        }
        return "count=" + allocated.length;
      },
    },
  };
  expect(Error.prototype.toString.call(errorLike)).toBe("CustomName: count=500");
});

test("Error.prototype.toString preserves coerced name when message getter creates many objects", () => {
  const errorLike = {
    name: {
      toString() {
        return "Custom" + "Name";
      },
    },
    get message() {
      const allocated = [];
      for (const i of Array(500).keys()) {
        allocated.push({ i, text: "item-" + i });
      }
      return "from-getter=" + allocated.length;
    },
  };
  expect(Error.prototype.toString.call(errorLike)).toBe("CustomName: from-getter=500");
});

test("Error.prototype.toString converts name before reading message", () => {
  const log = [];
  const errorLike = {
    get name() {
      log.push("get name");
      return {
        toString() {
          log.push("name toString");
          return "N";
        },
      };
    },
    get message() {
      log.push("get message");
      return {
        toString() {
          log.push("message toString");
          return "M";
        },
      };
    },
  };
  expect(Error.prototype.toString.call(errorLike)).toBe("N: M");
  expect(log).toEqual(["get name", "name toString", "get message", "message toString"]);
});

test("Error.prototype.toString stops before reading message when name conversion throws", () => {
  const log = [];
  const sentinel = new RangeError("name conversion failed");
  const errorLike = {
    get name() {
      log.push("get name");
      return {
        toString() {
          log.push("name toString");
          throw sentinel;
        },
      };
    },
    get message() {
      log.push("get message");
      return "M";
    },
  };
  let caught;
  try {
    Error.prototype.toString.call(errorLike);
  } catch (e) {
    caught = e;
  }
  expect(caught).toBe(sentinel);
  expect(log).toEqual(["get name", "name toString"]);
});

test("Error.prototype.toString stops immediately when name getter throws", () => {
  const log = [];
  const sentinel = new RangeError("name getter failed");
  const errorLike = {
    get name() {
      log.push("get name");
      throw sentinel;
    },
    get message() {
      log.push("get message");
      return "M";
    },
  };
  let caught;
  try {
    Error.prototype.toString.call(errorLike);
  } catch (e) {
    caught = e;
  }
  expect(caught).toBe(sentinel);
  expect(log).toEqual(["get name"]);
});

test("Error.prototype.toString converts name before message getter throws", () => {
  const log = [];
  const sentinel = new RangeError("message getter failed");
  const errorLike = {
    get name() {
      log.push("get name");
      return {
        toString() {
          log.push("name toString");
          return "N";
        },
      };
    },
    get message() {
      log.push("get message");
      throw sentinel;
    },
  };
  let caught;
  try {
    Error.prototype.toString.call(errorLike);
  } catch (e) {
    caught = e;
  }
  expect(caught).toBe(sentinel);
  expect(log).toEqual(["get name", "name toString", "get message"]);
});

test("Error.prototype.toString propagates error when message conversion throws", () => {
  const log = [];
  const sentinel = new RangeError("message conversion failed");
  const errorLike = {
    get name() {
      log.push("get name");
      return {
        toString() {
          log.push("name toString");
          return "N";
        },
      };
    },
    get message() {
      log.push("get message");
      return {
        toString() {
          log.push("message toString");
          throw sentinel;
        },
      };
    },
  };
  let caught;
  try {
    Error.prototype.toString.call(errorLike);
  } catch (e) {
    caught = e;
  }
  expect(caught).toBe(sentinel);
  expect(log).toEqual(["get name", "name toString", "get message", "message toString"]);
});

test("Error.prototype.toString uses 'Error' when name is undefined on a plain object", () => {
  const log = [];
  const errorLike = {
    get name() {
      log.push("get name");
      return undefined;
    },
    get message() {
      log.push("get message");
      return "detail";
    },
  };
  expect(Error.prototype.toString.call(errorLike)).toBe("Error: detail");
  expect(log).toEqual(["get name", "get message"]);
});

test("Error.prototype.toString uses empty string when message is undefined", () => {
  expect(Error.prototype.toString.call({ name: "Custom", message: undefined })).toBe("Custom");
});

test("Error.prototype.toString returns 'Error' when both name and message are undefined", () => {
  expect(Error.prototype.toString.call({ name: undefined, message: undefined })).toBe("Error");
});

test("Error.prototype.toString omits separator when coerced name is empty", () => {
  const errorLike = {
    name: {
      toString() {
        return "";
      },
    },
    message: "only message",
  };
  expect(Error.prototype.toString.call(errorLike)).toBe("only message");
});

test("Error.prototype.toString omits separator when coerced message is empty", () => {
  const errorLike = {
    name: "OnlyName",
    message: {
      toString() {
        return "";
      },
    },
  };
  expect(Error.prototype.toString.call(errorLike)).toBe("OnlyName");
});

test("Error.prototype.toString throws TypeError for Symbol name before reading message", () => {
  const log = [];
  const errorLike = {
    get name() {
      log.push("get name");
      return Symbol("n");
    },
    get message() {
      log.push("get message");
      return "M";
    },
  };
  expect(() => Error.prototype.toString.call(errorLike)).toThrow(TypeError);
  expect(log).toEqual(["get name"]);
});

test("Error.prototype.toString throws TypeError for Symbol message after converting name", () => {
  const log = [];
  const errorLike = {
    get name() {
      log.push("get name");
      return {
        toString() {
          log.push("name toString");
          return "N";
        },
      };
    },
    get message() {
      log.push("get message");
      return Symbol("m");
    },
  };
  expect(() => Error.prototype.toString.call(errorLike)).toThrow(TypeError);
  expect(log).toEqual(["get name", "name toString", "get message"]);
});

test("Error.prototype.toString throws TypeError on primitive receiver before reading properties", () => {
  const log = [];
  Object.defineProperty(Number.prototype, "name", {
    get() {
      log.push("get name");
      return "Num";
    },
    configurable: true,
  });
  Object.defineProperty(Number.prototype, "message", {
    get() {
      log.push("get message");
      return "msg";
    },
    configurable: true,
  });
  try {
    expect(() => Error.prototype.toString.call(42)).toThrow(TypeError);
    expect(log).toEqual([]);
  } finally {
    delete Number.prototype.name;
    delete Number.prototype.message;
  }
});
