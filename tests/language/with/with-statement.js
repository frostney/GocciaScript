const TOP_LEVEL_LIMIT = 16;

describe("with statement", () => {
  test("an object property shadows a top-level const of the same name", () => {
    const shadowing = { TOP_LEVEL_LIMIT: 5 };
    const readInside = () => {
      with (shadowing) {
        return TOP_LEVEL_LIMIT;
      }
    };
    const readThroughClosure = () => {
      with (shadowing) {
        return (() => TOP_LEVEL_LIMIT)();
      }
    };
    const readWithoutProperty = () => {
      with ({}) {
        return TOP_LEVEL_LIMIT;
      }
    };

    expect(readInside()).toBe(5);
    expect(readThroughClosure()).toBe(5);
    expect(readWithoutProperty()).toBe(16);
    shadowing.TOP_LEVEL_LIMIT = 6;
    expect(readInside()).toBe(6);
    expect((() => TOP_LEVEL_LIMIT)()).toBe(16);
  });

  test("reads and writes object properties before outer bindings", () => {
    const obj = { x: 2 };
    let result = 0;

    with (obj) {
      result = x;
      x = 5;
    }

    expect(result).toBe(2);
    expect(obj.x).toBe(5);
  });

  test("lexical declarations inside the body shadow the object environment", () => {
    const obj = { x: 1 };
    let result = 0;

    with (obj) {
      let x = 4;
      result = x;
    }

    expect(result).toBe(4);
    expect(obj.x).toBe(1);
  });

  test("falls back to the outer scope when the object lacks a binding", () => {
    const obj = {};
    let value = 1;

    with (obj) {
      value = 3;
    }

    expect(value).toBe(3);
  });

  test("honors Symbol.unscopables", () => {
    const obj = { x: 1 };
    obj[Symbol.unscopables] = { x: true };
    let x = 9;
    let result = 0;

    with (obj) {
      result = x;
    }

    expect(result).toBe(9);
  });

  test("with object bindings shadow outer const bindings in bytecode", () => {
    const obj = { x: "object x" };
    const x = "outer x";
    let result = "";

    with (obj) {
      result = x;
    }

    expect(result).toBe("object x");
  });

  test("Symbol.unscopables checks prototype chains", () => {
    const x = "outer x";
    const y = "outer y";
    const proto = { x: "object x", y: "object y" };
    const obj = Object.create(proto);
    let seenX = "";
    let seenY = "";
    let deleteResult = true;

    obj[Symbol.unscopables] = { x: true, y: false };

    with (obj) {
      seenX = x;
      deleteResult = delete x;
      seenY = y;
    }

    expect(seenX).toBe("outer x");
    expect(deleteResult).toBe(false);
    expect(seenY).toBe("object y");
  });

  test("inherited Symbol.unscopables controls object environment bindings", () => {
    const x = "outer x";
    let obj = {
      x: "object x",
      [Symbol.unscopables]: { x: true }
    };
    let result = "";

    obj = Object.create(obj);

    with (obj) {
      result = x;
    }

    expect(result).toBe("outer x");
  });

  test("closures created inside with retain the object environment", () => {
    const obj = { x: 4 };
    let read;

    with (obj) {
      read = () => x;
    }

    obj.x = 6;
    expect(read()).toBe(6);
  });

  test("closures created inside with retain the object environment after throw", () => {
    const obj = { x: 2 };
    let x = 1;
    let read;

    try {
      with (obj) {
        read = () => x;
        throw "stop";
      }
    } catch (e) {
    }

    expect(read()).toBe(2);
    expect(x).toBe(1);
  });

  test("closures prefer lexical declarations created inside the with body", () => {
    const obj = { x: 1 };
    let read;

    with (obj) {
      let x = 2;
      read = () => x;
    }

    obj.x = 3;
    expect(read()).toBe(2);
    expect(obj.x).toBe(3);
  });

  test("calls object-environment methods with the object as this", () => {
    const obj = {
      x: 3,
      get() {
        return this.x;
      },
      inc() {
        this.x += 1;
      }
    };
    let seen = 0;

    with (obj) {
      seen = get();
      inc();
    }

    expect(seen).toBe(3);
    expect(obj.x).toBe(4);
  });

  test("tagged template calls object-environment methods with the object as this", () => {
    const obj = {
      x: 42,
      tag(strings) {
        return this.x + strings.length;
      }
    };
    let result = 0;

    with (obj) {
      result = tag`value`;
    }

    expect(result).toBe(43);
  });

  test("optional calls to object-environment methods keep the object as this", () => {
    const obj = {
      x: 7,
      get() {
        return this.x;
      }
    };
    let result = 0;

    with (obj) {
      result = get?.();
    }

    expect(result).toBe(7);
  });

  test("nullish optional calls to object-environment methods short-circuit the chain", () => {
    const obj = { get: null };
    let result = "unset";

    with (obj) {
      result = get?.().x;
    }

    expect(result).toBe(undefined);
  });

  test("compound assignments and updates target the object binding", () => {
    const obj = { x: 1 };

    with (obj) {
      x += 2;
      x++;
    }

    expect(obj.x).toBe(4);
  });

  test("compound assignments keep the with target resolved before the RHS", () => {
    let x = 1;
    const obj = {};

    with (obj) {
      x += (obj.x = 100, 2);
    }

    expect(x).toBe(3);
    expect(obj.x).toBe(100);
  });

  test("assignments resolve the object-environment target before evaluating the value", () => {
    let log = "";
    const obj = {
      x: 1,
      [Symbol.unscopables]: {
        get x() {
          log += "u";
          return false;
        }
      }
    };

    with (obj) {
      x = (log += "r", 2);
    }

    expect(log).toBe("ur");
    expect(obj.x).toBe(2);
  });

  test("logical assignments keep the with target resolved before the RHS", () => {
    let x = undefined;
    const obj = {};

    with (obj) {
      x ??= (obj.x = "object", "outer");
    }

    expect(x).toBe("outer");
    expect(obj.x).toBe("object");
  });

  test("unscopables-hidden assignments keep the resolved outer target", () => {
    let log = "";
    let x = 1;
    const obj = {
      x: 10,
      [Symbol.unscopables]: {
        get x() {
          log += "u";
          return true;
        }
      }
    };

    with (obj) {
      x = (log += "r", 2);
    }

    expect(log).toBe("ur");
    expect(x).toBe(2);
    expect(obj.x).toBe(10);
  });

  test("var declarations inside with hoist to the containing scope", () => {
    with ({}) {
      var hoistedFromWith = 7;
    }

    const value = hoistedFromWith;
    expect(value).toBe(7);
  });

  test("a finally block run by a return out of the body does not see the object environment", () => {
    const x = "outer";
    const seen = [];
    const run = () => {
      try {
        with ({ x: "object" }) {
          seen.push(x);
          return seen;
        }
      } finally {
        seen.push(x);
        seen.push((() => x)());
      }
    };

    expect(run()).toEqual(["object", "outer", "outer"]);
  });

  test("a finally block run by a break or continue out of the body does not see the object environment", () => {
    const x = "outer";
    const seen = [];
    for (const item of [1, 2]) {
      try {
        with ({ x: "object" + item }) {
          seen.push(x);
          if (item === 1) continue;
          break;
        }
      } finally {
        seen.push(x);
      }
    }

    expect(seen).toEqual(["object1", "outer", "object2", "outer"]);
  });

  test("a finally block inside the body still sees the object environment after a return out of a nested with", () => {
    const x = "outer";
    const y = "outer";
    const seen = [];
    const run = () => {
      with ({ x: "object" }) {
        let y = "body";
        try {
          with ({ x: "nested", y: "nested" }) {
            seen.push(x + y);
            return seen;
          }
        } finally {
          seen.push(x + y);
        }
      }
    };

    expect(run()).toEqual(["nestednested", "objectbody"]);
    expect(y).toBe("outer");
  });

  test("the object environment is back in place after a finally block runs in the body", () => {
    const x = "outer";
    const seen = [];
    for (const item of [1, 2]) {
      with ({ x: "object" }) {
        let y = "body";
        try {
          if (item === 1) continue;
        } finally {
          seen.push(x + y);
        }
        seen.push(x + y);
      }
    }

    expect(seen).toEqual(["objectbody", "objectbody", "objectbody"]);
  });

  test("throws when the object expression cannot be converted to an object", () => {
    expect(() => {
      with (null) {
      }
    }).toThrow(TypeError);
  });

  describe("whose object is a Proxy", () => {
    const calls = [];
    afterEach(() => {
      calls.length = 0;
    });

    const proxy = new Proxy({}, {
      has(_target, key) {
        if (key !== "x") return false;
        calls.push("has");
        return true;
      },
      get(_target, key) {
        if (key === Symbol.unscopables) calls.push("unscopables");
        if (key !== "x") return undefined;
        calls.push("get");
        return 1;
      },
      set(_target, key) {
        if (key === "x") calls.push("set");
        return true;
      },
    });

    test("asks for the name twice on a read, with Symbol.unscopables between", () => {
      let value;
      with (proxy) value = x;
      expect(calls.splice(0)).toEqual(["has", "unscopables", "has", "get"]);
      expect(value).toBe(1);
    });

    test("asks for the name twice on typeof, with Symbol.unscopables between", () => {
      let value;
      with (proxy) value = typeof x;
      expect(calls.splice(0)).toEqual(["has", "unscopables", "has", "get"]);
      expect(value).toBe("number");
    });

    test("asks for the name twice on an assignment, with Symbol.unscopables between", () => {
      with (proxy) x = 2;
      expect(calls.splice(0)).toEqual(["has", "unscopables", "has", "set"]);
    });

    describe("that has the name for the first question only", () => {
      const leaving = () => {
        let present = true;
        return new Proxy({}, {
          has(_target, key) {
            if (key !== "y") return false;
            const was = present;
            present = false;
            return was;
          },
        });
      };

      test("throws a ReferenceError on a strict read", () => {
        let read;
        with (leaving()) read = () => { "use strict"; return y; };
        expect(read).toThrow(ReferenceError);
      });

      test("throws a ReferenceError on a strict typeof", () => {
        let read;
        with (leaving()) read = () => { "use strict"; return typeof y; };
        expect(read).toThrow(ReferenceError);
      });

      test("throws a ReferenceError on a strict assignment", () => {
        let assign;
        with (leaving()) assign = () => { "use strict"; y = 5; };
        expect(assign).toThrow(ReferenceError);
      });

      test("is undefined for a non-strict read", () => {
        let value = 1;
        with (leaving()) value = y;
        expect(value).toBeUndefined();
      });

      test("is undefined for a non-strict typeof", () => {
        let value;
        with (leaving()) value = typeof y;
        expect(value).toBe("undefined");
      });
    });
  });

  describe("that has the name of an assignment whose value runs code", () => {
    const calls = [];
    const value = (result) => {
      calls.push("value");
      return result;
    };
    const source = {
      get a() {
        calls.push("getter");
        return 1;
      },
    };
    const scope = new Proxy({}, {
      has(_target, key) {
        if (key !== "__withOwned") return false;
        calls.push("has");
        return true;
      },
      set(_target, key, newValue) {
        calls.push(`set ${newValue}`);
        return true;
      },
    });

    test.each([
      ["name = value()", () => { with (scope) __withOwned = value(1); }, ["value"]],
      ["[name = value()] = []", () => { with (scope) [__withOwned = value(1)] = []; }, ["value"]],
      ["({ a: name } = source)", () => { with (scope) ({ a: __withOwned } = source); }, ["getter"]],
    ])("asks the object before the value and before the set: %s", (_text, run, between) => {
      run();
      expect(calls.splice(0)).toEqual(["has", ...between, "has", "set 1"]);
      expect("__withOwned" in globalThis).toBe(false);
    });
  });

  describe("that does not have a name a Proxy on globalThis's prototype chain owns", () => {
    const calls = [];
    afterEach(() => {
      calls.length = 0;
    });

    const staying = new Proxy({}, {
      has(_target, key) {
        if (key !== "__withFallbackGlobal") return false;
        calls.push("has");
        return true;
      },
      get(_target, key, receiver) {
        if (key !== "__withFallbackGlobal") return undefined;
        calls.push(["get", receiver === globalThis]);
        return 1;
      },
      set(_target, key, value, receiver) {
        if (key === "__withFallbackGlobal") calls.push(["set", value, receiver === globalThis]);
        return true;
      },
    });

    test.each([
      ["a compound assignment", () => { with ({}) __withFallbackGlobal += 2; }, 3],
      ["an increment", () => { with ({}) __withFallbackGlobal++; }, 2],
    ])("asks the Proxy three times for %s", (_name, run, stored) => {
      const saved = Object.getPrototypeOf(globalThis);
      Object.setPrototypeOf(globalThis, staying);
      try {
        run();
      } finally {
        Object.setPrototypeOf(globalThis, saved);
      }
      expect(calls.splice(0)).toEqual(["has", "has", ["get", true], "has", ["set", stored, true]]);
    });
  });
});
