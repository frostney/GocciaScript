describe("String constructor", () => {
  test("new String() creates wrapper object", () => {
    const s = new String("hello");
    expect(typeof s).toBe("object");
    expect(s.valueOf()).toBe("hello");
  });

  test("new String() has string methods", () => {
    const s = new String("hello");
    expect(s.toUpperCase()).toBe("HELLO");
    expect(s.slice(1, 3)).toBe("el");
    expect(s.includes("ell")).toBe(true);
  });

  test("new String().length works", () => {
    const s = new String("hello");
    expect(s.length).toBe(5);
  });

  test("new String() index access works", () => {
    const s = new String("hello");
    expect(s[0]).toBe("h");
    expect(s[4]).toBe("o");
  });

  test("new String() respects ordinary prototype lookup", () => {
    const ownUndefined = new String("hello");
    ownUndefined.toString = undefined;
    expect(ownUndefined.toString).toBeUndefined();

    const nullPrototype = new String("hello");
    Object.setPrototypeOf(nullPrototype, null);
    expect(nullPrototype.toString).toBeUndefined();
  });

  test("String() as function returns primitive", () => {
    const s = String(42);
    expect(typeof s).toBe("string");
    expect(s).toBe("42");
  });

  test("new String() instanceof String", () => {
    const s = new String("hello");
    expect(s instanceof String).toBe(true);
  });

  test("new String(symbol) throws TypeError (ES2026 §22.1.1.1)", () => {
    expect(() => new String(Symbol("x"))).toThrow(TypeError);
    expect(String(Symbol("x"))).toBe("Symbol(x)");
  });

  test("String(obj) invokes user toString() (ES2026 §7.1.17 ToString)", () => {
    class Foo {
      toString() { return "via toString"; }
    }
    expect(String(new Foo())).toBe("via toString");
  });

  test("String(obj) prefers toString() over valueOf() (string hint)", () => {
    const obj = {
      toString() { return "from toString"; },
      valueOf() { return "from valueOf"; },
    };
    expect(String(obj)).toBe("from toString");
  });

  test("String(obj) falls back to valueOf() when toString() returns non-primitive", () => {
    const obj = {
      toString() { return {}; },
      valueOf() { return "fallback"; },
    };
    expect(String(obj)).toBe("fallback");
  });

  test("String(obj) throws TypeError when neither method returns a primitive", () => {
    const obj = {
      toString() { return {}; },
      valueOf() { return {}; },
    };
    expect(() => String(obj)).toThrow(TypeError);
  });

  test("new String(obj) invokes user toString() and wraps the result", () => {
    class Foo {
      toString() { return "wrapped"; }
    }
    const s = new String(new Foo());
    expect(typeof s).toBe("object");
    expect(s.valueOf()).toBe("wrapped");
  });

  test("new String(obj) coerces the argument once", () => {
    let calls = 0;
    const obj = {
      toString() {
        calls += 1;
        return "wrapped once";
      },
    };

    const s = new String(obj);
    expect(s.valueOf()).toBe("wrapped once");
    expect(calls).toBe(1);
  });

  test("String(stringWrapper) unwraps via toString()", () => {
    const wrapped = new String("hi");
    expect(String(wrapped)).toBe("hi");
  });

  test("String(obj) returns the string when garbage collection runs inside toString()", () => {
    const makeToString = (padLen) => () => {
      Goccia.gc();
      if (padLen > 0) {
        "p".repeat(padLen);
      }
      return "s".repeat(2);
    };

    const results = [0, 1, 2, 3, 4, 5, 6, 7].map((pad) => {
      const fn = makeToString(pad);
      Goccia.gc();
      const obj = { toString: fn };
      return String(obj);
    });

    expect(results).toEqual(["ss", "ss", "ss", "ss", "ss", "ss", "ss", "ss"]);
  });

  test("String(obj) returns the string when garbage collection runs inside Symbol.toPrimitive", () => {
    const makeToPrimitive = (padLen) => (hint) => {
      Goccia.gc();
      if (padLen > 0) {
        "p".repeat(padLen);
      }
      return hint === "string" ? "s".repeat(2) : "d".repeat(2);
    };

    const results = [0, 1, 2, 3, 4, 5, 6, 7].map((pad) => {
      const fn = makeToPrimitive(pad);
      Goccia.gc();
      const obj = { [Symbol.toPrimitive]: fn };
      return String(obj);
    });

    expect(results).toEqual(["ss", "ss", "ss", "ss", "ss", "ss", "ss", "ss"]);
  });

  test("new String(obj) wraps the string when garbage collection runs inside toString()", () => {
    const fn = () => {
      Goccia.gc();
      return "s".repeat(2);
    };
    Goccia.gc();
    const obj = { toString: fn };
    const wrapped = new String(obj);
    expect(typeof wrapped).toBe("object");
    expect(wrapped.valueOf()).toBe("ss");
  });

  test("String(obj) throws TypeError when toString() returns a Symbol after garbage collection", () => {
    const fn = () => {
      Goccia.gc();
      return Symbol("x");
    };
    Goccia.gc();
    const obj = { toString: fn };
    expect(() => String(obj)).toThrow(TypeError);
    expect(() => String(obj)).toThrow("Symbol");
  });

  test("String(number) is the number in decimal", () => {
    const texts = [
      [0, "0"], [9, "9"], [10, "10"], [1023, "1023"], [1024, "1024"], [-0, "0"], [-1, "-1"], [-10, "-10"],
      [2147483647, "2147483647"], [-2147483648, "-2147483648"], [2147483648, "2147483648"], [1e21, "1e+21"], [1.5, "1.5"],
    ];
    for (const [value, text] of texts) {
      expect(String(value)).toBe(text);
    }
    expect([10, 20, 30][String(1)]).toBe(20);
  });
});
