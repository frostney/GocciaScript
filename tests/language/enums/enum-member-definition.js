/*---
description: Each enum member defines an own property of the enum, whatever its name and whatever Object.prototype holds
features: [enum-declaration]
---*/

test("a member named __proto__ is a member of the enum", () => {
  enum E { __proto__ = 1, B = 2 }

  expect([...E]).toEqual([["__proto__", 1], ["B", 2]]);
});

test("a member named __proto__ is an own property of the enum", () => {
  enum E { __proto__ = 1, B = 2 }

  expect(Object.getOwnPropertyNames(E)).toEqual(["__proto__", "B"]);
  expect(E.__proto__).toBe(1);
});

test("a member named __proto__ leaves the enum's prototype null", () => {
  enum E { __proto__ = 1 }

  expect(Object.getPrototypeOf(E)).toBe(null);
});

test("a string-literal member named __proto__ is a member of the enum", () => {
  enum E { "__proto__" = "x", B = 2 }

  expect([...E]).toEqual([["__proto__", "x"], ["B", 2]]);
  expect(E["__proto__"]).toBe("x");
});

test("a member named __proto__ is read only, like every member", () => {
  enum E { __proto__ = 1 }

  expect(Object.getOwnPropertyDescriptor(E, "__proto__")).toEqual({
    value: 1,
    writable: false,
    enumerable: true,
    configurable: false,
  });
});

test("a member named __proto__ with an object value is refused by the value check", () => {
  const o = { y: 1 };

  expect(() => {
    enum E { __proto__ = o, B = 2 }
  }).toThrow(new TypeError("Enum member '__proto__' must be a number, string, symbol, or bigint"));
});

test("a later initializer reads a member named __proto__ by its name", () => {
  enum E { __proto__ = 1, B = __proto__ }

  expect([...E]).toEqual([["__proto__", 1], ["B", 1]]);
});

test("a later initializer reads a member named __proto__ through the enum", () => {
  enum E { __proto__ = 1, B = E.__proto__ + 1 }

  expect(E.B).toBe(2);
});

test("a setter on Object.prototype neither runs nor swallows a member of its name", () => {
  const seen = [];
  Object.defineProperty(Object.prototype, "enumMemberSetter", {
    set(v) { seen.push(v); },
    configurable: true,
  });
  try {
    enum E { enumMemberSetter = 1, B = 2 }

    expect([...E]).toEqual([["enumMemberSetter", 1], ["B", 2]]);
    expect(seen).toEqual([]);
  } finally {
    delete Object.prototype.enumMemberSetter;
  }
});

test("a getter-only accessor on Object.prototype does not refuse a member of its name", () => {
  Object.defineProperty(Object.prototype, "enumMemberGetter", {
    get() { return 9; },
    configurable: true,
  });
  try {
    enum E { enumMemberGetter = 1, B = 2 }

    expect([...E]).toEqual([["enumMemberGetter", 1], ["B", 2]]);
    expect(E.enumMemberGetter).toBe(1);
  } finally {
    delete Object.prototype.enumMemberGetter;
  }
});

test("a non-writable data property on Object.prototype does not refuse a member of its name", () => {
  Object.defineProperty(Object.prototype, "enumMemberReadOnly", {
    value: 9,
    writable: false,
    configurable: true,
  });
  try {
    enum E { enumMemberReadOnly = 1, B = 2 }

    expect([...E]).toEqual([["enumMemberReadOnly", 1], ["B", 2]]);
    expect(E.enumMemberReadOnly).toBe(1);
  } finally {
    delete Object.prototype.enumMemberReadOnly;
  }
});

test("defining a member and reading the members ask nothing of a prototype an initializer set", () => {
  const asked = [];
  const proto = new Proxy({}, {
    get(target, key, receiver) { asked.push("get"); return Reflect.get(target, key, receiver); },
    set(target, key, value, receiver) { asked.push("set"); return Reflect.set(target, key, value, receiver); },
    has(target, key) { asked.push("has"); return Reflect.has(target, key); },
    defineProperty(target, key, descriptor) {
      asked.push("defineProperty");
      return Reflect.defineProperty(target, key, descriptor);
    },
    getOwnPropertyDescriptor(target, key) {
      asked.push("getOwnPropertyDescriptor");
      return Reflect.getOwnPropertyDescriptor(target, key);
    },
  });
  enum E { a = 1, B = (Object.setPrototypeOf(E, proto), 2), c = 3 }

  expect([...E]).toEqual([["a", 1], ["B", 2], ["c", 3]]);
  expect(Object.getOwnPropertyNames(E)).toEqual(["a", "B", "c"]);
  expect(asked).toEqual([]);
});

test("a declaration evaluated many times gives the same members in the same order each time", () => {
  const make = () => {
    enum E { b = 1, "10" = 2, "" = 3, __proto__ = 4 }
    return E;
  };
  const made = Array.from({ length: 5000 }, () => make());
  const last = made[made.length - 1];

  expect([...last]).toEqual([["b", 1], ["10", 2], ["", 3], ["__proto__", 4]]);
  expect(Object.getOwnPropertyNames(last)).toEqual(["10", "b", "", "__proto__"]);
  expect(Object.getPrototypeOf(last)).toBe(null);
});
