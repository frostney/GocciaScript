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
  }).toThrow(new TypeError("Enum member '__proto__' must be a number, string, or symbol"));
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

test("a member that a later initializer deleted takes no value from Object.prototype", () => {
  Object.prototype.enumMemberInherited = 5;
  try {
    expect(() => {
      enum E { enumMemberInherited = 1, B = (delete E.enumMemberInherited, 2) }
    }).toThrow(new TypeError("Enum member 'enumMemberInherited' was deleted before the enum was made"));
  } finally {
    delete Object.prototype.enumMemberInherited;
  }
});

test("a member that a later initializer deleted is not read through a prototype the initializer set", () => {
  const asked = [];

  expect(() => {
    enum E {
      a = 1,
      B = (Object.setPrototypeOf(E, new Proxy({}, { get(t, k) { asked.push(k); return 7; } })), delete E.a, 2),
    }
  }).toThrow(new TypeError("Enum member 'a' was deleted before the enum was made"));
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

test("a property that an initializer adds through the enum's name is not a member", () => {
  enum E { A = (E.extra = 5, 1), B = 2 }

  expect([...E]).toEqual([["A", 1], ["B", 2]]);
  expect(Object.getOwnPropertyNames(E)).toEqual(["A", "B"]);
  expect(E.extra).toBe(undefined);
});
