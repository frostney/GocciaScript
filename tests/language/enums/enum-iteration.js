/*---
description: Enum objects support Symbol.iterator yielding [key, value] entries
features: [enum-declaration, symbol-iterator]
---*/

test("enum is iterable via Symbol.iterator", () => {
  enum Direction {
    Up = 0,
    Down = 1,
    Left = 2,
    Right = 3
  }

  expect(typeof Direction[Symbol.iterator]).toBe("function");
});

test("spread operator on enum yields entries", () => {
  enum Status {
    Active = 1,
    Inactive = 0
  }

  const entries = [...Status];
  expect(entries.length).toBe(2);
});

test("entries are [key, value] pairs", () => {
  enum Color {
    Red = "red",
    Blue = "blue"
  }

  const entries = [...Color];
  expect(entries[0][0]).toBe("Red");
  expect(entries[0][1]).toBe("red");
  expect(entries[1][0]).toBe("Blue");
  expect(entries[1][1]).toBe("blue");
});

test("entries preserve declaration order", () => {
  enum Order {
    C = 3,
    A = 1,
    B = 2
  }

  const entries = [...Order];
  expect(entries[0][0]).toBe("C");
  expect(entries[1][0]).toBe("A");
  expect(entries[2][0]).toBe("B");
});

test("Array.from works on enum", () => {
  enum Nums {
    X = 10,
    Y = 20
  }

  const arr = Array.from(Nums);
  expect(arr.length).toBe(2);
  expect(arr[0][0]).toBe("X");
  expect(arr[0][1]).toBe(10);
});

test("destructuring entries in for-of", () => {
  enum Size {
    Small = "S",
    Medium = "M",
    Large = "L"
  }

  const keys = [];
  const values = [];
  const entries = [...Size];
  entries.forEach(([key, value]) => {
    keys.push(key);
    values.push(value);
  });

  expect(keys.length).toBe(3);
  expect(keys[0]).toBe("Small");
  expect(values[0]).toBe("S");
});

test("entries name a member named with a reserved word by that word", () => {
  enum Keywords {
    A = 1,
    class = 2,
    default = 3
  }

  expect([...Keywords]).toEqual([["A", 1], ["class", 2], ["default", 3]]);
});

test("entries name a string-literal member that spells a reserved word by that word", () => {
  enum Keywords {
    "new" = 1,
    "yield" = 2
  }

  expect([...Keywords]).toEqual([["new", 1], ["yield", 2]]);
});

test("entries keep declaration order when members have whole-number string names", () => {
  enum E { b = 1, "10" = 2, "2" = 3, a = 4 }

  expect([...E]).toEqual([["b", 1], ["10", 2], ["2", 3], ["a", 4]]);
});

test("entries keep a member named \"0\" where it was declared", () => {
  enum E { b = 1, "0" = 2 }

  expect([...E]).toEqual([["b", 1], ["0", 2]]);
});

test("entries keep a member named with the largest array index where it was declared", () => {
  enum E { b = 1, "4294967294" = 2 }

  expect([...E]).toEqual([["b", 1], ["4294967294", 2]]);
});

test("entries keep a member named one past the largest array index where it was declared", () => {
  enum E { b = 1, "4294967295" = 2, "1" = 3 }

  expect([...E]).toEqual([["b", 1], ["4294967295", 2], ["1", 3]]);
});

test("entries keep members with number-like names that are no array index where they were declared", () => {
  enum E { b = 1, "-1" = 2, "01" = 3, "1.5" = 4, "1" = 5 }

  expect([...E]).toEqual([["b", 1], ["-1", 2], ["01", 3], ["1.5", 4], ["1", 5]]);
});

test("Object.keys lists whole-number names first, as for any object", () => {
  enum E { b = 1, "10" = 2, "2" = 3, a = 4 }

  expect(Object.keys(E)).toEqual(["2", "10", "b", "a"]);
});

test("Reflect.ownKeys lists whole-number names first, then the other names, then the symbols", () => {
  enum E { b = 1, "2" = 2 }

  expect(Reflect.ownKeys(E)).toEqual(["2", "b", Symbol.iterator, Symbol.toStringTag]);
});

test("a member with a whole-number name is read by that number", () => {
  enum E { b = 1, "2" = 3 }

  expect(E[2]).toBe(3);
});

test("entries name a repeated member once, where it first appears, with its last value", () => {
  enum E { A = 1, B = 2, A = 3 }

  expect([...E]).toEqual([["A", 3], ["B", 2]]);
});
