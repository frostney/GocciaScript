/*---
description: A later initializer names an earlier member only when the member's name is an identifier name; any other name binds nothing and shadows nothing
features: [enum-declaration]
---*/

test("a member named \"%this\" leaves this in a later initializer the receiver", () => {
  const o = {
    m() {
      enum E { "%this" = 1, B = (() => typeof this)() }
      return E.B;
    },
  };

  expect(o.m()).toBe("object");
});

test("a later initializer that makes this a member value fails as it does after any member", () => {
  const o = {
    m() {
      enum E { "%this" = 1, B = (() => this)() }
      return E.B;
    },
  };

  expect(() => o.m()).toThrow(new TypeError("Enum member 'B' must be a number, string, symbol, or bigint"));
});

test("a member named \"%home\" leaves super in a later initializer the method's", () => {
  class P {
    v() { return 10; }
  }
  class C extends P {
    m() {
      enum E { "%home" = 1, B = (() => super.v())() }
      return E.B;
    }
  }

  expect(new C().m()).toBe(10);
});

test("a member named \"%newtarget\" leaves new.target in a later initializer the constructor", () => {
  class C {
    constructor() {
      enum E { "%newtarget" = 1, B = (() => typeof new.target)() }
      this.b = E.B;
    }
  }

  expect(new C().b).toBe("function");
});

test("a member named \"%this\" is still a member of the enum", () => {
  enum E { "%this" = 1, B = 2 }

  expect(E["%this"]).toBe(1);
});

test("a member named \"%this\" is iterated where it was declared", () => {
  enum E { A = 0, "%this" = 1, B = 2 }

  expect([...E]).toEqual([["A", 0], ["%this", 1], ["B", 2]]);
});

test("an empty member name is a member of the enum", () => {
  enum E { "" = 1, B = 2 }

  expect([...E]).toEqual([["", 1], ["B", 2]]);
});

test("a member name with a space is a member of the enum", () => {
  enum E { "a b" = 1, B = 2 }

  expect([...E]).toEqual([["a b", 1], ["B", 2]]);
});

test("a member name that starts with a digit is a member of the enum", () => {
  enum E { "1a" = 1, B = 2 }

  expect([...E]).toEqual([["1a", 1], ["B", 2]]);
});

test("a member whose name holds a backslash binds nothing a later initializer names", () => {
  const x = "outer";
  enum E { "\\u0078" = 1, B = x }

  expect([...E]).toEqual([["\\u0078", 1], ["B", "outer"]]);
});

test("a string-literal member that spells an identifier is a binding of later initializers", () => {
  enum E { "x" = 1, B = x + 1 }

  expect(E.B).toBe(2);
});

test("a string-literal member that spells an identifier with a Unicode escape is a binding of later initializers", () => {
  enum E { "\u0078" = 1, B = x + 1 }

  expect(E.B).toBe(2);
});

test("a string-literal member that spells an emoji identifier is a binding of later initializers", () => {
  enum E { "😀" = 1, B = 😀 + 1 }

  expect(E.B).toBe(2);
});

test("a member named like the enum shadows the enum's name in later initializers", () => {
  enum E { E = 1, B = E + 1 }

  expect([...E]).toEqual([["E", 1], ["B", 2]]);
});

test("members of other names leave each later initializer its values", () => {
  enum E { a = 1, "%this" = 2, "1" = 3, __proto__ = 4, "a b" = 5, b = a + __proto__ }

  expect([...E]).toEqual([["a", 1], ["%this", 2], ["1", 3], ["__proto__", 4], ["a b", 5], ["b", 5]]);
});

test("an enum in a function keeps its identifier-named members bound after a member of another name", () => {
  const make = () => {
    enum E { "%this" = 1, A = 2, B = A + 1 }
    return [...E];
  };

  expect(make()).toEqual([["%this", 1], ["A", 2], ["B", 3]]);
});

test("an enum in a block keeps its identifier-named members bound after a member of another name", () => {
  let entries;
  {
    enum E { "%home" = 1, A = 2, B = A + 1 }
    entries = [...E];
  }

  expect(entries).toEqual([["%home", 1], ["A", 2], ["B", 3]]);
});
