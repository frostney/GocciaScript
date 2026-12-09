/*---
description: An enum member can be named with any IdentifierName, a reserved word included, or a string literal
features: [enum-declaration]
---*/

test("a reserved word names a member", () => {
  enum E {
    class = 3
  }

  expect(E.class).toBe(3);
});

test("a member named with a reserved word is read with a string key too", () => {
  enum E {
    default = 4
  }

  expect(E["default"]).toBe(4);
});

test("every reserved word that is a keyword names a member", () => {
  enum E {
    break = 1, case = 2, catch = 3, class = 4, const = 5, continue = 6, default = 7, delete = 8, do = 9,
    else = 10, enum = 11, export = 12, extends = 13, false = 14, finally = 15, for = 16, function = 17,
    if = 18, import = 19, in = 20, instanceof = 21, new = 22, null = 23, return = 24, super = 25,
    switch = 26, this = 27, throw = 28, true = 29, try = 30, typeof = 31, var = 32, void = 33,
    while = 34, with = 35
  }

  expect([
    E.break, E.case, E.catch, E.class, E.const, E.continue, E.default, E.delete, E.do, E.else, E.enum,
    E.export, E.extends, E.false, E.finally, E.for, E.function, E.if, E.import, E.in, E.instanceof, E.new,
    E.null, E.return, E.super, E.switch, E.this, E.throw, E.true, E.try, E.typeof, E.var, E.void, E.while,
    E.with,
  ]).toEqual(Array.from({ length: 35 }, (_, i) => i + 1));
});

test("every strict mode reserved word names a member", () => {
  enum E {
    implements = 1, interface = 2, let = 3, package = 4, private = 5, protected = 6, public = 7, static = 8
  }

  expect([E.implements, E.interface, E.let, E.package, E.private, E.protected, E.public, E.static])
    .toEqual([1, 2, 3, 4, 5, 6, 7, 8]);
});

test("yield, await and debugger name members", () => {
  enum E {
    yield = 1,
    await = 2,
    debugger = 3
  }

  expect([E.yield, E.await, E.debugger]).toEqual([1, 2, 3]);
});

test("as and from name members", () => {
  enum E {
    as = 1,
    from = 2
  }

  expect([E.as, E.from]).toEqual([1, 2]);
});

test("async, of, get and set still name members", () => {
  enum E {
    async = 1,
    of = 2,
    get = 3,
    set = 4
  }

  expect([E.async, E.of, E.get, E.set]).toEqual([1, 2, 3, 4]);
});

test("a string literal that spells a reserved word names the member of that name", () => {
  enum E {
    "class" = 2
  }

  expect(E.class).toBe(2);
});

test("a string literal that spells yield names the member of that name", () => {
  enum E {
    "yield" = 2
  }

  expect(E.yield).toBe(2);
});

test("every reserved word written as a string literal names a member", () => {
  enum E {
    "break" = 1, "case" = 2, "catch" = 3, "class" = 4, "const" = 5, "continue" = 6, "default" = 7,
    "delete" = 8, "do" = 9, "else" = 10, "enum" = 11, "export" = 12, "extends" = 13, "false" = 14,
    "finally" = 15, "for" = 16, "function" = 17, "if" = 18, "import" = 19, "in" = 20, "instanceof" = 21,
    "new" = 22, "null" = 23, "return" = 24, "super" = 25, "switch" = 26, "this" = 27, "throw" = 28,
    "true" = 29, "try" = 30, "typeof" = 31, "var" = 32, "void" = 33, "while" = 34, "with" = 35,
    "implements" = 36, "interface" = 37, "let" = 38, "package" = 39, "private" = 40, "protected" = 41,
    "public" = 42, "static" = 43, "yield" = 44, "await" = 45, "debugger" = 46
  }

  expect([
    E.break, E.case, E.catch, E.class, E.const, E.continue, E.default, E.delete, E.do, E.else, E.enum,
    E.export, E.extends, E.false, E.finally, E.for, E.function, E.if, E.import, E.in, E.instanceof, E.new,
    E.null, E.return, E.super, E.switch, E.this, E.throw, E.true, E.try, E.typeof, E.var, E.void, E.while,
    E.with, E.implements, E.interface, E.let, E.package, E.private, E.protected, E.public, E.static,
    E.yield, E.await, E.debugger,
  ]).toEqual(Array.from({ length: 46 }, (_, i) => i + 1));
});

test("a reserved word written with a Unicode escape names the member it spells", () => {
  enum E {
    cl\u0061ss = 5
  }

  expect(E.class).toBe(5);
});

test("a string literal with a Unicode escape names the member it spells", () => {
  enum E {
    "cl\u0061ss" = 5
  }

  expect(E.class).toBe(5);
});

test("a reserved-word member can come first", () => {
  enum E { new = 1, A = 2 }

  expect(E.new).toBe(1);
});

test("a reserved-word member can come between other members", () => {
  enum E { A = 1, in = 2, B = 3 }

  expect(E.in).toBe(2);
});

test("a reserved-word member can come last, before a trailing comma", () => {
  enum E {
    A = 1,
    typeof = 2,
  }

  expect(E.typeof).toBe(2);
});

test("a later member reaches a reserved-word member through the enum", () => {
  enum E {
    class = 1,
    B = E.class + 1
  }

  expect(E.B).toBe(2);
});

test("a member named yield in a generator method", () => {
  const o = {
    *g() {
      enum E {
        yield = 1
      }
      return E.yield;
    }
  };

  expect(o.g().next().value).toBe(1);
});

test("a member named await in an async arrow function", async () => {
  const f = async () => {
    enum E {
      await = 1
    }
    return E.await;
  };

  expect(await f()).toBe(1);
});

test("a string-literal member that spells an identifier is still a binding of later initializers", () => {
  enum E {
    "x" = 1,
    B = x + 1
  }

  expect(E.B).toBe(2);
});

test("a member named of is still a binding of later initializers", () => {
  enum E {
    of = 1,
    B = of + 1
  }

  expect(E.B).toBe(2);
});

test("reserved-word members between other members leave each later initializer its values", () => {
  enum E {
    A = 1,
    class = 2,
    B = A + 1,
    default = 3,
    C = A + B,
    D = (() => A + C)()
  }

  expect([E.A, E.class, E.B, E.default, E.C, E.D]).toEqual([1, 2, 2, 3, 3, 4]);
});

test("a member named with a reserved word cannot be written or removed", () => {
  enum E {
    class = 1
  }

  expect(() => {
    E.class = 2;
  }).toThrow(TypeError);
  expect(() => {
    delete E.class;
  }).toThrow(TypeError);
  expect(E.class).toBe(1);
});

test("an enum in a function takes a reserved word as a member name", () => {
  const f = () => {
    enum E {
      new = 1,
      B = E.new + 1
    }
    return E.B;
  };

  expect(f()).toBe(2);
});

test("await and arguments name members in a class static block", () => {
  class K {
    static values = [];
    static {
      enum S {
        await = 1,
        arguments = 2
      }
      K.values = [S.await, S.arguments];
    }
  }

  expect(K.values).toEqual([1, 2]);
});

test("arguments names a member in a class field initializer", () => {
  class K {
    value = (() => {
      enum S {
        arguments = 3
      }
      return S.arguments;
    })();
  }

  expect(new K().value).toBe(3);
});

test("an arrow function in a later initializer reads a member named await in a static block", () => {
  const await = 5;
  class K {
    static values = [];
    static {
      enum S {
        await = 1,
        B = (() => await)(),
        C = (() => await + S.await)()
      }
      K.values = [S.B, S.C];
    }
  }

  expect(K.values).toEqual([1, 2]);
});

test("an arrow function in a later initializer reads a member named await in an async function", async () => {
  const f = async () => {
    enum E {
      await = 1,
      B = (() => await)(),
      C = await Promise.resolve(3)
    }
    return [E.await, E.B, E.C];
  };

  expect(await f()).toEqual([1, 1, 3]);
});
