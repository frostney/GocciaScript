/*---
description: >
  Class expressions accept contextual identifier names such as from and as
  while keeping anonymous class expressions working in all expression positions.
features: [classes, decorators]
---*/

describe("class expression contextual names", () => {
  test("class expression named from sets its name property", () => {
    const C = class from {};
    expect(C.name).toBe("from");
  });

  test("class expression named as sets its name property", () => {
    const C = class as {};
    expect(C.name).toBe("as");
  });

  test("class expression named from binds its inner self-reference without leaking", () => {
    const from = "outer";
    const C = class from {
      static self() {
        return from;
      }
    };
    expect(C.self()).toBe(C);
    expect(from).toBe("outer");
  });

  test("class expression named as binds its inner self-reference without leaking", () => {
    const as = "outer";
    const C = class as {
      static self() {
        return as;
      }
    };
    expect(C.self()).toBe(C);
    expect(as).toBe("outer");
  });

  test("class expression named from with extends clause", () => {
    const C = class from extends Object {
      label() {
        return from.name;
      }
    };
    const instance = new C();
    expect(C.name).toBe("from");
    expect(instance instanceof Object).toBe(true);
    expect(instance.label()).toBe("from");
  });

  test("class expression named as with extends clause", () => {
    const C = class as extends Object {
      label() {
        return as.name;
      }
    };
    const instance = new C();
    expect(C.name).toBe("as");
    expect(instance instanceof Object).toBe(true);
    expect(instance.label()).toBe("as");
  });

  test("class expression named from before a line break", () => {
    const C = class from
    {};
    expect(C.name).toBe("from");
  });

  test("class expression named as before a line break and extends clause", () => {
    const C = class as
    extends Object
    {};
    expect(C.name).toBe("as");
    expect(new C() instanceof Object).toBe(true);
  });

  test("class expression named from as a call argument", () => {
    const readName = (cls) => cls.name;
    expect(readName(class from {})).toBe("from");
  });

  test("class expression named as as a default parameter value", () => {
    const pick = (C = class as {}) => C.name;
    expect(pick()).toBe("as");
  });

  test("class expression named from as an operand of new", () => {
    const instance = new (class from {
      tag() {
        return from.name;
      }
    })();
    expect(instance.tag()).toBe("from");
  });

  test("unparenthesized class expression named as as an operand of new", () => {
    const instance = new class as {
      tag() {
        return as.name;
      }
    }();
    expect(instance.tag()).toBe("as");
  });

  test("decorated class expression named from sets its name and binds it inside the class", () => {
    const seen = [];
    const record = (value, context) => {
      seen.push(context.name);
    };
    const C = @record class from {
      static self() {
        return from;
      }
    };
    expect(C.name).toBe("from");
    expect(C.self()).toBe(C);
    expect(seen).toEqual(["from"]);
  });

  test("class declarations named from and as continue to work", () => {
    class from {}
    class as {}
    expect(from.name).toBe("from");
    expect(as.name).toBe("as");
  });

  test("anonymous class expression before opening brace keeps inferred name", () => {
    const C = class {};
    expect(C.name).toBe("C");
  });

  test("anonymous class expression before extends keeps heritage and inferred name", () => {
    class Base {
      kind() {
        return "base";
      }
    }
    const C = class extends Base {};
    const instance = new C();
    expect(C.name).toBe("C");
    expect(instance instanceof Base).toBe(true);
    expect(instance.kind()).toBe("base");
  });

  test("anonymous class expression as a call argument has empty name", () => {
    const readName = (cls) => cls.name;
    expect(readName(class {})).toBe("");
  });

  test("anonymous class expression as a default parameter value infers parameter name", () => {
    const pick = (Fallback = class {}) => Fallback.name;
    expect(pick()).toBe("Fallback");
  });

  test("anonymous class expression as an operand of new constructs an instance", () => {
    const instance = new class {
      value() {
        return 7;
      }
    }();
    expect(instance.value()).toBe(7);
  });

  test("other contextual words remain valid class expression names", () => {
    const OfClass = class of {};
    const AsyncClass = class async {};
    const TargetClass = class target {};
    expect(OfClass.name).toBe("of");
    expect(AsyncClass.name).toBe("async");
    expect(TargetClass.name).toBe("target");
  });
});
