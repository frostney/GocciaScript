/*---
description: >
  Anonymous class expressions accept an implements clause with single,
  multiple, generic, qualified, contextual-keyword, and line-broken interface
  names, while keeping implements-prefixed class names intact.
features: [classes, types-as-comments]
---*/

interface I {
  x?: number;
}

interface J {
  x: number;
}

interface K {
  label(): string;
}

interface Boxed<T> {
  value: T;
}

class from {
  ok = true;
}

class as {
  ok = true;
}

declare namespace ns {
  interface Tagged {
    tag(): string;
  }
}

class Base {
  kind = "base";
}

describe("anonymous class expressions with implements clauses", () => {
  test("binding-inferred name on an anonymous class expression with implements", () => {
    const C = class implements I {};
    expect(C.name).toBe("C");
    expect(new C() instanceof C).toBe(true);
  });

  test("unattached anonymous class expression with implements has an empty name", () => {
    const readName = (cls: new () => I): string => cls.name;
    expect(readName(class implements I {})).toBe("");
    expect(readName(class {})).toBe("");
  });

  test("parenthesized anonymous class expression with multiple interfaces", () => {
    const C = (class implements I, J {
      x = 1;
    });
    expect(C.name).toBe("C");
    expect(new C().x).toBe(1);
  });

  test("anonymous class expression implementing three interfaces", () => {
    const C = class implements I, J, K {
      x = 2;
      label(): string {
        return "three";
      }
    };
    const instance = new C();
    expect(C.name).toBe("C");
    expect(instance.x).toBe(2);
    expect(instance.label()).toBe("three");
  });

  test("anonymous class expression implementing a generic interface", () => {
    const C = class implements Boxed<string> {
      value = "ok";
    };
    const instance = new C();
    expect(C.name).toBe("C");
    expect(instance.value).toBe("ok");
  });

  test("anonymous class expression implementing an interface with an object type argument", () => {
    const C = class implements Boxed<{ label: string }> {
      value = { label: "nested" };
    };
    const instance = new C();
    expect(C.name).toBe("C");
    expect(instance.value.label).toBe("nested");
  });

  test("anonymous class expression implementing a qualified interface name", () => {
    const C = class implements ns.Tagged {
      tag(): string {
        return "ns";
      }
    };
    const instance = new C();
    expect(C.name).toBe("C");
    expect(instance.tag()).toBe("ns");
  });

  test("anonymous class expression implementing contextual-keyword interface names", () => {
    const FromImpl = class implements from {
      ok = true;
    };
    const AsImpl = class implements as {
      ok = true;
    };
    expect(FromImpl.name).toBe("FromImpl");
    expect(new FromImpl().ok).toBe(true);
    expect(AsImpl.name).toBe("AsImpl");
    expect(new AsImpl().ok).toBe(true);
  });

  test("anonymous class expression with implements after a line break", () => {
    const C = class
      implements I {
      x = 3;
    };
    expect(C.name).toBe("C");
    expect(new C().x).toBe(3);
  });

  test("anonymous class expression with a line break after implements", () => {
    const C = class implements
      I {
      x = 4;
    };
    expect(C.name).toBe("C");
    expect(new C().x).toBe(4);
  });

  test("class expression named implementsX keeps its own name", () => {
    const C = class implementsX {
      static ownName(): string {
        return implementsX.name;
      }
    };
    expect(C.name).toBe("implementsX");
    expect(C.ownName()).toBe("implementsX");
  });

  test("class expression with an implements-prefixed name and an implements clause", () => {
    const C = class implementsI implements I {
      x = 5;
      static ownName(): string {
        return implementsI.name;
      }
    };
    expect(C.name).toBe("implementsI");
    expect(C.ownName()).toBe("implementsI");
    expect(new C().x).toBe(5);
  });

  test("named class expression with implements keeps its own name", () => {
    const C = class Named implements I {
      x = 6;
    };
    expect(C.name).toBe("Named");
    expect(new C().x).toBe(6);
  });

  test("anonymous derived class expression with extends and implements", () => {
    const C = class extends Base implements I {
      x = 7;
    };
    const instance = new C();
    expect(C.name).toBe("C");
    expect(instance instanceof Base).toBe(true);
    expect(instance.kind).toBe("base");
    expect(instance.x).toBe(7);
  });

  test("class declaration with implements keeps its own name", () => {
    class NamedDecl implements I {
      x = 8;
    }
    expect(NamedDecl.name).toBe("NamedDecl");
    expect(new NamedDecl().x).toBe(8);
  });
});
