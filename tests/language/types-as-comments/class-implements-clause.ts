/*---
description: >
  Class declarations and expressions accept valid TypeScript implements clauses
  — single, multiple, qualified, generic, contextual-keyword, and line-broken
  type references — and erase them without affecting runtime behavior.
features: [classes, types-as-comments]
---*/

interface I {
  x: number;
}

interface J {
  y: number;
}

interface Boxed<T> {
  value: T;
}

interface Pair<A, B> {
  first: A;
  second: B;
}

interface type {
  kind: string;
}

interface async {
  flag: boolean;
}

interface of {
  count: number;
}

interface get {
  label: string;
}

interface set {
  id: number;
}

interface declare {
  ok: boolean;
}

interface accessor {
  tag: string;
}

class as {
  code = 3;
}

class from {
  origin = "o";
}

interface eval {
  score: number;
}

interface arguments {
  size: number;
}

interface await {
  ready: boolean;
}

declare namespace ns {
  interface Tagged<T> {
    tag: T;
  }

  namespace deep {
    interface Nested<T> {
      item: T;
    }
  }

  interface DefaultShape {
    ok: boolean;
  }
  export { DefaultShape as default };
  export { DefaultShape as static };
  export { DefaultShape as void };
}

class Base {
  b = 1;
}

describe("class implements clauses", () => {
  test("class declaration with extends and multiple implemented interfaces", () => {
    class Derived extends Base implements I, J {
      x = 2;
      y = 3;
    }
    const instance = new Derived();
    expect(instance.b).toBe(1);
    expect(instance.x).toBe(2);
    expect(instance.y).toBe(3);
  });

  test("named class expression with extends and implements", () => {
    const C = class Named extends Base implements I, J {
      x = 4;
      y = 5;
    };
    const instance = new C();
    expect(C.name).toBe("Named");
    expect(instance.b).toBe(1);
    expect(instance.x).toBe(4);
    expect(instance.y).toBe(5);
  });

  test("anonymous class expression with generic and qualified interfaces", () => {
    const C = class implements Boxed<{ a: number }>, ns.Tagged<string> {
      value = { a: 7 };
      tag = "ok";
    };
    const instance = new C();
    expect(C.name).toBe("C");
    expect(instance.value.a).toBe(7);
    expect(instance.tag).toBe("ok");
  });

  test("deeply qualified interface name with type arguments", () => {
    class C implements ns.deep.Nested<number> {
      item = 9;
    }
    expect(new C().item).toBe(9);
  });

  test("qualified interface names with keyword member segments", () => {
    class C implements ns.default, ns.static, ns.void {
      ok = true;
    }
    expect(new C().ok).toBe(true);
  });

  test("object type argument with semicolons, optional fields, and method signatures", () => {
    class C implements Boxed<{ a: number; b?: string; read(k: string): number }> {
      value = {
        a: 1,
        read: (k: string): number => k.length,
      };
    }
    const instance = new C();
    expect(instance.value.a).toBe(1);
    expect(instance.value.read("abc")).toBe(3);
  });

  test("function and generic function type arguments", () => {
    class C implements Pair<(x: number) => string, Record<string, <T,>(x: T) => T>> {
      first = (x: number): string => String(x);
      second = {
        id: <T,>(x: T): T => x,
      };
    }
    const instance = new C();
    expect(instance.first(42)).toBe("42");
    expect(instance.second.id(5)).toBe(5);
  });

  test("tuple, union, intersection, and conditional type arguments", () => {
    class C<T>
      implements
        Pair<[string, number], string | number>,
        Boxed<T extends string ? { s: T } & { ok: boolean } : number>
    {
      first: [string, number] = ["a", 1];
      second: string | number = 2;
      value = 3 as T extends string ? { s: T } & { ok: boolean } : number;
    }
    const instance = new C<number>();
    expect(instance.first).toEqual(["a", 1]);
    expect(instance.second).toBe(2);
    expect(instance.value).toBe(3);
  });

  test("nested generic type arguments closed by >> and >>>", () => {
    class Two implements Boxed<Array<string>> {
      value = ["a", "b"];
    }
    class Three implements Boxed<Map<string, Array<number>>> {
      value = new Map([["k", [1, 2]]]);
    }
    expect(new Two().value).toEqual(["a", "b"]);
    expect(new Three().value.get("k")).toEqual([1, 2]);
  });

  test("string literal type argument holding braces and commas", () => {
    class C implements Boxed<"{,}">, I {
      value: "{,}" = "{,}";
      x = 11;
    }
    const instance = new C();
    expect(instance.value).toBe("{,}");
    expect(instance.x).toBe(11);
  });

  test("template literal type argument holding a substitution and closing brace", () => {
    class C implements Boxed<`id-${number}-}`> {
      value: `id-${number}-}` = "id-4-}";
    }
    expect(new C().value).toBe("id-4-}");
  });

  test("contextual keyword interface names", () => {
    class C
      implements type, async, of, get, set, declare, accessor, as, from, eval, arguments
    {
      kind = "k";
      flag = true;
      count = 1;
      label = "l";
      id = 2;
      ok = true;
      tag = "t";
      code = 3;
      origin = "o";
      score = 4;
      size = 5;
    }
    const instance = new C();
    expect(instance.kind).toBe("k");
    expect(instance.origin).toBe("o");
    expect(instance.size).toBe(5);
  });

  test("line breaks around implements, dots, type arguments, commas, and opening brace", () => {
    class C
      implements
        ns
          .
          Tagged
            <
              string
            >
        ,
        I
    {
      tag = "multi";
      x = 12;
    }
    const instance = new C();
    expect(instance.tag).toBe("multi");
    expect(instance.x).toBe(12);
  });

  test("abstract class declaration with implements clause", () => {
    abstract class Shape implements I {
      x = 15;
    }
    class Concrete extends Shape {}
    expect(new Concrete().x).toBe(15);
  });

  test("division in a parameter default inside type arguments", () => {
    const a = 6;
    const b = 3;
    class C implements Boxed<(x = a / b) => number> {
      value = (x: number = a / b): number => x;
    }
    expect(new C().value()).toBe(2);
  });

  test("chained division in a parameter default inside type arguments", () => {
    const a = 8;
    const b = 2;
    class C implements Boxed<(x = a / b / 2) => number> {
      value = (x: number = a / b / 2): number => x;
    }
    expect(new C().value()).toBe(2);
  });

  test("division in a computed property key inside type arguments", () => {
    const K = { a: 4 };
    class C implements Boxed<{ [K.a / 2]: number }> {
      value = { 2: 9 };
    }
    expect(new C().value[2]).toBe(9);
  });

  test("semicolons inside a function body in a parameter default within type arguments", () => {
    class C implements Boxed<(x = () => { for (;;) { break; } }) => number> {
      value = (): number => 7;
    }
    expect(new C().value()).toBe(7);
  });

  test("semicolons inside a function body in a computed key within type arguments", () => {
    class C implements Boxed<{ [(() => { for (;;) { break; } return 2; })()]: number }> {
      value = { 2: 8 };
    }
    expect(new C().value[2]).toBe(8);
  });

  test("line and block comments inside the implements clause", () => {
    class C
      implements /* before first */ I // between interfaces
      , /* before second */ J /* before body */
    {
      x = 1;
      y = 2;
    }
    const instance = new C();
    expect(instance.x).toBe(1);
    expect(instance.y).toBe(2);
  });

  test("await as an implemented interface name in script code", () => {
    class C implements await {
      ready = true;
    }
    expect(new C().ready).toBe(true);
  });

  test("await as an implemented interface name in a plain arrow parameter default inside a static block", () => {
    let result = false;
    class A {
      static {
        const f = (
          a = class C implements await {
            ready = true;
          }
        ) => new a().ready;
        result = f();
      }
    }
    expect(A.name).toBe("A");
    expect(result).toBe(true);
  });

  test("await as an implemented interface name in a plain arrow parameter default inside an async arrow", async () => {
    const g = async () => {
      const f = (
        a = class C implements await {
          ready = true;
        }
      ) => new a().ready;
      return f();
    };
    expect(await g()).toBe(true);
  });

  test("await as an implemented interface name in a nested plain arrow parameter default inside an async arrow", async () => {
    const g = async () => {
      const f = (
        a = (
          b = class C implements await {
            ready = true;
          }
        ) => new b().ready
      ) => a();
      return f();
    };
    expect(await g()).toBe(true);
  });

  test("await as an implemented interface name in a generic plain arrow parameter default inside an async arrow", async () => {
    const g = async () => {
      const f = <T,>(
        a = class C implements await {
          ready = true;
        }
      ) => new a().ready;
      return f<number>();
    };
    expect(await g()).toBe(true);
  });

  test("await as an implemented interface name in a setter's parameter default in async code and a static block", async () => {
    const ready = [];
    const target = {
      set x(a = class implements await { ready = true; }) { ready.push(new a().ready); }
    };
    target.x = undefined;
    class Outer {
      static {
        class Inner {
          static set x(a = class implements await { ready = true; }) { ready.push(new a().ready); }
        }
        Inner.x = undefined;
      }
    }
    expect(ready).toEqual([true, true]);
  });
});
