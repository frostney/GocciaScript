/*---
description: A generic class's or method's head ends at its body or its parameters, and what follows runs
features: [types-as-comments]
---*/

// A generic class's or method's head reads the token after its type
// parameters, or after the type arguments of its `extends` and `implements`
// clauses, as no expression's start: a `/` there is refused where the head
// stands (scripts/test-cli-parser.ts). What follows the head is read as before.
describe("the token after the type parameters of a class or a method", () => {
  test("a regular expression on the line after a generic class's body runs", () => {
    let matched = false;
    class Box<T> {}
    /x/.test("x") && (matched = true);
    expect(matched).toBe(true);
  });

  test("a generic class expression's body can be divided", () => {
    const quotient = class Box<T> {} / 2;
    expect(Number.isNaN(quotient)).toBe(true);
  });

  test("a generic method's parameter list follows its type parameters", () => {
    class Box {
      echo<T>(value: T): T {
        return value;
      }
    }
    expect(new Box().echo(5)).toBe(5);
  });

  test("a method named get, set or async can have type parameters", () => {
    class Box {
      get<T>(value: T): T {
        return value;
      }
      set<T>(value: T): T {
        return value;
      }
      async<T>(value: T): T {
        return value;
      }
      static async<T>(value: T): T {
        return value;
      }
    }
    const box = new Box();
    expect([box.get(1), box.set(2), box.async(3), Box.async(4)]).toEqual([1, 2, 3, 4]);
  });

  test("a class whose extends and implements clauses have type arguments runs", () => {
    interface Named<T> { name: T }
    class Base<T> {
      value = 6;
    }
    class Box<T> extends Base<T> implements Named<string> {
      name = "box";
    }
    expect(new Box<number>().value).toBe(6);
  });

  test("regular expressions in field initializers, computed keys, default parameters and decorators stay regular expressions", () => {
    let decorated = false;
    const tag = (pattern: RegExp) => (value: unknown) => {
      decorated = pattern.test("x");
      return value;
    };
    @tag(/x/)
    class Box {
      field = /x/;
      accessor stored = /y/;
      static shared = /z/;
      [/x/.source](value: RegExp = /w/) {
        return this.field.test("x") && this.stored.test("y") && Box.shared.test("z") && value.test("w");
      }
    }
    const box = new Box();
    expect(decorated).toBe(true);
    expect(box.x()).toBe(true);
  });

  test("valid nested type parameter and heritage lists ending in >> or >>> still run", async () => {
    interface Wrap<T> { value: T }
    interface Nested<T extends Wrap<string>> { item: T }
    interface DeepNested<T extends Wrap<Wrap<number>>> { item: T }
    interface DefaultNested<T = Wrap<string>> { item: T }
    interface Extended extends Wrap<Wrap<number>> {}
    type AliasTwo<T extends Wrap<string>> = T;
    type AliasThree<T extends Wrap<Wrap<number>>> = T;
    type AliasDefault<T = Wrap<string>> = T;

    class Base<T> {
      tag = "base";
    }
    class Two<T extends Wrap<string>> extends Base<Wrap<T>> implements Wrap<Wrap<string>> {
      value = { value: "ok" };
    }
    class Three<T extends Wrap<Wrap<number>>> extends Base<Wrap<Wrap<T>>> {}
    class WithDefault<T = Wrap<string>, U = Wrap<Wrap<number>>> {
      id<V extends Wrap<T>>(v: V): V {
        return v;
      }
      deep<V extends Wrap<Wrap<U>>>(v: V): V {
        return v;
      }
      def<V = Wrap<T>>(v: V): V {
        return v;
      }
      async fetch<V extends Wrap<T>>(v: V): Promise<V> {
        return v;
      }
      *iter<V extends Wrap<T>>(v: V) {
        yield v;
      }
      async *asyncIter<V extends Wrap<Wrap<T>>>(v: V) {
        yield v;
      }
      static build<V extends Wrap<string>>(v: V): V {
        return v;
      }
      #hidden<V extends Wrap<string>>(v: V): V {
        return v;
      }
      callHidden(v: Wrap<string>) {
        return this.#hidden(v);
      }
    }

    const inst = new WithDefault();
    const w = { value: "a" };
    const ww = { value: { value: 1 } };
    expect(new Two().tag).toBe("base");
    expect(new Three().tag).toBe("base");
    expect(inst.id(w)).toBe(w);
    expect(inst.deep(ww)).toBe(ww);
    expect(inst.def(w)).toBe(w);
    expect(await inst.fetch(w)).toBe(w);
    expect(inst.iter(w).next().value).toBe(w);
    expect((await inst.asyncIter(ww).next()).value).toBe(ww);
    expect(WithDefault.build(w)).toBe(w);
    expect(inst.callHidden(w)).toBe(w);
  });
});
