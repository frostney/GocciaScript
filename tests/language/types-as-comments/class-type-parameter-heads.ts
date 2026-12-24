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

  test("regular expressions in field initializers stay regular expressions", () => {
    class Box {
      field = /x/;
      accessor stored = /y/;
      static shared = /z/;
    }
    const box = new Box();
    expect([box.field.source, box.stored.source, Box.shared.source]).toEqual(["x", "y", "z"]);
  });

  test("a regular expression in a computed member name stays a regular expression", () => {
    class Box {
      [/x/.source]() {
        return 4;
      }
    }
    expect(new Box().x()).toBe(4);
  });

  test("a regular expression in a method's default parameter stays a regular expression", () => {
    class Box {
      read(value: RegExp = /w/) {
        return value.source;
      }
    }
    expect(new Box().read()).toBe("w");
  });

  test("a regular expression in a class decorator's argument stays a regular expression", () => {
    let decorated = false;
    const tag = (pattern: RegExp) => (value: unknown) => {
      decorated = pattern.test("x");
      return value;
    };
    @tag(/x/)
    class Box {}
    expect(decorated).toBe(true);
  });

  test("an interface's nested lists that end in >> or >>> are erased", () => {
    interface Wrap<T> { value: T }
    interface Nested<T extends Wrap<string>> { item: T }
    interface DeepNested<T extends Wrap<Wrap<number>>> { item: T }
    interface DefaultNested<T = Wrap<string>> { item: T }
    interface Extended extends Wrap<Wrap<number>> {}
    const extended: Extended = { value: { value: 1 } };
    expect(extended.value.value).toBe(1);
  });

  test("a type alias's nested lists that end in >> or >>> are erased", () => {
    type Wrap<T> = { value: T };
    type AliasTwo<T extends Wrap<string>> = T;
    type AliasThree<T extends Wrap<Wrap<number>>> = T;
    type AliasDefault<T = Wrap<string>> = T;
    const alias: AliasDefault = { value: "a" };
    expect(alias.value).toBe("a");
  });

  test("a class's nested lists that end in >> or >>> run", () => {
    interface Wrap<T> { value: T }
    class Base<T> {
      tag = "base";
    }
    class Two<T extends Wrap<string>> extends Base<Wrap<T>> implements Wrap<Wrap<string>> {
      value = { value: "ok" };
    }
    class Three<T extends Wrap<Wrap<number>>> extends Base<Wrap<Wrap<T>>> {}
    expect(new Two().tag).toBe("base");
    expect(new Three().tag).toBe("base");
  });

  test("a method's nested lists that end in >> or >>> run", async () => {
    interface Wrap<T> { value: T }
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
