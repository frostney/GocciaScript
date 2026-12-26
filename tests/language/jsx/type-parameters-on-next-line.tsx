/*---
description: A type parameter list that starts the line after a declaration's or a method's name is read as type parameters, not as an element, as TypeScript reads it
features: [jsx, types-as-comments, dynamic-import]
---*/

const made: unknown[] = [];
const createElement = (tag: unknown, props: { id?: string } | null) => {
  made.push(props?.id);
  return tag;
};

// prettier-ignore
test("a class's, an interface's and a type alias's type parameters on the next line", () => {
  class Box
  <T> {
    value: T;
    constructor(value: T) {
      this.value = value;
    }
  }
  interface Pair
  <A, B> {
    first: A;
    second: B;
  }
  type Wrap
  <T> = { inner: T };
  const pair: Pair<number, string> = { first: 1, second: "b" };
  const wrapped: Wrap<number> = { inner: 2 };
  expect(new Box("a").value).toBe("a");
  expect([pair.first, pair.second, wrapped.inner]).toEqual([1, "b", 2]);
});

// prettier-ignore
test("declare, abstract and named class expressions", () => {
  declare class Declared
  <T> {}
  abstract class Shape
  <T> {
    abstract area(): T;
  }
  class Square extends Shape<number> {
    area() {
      return 4;
    }
  }
  const Named = class Inner
  <T> {
    kind = "inner";
  };
  expect(new Square().area()).toBe(4);
  expect(new Named().kind).toBe("inner");
});

test("an exported default class whose type parameters stand on the next line", async () => {
  const { default: Holder } = await import("./helpers/default-class-type-parameters-next-line.tsx");
  expect(new Holder(3).value).toBe(3);
});

// prettier-ignore
test("a method's type parameters on the line after its name", () => {
  class Methods {
    plain
    <T>(value: T): T {
      return value;
    }
    static shared
    <T>(value: T): T {
      return value;
    }
    get
    <T>(value: T): T {
      return value;
    }
    "quoted"
    <T>(value: T): T {
      return value;
    }
    1
    <T>(value: T): T {
      return value;
    }
    #hidden
    <T>(value: T): T {
      return value;
    }
    callHidden<T>(value: T): T {
      return this.#hidden(value);
    }
    *items
    <T>(value: T) {
      yield value;
    }
    async later
    <T>(value: T): Promise<T> {
      return value;
    }
  }
  const m = new Methods();
  expect(m.plain("a")).toBe("a");
  expect(Methods.shared("b")).toBe("b");
  expect(m.get("c")).toBe("c");
  expect(m.quoted("d")).toBe("d");
  expect(m[1]("e")).toBe("e");
  expect(m.callHidden("f")).toBe("f");
  expect([...m.items("g")]).toEqual(["g"]);
  expect(m.later("h")).toBeInstanceOf(Promise);
});

// prettier-ignore
test("an interface's and a type literal's method signatures on the next line", () => {
  interface Echo {
    echo
    <T>(value: T): T;
  }
  type Repeat = {
    repeat
    <T>(value: T): T[];
  };
  const e: Echo = { echo: (value) => value };
  const r: Repeat = { repeat: (value) => [value, value] };
  expect(e.echo(1)).toBe(1);
  expect(r.repeat(2)).toEqual([2, 2]);
});

// prettier-ignore
test("an element after a complete declaration is still an element", () => {
  made.length = 0;
  class Done {}
  <b id="after-class" />;
  interface Shape {
    side: number;
  }
  <b id="after-interface" />;
  expect(made).toEqual(["after-class", "after-interface"]);
});

// prettier-ignore
test("an element after a block of a case or a default is still an element", () => {
  made.length = 0;
  for (const n of [1, 2]) {
    switch (n) {
      case 1: {
        if (made) { made.length; }
        <b id="in-case" />;
        break;
      }
      default: {
        if (made) { made.length; }
        <b id="in-default" />;
      }
    }
  }
  expect(made).toEqual(["in-case", "in-default"]);
});

// prettier-ignore
test("an element in the body of a function that returns void is still an element", () => {
  made.length = 0;
  const runner = {
    run(): void {
      if (made) { made.length; }
      <b id="in-void-function" />;
    },
  };
  class Runner {
    go(): void {
      if (made) { made.length; }
      <b id="in-void-method" />;
    }
    noted(): /* returns nothing */ void {
      if (made) { made.length; }
      <b id="in-void-after-comment" />;
    }
  }
  runner.run();
  new Runner().go();
  new Runner().noted();
  expect(made).toEqual(["in-void-function", "in-void-method", "in-void-after-comment"]);
});

// prettier-ignore
test("an element after class used as a property's name is still an element", () => {
  made.length = 0;
  const names = { class: "a" };
  if (names) { names.class; }
  <b id="after-class-key" />;
  class Field {
    class = 1;
    get other() { return this.class; }
  }
  if (made) { made.length; }
  <b id="after-class-field" />;
  expect(new Field().other).toBe(1);
  expect(made).toEqual(["after-class-key", "after-class-field"]);
});

// prettier-ignore
test("a method named class may have type parameters on the next line", () => {
  class Named {
    class
    <T>(value: T): T {
      return value;
    }
  }
  expect(new Named().class("a")).toBe("a");
});

// prettier-ignore
test("an object type in a class's or an interface's head leaves its body to come", () => {
  class Base<T> {
    base?: T;
  }
  class Typed extends Base<{ a: 1 }> {
    pick
    <T>(value: T): T {
      return value;
    }
  }
  class Defaulted<A = {}> {
    pick
    <T>(value: T): T {
      return value;
    }
  }
  interface Shaped<A = {}> {
    pick
    <T>(value: T): T;
  }
  class Bounded<T extends { id: string }> {
    pick
    <U>(value: U): U {
      return value;
    }
  }
  const mixin = (Base: new () => object) => class extends Base {};
  class Mixed extends mixin(class {}) {
    pick
    <U>(value: U): U {
      return value;
    }
  }
  type Keys = keyof {
    pick
    <T>(value: T): T;
  };
  const key: Keys = "pick";
  const shaped: Shaped = { pick: (value) => value };
  expect(new Typed().pick(1)).toBe(1);
  expect(new Defaulted().pick(2)).toBe(2);
  expect(shaped.pick(3)).toBe(3);
  expect(new Bounded().pick(4)).toBe(4);
  expect(new Mixed().pick(5)).toBe(5);
  expect(key).toBe("pick");
});
