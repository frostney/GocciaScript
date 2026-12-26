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
