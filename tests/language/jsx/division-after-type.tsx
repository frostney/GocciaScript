/*---
description: Division after a type that ends in type arguments is division, next to an element
features: [jsx, types-as-comments]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

test("division after an as assertion in a child container", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as Array<number>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after an as assertion in an attribute", () => {
  const n = 10;
  // prettier-ignore
  const el = <p v={n as Array<number>/5} id="next" />;
  expect(el.props).toEqual({ v: 2, id: "next" });
});

test("division after a satisfies assertion before an element on the same line", () => {
  const n = 10;
  // prettier-ignore
  const q = n satisfies Array<number> / 5, el = <p>{q}</p>;
  expect(el.children).toEqual([2]);
});

test("division after nested type arguments that close with >>", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as Array<Array<number>>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after three lists that close with >>>", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as Array<Array<Array<number>>>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after a union that ends in a list", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as string | Map<"a>", { b: Array<number> }>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after a function type's return type", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as (a: number) => Array<number>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after a conditional type", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as string extends "?" ? number : Array</* > */ string>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after the second of two assertions", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as Array<number> as Set<number>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division on the line after an assertion", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as Array<number>
    / 5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after a new expression's type arguments", () => {
  class Box<T> {
    valueOf() {
      return 10;
    }
  }
  // prettier-ignore
  const el = <p>{new Box<number>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after a member of an import type", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as import("m").Box<number>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after an import type's own arguments", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as import("m")<number>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division after a query of a binding named like a predefined type", () => {
  const n = 10;
  // prettier-ignore
  const el = <p>{n as typeof number<string>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("a regular expression after a comparison stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([true]);
});

test("a regular expression after a predefined type's comparison stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a as number > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([true]);
});

test("a regular expression after a parenthesized assertion stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{(a as number) < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false]);
});

test("a predefined type takes no list, so a regular expression after its comparison stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a as number < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false]);
});

test("a number literal type takes no list, so a regular expression after its comparison stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a as 1 < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false]);
});

test("a decimal literal type takes no list, so a regular expression after its comparison stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a as 1.5 < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false]);
});

test("a negative decimal literal type takes no list, so a regular expression after its comparison stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a as -1.5 < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false]);
});

test("a string literal type takes no list, so a regular expression after its comparison stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a as "a" < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false]);
});

test("a const assertion takes no list, so a regular expression after its comparison stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a as const < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false]);
});

test("a closed list takes no list, so a regular expression after its comparison stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a as Set<number> < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false]);
});

test("an array type takes no list, so a regular expression after its comparison stays one", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a as number[] < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false]);
});

test("an inferred type's constraint does not take the conditional expression's branches", () => {
  const a = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{a as string extends infer U extends number ? U : never ? b : a < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([0]);
});

test("a shift after a typeof query is not a list", () => {
  const n = 1;
  // prettier-ignore
  const el = <p>{n as typeof n << 2 > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([true]);
});

test("a name spelled as keeps the regular expression after its comparison", () => {
  const as = 1;
  const b = 0;
  // prettier-ignore
  const el = <p>{as < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false]);
});

test("a member spelled as keeps the regular expression after its comparison", () => {
  const o = { as: 1 };
  const b = 0;
  // prettier-ignore
  const el = <p>{o.as < b > /<b>/.exec("x")}</p>;
  expect(el.children).toEqual([false]);
});

// Each of these compares `new Foo` with an operand that no type is, so the `/`
// after the second comparison starts a regular expression.
describe("a comparison of a new expression keeps the regular expression after it", () => {
  class Foo {
    valueOf() {
      return 1;
    }
  }
  const two = 2;
  const f = () => 2;

  test("with a regular expression that starts with an equals sign", () => {
    // prettier-ignore
    const el = <p>{new Foo < two > /=<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });

  test("with a negated operand", () => {
    // prettier-ignore
    const el = <p>{new Foo < -two > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([false]);
  });

  test("with a negative number after typeof", () => {
    // prettier-ignore
    const el = <p>{new Foo < typeof -1 > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([false]);
  });

  test("with a parenthesized call", () => {
    // prettier-ignore
    const el = <p>{new Foo < (f()) > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });

  test("with a parenthesized tagged template", () => {
    // prettier-ignore
    const el = <p>{new Foo < (f`a`) > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });

  test("with a parenthesized division", () => {
    // prettier-ignore
    const el = <p>{new Foo < (two / 1) > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });

  test("with a parenthesized assertion", () => {
    // prettier-ignore
    const el = <p>{new Foo < (two as number) > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });

  test("with a parenthesized void expression", () => {
    // prettier-ignore
    const el = <p>{new Foo < (void 0) > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([false]);
  });

  test("with a void expression whose number starts with a dot", () => {
    // prettier-ignore
    const el = <p>{new Foo < void .5 > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([false]);
  });

  test("with a parenthesized comparison", () => {
    // prettier-ignore
    const el = <p>{new Foo < (0 < two) > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([false]);
  });

  test("with a template that substitutes an expression", () => {
    // prettier-ignore
    const el = <p>{new Foo < `${two + 1}` > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });

  test("with a template that substitutes a call", () => {
    // prettier-ignore
    const el = <p>{new Foo < `${f()}` > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });

  test("with a tagged template that substitutes a type's name", () => {
    // prettier-ignore
    const el = <p>{new Foo < f`${two}` > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });

  test("with a parenthesized assertion to a constructor type", () => {
    // prettier-ignore
    const el = <p>{new Foo < (two as new () => string) > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });

  test("with a call inside a nested new expression's arguments", () => {
    // prettier-ignore
    const el = <p>{new Foo < (new Foo(f())) > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([false]);
  });

  test("with a call of a function named abstract", () => {
    const abstract = f;
    // prettier-ignore
    const el = <p>{new Foo < abstract (two) > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });

  test("with a call of a method named readonly", () => {
    const o = { readonly: f };
    // prettier-ignore
    const el = <p>{new Foo < o.readonly (two) > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });
});

test("division after a new expression's list that holds types in brackets", () => {
  class Box<A, B, C, D> {
    valueOf() {
      return 10;
    }
  }
  // prettier-ignore
  const el = <p>{new Box<-1, (a: number, b: Array<void>) => void, [a: string, b?: keyof (string | number)], { m(x: number): void; n: "/" }>/5}</p>;
  expect(el.children).toEqual([2]);
});

test("division on the next line after a new expression's type arguments", () => {
  class Box<T> {
    valueOf() {
      return 10;
    }
  }
  // prettier-ignore
  const el = <p>{new Box<number>
    /5}</p>;
  expect(el.children).toEqual([2]);
});

describe("division after a new expression's list that holds", () => {
  class Box<A, B = A> {
    valueOf() {
      return 10;
    }
  }

  test("a template literal type with a substitution", () => {
    // prettier-ignore
    const el = <p>{new Box<`user-${string}`>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a constructor type", () => {
    // prettier-ignore
    const el = <p>{new Box<new (x: number) => string>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("an abstract constructor type", () => {
    // prettier-ignore
    const el = <p>{new Box<abstract new () => string>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a generic constructor type", () => {
    // prettier-ignore
    const el = <p>{new Box<new <T extends string>(x: T) => T>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a generic function type in an object type", () => {
    // prettier-ignore
    const el = <p>{new Box<{ m: <T>(x: T) => T }>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a mapped type that renames its keys", () => {
    // prettier-ignore
    const el = <p>{new Box<{ [K in "a" as "b"]: number }>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a mapped type that renames its keys with a template", () => {
    // prettier-ignore
    const el = <p>{new Box<{ [K in "a" as `x${K}`]: number }>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("the three inside each other", () => {
    // prettier-ignore
    const el = <p>{new Box<{ m: new () => Array<`a-${"b" | "c"}`> }, `${Box<`x${number}`>["k"]}`>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a constructor type, before an element on the same line", () => {
    // prettier-ignore
    const h = new Box<new () => string>/5, el = <p>{h}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a constructor type, in an attribute", () => {
    // prettier-ignore
    const el = <p a={new Box<number>/5} b={new Box<new () => string>/5} />;
    expect(el.props).toEqual({ a: 2, b: 2 });
  });
});

describe("division after a new expression's type arguments whose callee is", () => {
  class Box<T> {
    valueOf() {
      return 10;
    }
  }
  const ns = { Box, "a-b": Box };

  test("in parentheses", () => {
    // prettier-ignore
    const el = <p>{new (Box)<number>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a computed member", () => {
    // prettier-ignore
    const el = <p>{new ns["a-b"]<number>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a member after spaces and a comment", () => {
    // prettier-ignore
    const el = <p>{new ns /* < */ . Box<number>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a name outside ASCII", () => {
    const Größe = Box;
    // prettier-ignore
    const el = <p>{new Größe<number>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("on the line above them", () => {
    // prettier-ignore
    const el = <p>{new Box
      <number>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("in parentheses that hold a division", () => {
    // prettier-ignore
    const el = <p>{new (4/2 && Box)<number>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("in parentheses that hold a regular expression with a bracket", () => {
    // prettier-ignore
    const el = <p>{new (/[)]/ && Box)<number>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("in parentheses that hold another such division", () => {
    // prettier-ignore
    const el = <p>{new (new (Box)<string>/5 && Box)<number>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a member of an array literal", () => {
    // prettier-ignore
    const el = <p>{new [Box][0]<number>/5}</p>;
    expect(el.children).toEqual([2]);
  });

  test("in parentheses, in the arguments of another new", () => {
    // prettier-ignore
    const el = <p>{new Array(new (Box)<number>/5, 1).length}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a private member", () => {
    class Holder {
      static #Box = Box;
      static make() {
        // prettier-ignore
        return <p>{new Holder.#Box<number>/5}</p>;
      }
    }
    expect(Holder.make().children).toEqual([2]);
  });
});

describe("a regular expression after a comparison with the result of a member named new", () => {
  const o = { new: (n) => n };

  test("on the line after its dot", () => {
    // prettier-ignore
    const compared = o.
      new(1) < 2 > /<b>/.test("<b>");
    expect(compared).toBe(false);
  });

  test("after a dot and a space", () => {
    // prettier-ignore
    const compared = o. new(1) < 2 > /<b>/.test("<b>");
    expect(compared).toBe(false);
  });

  test("after an optional chain's dot and a comment", () => {
    // prettier-ignore
    const compared = o?./* c */new(1) < 2 > /<b>/.test("<b>");
    expect(compared).toBe(false);
  });
});
