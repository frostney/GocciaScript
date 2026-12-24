/*---
description: Type arguments before a tagged template inside a new expression belong to the tag before new applies
features: [types-as-comments, new-expression, tagged-templates]
---*/

export {};

describe("type arguments before a tagged template inside new", () => {
  const makeClass = (strings: TemplateStringsArray, ...values: unknown[]) => {
    const label = strings.reduce(
      (acc, part, index) => acc + part + (index < values.length ? String(values[index]) : ""),
      "",
    );
    return class {
      x = 5;
      label = label;
      args: unknown[];
      strings = strings;
      constructor(...args: unknown[]) {
        this.args = args;
      }
      valueOf() {
        return 10;
      }
    };
  };

  test("a typed tag inside new reads as an untyped one", () => {
    const A = (s: TemplateStringsArray) => class {
      x = 5;
    };
    declare class Ambient extends new A<number>`t` {}

    const k = A<number>`t`;

    expect(new A`t`().x).toBe(5);
    expect(new A<number>`t`().x).toBe(5);
    expect(new k().x).toBe(5);
  });

  test("class extends accepts new with a typed tag", () => {
    const A = (s: TemplateStringsArray) => class {
      x = 5;
    };
    const makeBaseFactory = (s: TemplateStringsArray) => class {
      constructor() {
        return class {
          tag = s[0];
        };
      }
    };

    // Reads as `class C extends (new (A`t`)) {}`: the heritage is an instance, not a constructor.
    expect(() => {
      class C extends new A<number>`t` {}
      return C;
    }).toThrow(TypeError);

    class Derived extends new makeBaseFactory<number>`base` {
      extra = 1;
    }

    const instance = new Derived();
    expect(instance.tag).toBe("base");
    expect(instance.extra).toBe(1);
  });

  test("class extends followed by heritage type arguments and implements", () => {
    interface Marker<T> {
      extra: T;
    }
    const makeBaseFactory = (s: TemplateStringsArray) => class {
      constructor() {
        return class {
          tag = s[0];
        };
      }
    };

    class Derived<U> extends new makeBaseFactory<number>`heritage`<string> implements Marker<U> {
      extra = 9 as unknown as U;
    }

    const instance = new Derived<number>();
    expect(instance.tag).toBe("heritage");
    expect(instance.extra).toBe(9);
  });

  test("chained templates and trailing new arguments or type arguments", () => {
    const chain = (first: TemplateStringsArray) => (second: TemplateStringsArray) => class {
      pair = `${first[0]}:${second[0]}`;
      args: unknown[];
      constructor(...args: unknown[]) {
        this.args = args;
      }
    };

    expect(new chain<number>`a``b`().pair).toBe("a:b");
    expect(new chain<number>`a`<string>`b`().pair).toBe("a:b");
    expect(new chain`a`<string>`b`().pair).toBe("a:b");
    expect(new chain<number>`a`<string>`b`(1, 2).args).toEqual([1, 2]);
    expect(new makeClass<number>`t`(3, 4).args).toEqual([3, 4]);
    expect(new makeClass<number>`t`<string>(5, 6).args).toEqual([5, 6]);
    expect((new makeClass<number>`t`<string>).x).toBe(5);
    expect(new makeClass<number>`t`().x).toBe(5);
    expect(new makeClass<number>`t`()["x"]).toBe(5);
    expect(new makeClass<number>`t` / 2).toBe(5);
    expect(new makeClass<number>`t`<string> / 2).toBe(5);
  });

  test("complex type arguments before a template inside new", () => {
    // Nested `>>` and `>>>`, negative literal, mapped type, conditional type,
    // constructor type, template literal type, and index signature (fallback scan).
    expect(new makeClass<Array<number>>`nested`().label).toBe("nested");
    expect(new makeClass<Array<Array<number>>>`triple`().label).toBe("triple");
    expect(new makeClass<-1>`neg`().label).toBe("neg");
    expect(new makeClass<{ [K in "a" | "b"]: K }>`mapped`().label).toBe("mapped");
    expect(new makeClass<string extends number ? 1 : 2>`cond`().label).toBe("cond");
    expect(new makeClass<new () => string>`ctor`().label).toBe("ctor");
    expect(new makeClass<`id-${string}`>`tpl`().label).toBe("tpl");
    expect(new makeClass<{ [key: string]: number }>`index`().label).toBe("index");
  });

  test("type arguments after member, computed member, parenthesized callee, and nested new", () => {
    const holder = { tag: makeClass };
    const key = "tag";

    expect(new holder.tag<number>`member`().label).toBe("member");
    expect(new holder[key]<number>`computed`().label).toBe("computed");
    expect(new (makeClass)<number>`paren`().label).toBe("paren");
    expect(new (holder.tag)<number>`paren-member`().label).toBe("paren-member");

    class Outer<T> {
      constructor() {
        return class {
          value: number;
          constructor(value: number) {
            this.value = value;
          }
        };
      }
    }
    expect(new new Outer<number>()(7).value).toBe(7);

    const outerTag = (s: TemplateStringsArray) => class {
      constructor() {
        return class {
          tag = s[0];
          value: number;
          constructor(value: number) {
            this.value = value;
          }
        };
      }
    };
    expect(new new outerTag<number>`inner`()(8).tag).toBe("inner");
    expect(new new outerTag<number>`inner`()(8).value).toBe(8);
  });

  test("type arguments after new.target, super, and import.meta", () => {
    class TargetCarrier {
      static tag = makeClass;
      result: string;
      constructor() {
        this.result = new new.target.tag<number>`from-new-target`().label;
      }
    }
    expect(new TargetCarrier().result).toBe("from-new-target");

    // Calling new.target directly as a typed tag inside new tries to invoke
    // the class as a function (same as `new new.target`t`` without type args).
    class DirectTarget {
      constructor() {
        return new new.target<number>`direct`;
      }
    }
    expect(() => new DirectTarget()).toThrow(TypeError);

    class Base {
      tag(strings: TemplateStringsArray) {
        const prefix = (this as { prefix: string }).prefix;
        return class {
          text = prefix + strings[0];
        };
      }
    }
    class Sub extends Base {
      prefix = "sub:";
      fromDot() {
        return new super.tag<number>`dot`().text;
      }
      fromBracket() {
        return new super["tag"]<number>`bracket`().text;
      }
    }
    expect(new Sub().fromDot()).toBe("sub:dot");
    expect(new Sub().fromBracket()).toBe("sub:bracket");

    import.meta.testTagForNew = makeClass;
    try {
      expect(new import.meta.testTagForNew<number>`meta`().label).toBe("meta");
    } finally {
      delete import.meta.testTagForNew;
    }
  });

  test("substitutions, multi-line templates, and a line break between '>' and the template", () => {
    const order: number[] = [];
    const record = (n: number) => {
      order.push(n);
      return n;
    };

    const withSubst = new makeClass<number>`a=${record(1)},b=${record(2)}`;
    expect(withSubst.label).toBe("a=1,b=2");
    expect(order).toEqual([1, 2]);

    const multiLine = new makeClass<number>`first
second`;
    expect(multiLine.label).toBe("first\nsecond");

    // Matches TypeScript 5.9.3: a line break between `>` and `` ` `` keeps the
    // template attached to the typed tag inside `new`.
    // prettier-ignore
    const acrossBreak = new makeClass<number>
      `after-break`().label;
    expect(acrossBreak).toBe("after-break");
  });

  test("tagged template strings array keeps call-site identity", () => {
    let count = 0;
    const siteNoSubst = () => new makeClass<number>`cached`().strings;
    const siteWithSubst = () => new makeClass<number>`cached-${++count}`().strings;

    const first = siteNoSubst();
    const second = siteNoSubst();
    expect(first).toBe(second);
    expect(Object.isFrozen(first)).toBe(true);

    const firstSubst = siteWithSubst();
    const secondSubst = siteWithSubst();
    expect(firstSubst).toBe(secondSubst);
    expect(Object.isFrozen(firstSubst)).toBe(true);
  });

  test("works after await, yield, throw, return, in arrow bodies and defaults, and in decorators", async () => {
    const asyncResult = await (async () => await new makeClass<number>`awaited`().label)();
    expect(asyncResult).toBe("awaited");

    const generatorHolder = {
      *gen() {
        yield new makeClass<number>`yielded`().label;
      },
    };
    expect(generatorHolder.gen().next().value).toBe("yielded");

    let caught: { label: string } | undefined;
    try {
      throw new makeClass<number>`thrown`;
    } catch (error) {
      caught = error as { label: string };
    }
    expect(caught?.label).toBe("thrown");

    const returned = (() => {
      return new makeClass<number>`returned`().label;
    })();
    expect(returned).toBe("returned");

    const conciseArrow = () => new makeClass<number>`arrow`().label;
    expect(conciseArrow()).toBe("arrow");

    const withDefault = (value = new makeClass<number>`default`) => value.label;
    expect(withDefault()).toBe("default");

    // In a type-level parameter default, a template continues `new`'s callee so
    // trailing multi-argument constructor type arguments are erased whole.
    const typedDefault: (value = new makeClass<number>`default`<string, boolean>) => number = () => 11;
    expect(typedDefault()).toBe(11);

    const seenDecorated: string[] = [];
    const makeDecorator = (strings: TemplateStringsArray) => class {
      constructor() {
        return (_value: unknown, context: { name: string }) => {
          seenDecorated.push(`${strings[0]}:${context.name}`);
        };
      }
    };

    @(new makeDecorator<number>`direct`)
    class Decorated {}

    const wrap = (tagResult: { label: string }) => (_value: unknown, context: { name: string }) => {
      seenDecorated.push(`${tagResult.label}:${context.name}`);
    };

    @wrap(new makeClass<number>`arg`)
    class DecoratedArg {}

    expect(new Decorated()).toBeInstanceOf(Decorated);
    expect(new DecoratedArg()).toBeInstanceOf(DecoratedArg);
    expect(seenDecorated).toEqual(["direct:Decorated", "arg:DecoratedArg"]);
  });

  test("members after a typed template go on with new's callee, up to its own type arguments", () => {
    class Item<T> {
      value: unknown;
      constructor(value: unknown = "none") {
        this.value = value;
      }
    }
    const holder = (strings: TemplateStringsArray) => ({
      Item,
      tag: (inner: TemplateStringsArray) => ({ Item, both: strings[0] + inner[0] }),
    });

    expect(new holder<number>`t`.Item<string>("a").value).toBe("a");
    expect(new holder<number>`t`["Item"]<string>("b").value).toBe("b");
    expect(new holder<number>`t`.tag<string>`u`.Item<Array<number>>("c").value).toBe("c");
    expect((new holder<number>`t`.Item<string>).value).toBe("none");

    const erased: (value = new holder<number>`t`.Item<string, boolean>) => number = () => 7;
    expect(erased()).toBe(7);
    const substituted: (value = new holder<number>`${1}t${2}`.Item<string, boolean>) => number = () => 8;
    expect(substituted()).toBe(8);
  });

  test("neighboring new expressions and comparisons keep their results", () => {
    class Box<T> {
      value: number;
      constructor(value = 1) {
        this.value = value;
      }
      valueOf() {
        return this.value;
      }
    }
    const b = 2;
    const f = () => 2;

    expect(new Box<number>(42).value).toBe(42);
    expect((new Box<number>).value).toBe(1);
    expect(new Box < b).toBe(true);
    expect(new Box < b + 1 > `0`).toBe(true);
    expect(new Box < b - 1 > `0`).toBe(false);
    expect(new Box < f() > `0`).toBe(true);
  });
});
