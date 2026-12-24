/*---
description: Type arguments before a tagged template inside new work in TSX alongside JSX elements and divisions
features: [jsx, types-as-comments, new-expression, tagged-templates]
---*/

const createElement = (tag: unknown, props: unknown, ...children: unknown[]) => ({
  tag,
  props,
  children,
});

describe("type arguments before a tagged template inside new in TSX", () => {
  class Box<T> {
    value?: T;
  }

  const makeClass = (strings: TemplateStringsArray, ...values: unknown[]) => {
    const label = strings.reduce(
      (acc, part, index) => acc + part + (index < values.length ? String(values[index]) : ""),
      "",
    );
    return class {
      x = 5;
      label = label;
      valueOf() {
        return 10;
      }
    };
  };

  const chain = (first: TemplateStringsArray) => (second: TemplateStringsArray) => class {
    x = `${first[0]}:${second[0]}`;
    valueOf() {
      return 10;
    }
  };

  test("reads type arguments before a template inside JSX children and attributes", () => {
    const el = (
      <p v={new makeClass<Box>`attr`().label}>
        {new makeClass<number>`t`().x}
      </p>
    );

    expect(el.props).toEqual({ v: "attr" });
    expect(el.children).toEqual([5]);
  });

  test("reads constructor and nested generic types before a template without misreading JSX", () => {
    // prettier-ignore
    const el = <p>{new makeClass<new () => string>`ctor`().label}:{new makeClass<Box<number>>`nested`().label}</p>;

    expect(el.children).toEqual(["ctor", ":", "nested"]);
  });

  test("reads chained templates with type arguments in TSX", () => {
    // prettier-ignore
    const el = <p>{new chain<Box>`a`<Box>`b`().x}</p>;
    // prettier-ignore
    const ctorChain = <p>{new chain<new () => string>`c`<new () => number>`d`().x}</p>;
    // prettier-ignore
    const untypedFirst = <p>{new chain`e`<Box>`f`().x}</p>;

    expect(el.children).toEqual(["a:b"]);
    expect(ctorChain.children).toEqual(["c:d"]);
    expect(untypedFirst.children).toEqual(["e:f"]);
  });

  test("preserves division after a tagged template and after trailing type arguments in TSX", () => {
    // prettier-ignore
    const divAfterTpl = <p>{new makeClass<number>`t`/5}</p>;
    // prettier-ignore
    const divAfterSecondArgs = <p>{new makeClass<number>`t`<Box>/5}</p>;
    // prettier-ignore
    const divAfterUntypedTplArgs = <p>{new makeClass`t`<Box>/5}</p>;

    expect(divAfterTpl.children).toEqual([2]);
    expect(divAfterSecondArgs.children).toEqual([2]);
    expect(divAfterUntypedTplArgs.children).toEqual([2]);
  });

  test("keeps a regex after a comparison on a member access following the template", () => {
    const high = 10;
    // prettier-ignore
    const el = <p>{new makeClass<number>`t`().x < high > /<b>/.test("x")}</p>;

    expect(el.children).toEqual([true]);
  });

  test("reads the type arguments of a member after the template", () => {
    class Item<T> {
      value: unknown;
      constructor(value: unknown) {
        this.value = value;
      }
      valueOf() {
        return 10;
      }
    }
    const holder = (strings: TemplateStringsArray) => ({ Item, tag: () => ({ Item }) });
    // prettier-ignore
    const el = <p>{new holder<Box>`t`.Item<Box>("a").value}{new holder`t`.tag<Box>`u`["Item"]<Box>("b").value}</p>;
    // prettier-ignore
    const divided = <p>{new holder<Box>`t`.Item<Box>/5}</p>;

    expect(el.children).toEqual(["a", "b"]);
    expect(divided.children).toEqual([2]);
  });

  test("transforms JSX inside a substitution and still reads a following typed template", () => {
    const withChild = (first: TemplateStringsArray, child: { tag: string }) => (second: TemplateStringsArray) => class {
      text = `${first[0]}${child.tag}:${second[0]}`;
    };
    // prettier-ignore
    const el = <p>{new withChild<Box>`tag:${<span />}`<Box>`end`().text}</p>;

    expect(el.children).toEqual(["tag:span:end"]);
  });

  test("reads a line break between '>' and the template before chained type arguments", () => {
    // prettier-ignore
    const el = <p>{new chain<Box>
      `top`<Box>`bottom`().x}</p>;

    expect(el.children).toEqual(["top:bottom"]);
  });

  test("reads class extends with new and a typed template in TSX", () => {
    const makeBaseFactory = (s: TemplateStringsArray) => class {
      constructor() {
        return class {
          tag = s[0];
        };
      }
    };

    class Derived extends new makeBaseFactory<Box>`tsx-base` {}
    const el = <p>{new Derived().tag}</p>;

    expect(el.children).toEqual(["tsx-base"]);
  });
});
