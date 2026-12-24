/*---
description: Nested declaration-head type parameters ending in >> or >>> and neighboring regular expressions run in TSX
features: [jsx, types-as-comments]
---*/

const createElement = (tag: unknown, props: unknown, ...children: unknown[]) => ({
  tag,
  props,
  children,
});

test("nested class, method, interface and type alias lists ending in >> or >>> run next to JSX", () => {
  interface Wrap<T> {
    value: T;
  }
  interface Pair<T extends Wrap<string>> {
    item: T;
  }
  type Deep<T extends Wrap<Wrap<number>>> = T;
  type WithDefault<T = Wrap<string>> = T;

  class Base<T> {
    kind = "base";
  }
  class Holder<T extends Wrap<string>> extends Base<Wrap<T>> implements Wrap<Wrap<string>> {
    value = { value: "ok" };
    pattern = /x/;
    echo<U extends Wrap<Wrap<number>>>(v: U): U {
      return v;
    }
    def<U = Wrap<string>>(v: U): U {
      return v;
    }
  }

  const h = new Holder();
  const el = <span>{h.echo({ value: { value: 3 } }).value.value}</span>;
  expect(h.pattern.test("x")).toBe(true);
  expect(h.def({ value: "a" }).value).toBe("a");
  expect(el.children).toEqual([3]);
});
