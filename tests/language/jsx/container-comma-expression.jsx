/*---
description: A comma expression in an expression container is one value, its last, as TypeScript, esbuild and Bun read it
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

describe("a comma expression in a container", () => {
  test("is one value, its last, as TypeScript reads it", () => {
    let calls = 0;
    const count = () => { calls++; return calls; };
    const el = <p q={count(), "q"}>{count(), "child"}{...(count(), ["s"])}</p>;
    expect(el.props).toEqual({ q: "q" });
    expect(el.children).toEqual(["child", "s"]);
    expect(calls).toBe(3);
  });

  test("is one value in a spread attribute and a spread child", () => {
    const first = { a: 1 };
    const el = <p {...first, { b: 2 }}>{...[1], [2, 3]}</p>;
    expect(el.props).toEqual({ b: 2 });
    expect(el.children).toEqual([2, 3]);
  });

  test("is one value with a comparison in it", () => {
    const a = 1, b = 2;
    const el = <p q={a < b, a > b}>{a < b, (b)}</p>;
    expect(el.props.q).toBe(false);
    expect(el.children).toEqual([2]);
  });
});
