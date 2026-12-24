/*---
description: In a JSX source, a / starts a regular expression where an operand may start and divides after an operand, in a child container as at the top level
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

describe("a / in a JSX source", () => {
  test("starts a regular expression after an if header", () => {
    const el = <p>{(() => { if (true) /}/.test("}"); return "ok"; })()}</p>;
    expect(el.children).toEqual(["ok"]);
  });

  test("starts a regular expression after a for-of header", () => {
    const el = <p>{(() => { for (const x of ["}"]) /}/.test(x); return "ok"; })()}</p>;
    expect(el.children).toEqual(["ok"]);
  });

  test("starts a regular expression after else", () => {
    const el = <p>{(() => { if (false) return "no"; else /}/.test("}"); return "ok"; })()}</p>;
    expect(el.children).toEqual(["ok"]);
  });

  test("starts a regular expression after a prefix ! that follows else", () => {
    const el = <p>{(() => { if (false) return "no"; else !/[{']/.test("x"); return "ok"; })()}</p>;
    expect(el.children).toEqual(["ok"]);
  });

  test("starts a regular expression on the line after a block", () => {
    const el = (
      <p>
        {(() => {
          { void 0; }
          /'/.test("'");
          return "ok";
        })()}
      </p>
    );
    expect(el.children).toEqual(["ok"]);
  });

  test("divides on the line after an operand", () => {
    const eight = 8;
    const half = eight
      / 2;
    const el = <p>{half}</p>;
    expect(el.children).toEqual([4]);
  });

  test("divides after a property named like a keyword", () => {
    const o = { return: 8 };
    const el = <p>{o.return / 2}</p>;
    expect(el.children).toEqual([4]);
  });

  test("divides after a private name spelled like a keyword", () => {
    class C { #in = 8; render() { return <p>{this.#in / 2}</p>; } }
    expect(new C().render().children).toEqual([4]);
  });

  test("divides after a non-ASCII name in a child container", () => {
    const π = 4;
    const el = <p>{π / 2}</p>;
    expect(el.children).toEqual([2]);
  });

  test("divides after a non-ASCII name in a template substitution", () => {
    const π = 4;
    const el = <p>{`${π / 2}`}</p>;
    expect(el.children).toEqual(["2"]);
  });

  test("divides after a number that ends in a dot", () => {
    // prettier-ignore
    const el = <p a={1. / 2}>{1. / 2}{1_0./5/1}{1.e1 / 2}{1..toFixed(1)}{1./* c *// 2}</p>;
    expect(el.props).toEqual({ a: 0.5 });
    expect(el.children).toEqual([0.5, 2, 5, "1.0", 0.5]);
  });

  test("divides after a member of a number that starts with a dot", () => {
    // prettier-ignore
    const el = <p>{.5.ein / 2}{.5 / 2}{[...[.5, 1. / 2]]}{Math.max(...[1. / 2], .5e1/2)}</p>;
    expect(el.children).toEqual([NaN, 0.25, [0.5, 0.5], 2.5]);
  });

  test("divides after a spread number that ends in a dot", () => {
    // prettier-ignore
    const el = <p>{{ ...1. / 2 }}{[...1. + "a"]}</p>;
    expect(el.children).toEqual([{}, ["1", "a"]]);
  });

  test("divides after a type whose type arguments hold a number with a dot at an end", () => {
    const x = 1;
    // prettier-ignore
    const el = <p>{x as Foo<1.> / 2}{x as Foo<.5> / 2}{x as Foo<-.5, 1.5> / 2}</p>;
    expect(el.children).toEqual([0.5, 0.5, 0.5]);
  });

  test("divides after a parenthesized operand", () => {
    const el = <p>{(4) / 2}</p>;
    expect(el.children).toEqual([2]);
  });

  test("a regular expression after a new expression's comparison stays one", () => {
    class Box {
      valueOf() {
        return 1;
      }
    }
    const b = 2;
    // prettier-ignore
    const el = <p>{new Box < b > /<b>/.test("x")}</p>;
    expect(el.children).toEqual([true]);
  });

  test("a call of a function named as after a block keeps the regular expression", () => {
    const calls = [];
    const as = (element) => {
      calls.push(element);
      return { size: 1 };
    };
    const y = 0;
    // prettier-ignore
    if (y === 1) {} as(<p />).size < y > /<b>/.exec("x");
    expect(calls[0].tag).toBe("p");
  });

  test("a call of a function named as after a line break in a comment keeps the regular expression", () => {
    const calls = [];
    const as = (element) => {
      calls.push(element);
      return { size: 1 };
    };
    const y = 0;
    // prettier-ignore
    y /*
    */ as(<p />).size < y > /<b>/.exec("x");
    expect(calls[0].tag).toBe("p");
  });
});

test("a regular expression after a keyword that a spread's dots precede", () => {
  // prettier-ignore
  const letters = [...typeof /<b>/];
  expect(letters.join("")).toBe("object");
});
