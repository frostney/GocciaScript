/*---
description: Whitespace and comments may stand around an attribute's =, after a spread's {, and inside a closing tag, and a comment after <, as TypeScript's JSX allows
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

describe("trivia inside a JSX tag", () => {
  test("a comment after an attribute's =", () => {
    const el = <div id=/* c */"a" />;
    expect(el.props).toEqual({ id: "a" });
  });

  test("a comment before an attribute's =", () => {
    const el = <div id /* c */ = "a" />;
    expect(el.props).toEqual({ id: "a" });
  });

  test("a line comment and a line break after an attribute's =", () => {
    const el = <div id= // the id
      "a" title="t" />;
    expect(el.props).toEqual({ id: "a", title: "t" });
  });

  test("whitespace between a spread's { and ...", () => {
    const rest = { q: 1 };
    const el = <div { ...rest} />;
    expect(el.props).toEqual({ q: 1 });
  });

  test("a comment between a spread's { and ...", () => {
    const rest = { q: 1 };
    const el = <div {/* c */...rest} />;
    expect(el.props).toEqual({ q: 1 });
  });

  test("whitespace around a shorthand attribute's name", () => {
    const value = 2;
    const el = <div { value } />;
    expect(el.props).toEqual({ value: 2 });
  });

  test("whitespace alone between < and a name does not open an element", () => {
    const a = 1;
    const b = 2;
    expect([a < b]).toEqual([true]);
  });

  test("a comment between < and the tag name", () => {
    const el = </* c */div />;
    expect(el.tag).toBe("div");
  });

  test("a comment inside a closing tag", () => {
    const el = <div>x</div /* c */>;
    expect(el.children).toEqual(["x"]);
  });

  test("whitespace after a closing tag's </", () => {
    const el = <div>x</ div>;
    expect(el.children).toEqual(["x"]);
  });

  test("a comparison on the line after an expression is still a comparison", () => {
    const a = 1;
    const b = 2;
    const c = 3;
    const result = a
      < /* c */ b > c;
    expect(result).toBe(false);
  });
});
