/*---
description: A template literal's substitution is read as an expression, so an element in it is transformed and a backtick or brace in its strings does not end it
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

describe("a template substitution in a JSX source", () => {
  test("an element in a substitution is transformed", () => {
    const parts = [];
    const tag = (strings, value) => { parts.push(value); return strings.join("|"); };
    const text = tag`a${<b id="x" />}c`;
    expect(text).toBe("a|c");
    expect(parts[0].tag).toBe("b");
    expect(parts[0].props).toEqual({ id: "x" });
  });

  test("a backtick in a string in a substitution", () => {
    const el = <p>{`${"`"}`}</p>;
    expect(el.children).toEqual(["`"]);
  });

  test("a closing brace in a string in a substitution", () => {
    const el = <p>{`${"}"}!`}</p>;
    expect(el.children).toEqual(["}!"]);
  });
});
