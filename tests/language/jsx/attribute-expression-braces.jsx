/*---
description: A JSX attribute expression and a spread attribute end at their own closing brace, whatever braces the strings, templates, comments and regular expressions inside them hold
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

describe("braces inside a JSX attribute expression", () => {
  test("a closing brace in a double-quoted string", () => {
    const el = <div title={"}"} />;
    expect(el.props.title).toBe("}");
  });

  test("an opening brace in a single-quoted string", () => {
    const el = <div title={'{'} />;
    expect(el.props.title).toBe("{");
  });

  test("a closing brace in a template literal", () => {
    const el = <div title={`}`} />;
    expect(el.props.title).toBe("}");
  });

  test("braces in a template literal's substitution and text", () => {
    const close = "}";
    const el = <div title={`${close}{`} />;
    expect(el.props.title).toBe("}{");
  });

  test("a closing brace in a regular expression literal", () => {
    const el = <div title={/}/.source} />;
    expect(el.props.title).toBe("}");
  });

  test("braces in a regular expression's character class", () => {
    const el = <div matches={/[{}]/.test("{")} />;
    expect(el.props.matches).toBe(true);
  });

  test("a regular expression after a keyword that takes an operand", () => {
    const el = <div kind={typeof /}/} />;
    expect(el.props.kind).toBe("object");
  });

  test("a closing brace in a block comment", () => {
    const el = <div count={/* } */ 1} />;
    expect(el.props.count).toBe(1);
  });

  test("a closing brace in a line comment", () => {
    const el = <div count={// }
      1} />;
    expect(el.props.count).toBe(1);
  });

  test("division after a number is not read as a regular expression", () => {
    const el = <div half={4 / 2 / 1} />;
    expect(el.props.half).toBe(2);
  });

  test("division after a call's closing parenthesis is not read as a regular expression", () => {
    const el = <div mapped={[2].map((x) => x / 2)[0]} />;
    expect(el.props.mapped).toBe(1);
  });

  test("division after a non-ASCII name", () => {
    const π = 4;
    const el = <div half={π / 2} id="next" />;
    expect(el.props).toEqual({ half: 2, id: "next" });
  });

  test("division after a parenthesized value under a key named for", () => {
    const n = 4;
    const el = <div value={{ for: (n) / 2 }} id="next" />;
    expect(el.props).toEqual({ value: { for: 2 }, id: "next" });
  });

  test("a closing brace in a string attribute of a nested element", () => {
    const el = <div child={<b title="}" />} />;
    expect(el.props.child.props.title).toBe("}");
  });

  test("an apostrophe in a nested element's text", () => {
    const el = <div child={<p>It's here</p>} id="next" />;
    expect(el.props.child.children).toEqual(["It's here"]);
    expect(el.props.id).toBe("next");
  });

  test("a nested element with a closing tag and a container of its own", () => {
    const el = <div child={<p>{"}"}</p>} />;
    expect(el.props.child.children).toEqual(["}"]);
  });

  test("a generic arrow is not read as a nested element", () => {
    const el = <div pick={<T,>(x: T) => x} />;
    expect(el.props.pick(3)).toBe(3);
  });

  test("a comparison is not read as a nested element", () => {
    const a = 1;
    const b = 2;
    const el = <div less={a < b} />;
    expect(el.props.less).toBe(true);
  });

  test("division after a postfix increment", () => {
    let i = 4;
    const el = <div half={i++ / 2} id="next" />;
    expect(el.props).toEqual({ half: 2, id: "next" });
  });

  test("division of a variable named of", () => {
    const of = 4;
    const el = <div half={of / 2} id="next" />;
    expect(el.props).toEqual({ half: 2, id: "next" });
  });

  test("a regular expression that starts the statement after an if header", () => {
    const el = <div check={() => { if (true) /'/.test("'"); return 1; }} id="next" />;
    expect(el.props.check()).toBe(1);
    expect(el.props.id).toBe("next");
  });

  test("a constrained generic arrow with a block body", () => {
    const el = <div pick={<T extends object>(x: T) => { return x; }} id="next" />;
    expect(el.props.pick({ a: 1 })).toEqual({ a: 1 });
    expect(el.props.id).toBe("next");
  });

  test("an escaped backtick in a template literal", () => {
    const el = <div title={`a\`b`} id="next" />;
    expect(el.props).toEqual({ title: "a`b", id: "next" });
  });

  test("a backtick in a string in a template substitution", () => {
    const el = <div title={`${"`"}`} id="next" />;
    expect(el.props).toEqual({ title: "`", id: "next" });
  });

  test("an apostrophe in a template nested in a substitution", () => {
    const el = <div title={`a${`it's`}b`} id="next" />;
    expect(el.props).toEqual({ title: "ait'sb", id: "next" });
  });

  test("a left shift is not read as a nested element", () => {
    const a = 1;
    const b = 2;
    const el = <div shifted={a <<b / 2} id="next" />;
    expect(el.props).toEqual({ shifted: 2, id: "next" });
  });

  test("the attribute after one with a brace in a string still reads", () => {
    const el = <div title={"}"} id="next" />;
    expect(el.props).toEqual({ title: "}", id: "next" });
  });
});

describe("braces inside a JSX spread attribute", () => {
  test("a closing brace in a string", () => {
    const el = <div {...{ title: "}" }} />;
    expect(el.props.title).toBe("}");
  });

  test("a closing brace in a template literal", () => {
    const el = <div {...{ title: `}` }} />;
    expect(el.props.title).toBe("}");
  });

  test("division after a non-ASCII name", () => {
    const größe = 4;
    const el = <div {...{ half: größe / 2 }} />;
    expect(el.props.half).toBe(2);
  });

  test("a closing brace in a regular expression and a comment", () => {
    const el = <div {...{ title: /}/.source /* } */ }} />;
    expect(el.props.title).toBe("}");
  });
});
