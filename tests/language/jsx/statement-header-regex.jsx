/*---
description: A regular expression literal can start the statement after an if header's closing parenthesis, in a child container as in a function body
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

describe("a regular expression after a statement header", () => {
  test("after an if header in a child container", () => {
    const el = <p>{(() => { if (true) /}/.test("}"); return "ok"; })()}</p>;
    expect(el.children).toEqual(["ok"]);
  });

  test("after an if header at the top level of a test body", () => {
    let seen = 0;
    if (seen === 0) /x/.test(String(seen++));
    const el = <p>{seen}</p>;
    expect(el.children).toEqual([1]);
  });

  test("division after a parenthesized operand stays division", () => {
    const el = <p>{(4) / 2}</p>;
    expect(el.children).toEqual([2]);
  });
});
