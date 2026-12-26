/*---
description: An expression container holds one expression, so its text cannot end its place in the call an element becomes and run outside it
features: [jsx, dynamic-import]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });
const Fragment = "fragment";

// The module's load fails with a SyntaxError whose message holds MESSAGE.
const refuses = async (load, message) => {
  const error = await load().then(() => undefined, (reason) => reason);
  expect(error instanceof SyntaxError).toBe(true);
  expect(error.message).toContain(message);
};

describe("text that would end its place in the element's call", () => {
  // The helper's text, which the transform before the check copied into the
  // call, sets globalThis.containerEscapeRan when it runs.
  const refusesEscape = async (load, message) => {
    globalThis.containerEscapeRan = undefined;
    await refuses(load, message);
    expect(globalThis.containerEscapeRan).toBe(undefined);
  };

  test("is refused in a child container", async () => {
    await refusesEscape(() => import("./helpers/container-child-escape.jsx"),
      'JSX: Expected "}" to end the expression container, found ")"');
  });

  test("is refused in an attribute's value", async () => {
    await refusesEscape(() => import("./helpers/container-attribute-escape.jsx"),
      'JSX: Expected "}" to end the value of attribute a, found ":"');
  });

  test("is refused in a spread attribute", async () => {
    await refusesEscape(() => import("./helpers/container-spread-attribute-escape.jsx"),
      'JSX: Expected "}" to end the spread attribute, found ")"');
  });

  test("is refused in a spread child", async () => {
    await refusesEscape(() => import("./helpers/container-spread-child-escape.jsx"),
      'JSX: Expected "}" to end the spread child, found ")"');
  });

  test("is refused in an element inside a fragment", async () => {
    await refusesEscape(() => import("./helpers/container-escape-in-fragment.jsx"),
      'JSX: Expected "}" to end the expression container, found ")"');
  });

  test("is refused around elements, in an element inside an attribute's value", async () => {
    await refusesEscape(() => import("./helpers/container-escape-in-attribute.jsx"),
      'JSX: Expected "}" to end the expression container, found ")"');
  });

  test("is refused when it ends in a comma", async () => {
    await refuses(() => import("./helpers/container-trailing-comma.jsx"), "in the expression container");
  });

  test("is refused when an attribute's value holds no expression", async () => {
    await refuses(() => import("./helpers/container-empty-attribute.jsx"),
      "JSX: Expected an expression in the value of attribute b");
  });

  test("is refused when a spread attribute holds no expression", async () => {
    await refuses(() => import("./helpers/container-empty-spread.jsx"),
      "JSX: Expected an expression in the spread attribute");
  });

  test("is refused where await reads as other tokens as a name than as an operator", async () => {
    await refuses(() => import("./helpers/container-await-tokens.jsx"),
      'reads as other tokens where "await" or "yield" is a name than where it is an operator');
  });
});

// These programs ran before the container check as well; the tests keep the
// check from refusing what a program may hold.
describe("brackets and commas inside the one expression", () => {
  const f = (...args) => args;

  test("stay in strings and templates", () => {
    const a = 1;
    const el = <p q={"}), ("} r={`${a}), (`}>{'), ('}{`${f(a, a)}]`}</p>;
    expect(el.props).toEqual({ q: "}), (", r: "1), (" });
    expect(el.children).toEqual(["), (", "1,1]"]);
  });

  test("stay in regular expressions and comments", () => {
    const el = (
      <p q={/\)/.source}>
        {/[)]/g.source /* ), ( */}
        {// ), (
          f(1, 2)}
      </p>
    );
    expect(el.props.q).toBe("\\)");
    expect(el.children).toEqual(["[)]", [1, 2]]);
  });

  test("stay in calls, arrays and objects", () => {
    const el = <p q={f(1, 2)} {...{ r: [3, 4] }}>{[5, 6]}{...[7, 8]}</p>;
    expect(el.props).toEqual({ q: [1, 2], r: [3, 4] });
    expect(el.children).toEqual([[5, 6], 7, 8]);
  });

  test("stay in nested elements and their containers", () => {
    const el = <p q={<b r={f(1, 2)}>), (</b>}>{<i>{"), ("}</i>}{f(<b />, <i />).length}</p>;
    expect(el.props.q.props.r).toEqual([1, 2]);
    expect(el.props.q.children).toEqual(["), ("]);
    expect(el.children[0].children).toEqual(["), ("]);
    expect(el.children[1]).toBe(2);
  });

  test("let an element go on as a member", () => {
    const el = <p q={<b r="s" />.props.r}>{<i />.tag}</p>;
    expect(el.props.q).toBe("s");
    expect(el.children).toEqual(["i"]);
  });
});
