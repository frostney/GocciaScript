/*---
description: A `{` right after an expression container's or a template substitution's opening brace opens an object literal, whose `}` ends no statement, so a `/` after it divides and a `<` compares
features: [jsx]
---*/

const createElement = (tag, props, ...children) => [tag, props, ...children];
const f = () => 2;
const b = 1;
const c = 0;

// prettier-ignore
test("an object literal at the start of an attribute's value, a substitution and a child", () => {
  expect(<p a={{b: 1} / f(<q />) / 1} />).toEqual(["p", { a: NaN }]);
  expect(`${{a: 1} / f(<q />) / 1}`).toBe("NaN");
  expect(<p>{{b: 1} <b> c}</p>).toEqual(["p", null, false]);
});
