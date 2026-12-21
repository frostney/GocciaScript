/*---
description: With traditional loops enabled, a for-in head whose target carries an assertion stays a for-in head when a semicolon follows inside its right operand
features: [types-as-comments, compat-for-in-loop, compat-traditional-for-loop]
---*/

describe("an assertion on a for-in target with traditional loops enabled", () => {
  test("a regular expression holding a semicolon in the right operand", () => {
    const keys: string[] = [];
    let key;
    for (key as string in /;/.exec(";").groups ?? { p: 1 }) keys.push(key);

    expect(keys).toEqual(["p"]);
  });

  test("an operator in the asserted type before that operand", () => {
    const keys: (string | undefined)[] = [];
    let key;
    for (key as string | undefined in /;/.exec(";").groups ?? { q: 1 }) keys.push(key);

    expect(keys).toEqual(["q"]);
  });

  test("satisfies before that operand", () => {
    const keys: string[] = [];
    let key;
    for (key satisfies string in /;/.exec(";").groups ?? { r: 1 }) keys.push(key);

    expect(keys).toEqual(["r"]);
  });
});
