/*---
description: An as or satisfies assertion on a for-in target is erased, and the loop assigns each key to the target under it
features: [types-as-comments, compat-for-in-loop]
---*/

describe("an assertion on a for-in target", () => {
  test("as on a variable", () => {
    const keys: string[] = [];
    let key;
    for (key as any in { p: 1, q: 2 }) keys.push(key);

    expect(keys).toEqual(["p", "q"]);
  });

  test("satisfies on a variable", () => {
    const keys: string[] = [];
    let key;
    for (key satisfies string in { p: 1, q: 2 }) keys.push(key);

    expect(keys).toEqual(["p", "q"]);
  });

  test("as on a member", () => {
    const box = { key: "" };
    for (box.key as string in { r: 1 });

    expect(box.key).toBe("r");
  });

  test("the right operand is not part of the type", () => {
    const source = { s: 1 };
    const other = { t: 2 };
    const keys: string[] = [];
    let key;
    for (key as string in true ? source : other) keys.push(key);

    expect(keys).toEqual(["s"]);
  });
});
