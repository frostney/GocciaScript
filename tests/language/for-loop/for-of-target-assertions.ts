/*---
description: With traditional for loops enabled, a for-of head whose target carries an assertion is still read as a for-of head, whatever operators its type holds, and a traditional loop whose initializer asserts its target still runs
features: [types-as-comments, for-of, compat-traditional-for-loop]
---*/

describe("a for-of target's assertion with traditional for loops enabled", () => {
  test("a union type before a regular expression", () => {
    const seen: string[] = [];
    let item;
    for (item as string | undefined of /;/.exec(";")) seen.push(item);

    expect(seen).toEqual([";"]);
  });

  test("a function type before a regular expression", () => {
    let item;
    for (item as () => void of /;/.exec(";"));

    expect(item).toBe(";");
  });

  test("a type query before a regular expression", () => {
    const sample = "";
    let item;
    for (item as typeof sample of /;/.exec(";"));

    expect(item).toBe(";");
  });

  test("type arguments before a regular expression", () => {
    let item;
    for (item as Array<string> of /;/.exec(";"));

    expect(item).toBe(";");
  });

  test("void before a regular expression", () => {
    let item;
    for (item as void of /;/.exec(";"));

    expect(item).toBe(";");
  });

  test("satisfies with a union type before a regular expression", () => {
    let item;
    for (item satisfies string | undefined of /;/.exec(";"));

    expect(item).toBe(";");
  });
});

describe("a traditional for loop whose initializer asserts its target", () => {
  test("the loop runs to its condition", () => {
    const seen: number[] = [];
    let index;
    for (index as number = 0; index < 2; index++) seen.push(index);

    expect(seen).toEqual([0, 1]);
  });

  test("an operand named of in the condition", () => {
    const of = 3;
    const seen: number[] = [];
    let index;
    for (index as number = 1; index < of; index++) seen.push(index);

    expect(seen).toEqual([1, 2]);
  });

  test("an operand named of in the initializer", () => {
    const of = 3;
    const seen: number[] = [];
    let index;
    for (index as number = of; index < 5; index++) seen.push(index);

    expect(seen).toEqual([3, 4]);
  });
});
