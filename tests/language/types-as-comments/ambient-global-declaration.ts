/*---
description: declare global is skipped with its body, on the keyword's line or a later one
features: [types-as-comments]
---*/

describe("declare global with a body", () => {
  test("a body on the keyword's line is skipped", () => {
    let value = 0;
    declare global { interface Window { app: unknown } }
    value = 1;

    expect(value).toBe(1);
    expect(typeof Window).toBe("undefined");
  });

  test("a brace that starts the next line is the body", () => {
    const calls: string[] = [];
    declare global
    { interface Window { app: unknown } }
    calls.push("after");

    expect(calls).toEqual(["after"]);
    expect(typeof Window).toBe("undefined");
  });

  test("a body after a blank line is skipped", () => {
    let value = 0;
    declare global

    {
      interface Window { app: unknown }
    }
    value = 2;

    expect(value).toBe(2);
  });

  test("a body after a comment is skipped", () => {
    let value = 0;
    declare global /* the body */ { interface Window { app: unknown } }
    value = 3;

    expect(value).toBe(3);
  });

  test("a body after a line comment is skipped", () => {
    let value = 0;
    declare global // the body
    { interface Window { app: unknown } }
    value = 4;

    expect(value).toBe(4);
  });

  test("a statement on the line of the body's closing brace runs", () => {
    let value = 0;
    declare global { interface Window { app: unknown } } value = 5;

    expect(value).toBe(5);
  });

  test("a block after the body runs", () => {
    const calls: string[] = [];
    declare global { interface Window { app: unknown } }
    { calls.push("block"); }

    expect(calls).toEqual(["block"]);
  });
});

describe("global as a name", () => {
  test("a variable may be named global", () => {
    const global = 1;

    expect(global).toBe(1);
  });

  test("declare and global as statements of their own read two variables", () => {
    const declare = 2;
    const global = 3;
    declare;
    global;

    expect(declare + global).toBe(5);
  });
});
