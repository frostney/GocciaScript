/*---
description: declare global with a body is skipped as before, and one with no body ends before the closing brace of its block
features: [types-as-comments]
---*/

let afterExport = 0;
export declare global { interface Window { app: unknown } }
afterExport = 1;

describe("declare global with a body, unchanged", () => {
  test("a body on the keyword's line is still skipped", () => {
    let value = 0;
    declare global { interface Window { app: unknown } }
    value = 1;

    expect(value).toBe(1);
    expect(typeof Window).toBe("undefined");
  });

  test("a brace that starts the next line is still the body", () => {
    const calls: string[] = [];
    declare global
    { interface Window { app: unknown } }
    calls.push("after");

    expect(calls).toEqual(["after"]);
    expect(typeof Window).toBe("undefined");
  });

  test("statements in the body still do not run", () => {
    const calls: string[] = [];
    declare global { calls.push("in body"); }
    calls.push("after");

    expect(calls).toEqual(["after"]);
  });

  test("a body after a blank line is still skipped", () => {
    let value = 0;
    declare global

    {
      interface Window { app: unknown }
    }
    value = 2;

    expect(value).toBe(2);
  });

  test("a body after a comment is still skipped", () => {
    let value = 0;
    declare global /* the body */ { interface Window { app: unknown } }
    value = 3;

    expect(value).toBe(3);
  });

  test("a body after a line comment is still skipped", () => {
    let value = 0;
    declare global // the body
    { interface Window { app: unknown } }
    value = 4;

    expect(value).toBe(4);
  });

  test("a statement on the line of the body's closing brace still runs", () => {
    let value = 0;
    declare global { interface Window { app: unknown } } value = 5;

    expect(value).toBe(5);
  });

  test("a block after the body still runs", () => {
    const calls: string[] = [];
    declare global { interface Window { app: unknown } }
    { calls.push("block"); }

    expect(calls).toEqual(["block"]);
  });
});

describe("declare global with no body and a semicolon, unchanged", () => {
  test("a semicolon still ends it", () => {
    let value = 0;
    declare global; value = 1;

    expect(value).toBe(1);
  });

  test("a semicolon on the next line still ends it", () => {
    let value = 0;
    declare global
    ;
    value = 2;

    expect(value).toBe(2);
  });

  test("a block after the semicolon is still a block, not a body", () => {
    const calls: string[] = [];
    declare global;
    { calls.push("block"); }

    expect(calls).toEqual(["block"]);
  });

});

describe("declare global with no body before a closing brace", () => {
  test("the closing brace of a block ends it", () => {
    const calls: string[] = [];
    { calls.push("in"); declare global }
    calls.push("after");

    expect(calls).toEqual(["in", "after"]);
  });

  test("a closing brace on the next line ends it", () => {
    const calls: string[] = [];
    {
      calls.push("in");
      declare global
    }
    calls.push("after");

    expect(calls).toEqual(["in", "after"]);
  });

  test("the closing brace of a function body ends it", () => {
    const calls: string[] = [];
    const f = () => { calls.push("in"); declare global };
    f();
    calls.push("after");

    expect(calls).toEqual(["in", "after"]);
  });

  test("the closing brace of a static block ends it", () => {
    const calls: string[] = [];
    class Holder { static { calls.push("in"); declare global } }
    calls.push("after");

    expect(typeof Holder).toBe("function");
    expect(calls).toEqual(["in", "after"]);
  });

  test("the closing brace of a switch ends it", () => {
    const calls: string[] = [];
    switch (1) { case 1: calls.push("in"); declare global }
    calls.push("after");

    expect(calls).toEqual(["in", "after"]);
  });
});

describe("export declare global, unchanged", () => {
  test("a body after export declare global is still skipped", () => {
    expect(afterExport).toBe(1);
  });
});

describe("global as a name, unchanged", () => {
  test("a variable may still be named global", () => {
    const global = 1;

    expect(global).toBe(1);
  });

  test("declare and global as statements of their own still read two variables", () => {
    const declare = 2;
    const global = 3;
    declare;
    global;

    expect(declare + global).toBe(5);
  });

  test("declare on one line and global on the next still read two variables", () => {
    const declare = 2;
    const global = 3;
    declare
    global;

    expect(declare + global).toBe(5);
  });
});
