/*---
description: typed annotations on unsupported function syntax follow warning-mode function fallback
features: [types-as-comments, parser-warnings, unsupported-features]
---*/

test("typed function declaration is skipped", () => {
  let x = 1;

  function foo<T>(value: T): T {
    x = 99;
    return value;
  }

  expect(x).toBe(1);
  expect(typeof foo).toBe("undefined");
});

test("typed function declaration with object return type is skipped", () => {
  let x = 1;

  function foo(): { value: number } {
    x = 99;
    return { value: 1 };
  }

  expect(x).toBe(1);
  expect(typeof foo).toBe("undefined");
});

test("typed function declaration with division in object return type computed key keeps following statement", () => {
  let a = 4;
  let b = 2;
  let ran = "before";

  function foo(): { [a / b]: number } {
    ran = "inside";
    return {};
  }
  ran = "after";

  expect(ran).toBe("after");
});

test("typed function declaration with division assignment in object return type computed key keeps following statement", () => {
  let a = 4;
  let b = 2;
  let ran = "before";

  function foo(): { [a /= b]: number } {
    ran = "inside";
    return {};
  }
  ran = "after";

  expect(ran).toBe("after");
});

test("typed function declaration with less-than in function return type default keeps following statement", () => {
  let a = 4;
  let b = 2;
  let ran = "before";

  function foo(): (x = a < b) => number {
    ran = "inside";
    return () => 1;
  }
  ran = "after";

  expect(ran).toBe("after");
});

test("typed function declaration with division in function return type default keeps following statement", () => {
  let a = 4;
  let b = 2;
  let ran = "before";

  function foo(): (x = a / b) => number {
    ran = "inside";
    return () => 1;
  }
  ran = "after";

  expect(ran).toBe("after");
});

test("typed function declaration with division in parameter type computed key keeps following statement", () => {
  let a = 4;
  let b = 2;
  let ran = "before";

  function foo(h: ({ [a / b]: z }) => number) {
    ran = "inside";
    return 1;
  }
  ran = "after";

  expect(ran).toBe("after");
});

test("typed function declaration with division in parameter type default keeps following statement", () => {
  let a = 4;
  let b = 2;
  let ran = "before";

  function foo(h: (x = a / b) => number) {
    ran = "inside";
    return 1;
  }
  ran = "after";

  expect(ran).toBe("after");
});

test("typed function declaration with division assignment in parameter type default keeps following statement", () => {
  let a = 4;
  let b = 2;
  let ran = "before";

  function foo(h: (x = a /= b) => number) {
    ran = "inside";
    return 1;
  }
  ran = "after";

  expect(ran).toBe("after");
});

test("typed function expression evaluates to undefined", () => {
  const fn = function <T>(value: T): T {
    return value;
  };

  expect(fn).toBe(undefined);
});

test("typed function expression with object return type evaluates to undefined", () => {
  const fn = function (): { value: number } {
    return { value: 1 };
  };

  expect(fn).toBe(undefined);
});

test("skipped function declaration with regular expression after if header keeps following statement", () => {
  let ran = "before";

  function f(s) {
    if (s) /}/.test(s);
    return 1;
  }
  ran = "after";

  expect(ran).toBe("after");
});

test("skipped function declaration with regular expression after block keeps following statement", () => {
  let ran = "before";

  function f(s) {
    { const k = 1; } /}/.test(s);
    return 1;
  }
  ran = "after";

  expect(ran).toBe("after");
});

test("skipped async function declaration with regular expression after while header keeps following statement", () => {
  let ran = "before";

  async function f(s) {
    while (s) /}/.test(s);
    return 1;
  }
  ran = "after";

  expect(ran).toBe("after");
});

test("skipped function expression with regular expression after for header evaluates to undefined", () => {
  const fn = function (s) {
    for (let i = 0; i < 1; i++) /"/.test(s);
    return 1;
  };

  expect(fn).toBe(undefined);
});
