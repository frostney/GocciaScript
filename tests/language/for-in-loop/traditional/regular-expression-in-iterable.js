/*---
description: With traditional loops enabled, a for-in head whose iterable holds a regular expression after await or after an if condition stays a for-in head
features: [compat-for-in-loop, compat-traditional-for-loop]
---*/

describe("a regular expression in a for-in head's iterable with traditional loops enabled", () => {
  test("after await, holding a semicolon", async () => {
    const keys = [];
    let key;
    for (key in await /a;b/.exec("a;b")) keys.push(key);

    expect(keys).toEqual(["0", "index", "input", "groups"]);
  });

  test("after an if condition in an arrow function, holding a semicolon", () => {
    const keys = [];
    const object = { a: 1 };
    let key;
    for (key in (() => { if (true) /;/.test(""); return object; })()) keys.push(key);

    expect(keys).toEqual(["a"]);
  });

  test("after an if condition, holding a bracket, before a semicolon", () => {
    const keys = [];
    const object = { a: 1 };
    let key;
    for (key in (() => { if (true) /[(]/.test("("); return object; })()) keys.push(key);
    ;

    expect(keys).toEqual(["a"]);
  });
});
