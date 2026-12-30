/*---
description: A line break ends an arrow function whose concise body ends in an asserted type before a line that starts with a call or a member access, and one with a block body before a type parameter list
features: [arrow-function]
---*/

test("a ( or [ line after a concise body that ends in a type is a statement of its own", () => {
  const seen: unknown[] = [];
  const f = () => seen as unknown
  (seen.push("group"))
  const g = () => seen satisfies unknown
  [1, 2].forEach((x) => seen.push(x))
  expect([typeof f, typeof g, ...seen]).toEqual(["function", "function", "group", 1, 2]);
});

test("a [ line after such a field is a member with a computed name", () => {
  class C {
    a = () => 1 as number
    ["k"] = 2
    b: () => void = () => {}
    *m() { yield 3; }
  }
  const c = new C();
  expect([Object.keys(c).join(), c.a(), ...c.m()]).toEqual(["a,k,b", 1, 3]);
});

test("a line that starts with a generic arrow function is a statement of its own", () => {
  const seen: string[] = [];
  let run: (() => void) | undefined;
  const f = () => {}
  <T>(x: T) => x
  run = () => { seen.push("ran"); }
  <T>(x: T) => x
  run();
  expect([typeof f, ...seen]).toEqual(["function", "ran"]);
});
