/*---
description: In non-strict code let written with an escape names all that the word may name but a lexical binding
features: [compat-non-strict-mode, compat-function, compat-var, compat-label, compat-for-in-loop, compat-traditional-for-loop]
---*/

test("names a var, with the escape in any letter", () => {
  var \u006cet = 1;
  expect(let).toBe(1);
  var l\u0065t = 2;
  expect(let).toBe(2);
  var le\u0074 = 3;
  expect(let).toBe(3);
  var l\u{65}t = 4;
  expect(let).toBe(4);
  expect(l\u0065t).toBe(4);
});

test("names a var with no initializer and a later declarator", () => {
  var l\u0065t;
  expect(let).toBeUndefined();
  var a = 1, l\u0065t = 2;
  expect(a + let).toBe(3);
});

test("names a var in a destructuring pattern", () => {
  var [l\u0065t] = [1];
  expect(let).toBe(1);
  var { a: l\u0065t } = { a: 2 };
  expect(let).toBe(2);
  var { l\u0065t } = { let: 3 };
  expect(let).toBe(3);
  var [...l\u0065t] = [4, 5];
  expect(let).toEqual([4, 5]);
  var [[l\u0065t = 6]] = [[]];
  expect(let).toBe(6);
});

test("names a var in a for-of, a for-in and a for(;;) head", () => {
  const seen = [];
  for (var l\u0065t of [1, 2]) seen.push(let);
  for (var [l\u0065t] of [[3]]) seen.push(let);
  for (var l\u0065t in { a: 0 }) seen.push(let);
  for (var [l\u0065t] in { bc: 0 }) seen.push(let);
  for (var l\u0065t = 4; let < 6; let++) seen.push(let);
  for (var [l\u0065t] = [6]; let < 7; let++) seen.push(let);
  expect(seen).toEqual([1, 2, 3, "a", "b", 4, 5, 6]);
});

test("names a function and a function expression", () => {
  function l\u0065t() { return 1; }
  expect(let()).toBe(1);
  const f = function l\u0065t() { return typeof let; };
  expect(f()).toBe("function");
});

test("names a parameter", () => {
  function plain(l\u0065t) { return let + 1; }
  function withDefault(l\u0065t = 2) { return let; }
  function rest(...l\u0065t) { return let.length; }
  function inPattern([l\u0065t], { a: b }) { return let + b; }
  const arrow = (l\u0065t) => let * 2;
  const bare = l\u0065t => let * 3;
  const arrowPattern = ({ a: l\u0065t }) => let;
  expect(plain(1)).toBe(2);
  expect(withDefault()).toBe(2);
  expect(rest(1, 2, 3)).toBe(3);
  expect(inPattern([1], { a: 2 })).toBe(3);
  expect(arrow(2)).toBe(4);
  expect(bare(2)).toBe(6);
  expect(arrowPattern({ a: 7 })).toBe(7);
});

test("names a catch parameter", () => {
  let caught;
  try { throw 7; } catch (l\u0065t) { caught = let; }
  expect(caught).toBe(7);
});

test("names a label", () => {
  let sum = 0;
  l\u0065t: for (const x of [1, 2]) {
    sum += x;
    break l\u0065t;
  }
  expect(sum).toBe(1);
});

test("names a property, a method and a class member", () => {
  const o = { l\u0065t: 1 };
  const m = { l\u0065t() { return 2; } };
  class C {
    l\u0065t() { return 3; }
    static l\u0065t = 4;
  }
  expect(o.let).toBe(1);
  expect(o.l\u0065t).toBe(1);
  expect(m.let()).toBe(2);
  expect(new C().let()).toBe(3);
  expect(C.let).toBe(4);
});

test("is a key in a lexical pattern, and the variable a default value reads", () => {
  var let = 5;
  const { l\u0065t: a } = { let: 1 };
  const [b = l\u0065t] = [];
  const { c = l\u0065t + 1 } = {};
  expect([a, b, c]).toEqual([1, 5, 6]);
});

test("is the variable where it is read and assigned", () => {
  var let = 1;
  l\u0065t = 2;
  expect(l\u0065t + 1).toBe(3);
  [l\u0065t] = [4];
  expect(let).toBe(4);
  ({ a: l\u0065t } = { a: 5 });
  expect(let).toBe(5);
});
