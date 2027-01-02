/*---
description: Non-strict code may use let as a parameter, catch parameter or function name, and in a binding pattern of one
features: [compat-function, compat-non-strict-mode]
---*/

test("let names a plain and a rest parameter of a non-strict function", () => {
  function plain(let) { return let + 1; }
  function rest(x, ...let) { return let.length + x; }
  expect(plain(1)).toBe(2);
  expect(rest(1, 2, 3)).toBe(3);
});

test("let names a rest parameter of a non-strict arrow", () => {
  const f = (...let) => let.length;
  expect(f(1, 2)).toBe(2);
});

test("let names a catch parameter, a function and a function expression", () => {
  let caught;
  try { throw 7; } catch (let) { caught = let; }
  expect(caught).toBe(7);
  function let() { return 1; }
  expect(let()).toBe(1);
  const f = function let() { return typeof let; };
  expect(f()).toBe("function");
});

test("let names a generator, an async and an async generator function expression", async () => {
  const numbers = function* let() { yield typeof let; };
  expect([...numbers()]).toEqual(["function"]);
  expect(numbers.name).toBe("let");
  const later = async function let() { return typeof let; };
  expect(await later()).toBe("function");
  expect(later.name).toBe("let");
  const stream = async function* let() { yield typeof let; };
  expect((await stream().next()).value).toBe("function");
  expect(stream.name).toBe("let");
});

test("a function expression named let in a default is read ahead as the parse reads it", () => {
  const f = (a = function* let() {} / 2, b = async function let() {} / 2, c = async function* let() {} / 2) => [a, b, c];
  expect(f()).toEqual([NaN, NaN, NaN]);
});

test("let names a parameter of a non-strict arrow function", async () => {
  const one = (let) => let + 1;
  const second = (x, let, y = let) => x + let + y;
  const given = (let = 4) => let;
  const bare = let => let * 2;
  const later = async (let) => let;
  const laterBare = async let => let + 2;
  expect([one(1), second(1, 2), given(), bare(3)]).toEqual([2, 5, 4, 6]);
  expect([await later(5), await laterBare(5)]).toEqual([5, 7]);
});

test("let names a binding in a pattern of a parameter", () => {
  const shorthand = ({ let }) => let;
  const defaulted = ({ let = 2 }, [other = let] = []) => [let, other];
  const nested = ({ a: { b: [let] } }) => let;
  const rest = ({ a, ...let }, [...others]) => [let, others];
  function declared([let], { x: let2 = let }) { return [let, let2]; }
  const method = { m({ let }) { return let; } };
  expect(shorthand({ let: 1 })).toBe(1);
  expect(defaulted({})).toEqual([2, 2]);
  expect(nested({ a: { b: [3] } })).toBe(3);
  expect(rest({ a: 1, b: 2 }, [3])).toEqual([{ b: 2 }, [3]]);
  expect(declared([4], {})).toEqual([4, 4]);
  expect(method.m({ let: 5 })).toBe(5);
});

// ES2026 §14.15.1 has no rule on the name, as none forbids `catch (let)`; V8
// refuses the patterns.
test("let names a binding in a pattern of a catch parameter", () => {
  let caught;
  try { throw { let: 7 }; } catch ({ let }) { caught = let; }
  expect(caught).toBe(7);
  try { throw [8]; } catch ([let]) { caught = let; }
  expect(caught).toBe(8);
});
