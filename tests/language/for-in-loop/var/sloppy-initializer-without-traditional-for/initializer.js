/*---
description: A for-in head's var initializer (Annex B.3.5) needs no traditional for loops
features: [compat-for-in-loop, compat-var, compat-non-strict-mode]
---*/

test("the initializer runs once, before the object expression", () => {
  let effects = 0;
  let iterations = 0;
  for (var a = (++effects, -1) in { x: 0, y: 1 }) {
    iterations += 1;
  }
  expect(effects).toBe(1);
  expect(iterations).toBe(2);
  expect(a).toBe("y");
});

test("an empty object leaves the initialized value", () => {
  for (var b = 7 in {});
  expect(b).toBe(7);
});

test("an initializer with a regular expression, a template and a parenthesized in keeps its value", () => {
  for (var c = (/a/).source + `${"b" in { b: 1 }}` in {});
  expect(c).toBe("atrue");
});

test("an in after a conditional's alternate is the for-in's", () => {
  for (var d = true ? 1 : 2 in { q: 1 });
  expect(d).toBe("q");
});

test("an arrow initializer may return a regular expression", () => {
  for (var e = () => { return /\(/; } in {});
  expect(e().source).toBe("\\(");
});

test("an arrow initializer may hold a regular expression right after an if condition", () => {
  for (var f = () => { if (true) /\(/; return 1; } in {});
  expect(f()).toBe(1);
});

test("an initializer may await a regular expression", async () => {
  const read = async () => {
    for (var g = await /\(/ in {});
    return g;
  };
  expect((await read()).source).toBe("\\(");
});

test("a member named return is an operand, so a slash after it divides", () => {
  const o = { return: 3 };
  for (var r = o.return / 3 in {});
  expect(r).toBe(1);
});

test("a sloppy binding named let may have an initializer", () => {
  for (var let = 7 in {});
  expect(let).toBe(7);
});
