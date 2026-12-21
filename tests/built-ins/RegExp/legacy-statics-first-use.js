/*---
description: RegExp's legacy statics keep the script's last match across the first use of a built-in set up on first use, whose set-up runs matches of its own
features: [RegExp, Temporal, URL, DOMException]
---*/

// RegExp.$1, lastMatch and the others as the script's last match left them
const statics = () => [RegExp.input, RegExp.lastMatch, RegExp.lastParen, RegExp.leftContext, RegExp.rightContext, RegExp.$1];

test("the first use of Temporal leaves the script's last match in RegExp's legacy statics", () => {
  /a(b)/.exec("xabz");
  expect(typeof Temporal.Now).toBe("object");
  expect(statics()).toEqual(["xabz", "ab", "b", "x", "z", "b"]);
});

test("the first use of URL leaves the script's last match", () => {
  /c(d)/.exec("cde");
  expect(typeof URL).toBe("function");
  expect(statics()).toEqual(["cde", "cd", "d", "", "e", "d"]);
});

test("the first error a build makes (atob's DOMException) leaves the script's last match", () => {
  /e(f)/.exec("efg");
  let name = "";
  try { atob("!"); } catch (e) { name = e.name; }
  expect(name).toBe("InvalidCharacterError");
  expect(statics()).toEqual(["efg", "ef", "f", "", "g", "f"]);
});
