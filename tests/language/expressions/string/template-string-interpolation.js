/*---
description: Template literal interpolation support
features: [template-literals, template-interpolation]
---*/

test("template literal interpolation", () => {
  const name = "world";
  const greeting = `Hello ${name}!`;
  expect(greeting).toBe("Hello world!");

  const x = 5;
  const y = 10;
  const math = `${x} + ${y} = ${x + y}`;
  expect(math).toBe("5 + 10 = 15");
});

test("a substitution is converted before the next one is evaluated", () => {
  const log = [];
  const part = (name) => ({ toString() { log.push("string " + name); return name; } });
  const get = (name) => { log.push("get " + name); return part(name); };
  expect(`${get("a")}${get("b")}-${get("c")}`).toBe("ab-c");
  expect(log).toEqual(["get a", "string a", "get b", "string b", "get c", "string c"]);
});

test("a template of substitutions alone is a string", () => {
  expect(`${1}`).toBe("1");
  expect(`${1}${2}`).toBe("12");
  expect(`${""}${""}`).toBe("");
  expect(`${null}${undefined}${true}`).toBe("nullundefinedtrue");
  expect(`${{ toString: () => "object", valueOf: () => 1 }}`).toBe("object");
  expect(() => `${Symbol("s")}`).toThrow(TypeError);
  expect(() => `text ${Symbol("s")}`).toThrow(TypeError);
});

test("a template assigned to a variable it reads uses the old value", () => {
  let text = "a";
  text = `${text}${text}b`;
  expect(text).toBe("aab");
  text = `<${text}|${(text = "c")}|${text}>`;
  expect(text).toBe("<aab|c|c>");
});

test("a number is substituted in decimal", () => {
  const texts = [
    [0, "0"], [9, "9"], [10, "10"], [1023, "1023"], [1024, "1024"], [-0, "0"], [-1, "-1"], [-10, "-10"],
    [2147483647, "2147483647"], [-2147483648, "-2147483648"], [2147483648, "2147483648"], [1e21, "1e+21"], [1.5, "1.5"],
  ];
  for (const [value, text] of texts) {
    expect(`${value}`).toBe(text);
    expect(`<${value}>`).toBe("<" + text + ">");
  }
});
