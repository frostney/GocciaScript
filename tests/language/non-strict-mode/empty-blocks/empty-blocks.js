/*---
description: Empty blocks, which the front end reads without a statement list of their own, behave as ES2026 §14.2 says beside the statements around them
features: [compat-function, compat-label, compat-non-strict-mode, compat-var, unsafe-function-constructor]
---*/

describe("empty blocks", () => {
  test("a function body of empty blocks runs and returns undefined", () => {
    expect(new Function("{}")()).toBeUndefined();
    expect(new Function("{}{}{}")()).toBeUndefined();
    expect(new Function("{}".repeat(4096))()).toBeUndefined();
    expect(new Function("{}".repeat(4096) + "return 1;")()).toBe(1);
  });

  test("a statement between empty blocks runs in order", () => {
    expect(new Function("var a = []; {} a.push(1); {} { {} a.push(2); {} } {} return a;")()).toEqual([1, 2]);
  });

  test("a var in a block among empty blocks is hoisted", () => {
    expect(new Function("{} { {} var hoisted = 6; } {} return hoisted;")()).toBe(6);
    expect(new Function("var before = typeof hoisted; {} { {} var hoisted; } return before;")()).toBe("undefined");
  });

  test("a function in a block among empty blocks gets its Annex B var", () => {
    expect(new Function("{} { {} function annexB() { return 7; } } {} return annexB();")()).toBe(7);
  });

  test("a lexical name declared twice beside empty blocks is still an early error", () => {
    expect(() => new Function("{} let twice; {} let twice;")).toThrow(SyntaxError);
    expect(() => new Function("{ let inner; {} let inner; }")).toThrow(SyntaxError);
    expect(() => new Function("let shadowed; { {} { var shadowed; } }")).toThrow(SyntaxError);
  });

  test("the same name in separate blocks beside empty ones is no error", () => {
    expect(new Function("{} let d = 1; { {} let d = 2; } return d;")()).toBe(1);
  });

  test("an unclosed block is a SyntaxError, empty or not", () => {
    expect(() => new Function("{")).toThrow(SyntaxError);
    expect(() => new Function("{ {}")).toThrow(SyntaxError);
    expect(() => new Function("{} {")).toThrow(SyntaxError);
  });

  test("a labelled empty block runs, and a break out of a labelled block goes on after it", () => {
    expect(new Function("label: {} return 8;")()).toBe(8);
    expect(new Function("label: { break label; } return 9;")()).toBe(9);
  });
});
