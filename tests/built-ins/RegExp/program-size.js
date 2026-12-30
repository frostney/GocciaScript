/*---
description: A regular expression whose compiled program does not fit the VM's operands is a SyntaxError, and one with a million choices needs no native stack for them
features: [RegExp, Goccia]
---*/

// The VM encodes an instruction as an 8-bit opcode and a 24-bit operand, so a
// program can hold 16,777,215 instructions and a lookaround can end at most
// 8,388,607 instructions in. A larger pattern used to compile with truncated
// jump targets and return wrong results; it is now a SyntaxError. (ECMA-262
// sets no size limit, and Node.js accepts these patterns: the error is this
// engine's limit, reported instead of a wrong answer, so a pattern Node.js
// accepts can be a SyntaxError here.)
//
// Each pattern compiles to millions of instructions (tens of MB), more than a
// 32-bit process running parallel test workers can spare, so the tests run
// on 64-bit targets only.
const is64Bit = typeof Goccia !== "undefined" &&
  ["x86_64", "aarch64", "powerpc64"].includes(Goccia.build.arch);

describe.runIf(is64Bit)("regular expression program size", () => {
  // (?:a{1000}){16777}a{212} compiles to exactly 16,777,215 instructions.
  test("a program of exactly 16,777,215 instructions compiles and matches", () => {
    expect(new RegExp("(?:a{1000}){16777}a{212}").test("b")).toBe(false);
  });

  test("a program of 16,777,216 instructions is a SyntaxError", () => {
    expect(() => new RegExp("(?:a{1000}){16777}a{213}")).toThrow(SyntaxError);
  });

  test("a jump target past 16,777,215 is a SyntaxError, not a truncated target", () => {
    expect(() => new RegExp("(?:a{1000}){17000}|b")).toThrow(SyntaxError);
    expect(() => new RegExp("b|(?:a{1000}){17000}")).toThrow(SyntaxError);
  });

  // An alternation shifts the lookahead's end target by one instruction:
  // a{604} puts it at 8,388,608, one past the largest lookaround target.
  test("a lookaround ending at 8,388,607 matches and one past it is a SyntaxError", () => {
    expect(new RegExp("(?=(?:a{1000}){8388}a{603})|b").test("b")).toBe(true);
    expect(() => new RegExp("(?=(?:a{1000}){8388}a{604})|b")).toThrow(SyntaxError);
  });

  test("a quantified lookaround copied past 8,388,607 is a SyntaxError", () => {
    expect(() => new RegExp("(?:(?=a)a{1000}){8400}|b")).toThrow(SyntaxError);
  });
});

// Each item compiles to a split, a choice between two ways on. The passes that
// look for a pattern's possible starts used to recurse at each split, so
// 1,500,000 of them overflowed the 64 MiB stack a test file runs on (#2824).
// A 32-bit process has less memory, and WebAssembly a smaller stack too, which
// 300,000 items overflowed.
const gcStress = typeof Goccia !== "undefined" && Goccia.build.gcStress;
describe.skipIf(gcStress)("a pattern with a split for each of its items", () => {
  const ITEMS = is64Bit ? 1500000 : 300000;

  test.each(["a?", "a*", "a??", "(?:a)?", "a{0,1}", "ab|"])("%s repeated, then b", (item) => {
    const re = new RegExp(item.repeat(ITEMS) + "b");
    expect(re.exec("cb").index).toBe(1);
    expect(re.test("c")).toBe(false);
  });

  // An item with a lookahead takes more instructions: a program holds no 1,400,000 of them.
  test("an optional lookahead repeated, then b", () => {
    const re = new RegExp("(?=a)?".repeat(is64Bit ? 1300000 : 300000) + "b");
    expect(re.exec("cb").index).toBe(1);
  });

  // Matching this one takes more steps than the engine allows.
  test("an optional character class repeated compiles", () => {
    expect(new RegExp("[ab]?".repeat(ITEMS) + "b")).toBeInstanceOf(RegExp);
  });

  test("^ in each of them still matches at the start only", () => {
    const re = new RegExp("^a|".repeat(ITEMS) + "^b");
    expect(re.test("b")).toBe(true);
    expect(re.test("cb")).toBe(false);
  });

  test("^ under the m flag in each of them still matches after a line break", () => {
    const re = new RegExp("^a|".repeat(ITEMS) + "^b", "m");
    expect(re.exec("c\nb").index).toBe(2);
    expect(re.test("cb")).toBe(false);
  });
});
