import { describe, expect, test } from "bun:test";
import { extractSourceTests } from "@/lib/playground-tests";

describe("extractSourceTests", () => {
  test("lists a plain test with its expect count", () => {
    expect(
      extractSourceTests(
        'test("plain", () => { expect(1).toBe(1); expect(2).toBe(2); });',
      ),
    ).toEqual([{ name: "plain", suite: null, status: null, assertions: 2 }]);
  });

  test("names a test's suite and takes the suite's status", () => {
    expect(
      extractSourceTests(
        [
          'describe("s", () => {',
          '  it.skip("x", () => {});',
          "  test('y', () => { expect(1).toBe(1); });",
          "});",
          'describe.skip("off", () => {',
          '  test("z", () => {});',
          "});",
        ].join("\n"),
      ),
    ).toEqual([
      { name: "x", suite: "s", status: "skip", assertions: 0 },
      { name: "y", suite: "s", status: null, assertions: 1 },
      { name: "z", suite: "off", status: "skip", assertions: 0 },
    ]);
  });

  test("reads the only, skip and todo modifiers", () => {
    expect(
      extractSourceTests(
        [
          'test.only("o", () => { expect(1).toBe(1); });',
          'test.skip("s", () => {});',
          'test.todo("t");',
          "test.skip.each([[1]])(`e %i`, (n) => { expect(n).toBe(1); });",
        ].join("\n"),
      ),
    ).toEqual([
      { name: "o", suite: null, status: "only", assertions: 1 },
      { name: "s", suite: null, status: "skip", assertions: 0 },
      { name: "t", suite: null, status: "todo", assertions: 0 },
      { name: "e %i", suite: null, status: "skip", assertions: 1 },
    ]);
  });

  test("reads the title after .each, .for, .runIf and .skipIf chains", () => {
    expect(
      extractSourceTests(
        [
          'test.each([[1, 2], [3, f(4)]])("each %i", (a) => { expect(a).toBeTruthy(); });',
          'test.for([1, 2])("for %i", (n) => { expect(n).toBeTruthy(); });',
          'test.runIf(true)("runIf", () => {});',
          'test.skipIf(false).each([[1]])("skipIf each %i", () => {});',
          'describe.each([["a"]])("suite %s", (name) => {',
          '  test("inner", () => { expect(name).toBe("a"); });',
          "});",
        ].join("\n"),
      ),
    ).toEqual([
      { name: "each %i", suite: null, status: null, assertions: 1 },
      { name: "for %i", suite: null, status: null, assertions: 1 },
      { name: "runIf", suite: null, status: null, assertions: 0 },
      { name: "skipIf each %i", suite: null, status: null, assertions: 0 },
      { name: "inner", suite: "suite %s", status: null, assertions: 1 },
    ]);
  });

  test("skips a comment before the title and ignores calls in comments and strings", () => {
    expect(
      extractSourceTests(
        [
          '// test("commented", () => {});',
          'const text = "test(\\"in a string\\", () => {})";',
          'test(/* a comment */ "after a comment", () => { expect(text).toBeTruthy(); });',
        ].join("\n"),
      ),
    ).toEqual([
      { name: "after a comment", suite: null, status: null, assertions: 1 },
    ]);
  });
});
