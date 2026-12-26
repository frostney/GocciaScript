import { describe, expect, test } from "bun:test";
import { extractSourceTests, sourceTestLines } from "@/lib/playground-tests";

describe("extractSourceTests", () => {
  test("lists a plain test with its expect count", () => {
    expect(
      extractSourceTests(
        'test("plain", () => { expect(1).toBe(1); expect(2).toBe(2); });',
      ),
    ).toEqual([
      { name: "plain", suite: null, status: null, assertions: 2, exact: true },
    ]);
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
      { name: "x", suite: "s", status: "skip", assertions: 0, exact: true },
      { name: "y", suite: "s", status: null, assertions: 1, exact: true },
      { name: "z", suite: "off", status: "skip", assertions: 0, exact: true },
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
      { name: "o", suite: null, status: "only", assertions: 1, exact: true },
      { name: "s", suite: null, status: "skip", assertions: 0, exact: true },
      { name: "t", suite: null, status: "todo", assertions: 0, exact: true },
      {
        name: "e %i",
        suite: null,
        status: "skip",
        assertions: 1,
        exact: false,
      },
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
      {
        name: "each %i",
        suite: null,
        status: null,
        assertions: 1,
        exact: false,
      },
      {
        name: "for %i",
        suite: null,
        status: null,
        assertions: 1,
        exact: false,
      },
      { name: "runIf", suite: null, status: null, assertions: 0, exact: false },
      {
        name: "skipIf each %i",
        suite: null,
        status: null,
        assertions: 0,
        exact: false,
      },
      {
        name: "inner",
        suite: "suite %s",
        status: null,
        assertions: 1,
        exact: false,
      },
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
      {
        name: "after a comment",
        suite: null,
        status: null,
        assertions: 1,
        exact: true,
      },
    ]);
  });

  test("names every enclosing suite and marks titles the runner may change", () => {
    expect(
      extractSourceTests(
        [
          'describe("outer", () => {',
          '  describe.skip("inner", () => {',
          '    test("deep", () => {});',
          "  });",
          '  test("escaped \\" title", () => {});',
          "  test(`templated ${1}`, () => {});",
          "});",
        ].join("\n"),
      ),
    ).toEqual([
      {
        name: "deep",
        suite: "outer > inner",
        status: "skip",
        assertions: 0,
        exact: true,
      },
      {
        name: 'escaped \\" title',
        suite: "outer",
        status: null,
        assertions: 0,
        exact: false,
      },
      {
        name: "templated ${1}",
        suite: "outer",
        status: null,
        assertions: 0,
        exact: false,
      },
    ]);
  });

  test("reads tagged-template tables and parameters that destructure", () => {
    expect(
      extractSourceTests(
        [
          "test.each`",
          "  a | b",
          "  ${1} | ${2}",
          '`("template $a", ({ a, b }) => { expect(a).toBeLessThan(b); });',
          "describe.for`",
          "  n",
          "  ${1}",
          '`("suite $n", ({ n }) => {',
          '  test("in template suite", () => { expect(n).toBe(1); });',
          "});",
          'test("after", () => { expect(1).toBe(1); });',
        ].join("\n"),
      ),
    ).toEqual([
      {
        name: "template $a",
        suite: null,
        status: null,
        assertions: 1,
        exact: false,
      },
      {
        name: "in template suite",
        suite: "suite $n",
        status: null,
        assertions: 1,
        exact: false,
      },
      { name: "after", suite: null, status: null, assertions: 1, exact: true },
    ]);
  });
});

// Reports as GocciaTestRunner --output=json gives them, cut to what is read.
const nested = [
  'describe("O", () => {',
  '  describe("I", () => {',
  '    test("t1", () => { expect(1).toBe(2); });',
  '    test("t2", () => { expect(1).toBe(1); });',
  "  });",
  "});",
  'test("top", () => {});',
].join("\n");

describe("sourceTestLines", () => {
  test("fails the test the report names under its full suite path and passes the rest", () => {
    expect(
      sourceTestLines(extractSourceTests(nested), {
        ok: false,
        failed: 1,
        files: [
          {
            errorMessage: "",
            error: null,
            failedTests: ['Test "t1" in suite "O > I": Expected 1 to be 2'],
          },
        ],
      }),
    ).toEqual([
      { kind: "err", text: "FAIL O > I > t1 (1 assertions)" },
      { kind: "log", text: "PASS O > I > t2 (1 assertions)" },
      { kind: "log", text: "PASS top (0 assertions)" },
    ]);
  });

  test("gives no verdict after a failure that names no declared test", () => {
    const tests = extractSourceTests(
      'test("x", () => {});\nconst = 1;\ntest.skip("s", () => {});',
    );
    // a syntax error, a top-level throw, a hook's error and a failed .each row
    const reports = [
      {
        ok: false,
        failed: 1,
        files: [
          {
            errorMessage: "Expected variable name",
            error: { type: "SyntaxError", message: "Expected variable name" },
            failedTests: ["b.js: Expected variable name"],
          },
        ],
      },
      { ok: false, failed: 0, suiteErrors: 1, files: [{ failedTests: [] }] },
      {
        ok: false,
        failed: 1,
        files: [{ failedTests: ['Test "each 1": Expected 1 to be 2'] }],
      },
      { ok: false, files: [] },
    ];
    for (const report of reports) {
      expect(sourceTestLines(tests, report)).toEqual([
        { kind: "log", text: "— x (0 assertions)" },
        { kind: "log", text: "SKIP s (0 assertions)" },
      ]);
    }
  });

  test("gives no verdict to a test whose title or run is decided when the file runs", () => {
    expect(
      sourceTestLines(
        extractSourceTests(
          [
            'test.runIf(false)("conditional", () => {});',
            'test.each([[1]])("row %i", () => {});',
            'describe.each([["a"]])("suite %s", () => { test("in", () => {}); });',
            'test("plain", () => {});',
          ].join("\n"),
        ),
        { ok: true, failed: 0, files: [{ errorMessage: "", failedTests: [] }] },
      ),
    ).toEqual([
      { kind: "log", text: "— conditional (0 assertions)" },
      { kind: "log", text: "— row %i (0 assertions)" },
      { kind: "log", text: "— suite %s > in (0 assertions)" },
      { kind: "log", text: "PASS plain (0 assertions)" },
    ]);
  });

  test("skips the tests a .only leaves out, keeps todo and leaves out shared titles", () => {
    expect(
      sourceTestLines(
        extractSourceTests(
          [
            'test.only("focused", () => { expect(1).toBe(1); });',
            'test("left out", () => {});',
            'test.todo("later");',
            'test("same", () => {});',
            'test("same", () => {});',
          ].join("\n"),
        ),
        { ok: true, failed: 0, files: [{ errorMessage: "", failedTests: [] }] },
      ),
    ).toEqual([
      { kind: "log", text: "PASS focused [only] (1 assertions)" },
      { kind: "log", text: "SKIP left out (0 assertions)" },
      { kind: "log", text: "TODO later (0 assertions)" },
    ]);
  });
});
