import { describe, expect, test } from "bun:test";
import {
  extractSourceTests,
  readSourceTests,
  sourceTestLines,
} from "@/lib/playground-tests";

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

// Reports as GocciaTestRunner --output=json gives them for each source, cut
// to what is read. X fails.
const X = "expect(1).toBe(2)";
const linesFor = (
  source: string,
  report: Parameters<typeof sourceTestLines>[1],
) => sourceTestLines(readSourceTests(source), report);

describe("sourceTestLines", () => {
  test("gives every verdict when the run registered exactly the declared tests", () => {
    expect(
      linesFor(
        `test("a", () => {}); test.skip("s", () => {}); test.todo("t"); test("f", () => { ${X}; });`,
        {
          ok: false,
          totalTests: 4,
          skipped: 2,
          failed: 1,
          files: [
            { errorMessage: "", failedTests: ['Test "f": Expected 1 to be 2'] },
          ],
        },
      ),
    ).toEqual([
      { kind: "log", text: "PASS a (0 assertions)" },
      { kind: "log", text: "SKIP s (0 assertions)" },
      { kind: "log", text: "TODO t (0 assertions)" },
      { kind: "err", text: "FAIL f (1 assertions)" },
    ]);
  });

  test("names a failed test by its full suite path", () => {
    expect(
      linesFor(
        `describe("O", () => { describe("I", () => { test("t1", () => { ${X}; }); test("t2", () => {}); }); }); test("top", () => {});`,
        {
          ok: false,
          totalTests: 3,
          skipped: 0,
          failed: 1,
          files: [
            {
              errorMessage: "",
              failedTests: ['Test "t1" in suite "O > I": Expected 1 to be 2'],
            },
          ],
        },
      ),
    ).toEqual([
      { kind: "err", text: "FAIL O > I > t1 (1 assertions)" },
      { kind: "log", text: "PASS O > I > t2 (0 assertions)" },
      { kind: "log", text: "PASS top (0 assertions)" },
    ]);
  });

  test("names a failed test in a suite with an empty name as the runner does", () => {
    expect(
      linesFor(
        `describe("", () => { test("f", () => { ${X}; }); }); describe("O", () => { describe("", () => { test("g", () => { ${X}; }); }); });`,
        {
          ok: false,
          totalTests: 2,
          skipped: 0,
          failed: 2,
          files: [
            {
              errorMessage: "",
              failedTests: [
                'Test "f": Expected 1 to be 2',
                'Test "g" in suite "O > ": Expected 1 to be 2',
              ],
            },
          ],
        },
      ),
    ).toEqual([
      { kind: "err", text: "FAIL f (1 assertions)" },
      { kind: "err", text: "FAIL O >  > g (1 assertions)" },
    ]);
  });

  test("gives no verdict after a failure that names no one declared test", () => {
    const source =
      'test("x", () => {});\nconst = 1;\ntest.skip("s", () => {});';
    // a syntax error, a suite's error, a failed .each row and a failed run
    // with no failure listed
    const reports = [
      {
        ok: false,
        totalTests: 1,
        failed: 1,
        files: [
          {
            errorMessage: "Expected variable name",
            error: { type: "SyntaxError", message: "Expected variable name" },
            failedTests: ["b.js: Expected variable name"],
          },
        ],
      },
      { ok: false, totalTests: 2, skipped: 1, suiteErrors: 1, files: [] },
      {
        ok: false,
        totalTests: 2,
        skipped: 1,
        failed: 1,
        files: [{ failedTests: ['Test "each 1": Expected 1 to be 2'] }],
      },
      { ok: false, files: [] },
    ];
    for (const report of reports) {
      expect(linesFor(source, report)).toEqual([
        { kind: "log", text: "— x (0 assertions)" },
        { kind: "log", text: "— s (0 assertions)" },
      ]);
    }
    // a failure that two declared titles' prefixes fit: `a` and `a": x`
    expect(
      linesFor(`test('a": x', () => { ${X}; }); test("a", () => {});`, {
        ok: false,
        totalTests: 2,
        skipped: 0,
        failed: 1,
        files: [{ failedTests: ['Test "a": x": Expected 1 to be 2'] }],
      }),
    ).toEqual([
      { kind: "log", text: '— a": x (1 assertions)' },
      { kind: "log", text: "— a (0 assertions)" },
    ]);
  });

  test("gives no verdict when the run's counts or the titles may differ from the source", () => {
    const passed = { ok: true, failed: 0, files: [{ failedTests: [] }] };
    const cases: [string, number, number, string[]][] = [
      // a test the run never registers
      [
        `if (false) { test("never", () => { ${X}; }); } test("a", () => {});`,
        1,
        0,
        ["— never (1 assertions)", "— a (0 assertions)"],
      ],
      // a .only the run never registers
      [
        `if (false) { test.only("o", () => {}); } test("q", () => {});`,
        1,
        0,
        ["— o [only] (0 assertions)", "— q (0 assertions)"],
      ],
      // a .only whose title is no literal focuses the run
      [
        `const t = "a"; test.only(t, () => {}); test("b", () => {});`,
        2,
        1,
        ["— b (0 assertions)"],
      ],
      // a title joined to more text
      [
        'test("a" + "b", () => {}); test("c", () => {});',
        2,
        0,
        ["— a (0 assertions)", "— c (0 assertions)"],
      ],
      // titles filled or runs decided when the file runs
      [
        'test.runIf(false)("conditional", () => {}); test.each([[1]])("row %i", () => {}); describe.each([["a"]])("suite %s", () => { test("in", () => {}); }); test("plain", () => {});',
        4,
        1,
        [
          "— conditional (0 assertions)",
          "— row %i (0 assertions)",
          "— suite %s > in (0 assertions)",
          "— plain (0 assertions)",
        ],
      ],
    ];
    for (const [source, totalTests, skipped, lines] of cases) {
      expect(
        linesFor(source, { ...passed, totalTests, skipped }).map(
          (line) => line.text,
        ),
      ).toEqual(lines);
    }
  });

  test("lets a skipped suite win over an only inside it, and a failure over focus", () => {
    expect(
      linesFor(
        `describe.skip("K", () => { describe.only("S", () => { test("p", () => { ${X}; }); }); }); test("q", () => {});`,
        { ok: true, totalTests: 2, skipped: 2, failed: 0, files: [] },
      ).map((line) => line.text),
    ).toEqual(["SKIP K > S > p (1 assertions)", "SKIP q (0 assertions)"]);
    expect(
      linesFor(
        `if (false) { test.only("o", () => {}); } test("q", () => { ${X}; });`,
        {
          ok: false,
          totalTests: 1,
          skipped: 0,
          failed: 1,
          files: [{ failedTests: ['Test "q": Expected 1 to be 2'] }],
        },
      ).map((line) => line.text),
    ).toEqual(["— o [only] (0 assertions)", "FAIL q (1 assertions)"]);
  });

  test("lists a test whose callback is a reference, skips focused-out tests and leaves out shared titles", () => {
    expect(
      linesFor(
        [
          "const check = () => {};",
          'test.only("focused", check);',
          'test("left out", () => {});',
          'test.todo("later");',
          'test("same", () => {});',
          'test("same", () => {});',
        ].join("\n"),
        { ok: true, totalTests: 5, skipped: 4, failed: 0, files: [] },
      ),
    ).toEqual([
      { kind: "log", text: "PASS focused [only]" },
      { kind: "log", text: "SKIP left out (0 assertions)" },
      { kind: "log", text: "TODO later (0 assertions)" },
    ]);
  });
});

describe("readSourceTests", () => {
  test("marks a source with a call it cannot read incomplete", () => {
    expect(readSourceTests('test("a", () => {});').complete).toBe(true);
    expect(readSourceTests("test(name, () => {});").complete).toBe(false);
    expect(readSourceTests('describe("s", body);').complete).toBe(false);
    expect(readSourceTests('test.concurrent("c", () => {});').complete).toBe(
      false,
    );
    expect(readSourceTests("for (const it of list) use(it);").complete).toBe(
      true,
    );
  });

  test("reads a call as exact only when it is a statement of its file or suite", () => {
    const exactness = (source: string) =>
      readSourceTests(source).tests.map((test) => [test.name, test.exact]);
    expect(
      exactness(
        [
          "const n = 1",
          'test("after a statement without a semicolon", () => {})',
          "setup()",
          'test("after a call", () => {})',
          'if (n) test("under an if", () => {});',
          'else test("under an else", () => {});',
          'for (const x of [1]) test("in a loop", () => {});',
          'const helper = () => test("in a helper", () => {});',
          'n && test("in an expression", () => {});',
          'describe("s", () => {',
          '  test("in a suite", () => {});',
          '  [1].forEach(() => { test("in a callback", () => {}); });',
          "});",
        ].join("\n"),
      ),
    ).toEqual([
      ["after a statement without a semicolon", true],
      ["after a call", true],
      ["under an if", false],
      ["under an else", false],
      ["in a loop", false],
      ["in a helper", false],
      ["in an expression", false],
      ["in a suite", true],
      ["in a callback", false],
    ]);
  });
});
