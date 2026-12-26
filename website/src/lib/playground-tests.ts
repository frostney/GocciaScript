/**
 * The tests a playground test file declares, read from its source so the
 * playground can print one line for each test after a run: each `test` or
 * `it` call with a string title, its enclosing `describe` suites, its
 * `only`/`skip`/`todo` status and the number of `expect` calls in its body.
 * The source is read, not run, so a regular expression literal that holds a
 * quote or a comment marker can hide the tests after it.
 */

export type SourceTestCase = {
  name: string;
  /** The enclosing suites' names, outermost first, joined with ` > ` as the
   *  test runner names a test's suite; null at the top level. */
  suite: string | null;
  status: "only" | "skip" | "todo" | null;
  assertions: number;
  /** Whether the runner reports the test under exactly this suite and name,
   *  and runs it unless its status says otherwise: false under `.each`,
   *  `.for`, `.runIf` or `.skipIf` (the title is filled, or the run decided,
   *  when the file runs), and for a title with an escape or a `${…}`. */
  exact: boolean;
};
type SourceTestStatus = SourceTestCase["status"];

function blankOutRange(source: string, start: number, end: number) {
  let result = "";
  for (let i = start; i < end; i++) {
    result += source[i] === "\n" ? "\n" : " ";
  }
  return result;
}

/** The position after the string literal that starts at `start` (its quote),
 *  read as `blankSource` reads it. */
function stringEnd(source: string, start: number): number {
  const quote = source[start];
  let i = start + 1;
  while (i < source.length) {
    if (source[i] === "\\") {
      i += 2;
      continue;
    }
    if (source[i] === quote) return i + 1;
    i++;
  }
  return source.length;
}

/** The source with its comments, and with `strings` its string literals,
 *  blanked to spaces (line breaks kept), so each position still names the same
 *  character of the source. */
function blankSource(source: string, strings: boolean): string {
  let stripped = "";
  let i = 0;

  while (i < source.length) {
    const char = source[i];
    const next = source[i + 1];

    if (char === "/" && next === "/") {
      const start = i;
      i += 2;
      while (i < source.length && source[i] !== "\n") i++;
      stripped += blankOutRange(source, start, i);
      continue;
    }

    if (char === "/" && next === "*") {
      const start = i;
      i += 2;
      while (
        i < source.length &&
        !(source[i] === "*" && source[i + 1] === "/")
      ) {
        i++;
      }
      i = Math.min(i + 2, source.length);
      stripped += blankOutRange(source, start, i);
      continue;
    }

    if (char === '"' || char === "'" || char === "`") {
      const quote = char;
      const start = i;
      i++;
      while (i < source.length) {
        if (source[i] === "\\") {
          i += 2;
          continue;
        }
        if (source[i] === quote) {
          i++;
          break;
        }
        i++;
      }
      stripped += strings
        ? blankOutRange(source, start, i)
        : source.slice(start, i);
      continue;
    }

    stripped += char;
    i++;
  }

  return stripped;
}

function readStringLiteral(
  source: string,
  cursor: number,
): { value: string; end: number } | null {
  while (/\s/.test(source[cursor] ?? "")) cursor++;
  const quote = source[cursor];
  if (quote !== '"' && quote !== "'" && quote !== "`") return null;

  let value = "";
  cursor++;
  while (cursor < source.length) {
    const char = source[cursor];
    if (char === "\\") {
      value += source.slice(cursor, cursor + 2);
      cursor += 2;
      continue;
    }
    if (char === quote) return { value, end: cursor + 1 };
    value += char;
    cursor++;
  }

  return null;
}

function findCallEnd(source: string, openParen: number): number {
  let depth = 0;
  for (let i = openParen; i < source.length; i++) {
    const char = source[i];
    if (char === "(") depth++;
    if (char === ")") {
      depth--;
      if (depth === 0) return i;
    }
  }
  return source.length - 1;
}

/**
 * The call chain after a `test`, `it` or `describe` name, up to the call that
 * takes the title: its `.only`, `.skip` or `.todo` modifier, the position
 * after the title call's `(`, and whether the chain leaves the title and the
 * run as written (no `.each`, `.for`, `.runIf` or `.skipIf`). Their calls are
 * passed over whole, nested parentheses included, and so is the tagged
 * template of `.each` or `.for`. `structure` has comments and strings
 * blanked; whitespace is skipped in `commentFree`, which keeps the strings,
 * so the walk stops at the title. Null when the name is not a call.
 */
function readCallChain(
  structure: string,
  commentFree: string,
  cursor: number,
): { titleCall: number; status: SourceTestStatus; asWritten: boolean } | null {
  let status: SourceTestStatus = null;
  let asWritten = true;
  while (true) {
    while (/\s/.test(commentFree[cursor] ?? "")) cursor++;
    const rest = structure.slice(cursor);
    const modifier = rest.match(/^\.(only|skip|todo)\b/);
    if (modifier) {
      status = modifier[1] as SourceTestStatus;
      cursor += modifier[0].length;
      continue;
    }
    const predicate = rest.match(/^\.(runIf|skipIf|each|for)\b/);
    if (predicate) {
      asWritten = false;
      cursor += predicate[0].length;
      while (/\s/.test(commentFree[cursor] ?? "")) cursor++;
      if (structure[cursor] === "(") {
        cursor = findCallEnd(structure, cursor) + 1;
        continue;
      }
      const tagged = predicate[1] === "each" || predicate[1] === "for";
      if (tagged && commentFree[cursor] === "`") {
        cursor = stringEnd(commentFree, cursor);
        continue;
      }
      return null;
    }
    if (structure[cursor] === "(") {
      return { titleCall: cursor + 1, status, asWritten };
    }
    return null;
  }
}

/** Skips the whitespace and comments before a call's first argument. */
function skipToArgument(commentFree: string, cursor: number): number {
  while (/\s/.test(commentFree[cursor] ?? "")) cursor++;
  return cursor;
}

function countExpectCalls(source: string): number {
  return blankSource(source, true).match(/\bexpect\s*\(/g)?.length ?? 0;
}

function findBlockEnd(source: string, bodyStart: number): number {
  let depth = 0;
  for (let i = bodyStart; i < source.length; i++) {
    const char = source[i];
    if (char === "{") depth++;
    if (char === "}") {
      depth--;
      if (depth === 0) return i;
    }
  }
  return source.length;
}

function findExpressionEnd(source: string, bodyStart: number): number {
  let parenDepth = 0;
  let bracketDepth = 0;
  let braceDepth = 0;
  for (let i = bodyStart; i < source.length; i++) {
    const char = source[i];
    if (char === "(") parenDepth++;
    if (char === ")") {
      if (parenDepth === 0 && bracketDepth === 0 && braceDepth === 0) {
        return Math.max(bodyStart, i - 1);
      }
      parenDepth--;
    }
    if (char === "[") bracketDepth++;
    if (char === "]") bracketDepth--;
    if (char === "{") braceDepth++;
    if (char === "}") {
      if (braceDepth === 0 && parenDepth === 0 && bracketDepth === 0) {
        return Math.max(bodyStart, i - 1);
      }
      braceDepth--;
    }
    if (
      (char === "," || char === ";") &&
      parenDepth === 0 &&
      bracketDepth === 0 &&
      braceDepth === 0
    ) {
      return Math.max(bodyStart, i - 1);
    }
  }
  return source.length - 1;
}

function findCallbackBody(
  source: string,
  cursor: number,
): { start: number; end: number } | null {
  // a { or => inside the parameter list's parentheses (`({ a }) => …`) is
  // no body: only one at the call's own level is
  let parenDepth = 1;
  while (cursor < source.length) {
    const char = source[cursor];
    const next = source[cursor + 1];
    if (char === "{" && parenDepth === 1) {
      return { start: cursor, end: findBlockEnd(source, cursor) };
    }
    if (char === "=" && next === ">" && parenDepth === 1) {
      cursor += 2;
      while (/\s/.test(source[cursor] ?? "")) cursor++;
      if (source[cursor] === "{") {
        return { start: cursor, end: findBlockEnd(source, cursor) };
      }
      return { start: cursor, end: findExpressionEnd(source, cursor) };
    }
    if (char === "(") parenDepth++;
    if (char === ")") {
      parenDepth--;
      if (parenDepth === 0) return null;
    }
    if (char === ";") return null;
    cursor++;
  }
  return null;
}

export function extractSourceTests(source: string): SourceTestCase[] {
  const structureSource = blankSource(source, true);
  const commentFree = blankSource(source, false);
  const tests: SourceTestCase[] = [];
  const suites: {
    name: string;
    bodyStart: number;
    bodyEnd: number;
    status: SourceTestStatus;
    exact: boolean;
  }[] = [];
  // a call's title and callback, from the position after its name
  const readCall = (nameEnd: number) => {
    const chain = readCallChain(structureSource, commentFree, nameEnd);
    if (!chain) return null;
    const titleStart = skipToArgument(commentFree, chain.titleCall);
    const title = readStringLiteral(source, titleStart);
    if (!title) return null;
    // an escape or a ${…} makes the runner's title differ from the text
    const titleAsWritten =
      !title.value.includes("\\") &&
      !(source[titleStart] === "`" && title.value.includes("${"));
    return {
      name: title.value,
      status: chain.status,
      exact: chain.asWritten && titleAsWritten,
      body: findCallbackBody(structureSource, title.end),
    };
  };

  // a name that is not a property (`/x/.test(…)`) or part of a longer name
  const suiteStart = /(?<![.\w$])describe\b/g;
  let suiteMatch = suiteStart.exec(structureSource);
  while (suiteMatch) {
    const call = readCall(suiteStart.lastIndex);
    if (call?.body) {
      suites.push({
        name: call.name,
        bodyStart: call.body.start,
        bodyEnd: call.body.end,
        status: call.status,
        exact: call.exact,
      });
    }
    suiteMatch = suiteStart.exec(structureSource);
  }

  // the suites around a range, outermost first
  const enclosingSuites = (start: number, end: number) =>
    suites
      .filter(
        (candidate) => start > candidate.bodyStart && end < candidate.bodyEnd,
      )
      .sort((a, b) => a.bodyStart - b.bodyStart || b.bodyEnd - a.bodyEnd);
  const addTest = (
    call: { name: string; status: SourceTestStatus; exact: boolean },
    start: number,
    end: number,
    assertions: number,
  ) => {
    const around = enclosingSuites(start, end);
    // the innermost status that is set: a test in a skipped suite is skipped
    const inherited =
      [...around].reverse().find((suite) => suite.status !== null)?.status ??
      null;
    tests.push({
      name: call.name,
      suite: around.length
        ? around.map((suite) => suite.name).join(" > ")
        : null,
      status: call.status ?? inherited,
      assertions,
      exact: call.exact && around.every((suite) => suite.exact),
    });
  };

  const testStart = /(?<![.\w$])(?:test|it)\b/g;
  let match = testStart.exec(structureSource);
  while (match) {
    const call = readCall(testStart.lastIndex);
    if (!call) {
      match = testStart.exec(structureSource);
      continue;
    }
    const { body } = call;
    if (!body) {
      if (call.status === "skip" || call.status === "todo") {
        addTest(call, match.index, match.index, 0);
      }
      match = testStart.exec(structureSource);
      continue;
    }
    addTest(
      call,
      body.start,
      body.end,
      countExpectCalls(source.slice(body.start, body.end + 1)),
    );
    testStart.lastIndex = body.end + 1;
    match = testStart.exec(structureSource);
  }

  return tests;
}

export function testStatusKey(test: Pick<SourceTestCase, "name" | "suite">) {
  return `${test.suite ?? ""}\u0000${test.name}`;
}

/** A test runner's JSON report, as much of it as the lines below read. */
export type TestRunReport = {
  ok?: boolean;
  error?: unknown;
  failed?: number;
  suiteErrors?: number;
  files?: unknown[];
  results?: unknown[];
  failedTests?: unknown[];
};

/**
 * The tests a report names as failed, by `testStatusKey`, and whether it holds
 * a failure that names no test the source declares: a hook's, a suite's or
 * the file's, such as a syntax error, or a test whose title is filled when the
 * file runs. After one of those, no test without a failure of its own is
 * known to have passed.
 */
function reportFailures(report: TestRunReport, declared: Set<string>) {
  const failed = new Set<string>();
  let unattributed = Boolean(report.error) || (report.suiteErrors ?? 0) > 0;
  const rows = Array.isArray(report.files)
    ? report.files
    : Array.isArray(report.results)
      ? report.results
      : [];
  const entries: unknown[] = Array.isArray(report.failedTests)
    ? [...report.failedTests]
    : [];
  for (const row of rows) {
    if (!row || typeof row !== "object") continue;
    const { failedTests, errorMessage, error } = row as {
      failedTests?: unknown;
      errorMessage?: unknown;
      error?: unknown;
    };
    if (error || (typeof errorMessage === "string" && errorMessage !== "")) {
      unattributed = true;
    }
    if (Array.isArray(failedTests)) entries.push(...failedTests);
  }
  for (const entry of entries) {
    if (typeof entry !== "string") {
      unattributed = true;
      continue;
    }
    const quoted = entry.match(
      /^Test "([\s\S]*?)"(?: in suite "([\s\S]*?)")?: /,
    );
    const key = quoted
      ? testStatusKey({ name: quoted[1], suite: quoted[2] ?? null })
      : null;
    if (key !== null && declared.has(key)) failed.add(key);
    else unattributed = true;
  }
  if (typeof report.failed === "number" && report.failed > failed.size) {
    unattributed = true;
  }
  if (report.ok === false && entries.length === 0) unattributed = true;
  return { failed, unattributed };
}

/**
 * One line for each test the source declares, after a run that gave `report`:
 * `SKIP` and `TODO` as the source marks them (or a `.only` elsewhere leaves
 * them out), `FAIL` for a test the report names, and `PASS` only for a test
 * whose title and run are as written and that no failure in the report could
 * belong to. Any other test is listed with `—`: its result is in the summary,
 * not known by name. A title that two tests share is left out.
 */
export function sourceTestLines(
  sourceTests: SourceTestCase[],
  report: TestRunReport,
): { kind: "log" | "err"; text: string }[] {
  const keyCounts = new Map<string, number>();
  for (const test of sourceTests) {
    const key = testStatusKey(test);
    keyCounts.set(key, (keyCounts.get(key) ?? 0) + 1);
  }
  const { failed, unattributed } = reportFailures(
    report,
    new Set(keyCounts.keys()),
  );
  const hasOnly = sourceTests.some((test) => test.status === "only");
  const lines: { kind: "log" | "err"; text: string }[] = [];
  for (const test of sourceTests) {
    const key = testStatusKey(test);
    if ((keyCounts.get(key) ?? 0) > 1) continue;
    const focusedOut = hasOnly && test.status !== "only";
    const isFailed = failed.has(key) && !focusedOut;
    const verdict =
      test.status === "todo"
        ? "TODO"
        : test.status === "skip" || focusedOut
          ? "SKIP"
          : isFailed
            ? "FAIL"
            : test.exact && !unattributed
              ? "PASS"
              : "—";
    lines.push({
      kind: isFailed ? "err" : "log",
      text: `${verdict} ${test.suite ? `${test.suite} > ` : ""}${test.name}${
        test.status === "only" ? " [only]" : ""
      } (${test.assertions} assertions)`,
    });
  }
  return lines;
}
