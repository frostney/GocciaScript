/**
 * The tests a playground test file declares, read from its source so the
 * playground can print one line for each test after a run: each `test` or
 * `it` call with a string title, its enclosing `describe` suites, its
 * `only`/`skip`/`todo` status and the number of `expect` calls in its body.
 * The source is read, not run. A regular expression literal that holds a
 * quote or a comment marker, or a template literal with a quote or backtick
 * inside a `${…}`, can hide the tests after it; a test registered some other
 * way (a helper that calls `test`, `const t = test`) is not seen at all. The
 * counts `sourceTestLines` compares with the run catch most such files, and
 * one that hides a test as another goes unlisted can still pass them. The
 * runner does not escape a title in a failure's text, so a failing test whose
 * title is made when the file runs and holds another test's `a": ` is taken
 * for a failure of that test.
 */

export type SourceTestCase = {
  name: string;
  /** The enclosing suites' names, outermost first, joined with ` > ` as the
   *  test runner names a test's suite; null at the top level. */
  suite: string | null;
  /** `skip` when the test or a suite around it is skipped, which wins over an
   *  `only` inside it, then `todo`, then `only`. */
  status: "only" | "skip" | "todo" | null;
  /** The `expect` calls in its body; null when the body is not in the call,
   *  as in `test("a", check)`. */
  assertions: number | null;
  /** Whether the runner reports the test under exactly this suite and name,
   *  and registers it once whenever the file runs: false under `.each`,
   *  `.for`, `.runIf` or `.skipIf`, for a title with an escape or a `${…}` or
   *  that is not the whole first argument, and for a call that is not a
   *  statement of its file or suite body (inside an `if`, a loop, a function
   *  or an expression). */
  exact: boolean;
};

/** What `readSourceTests` reads from a test file's source. */
export type SourceTests = {
  tests: SourceTestCase[];
  /** False when the source has a `test`, `it` or `describe` call whose title
   *  is no string literal, or a suite whose body is not in the call. */
  complete: boolean;
  /** Whether a `.only` test or suite is declared anywhere, which focuses the
   *  run even inside a skipped suite. */
  focused: boolean;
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

/** The previous character that is not whitespace, and its position. */
function previousToken(structure: string, before: number) {
  let i = before - 1;
  while (i >= 0 && /\s/.test(structure[i])) i--;
  return { char: i >= 0 ? structure[i] : "", at: i };
}

/** The position of the `(` that the `)` at `close` closes. */
function findCallStart(structure: string, close: number): number {
  let depth = 0;
  for (let i = close; i >= 0; i--) {
    if (structure[i] === ")") depth++;
    if (structure[i] === "(") {
      depth--;
      if (depth === 0) return i;
    }
  }
  return 0;
}

/**
 * Whether the call whose name starts at `nameStart` is a statement of the
 * region that starts at `regionStart` (the file, or a suite's callback body):
 * no bracket of the region is open there and nothing makes it conditional,
 * such as an `if (…)`, `else`, `=>`, `?` or `&&` before it.
 */
function isStatementOf(
  structure: string,
  regionStart: number,
  nameStart: number,
): boolean {
  let braces = 0;
  let parens = 0;
  let brackets = 0;
  const from = structure[regionStart] === "{" ? regionStart + 1 : regionStart;
  for (let i = from; i < nameStart; i++) {
    const char = structure[i];
    if (char === "{") braces++;
    if (char === "}") braces--;
    if (char === "(") parens++;
    if (char === ")") parens--;
    if (char === "[") brackets++;
    if (char === "]") brackets--;
  }
  if (braces !== 0 || parens !== 0 || brackets !== 0) return false;
  const previous = previousToken(structure, nameStart);
  if (previous.at < from) return true;
  if (previous.char === ";" || previous.char === "{" || previous.char === "}") {
    return true;
  }
  if (previous.char === ")") {
    // the end of an earlier statement, unless it closes `if (…)` or a loop's
    const keyword = structure
      .slice(0, findCallStart(structure, previous.at))
      .match(/(\w+)\s*$/);
    return !keyword || !/^(?:if|for|while|with)$/.test(keyword[1]);
  }
  if (/[\w$\]'"`]/.test(previous.char)) {
    // an earlier statement without its semicolon, unless the word is a keyword
    // that takes the call as its operand or body
    const word = structure.slice(0, previous.at + 1).match(/(\w+)$/);
    return (
      !word ||
      !/^(?:else|do|return|yield|await|void|typeof|case|in|of|new)$/.test(
        word[1],
      )
    );
  }
  return false;
}

export function readSourceTests(source: string): SourceTests {
  const structureSource = blankSource(source, true);
  const commentFree = blankSource(source, false);
  const tests: SourceTestCase[] = [];
  let complete = true;
  let focused = false;
  const suites: {
    name: string;
    bodyStart: number;
    bodyEnd: number;
    status: SourceTestStatus;
    exact: boolean;
  }[] = [];
  // the suites around a position, outermost first
  const enclosingSuites = (at: number) =>
    suites
      .filter((candidate) => at > candidate.bodyStart && at < candidate.bodyEnd)
      .sort((a, b) => a.bodyStart - b.bodyStart || b.bodyEnd - a.bodyEnd);
  // a call's title and callback, from its name
  const readCall = (nameStart: number, nameEnd: number) => {
    const chain = readCallChain(structureSource, commentFree, nameEnd);
    if (!chain) {
      // a name followed by `(` or `.` that reads as no call this file knows
      const next = skipToArgument(commentFree, nameEnd);
      if (structureSource[next] === "(" || structureSource[next] === ".") {
        complete = false;
      }
      return null;
    }
    const titleStart = skipToArgument(commentFree, chain.titleCall);
    const title = readStringLiteral(source, titleStart);
    if (!title) {
      complete = false;
      return null;
    }
    if (chain.status === "only") focused = true;
    const afterTitle = structureSource[skipToArgument(commentFree, title.end)];
    // an escape or a ${…} makes the runner's title differ from the text, and
    // so does anything joined to the literal (`"a" + b`)
    const titleAsWritten =
      !title.value.includes("\\") &&
      !(source[titleStart] === "`" && title.value.includes("${")) &&
      (afterTitle === "," || afterTitle === ")");
    const around = enclosingSuites(nameStart);
    const region = around.length ? around[around.length - 1].bodyStart : 0;
    return {
      name: title.value,
      status: chain.status,
      exact:
        chain.asWritten &&
        titleAsWritten &&
        isStatementOf(structureSource, region, nameStart),
      body: findCallbackBody(structureSource, title.end),
    };
  };

  // a name that is not a property (`/x/.test(…)`) or part of a longer name;
  // suites in source order, so each one's own suites are known when it is read
  const suiteStart = /(?<![.\w$])describe\b/g;
  let suiteMatch = suiteStart.exec(structureSource);
  while (suiteMatch) {
    const call = readCall(suiteMatch.index, suiteStart.lastIndex);
    if (call?.body) {
      suites.push({
        name: call.name,
        bodyStart: call.body.start,
        bodyEnd: call.body.end,
        status: call.status,
        exact: call.exact,
      });
    } else if (call && call.status !== "todo") {
      complete = false;
    }
    suiteMatch = suiteStart.exec(structureSource);
  }

  const testStart = /(?<![.\w$])(?:test|it)\b/g;
  let match = testStart.exec(structureSource);
  while (match) {
    const call = readCall(match.index, testStart.lastIndex);
    if (!call) {
      match = testStart.exec(structureSource);
      continue;
    }
    const around = enclosingSuites(match.index);
    const statuses = [call.status, ...around.map((suite) => suite.status)];
    const status: SourceTestStatus = statuses.includes("skip")
      ? "skip"
      : statuses.includes("todo")
        ? "todo"
        : statuses.includes("only")
          ? "only"
          : null;
    const { body } = call;
    tests.push({
      name: call.name,
      suite: around.length
        ? around.map((suite) => suite.name).join(" > ")
        : null,
      status,
      assertions: body
        ? countExpectCalls(source.slice(body.start, body.end + 1))
        : call.status === "skip" || call.status === "todo"
          ? 0
          : null,
      exact: call.exact && around.every((suite) => suite.exact),
    });
    if (body) testStart.lastIndex = body.end + 1;
    match = testStart.exec(structureSource);
  }

  return { tests, complete, focused };
}

export function extractSourceTests(source: string): SourceTestCase[] {
  return readSourceTests(source).tests;
}

export function testStatusKey(test: Pick<SourceTestCase, "name" | "suite">) {
  return `${test.suite ?? ""}\u0000${test.name}`;
}

/** A test runner's JSON report, as much of it as the lines below read. */
export type TestRunReport = {
  ok?: boolean;
  error?: unknown;
  totalTests?: number;
  failed?: number;
  skipped?: number;
  suiteErrors?: number;
  files?: unknown[];
  results?: unknown[];
  failedTests?: unknown[];
};

/** How the runner begins a failure of the test: `Test "a" in suite "S": `,
 *  and `Test "a": ` at the top level or when the suites' joined name is
 *  empty, as in `describe("", …)`. */
function failurePrefix(test: SourceTestCase) {
  return `Test "${test.name}"${
    test.suite ? ` in suite "${test.suite}"` : ""
  }: `;
}

/**
 * The tests a report names as failed, by `testStatusKey`, and whether it holds
 * a failure that names no one declared test: a hook's, a suite's or the
 * file's, such as a syntax error, a test whose title is filled when the file
 * runs, or one that more than one declared test's prefix fits. After one of
 * those, no test without a failure of its own is known to have passed.
 */
function reportFailures(report: TestRunReport, tests: SourceTestCase[]) {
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
    const owners =
      typeof entry === "string"
        ? tests.filter((test) => entry.startsWith(failurePrefix(test)))
        : [];
    if (owners.length === 1) failed.add(testStatusKey(owners[0]));
    else unattributed = true;
  }
  if (report.ok === false && entries.length === 0) unattributed = true;
  return { failed, unattributed };
}

/**
 * One line for each test the source declares, after a run that gave `report`.
 * `FAIL` marks a test the report names. `PASS`, `SKIP` and `TODO` are given
 * only when the run is known to have registered exactly the declared tests:
 * every one is read exactly and is a statement of its file or suite, the
 * source has no call it cannot read, no failure in the report belongs to
 * anything else, and the run's test, skipped and failed counts equal the
 * declared ones. Otherwise any other test is listed with `—`: its result is
 * in the summary, not known by name. A title that two tests share is left
 * out, and a test a `.only` elsewhere leaves out is `SKIP` unless it failed.
 */
export function sourceTestLines(
  source: SourceTests,
  report: TestRunReport,
): { kind: "log" | "err"; text: string }[] {
  const { tests, complete, focused } = source;
  const { failed, unattributed } = reportFailures(report, tests);
  const keyCounts = new Map<string, number>();
  for (const test of tests) {
    const key = testStatusKey(test);
    keyCounts.set(key, (keyCounts.get(key) ?? 0) + 1);
  }
  const verdicts = tests.map((test) => {
    if (failed.has(testStatusKey(test))) return "FAIL";
    if (test.status === "todo") return "TODO";
    if (test.status === "skip" || (focused && test.status !== "only")) {
      return "SKIP";
    }
    return "PASS";
  });
  const count = (...kinds: string[]) =>
    verdicts.filter((verdict) => kinds.includes(verdict)).length;
  const registeredAsDeclared =
    complete &&
    !unattributed &&
    tests.every((test) => test.exact) &&
    report.totalTests === tests.length &&
    (report.skipped ?? 0) === count("SKIP", "TODO") &&
    (report.failed ?? 0) === count("FAIL");
  const lines: { kind: "log" | "err"; text: string }[] = [];
  tests.forEach((test, index) => {
    if ((keyCounts.get(testStatusKey(test)) ?? 0) > 1) return;
    const verdict = verdicts[index];
    const shown = verdict === "FAIL" || registeredAsDeclared ? verdict : "—";
    lines.push({
      kind: verdict === "FAIL" ? "err" : "log",
      text: `${shown} ${test.suite ? `${test.suite} > ` : ""}${test.name}${
        test.status === "only" ? " [only]" : ""
      }${test.assertions === null ? "" : ` (${test.assertions} assertions)`}`,
    });
  });
  return lines;
}
