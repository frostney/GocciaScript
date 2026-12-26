/**
 * The tests a playground test file declares, read from its source so the
 * playground can print one line for each test after a run: each `test` or
 * `it` call with a string title, its enclosing `describe` suite, its
 * `only`/`skip`/`todo` status and the number of `expect` calls in its body.
 */

export type SourceTestCase = {
  name: string;
  suite: string | null;
  status: "only" | "skip" | "todo" | null;
  assertions: number;
};
type SourceTestStatus = SourceTestCase["status"];

function blankOutRange(source: string, start: number, end: number) {
  let result = "";
  for (let i = start; i < end; i++) {
    result += source[i] === "\n" ? "\n" : " ";
  }
  return result;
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
 * takes the title: its `.only`, `.skip` or `.todo` modifier, and the position
 * after the title call's `(`. `.each(…)`, `.for(…)`, `.runIf(…)` and
 * `.skipIf(…)` calls are passed over whole, nested parentheses included.
 * `structure` has comments and strings blanked; whitespace is skipped in
 * `commentFree`, which keeps the strings, so the walk stops at the title.
 * Null when the name is not a call.
 */
function readCallChain(
  structure: string,
  commentFree: string,
  cursor: number,
): { titleCall: number; status: SourceTestStatus } | null {
  let status: SourceTestStatus = null;
  while (true) {
    while (/\s/.test(commentFree[cursor] ?? "")) cursor++;
    const rest = structure.slice(cursor);
    const modifier = rest.match(/^\.(only|skip|todo)\b/);
    if (modifier) {
      status = modifier[1] as SourceTestStatus;
      cursor += modifier[0].length;
      continue;
    }
    const predicate = rest.match(/^\.(?:runIf|skipIf|each|for)\s*\(/);
    if (predicate) {
      cursor = findCallEnd(structure, cursor + predicate[0].length - 1) + 1;
      continue;
    }
    if (structure[cursor] === "(") return { titleCall: cursor + 1, status };
    return null;
  }
}

/** Skips the whitespace and comments before a call's first argument. */
function skipToArgument(commentFree: string, cursor: number): number {
  while (/\s/.test(commentFree[cursor] ?? "")) cursor++;
  return cursor;
}

function countExpectCalls(source: string): number {
  return (
    blankSource(source, true).match(/\bexpect\s*\(/g)?.length ?? 0
  );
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
  let parenDepth = 1;
  while (cursor < source.length) {
    const char = source[cursor];
    const next = source[cursor + 1];
    if (char === "{") {
      return { start: cursor, end: findBlockEnd(source, cursor) };
    }
    if (char === "=" && next === ">") {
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
  }[] = [];
  // a call's title and callback, from the position after its name
  const readCall = (nameEnd: number) => {
    const chain = readCallChain(structureSource, commentFree, nameEnd);
    if (!chain) return null;
    const title = readStringLiteral(
      source,
      skipToArgument(commentFree, chain.titleCall),
    );
    if (!title) return null;
    return {
      name: title.value,
      status: chain.status,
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
      });
    }
    suiteMatch = suiteStart.exec(structureSource);
  }

  const testStart = /(?<![.\w$])(?:test|it)\b/g;
  let match = testStart.exec(structureSource);
  const findSuite = (start: number, end: number) =>
    suites
      .filter(
        (candidate) => start > candidate.bodyStart && end < candidate.bodyEnd,
      )
      .sort((a, b) => b.bodyStart - a.bodyStart || a.bodyEnd - b.bodyEnd)[0] ??
    null;

  while (match) {
    const call = readCall(testStart.lastIndex);
    if (!call) {
      match = testStart.exec(structureSource);
      continue;
    }
    const { name, status, body } = call;

    if (!body) {
      if (status === "skip" || status === "todo") {
        const suite = findSuite(match.index, match.index);
        tests.push({
          name,
          suite: suite?.name ?? null,
          status: status ?? suite?.status ?? null,
          assertions: 0,
        });
      }
      match = testStart.exec(structureSource);
      continue;
    }

    const suite = findSuite(body.start, body.end);
    tests.push({
      name,
      suite: suite?.name ?? null,
      status: status ?? suite?.status ?? null,
      assertions: countExpectCalls(source.slice(body.start, body.end + 1)),
    });
    testStart.lastIndex = body.end + 1;
    match = testStart.exec(structureSource);
  }

  return tests;
}
