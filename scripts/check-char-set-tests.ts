#!/usr/bin/env bun
/**
 * Fails on a set test that a non-ASCII character can answer wrongly, and on a
 * SysUtils call that counts a string's index in the code page's bytes.
 *
 * FPC tests a `WideChar` against a set of `AnsiChar` by converting the character
 * through the string manager first. A character the conversion cannot map
 * becomes `'?'`: under the applications' string manager (Goccia.ProcessEncoding, a
 * UTF-8 system code page) that is every character above U+007F, under FPC's
 * default one every character above U+00FF. So `C in ['/', '?', '#']` is true
 * for `ä` and for `日`, and `C in [#128..#255]` is false for `é` under a UTF-8
 * code page. `CharInSet(C, [...])` compares the code point itself and has
 * neither problem.
 *
 * The check reads every set literal written after `in`, in parentheses or not
 * (`in [...]`, `in ([...])`), in source/, comments and strings aside, to the
 * bracket that closes it, and fails on one that holds `'?'` or a character above
 * U+007F: `'?'` itself, a range over it such as `' '..'~'`, `'é'`, `#233`,
 * `#$E9`, or a range reaching above `#127`. A test whose operand is a byte or
 * an `AnsiChar`, which no conversion touches, carries a `char-set:` comment on
 * its line or the line above saying so. A named set constant tested with `in`
 * is outside the check: test those with `CharInSet`, or guard the operand with
 * `Ord(C) < 128` first.
 *
 * `LastDelimiter` and `IsDelimiter` exist only for the code page's strings: a
 * `string` passed to them is converted first, so under a UTF-8 code page the
 * index they take or answer counts bytes, and a character above U+007F before
 * the delimiter moves it. The check fails on every call: for `LastDelimiter`
 * use Goccia.StringIndex's `LastCharIndex`; for `IsDelimiter` test the character at
 * the index itself, `(I >= 1) and (I <= Length(S)) and CharInSet(S[I], [...])`.
 *
 * Usage:
 *   bun run scripts/check-char-set-tests.ts
 *   bun run scripts/check-char-set-tests.ts --self-test
 */

import { readdirSync, readFileSync } from "node:fs";
import { join, relative } from "node:path";

const ROOT = join(import.meta.dir, "..");
const SOURCE_DIRS = ["source"];
const EXTENSIONS = [".pas", ".inc", ".dpr", ".lpr", ".pp"];
const QUESTION_MARK = 0x3f;
const LAST_ASCII = 0x7f;

type Finding = { line: number; message: string };

type Token =
  | { kind: "word"; text: string; line: number }
  | { kind: "char"; codes: number[]; line: number }
  | { kind: "punct"; text: string; line: number };

/**
 * The code as tokens with their physical lines: words, character literals (a quoted string's code points, or a
 * `#n`/`#$h` code), and punctuation (`..` as one). Comments are dropped, and each comment's lines are recorded in
 * `exempt` when it holds `char-set:`.
 */
function tokenize(text: string): { tokens: Token[]; exempt: Set<number> } {
  const tokens: Token[] = [];
  const exempt = new Set<number>();
  let line = 1;
  let i = 0;
  const n = text.length;
  const comment = (start: number, end: number) => {
    const body = text.slice(start, end);
    const first = line;
    for (const ch of body) if (ch === "\n") line++;
    if (body.includes("char-set:")) for (let l = first; l <= line; l++) exempt.add(l);
  };
  while (i < n) {
    const c = text[i];
    if (c === "\n") {
      line++;
      i++;
    } else if (c === " " || c === "\t" || c === "\r") {
      i++;
    } else if (c === "/" && text[i + 1] === "/") {
      let end = text.indexOf("\n", i);
      if (end < 0) end = n;
      comment(i, end);
      i = end;
    } else if (c === "{") {
      let end = text.indexOf("}", i);
      end = end < 0 ? n : end + 1;
      comment(i, end);
      i = end;
    } else if (c === "(" && text[i + 1] === "*") {
      let end = text.indexOf("*)", i + 2);
      end = end < 0 ? n : end + 2;
      comment(i, end);
      i = end;
    } else if (c === "'") {
      let j = i + 1;
      let value = "";
      while (j < n && text[j] !== "\n") {
        if (text[j] === "'") {
          if (text[j + 1] === "'") {
            value += "'";
            j += 2;
            continue;
          }
          break;
        }
        value += text[j];
        j++;
      }
      tokens.push({ kind: "char", codes: [...value].map((ch) => ch.codePointAt(0) ?? 0), line });
      i = j + 1;
    } else if (c === "#") {
      const m = /^#(\$[0-9A-Fa-f]+|\d+)/.exec(text.slice(i, i + 16));
      if (m === null) {
        tokens.push({ kind: "punct", text: c, line });
        i++;
      } else {
        const code = m[1][0] === "$" ? Number.parseInt(m[1].slice(1), 16) : Number.parseInt(m[1], 10);
        tokens.push({ kind: "char", codes: [code], line });
        i += m[0].length;
      }
    } else if (/[A-Za-z_]/.test(c)) {
      const m = /^[A-Za-z_][A-Za-z0-9_]*/.exec(text.slice(i, i + 256));
      const word = m === null ? c : m[0];
      tokens.push({ kind: "word", text: word, line });
      i += word.length;
    } else if (c === "." && text[i + 1] === ".") {
      tokens.push({ kind: "punct", text: "..", line });
      i += 2;
    } else {
      tokens.push({ kind: "punct", text: c, line });
      i++;
    }
  }
  return { tokens, exempt };
}

/** Whether a set's elements, read from the tokens between its brackets, name '?' or a character above U+007F. */
function riskOf(tokens: Token[]): "question" | "high" | null {
  // parentheses around a range's ends, (' ')..('~'), group nothing a set reads: without them the ends adjoin `..`
  const elements = tokens.filter((t) => !(t.kind === "punct" && (t.text === "(" || t.text === ")")));
  let question = false;
  let high = false;
  const codeOf = (t: Token | undefined): number | null =>
    t !== undefined && t.kind === "char" && t.codes.length === 1 ? t.codes[0] : null;
  for (let k = 0; k < elements.length; k++) {
    const t = elements[k];
    if (t.kind !== "char") continue;
    const next = elements[k + 1];
    const low = codeOf(t);
    const top = next !== undefined && next.kind === "punct" && next.text === ".." ? codeOf(elements[k + 2]) : null;
    if (low !== null && top !== null) {
      if (low <= QUESTION_MARK && QUESTION_MARK <= top) question = true;
      if (top > LAST_ASCII) high = true;
      k += 2;
      continue;
    }
    for (const code of t.codes) {
      if (code === QUESTION_MARK) question = true;
      if (code > LAST_ASCII) high = true;
    }
  }
  if (question) return "question";
  return high ? "high" : null;
}

const isPunct = (t: Token | undefined, text: string): boolean =>
  t !== undefined && t.kind === "punct" && t.text === text;

function check(text: string): Finding[] {
  const { tokens, exempt } = tokenize(text);
  const findings: Finding[] = [];
  const exempted = (line: number) => exempt.has(line) || exempt.has(line - 1);
  // every token is visited, so a call inside a set and a set inside a call are both seen
  for (let k = 0; k < tokens.length; k++) {
    const t = tokens[k];
    if (t.kind !== "word") continue;
    const word = t.text.toLowerCase();
    if (word === "in") {
      // the set literal after `in`, in as many parentheses as it is written in
      let j = k + 1;
      while (isPunct(tokens[j], "(")) j++;
      if (!isPunct(tokens[j], "[")) continue;
      // its elements up to the bracket that closes it, nested brackets (an indexed element) included
      const elements: Token[] = [];
      let depth = 1;
      for (j++; j < tokens.length && depth > 0; j++) {
        if (isPunct(tokens[j], "[")) depth++;
        else if (isPunct(tokens[j], "]")) depth--;
        if (depth > 0) elements.push(tokens[j]);
      }
      const risk = riskOf(elements);
      if (risk !== null && !exempted(t.line))
        findings.push({
          line: t.line,
          message: risk === "question"
            ? "a set test holding '?' matches any character the string manager cannot convert: use CharInSet"
            : "a set test holding a character above U+007F misses it under a UTF-8 code page: use CharInSet",
        });
    } else if ((word === "lastdelimiter" || word === "isdelimiter") && isPunct(tokens[k + 1], "(")) {
      findings.push({
        line: t.line,
        message: word === "lastdelimiter"
          ? "LastDelimiter converts a string to the code page and counts its bytes: use LastCharIndex (Goccia.StringIndex)"
          : "IsDelimiter converts a string to the code page and indexes its bytes: test the character at the index " +
            "with a bounds check and CharInSet",
      });
    }
  }
  return findings;
}

function sourceFiles(dir: string): string[] {
  const out: string[] = [];
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    const path = join(dir, entry.name);
    if (entry.isDirectory()) out.push(...sourceFiles(path));
    else if (EXTENSIONS.some((ext) => entry.name.endsWith(ext))) out.push(path);
  }
  return out;
}

function selfTest(): number {
  // [name, source, the lines a finding names]
  const flagged: Array<[string, string, number[]]> = [
    ["question mark", "if S[I] in ['/', '?', '#'] then", [1]],
    ["question mark over two lines", "if (P in ['(', '[',\n  '?', '+']) then", [1]],
    ["a range over the question mark", "if C in [' '..'~'] then", [1]],
    ["a comment between in and the set", "if C in { why } ['?'] then", [1]],
    ["in and the set on two lines", "X := 0;\nif C in\n  ['?'] then\nY := 1;", [2]],
    ["a code above U+007F", "while C in ['a'..'z', #128..#255] do", [1]],
    ["a hex code above U+007F", "if C in [#$E9] then", [1]],
    ["a quoted character above U+007F", "if C in ['é'] then", [1]],
    ["the code of '?'", "if C in [#63] then", [1]],
    ["char-set: in a string exempts nothing", "S := 'char-set:';\nif C in ['?'] then", [2]],
    ["LastDelimiter", "I := LastDelimiter('/', S);", [1]],
    ["IsDelimiter", "if IsDelimiter('/', S, I) then", [1]],
    ["a set in parentheses", "if C in (['?']) then", [1]],
    ["a literal after an indexed element", "if C in [Delimiters[I], '?'] then", [1]],
    ["a call inside a set", "if I in [LastDelimiter('/', S)] then", [1]],
    ["a range over the question mark with its ends in parentheses", "if C in [(' ')..('~')] then", [1]],
  ];
  const passing: Array<[string, string]> = [
    ["ASCII only", "if C in ['/', '#', 'a'..'z'] then"],
    ["a range below the question mark", "if C in ['0'..'9', 'A'..'Z'] then"],
    ["CharInSet", "if CharInSet(C, ['/', '?', '#']) then"],
    ["a char-set comment", "// char-set: B is a byte\nif B in [Ord('?')] then"],
    ["a char-set comment on the line", "if B in [63] then { char-set: B is a byte }"],
    ["a comment naming '?' inside the set", "if C in ['/' { not '?' }] then"],
    ["a comment holding a set", "{ C in ['?'] } X := 1;"],
    ["a string holding a set", "S := 'C in [''?'']';"],
    ["an integer set", "if K in [1, 2, 3] then"],
    ["an identifier ending in in", "Begin_in [1]"],
    ["LastCharIndex", "I := LastCharIndex('/', S);"],
    ["LastDelimiter in a comment", "// LastDelimiter('/', S) counts bytes\nI := 0;"],
  ];
  let failures = 0;
  for (const [name, text, lines] of flagged) {
    const found = check(text).map((f) => f.line);
    if (JSON.stringify(found) !== JSON.stringify(lines)) {
      console.error(`self-test: "${name}" should be flagged on lines ${lines.join(",")}, got ${found.join(",") || "none"}`);
      failures++;
    }
  }
  for (const [name, text] of passing) {
    const found = check(text);
    if (found.length !== 0) {
      console.error(`self-test: "${name}" should pass, got ${found.map((f) => f.message).join(", ")}`);
      failures++;
    }
  }
  if (failures === 0) console.log(`self-test: ${flagged.length + passing.length} cases passed`);
  return failures === 0 ? 0 : 1;
}

if (process.argv.includes("--self-test")) {
  process.exit(selfTest());
}

let total = 0;
for (const dir of SOURCE_DIRS) {
  for (const file of sourceFiles(join(ROOT, dir))) {
    for (const finding of check(readFileSync(file, "utf8"))) {
      console.error(`${relative(ROOT, file)}:${finding.line}: ${finding.message}`);
      total++;
    }
  }
}
if (total > 0) {
  console.error(`${total} set test(s) or call(s) a non-ASCII character can answer wrongly`);
  process.exit(1);
}
console.log("No set test or call a non-ASCII character can answer wrongly.");
