#!/usr/bin/env bun
/**
 * Checks GocciaRunner's runtime suggestion table
 * (source/app/GocciaRunner.Suggestions.inc) against the engine's throw sites.
 *
 * Each row names a message template from the catalogue
 * (`SError*` in source/units/Goccia.Error.Messages.pas) and a suggestion
 * (`SSuggest*` in source/units/Goccia.Error.Suggestions.pas). The runner shows
 * a row's suggestion for a runtime error whose message the template matches
 * (`%s`, `%d` and `%x` match any text). The check fails when:
 *
 * - a row names a constant the catalogue does not have;
 * - a template or suggestion has non-ASCII text, or a template has fewer than
 *   8 characters besides its placeholders, too little to tell it apart;
 * - two rows have the same template text;
 * - nothing throws a template: no Pascal source under source/engine or
 *   source/units (the catalogues and Pascal tests aside) names its constant,
 *   and no one such source or prelude script holds each run of its text
 *   between placeholders inside a string literal (`'...'`, `"..."` or a
 *   template literal's text between `${...}`), the way a message built with
 *   `+`, `Format` or interpolation does.
 *
 * Usage:
 *   bun run scripts/check-runtime-suggestions.ts
 *   bun run scripts/check-runtime-suggestions.ts --self-test
 */

import { readFileSync, readdirSync, statSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = join(dirname(fileURLToPath(import.meta.url)), "..");
const TABLE = "source/app/GocciaRunner.Suggestions.inc";
const MESSAGES = "source/units/Goccia.Error.Messages.pas";
const SUGGESTIONS = "source/units/Goccia.Error.Suggestions.pas";
const TREES = ["source/engine", "source/units"];
// the engine's own development programs, which no application runs
const SKIPPED_DIRECTORIES = new Set(["source/engine/tools"]);
const MIN_LITERAL = 8;
const PLACEHOLDER = /%[sdx]/;

type Finding = { line: number; message: string };
type Row = { line: number; template: string; suggestion: string };
type Scanned = { identifiers: Set<string>; literals: Literals };

/** the `S...` constants of a catalogue unit, by name: each one's text, its quoted parts joined */
export function catalogue(text: string): Map<string, string> {
  const found = new Map<string, string>();
  const constant = /^\s*(S(?:Error|Suggest)\w+)\s*=\s*((?:'(?:[^']|'')*'\s*\+?\s*)+);/gm;
  for (const m of text.matchAll(constant)) {
    const parts = [...m[2].matchAll(/'((?:[^']|'')*)'/g)].map((p) => p[1].replaceAll("''", "'"));
    found.set(m[1], parts.join(""));
  }
  return found;
}

/** the table's rows: (SErrorX, SSuggestY) pairs with their line numbers */
export function tableRows(text: string): Row[] {
  const rows: Row[] = [];
  const lines = text.split("\n");
  for (let i = 0; i < lines.length; i++) {
    const m = /^\s*\(\s*(SError\w+)\s*,\s*(SSuggest\w+)\s*\)\s*,?\s*$/.exec(lines[i]);
    if (m) rows.push({ line: i + 1, template: m[1], suggestion: m[2] });
  }
  return rows;
}

/** a Pascal source's identifiers outside comments and strings, and its string literals (a run of quoted parts and
 * `#n` characters is one literal) */
export function scanPascal(text: string): { identifiers: Set<string>; literals: string[] } {
  const identifiers = new Set<string>();
  const literals: string[] = [];
  let i = 0;
  const n = text.length;
  while (i < n) {
    const c = text[i];
    if (c === "{") {
      const end = text.indexOf("}", i + 1);
      i = end < 0 ? n : end + 1;
    } else if (c === "(" && text[i + 1] === "*") {
      const end = text.indexOf("*)", i + 2);
      i = end < 0 ? n : end + 2;
    } else if (c === "/" && text[i + 1] === "/") {
      const end = text.indexOf("\n", i + 2);
      i = end < 0 ? n : end + 1;
    } else if (c === "'" || (c === "#" && /[0-9$]/.test(text[i + 1] ?? ""))) {
      let literal = "";
      while (i < n && (text[i] === "'" || text[i] === "#")) {
        if (text[i] === "'") {
          i++;
          while (i < n) {
            if (text[i] === "'" && text[i + 1] === "'") {
              literal += "'";
              i += 2;
            } else if (text[i] === "'") {
              i++;
              break;
            } else literal += text[i++];
          }
        } else {
          const m = /^#(\$[0-9A-Fa-f]+|[0-9]+)/.exec(text.slice(i, i + 12));
          if (!m) break;
          literal += String.fromCharCode(m[1].startsWith("$") ? parseInt(m[1].slice(1), 16) : parseInt(m[1], 10));
          i += m[0].length;
        }
      }
      literals.push(literal);
    } else if (/[A-Za-z_]/.test(c)) {
      let j = i + 1;
      while (j < n && /\w/.test(text[j])) j++;
      identifiers.add(text.slice(i, j));
      i = j;
    } else i++;
  }
  return { identifiers, literals };
}

const JS_ESCAPES: Record<string, string> = { n: "\n", r: "\r", t: "\t", b: "\b", f: "\f", v: "\v", "0": "\0" };

/** a prelude script's string literals: quoted strings and each run of a template literal's text between its
 * substitutions; comments and regular expression literals are skipped */
export function scanScript(text: string): string[] {
  const literals: string[] = [];
  const n = text.length;
  let i = 0;
  // the last significant character before a `/`: after an operand it divides, otherwise it opens a regex
  let previous = "";
  const readEscape = (): string => {
    const e = text[i + 1] ?? "";
    i += 2;
    if (e === "u" && text[i] === "{") {
      const end = text.indexOf("}", i);
      const code = parseInt(text.slice(i + 1, end), 16);
      i = end + 1;
      return String.fromCodePoint(code);
    }
    if (e === "u" || e === "x") {
      const width = e === "u" ? 4 : 2;
      const code = parseInt(text.slice(i, i + width), 16);
      i += width;
      return String.fromCharCode(code);
    }
    if (e === "\n") return "";
    return JS_ESCAPES[e] ?? e;
  };
  // a template literal from its opening backtick; returns at the closing one
  const readTemplate = (): void => {
    i++;
    let literal = "";
    while (i < n) {
      if (text[i] === "\\") literal += readEscape();
      else if (text[i] === "`") {
        i++;
        break;
      } else if (text[i] === "$" && text[i + 1] === "{") {
        literals.push(literal);
        literal = "";
        i += 2;
        readCode("}");
      } else literal += text[i++];
    }
    literals.push(literal);
  };
  // code up to the closing character (a substitution's `}`) or the end
  const readCode = (close: string | null): void => {
    let depth = 0;
    while (i < n) {
      const c = text[i];
      if (c === "/" && text[i + 1] === "/") {
        const end = text.indexOf("\n", i + 2);
        i = end < 0 ? n : end + 1;
      } else if (c === "/" && text[i + 1] === "*") {
        const end = text.indexOf("*/", i + 2);
        i = end < 0 ? n : end + 2;
      } else if (c === "'" || c === '"') {
        i++;
        let literal = "";
        while (i < n && text[i] !== c && text[i] !== "\n") {
          if (text[i] === "\\") literal += readEscape();
          else literal += text[i++];
        }
        i++;
        literals.push(literal);
        previous = "a";
      } else if (c === "`") {
        readTemplate();
        previous = "a";
      } else if (c === "/" && (previous === "" || /[(,=:[!&|?{};+\-*%<>~^]/.test(previous))) {
        // a regular expression literal: up to its closing `/`, past escapes and classes
        i++;
        let inClass = false;
        while (i < n && text[i] !== "\n") {
          if (text[i] === "\\") i += 2;
          else if (text[i] === "[") inClass = true, i++;
          else if (text[i] === "]") inClass = false, i++;
          else if (text[i] === "/" && !inClass) break;
          else i++;
        }
        i++;
        while (i < n && /\w/.test(text[i])) i++;
        previous = "a";
      } else if (close !== null && c === "{") {
        depth++;
        previous = c;
        i++;
      } else if (close !== null && c === close && depth === 0) {
        i++;
        return;
      } else {
        if (c === "}") depth--;
        if (!/\s/.test(c)) previous = /\w/.test(c) || c === ")" || c === "]" ? "a" : c;
        // a keyword before `/` (return, typeof) opens a regex as an operator does
        if (/[A-Za-z_$]/.test(c)) {
          let j = i + 1;
          while (j < n && /[\w$]/.test(text[j])) j++;
          const word = text.slice(i, j);
          previous = ["return", "typeof", "case", "do", "else", "in", "of", "void", "yield", "await", "throw", "new", "delete"].includes(word)
            ? "("
            : "a";
          i = j;
          continue;
        }
        i++;
      }
    }
  };
  readCode(null);
  return literals;
}

/** a template's runs of text between placeholders, blank ones left out */
export function fragments(template: string): string[] {
  return template.split(PLACEHOLDER).filter((f) => f.trim() !== "");
}

/** a source's literals: as written, as a set, and sorted for prefix searches, as written and each reversed */
export type Literals = { all: string[]; whole: Set<string>; sorted: string[]; reversed: string[] };

const reverse = (s: string) => [...s].reverse().join("");

export function literalIndex(literals: string[]): Literals {
  return { all: literals, whole: new Set(literals), sorted: [...literals].sort(), reversed: literals.map(reverse).sort() };
}

const isWord = (c: string) => /\w/.test(c);

/** whether a sorted list has a string that starts with the prefix and has a word boundary right after it (its
 * end, or a change between a word character and another) */
function hasPrefixAtBoundary(sorted: string[], prefix: string): boolean {
  let lo = 0;
  let hi = sorted.length;
  while (lo < hi) {
    const mid = (lo + hi) >> 1;
    if (sorted[mid] < prefix) lo = mid + 1;
    else hi = mid;
  }
  const k = prefix.length;
  for (let i = lo; i < sorted.length && sorted[i].startsWith(prefix); i++)
    if (k === sorted[i].length || isWord(sorted[i][k - 1]) !== isWord(sorted[i][k])) return true;
  return false;
}

/**
 * Whether the literals hold a run of a template's text: inside one literal, or as the end of one literal followed
 * by the start of another, as `(a ? "Map" : "Object") + ".groupBy requires ..."` writes it. Each part of a split
 * meets the rest of its literal at a word boundary, so "PlainMonthDay" and " is required" do not hold
 * "Day is required". The template's first run starts a literal and its last run ends one, so "Invalid time value"
 * does not hold "Invalid time".
 */
function holds(index: Literals, run: string, first: boolean, last: boolean): boolean {
  const inside = index.all.some(
    (l) => (first ? l.startsWith(run) : true) && (last ? l.endsWith(run) : true) && l.includes(run),
  );
  if (inside) return true;
  const reversed = reverse(run);
  for (let split = 1; split < run.length; split++) {
    const head = run.slice(0, split);
    const tail = run.slice(split);
    const headHeld = first ? index.whole.has(head) : hasPrefixAtBoundary(index.reversed, reversed.slice(run.length - split));
    const tailHeld = last ? index.whole.has(tail) : hasPrefixAtBoundary(index.sorted, tail);
    if (headHeld && tailHeld) return true;
  }
  return false;
}

/** whether one source's literals hold every run of the template's text */
export function literalsHold(index: Literals, template: string): boolean {
  const runs = template.split(PLACEHOLDER);
  return runs.every((run, i) => run.trim() === "" || holds(index, run, i === 0, i === runs.length - 1));
}

function sourceFiles(directory: string): string[] {
  const out: string[] = [];
  for (const name of readdirSync(join(ROOT, directory)).sort()) {
    const relative = `${directory}/${name}`;
    if (statSync(join(ROOT, relative)).isDirectory()) {
      if (!SKIPPED_DIRECTORIES.has(relative)) out.push(...sourceFiles(relative));
    } else if (/\.(pas|inc|dpr|js)$/.test(name)) out.push(relative);
  }
  return out;
}

/** the throw sites' sources: each Pascal source's identifiers and literals, and each prelude script's literals */
export function throwSources(files: { path: string; text: string }[]): Scanned[] {
  const out: Scanned[] = [];
  for (const { path, text } of files) {
    if (path === MESSAGES || path === SUGGESTIONS || path.endsWith(".Test.pas")) continue;
    if (path.endsWith(".js")) out.push({ identifiers: new Set(), literals: literalIndex(scanScript(text)) });
    else {
      const { identifiers, literals } = scanPascal(text);
      out.push({ identifiers, literals: literalIndex(literals) });
    }
  }
  return out;
}

export function check(
  tableText: string,
  messages: Map<string, string>,
  suggestions: Map<string, string>,
  sources: Scanned[],
): Finding[] {
  const findings: Finding[] = [];
  const rows = tableRows(tableText);
  if (rows.length === 0) findings.push({ line: 1, message: "the table has no rows" });
  const count = /RUNTIME_SUGGESTION_COUNT\s*=\s*(\d+)/.exec(tableText);
  if (!count || Number(count[1]) !== rows.length)
    findings.push({ line: 1, message: `RUNTIME_SUGGESTION_COUNT is ${count?.[1] ?? "missing"}, the table has ${rows.length} rows` });
  const seen = new Map<string, number>();
  for (const row of rows) {
    const template = messages.get(row.template);
    const suggestion = suggestions.get(row.suggestion);
    if (template === undefined) findings.push({ line: row.line, message: `${row.template} is not in ${MESSAGES}` });
    if (suggestion === undefined) findings.push({ line: row.line, message: `${row.suggestion} is not in ${SUGGESTIONS}` });
    if (template === undefined || suggestion === undefined) continue;
    if (!/^[\x20-\x7e]*$/.test(template + suggestion))
      findings.push({ line: row.line, message: `${row.template} or ${row.suggestion} has non-ASCII text` });
    if (template.split(PLACEHOLDER).join("").trim().length < MIN_LITERAL)
      findings.push({ line: row.line, message: `${row.template} ('${template}') has too little text to tell apart` });
    const earlier = seen.get(template);
    if (earlier !== undefined)
      findings.push({ line: row.line, message: `${row.template} ('${template}') repeats the template of line ${earlier}` });
    else seen.set(template, row.line);
    const thrown = sources.some((s) => s.identifiers.has(row.template) || literalsHold(s.literals, template));
    if (!thrown)
      findings.push({
        line: row.line,
        message: `nothing throws ${row.template} ('${template}'): no engine source names it or holds its text`,
      });
  }
  return findings;
}

function selfTest(): void {
  const failures: string[] = [];
  const expect = (label: string, actual: unknown, expected: unknown) => {
    if (JSON.stringify(actual) !== JSON.stringify(expected))
      failures.push(`${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`);
  };

  const pascal = scanPascal(
    "{ SErrorInComment 'not a literal' }\n(* SErrorOld *)\n// SErrorLine 'x'\n" +
      "ThrowTypeError(SErrorUsed); ThrowTypeError('it''s ' + Name + #39' gone'#10);",
  );
  expect("Pascal identifiers skip comments", ["SErrorInComment", "SErrorOld", "SErrorLine"].filter((x) => pascal.identifiers.has(x)), []);
  expect("Pascal identifier", pascal.identifiers.has("SErrorUsed"), true);
  expect("Pascal literals", pascal.literals, ["it's ", "' gone\n"]);

  const script = scanScript(
    "// 'comment'\n/* \"block\" */\nconst re = /['\"]/g; const half = a / 2; const q = b / c;\n" +
      "throw new TypeError(`Invalid URL: ${String(x)} at ${`inner ${y}`}!`);\n" +
      "throw new TypeError('spyOn: \\'' + p + '\\' failed'); if (x) return /a'b/.test(s);\n\"done\";",
  );
  expect("script literals", script, ["Invalid URL: ", " at ", "inner ", "", "!", "spyOn: '", "' failed", "done"]);

  expect("fragments", fragments("Cannot set property %s of #<%s> which has only a getter"), [
    "Cannot set property ",
    " of #<",
    "> which has only a getter",
  ]);
  const hold = (literals: string[], template: string) => literalsHold(literalIndex(literals), template);
  expect("literals hold a concatenated template", hold(["Invalid URL: "], "Invalid URL: %s"), true);
  expect("literals hold a text split across two", hold(["Map", ".groupBy requires an iterable"], "Map.groupBy requires an iterable"), true);
  expect("literals miss a different text", hold(["value is not iterable"], "'%s' is not iterable"), false);
  expect("literals miss a text split across three", hold(["Map", ".groupBy", " requires"], "Map.groupBy requires"), false);
  expect("literals miss a run inside a longer text", hold(["Invalid time value"], "Invalid time"), false);
  expect("literals miss a first run that does not start a literal", hold(["x: Invalid URL: "], "Invalid URL: %s"), false);
  expect("literals miss a text split inside a word", hold(["PlainMonthDay", " is required"], "Day is required"), false);
  expect("literals hold a text split after a space", hold(["Class constructor ", "cannot be invoked"], "Class constructor cannot be invoked"), true);

  const messages = new Map([
    ["SErrorThrown", "Thrown by name %s"],
    ["SErrorLiteral", "Thrown as text %s here"],
    ["SErrorDead", "Nobody throws this"],
    ["SErrorShort", "%s: %s"],
    ["SErrorSame", "Thrown by name %s"],
  ]);
  const suggestions = new Map([["SSuggestA", "do this"]]);
  const sources: Scanned[] = [
    { identifiers: new Set(["SErrorThrown", "SErrorShort", "SErrorSame"]), literals: literalIndex([]) },
    { identifiers: new Set(), literals: literalIndex(["Thrown as text ", " here"]) },
  ];
  const table = (names: string[]) =>
    `const\n  RUNTIME_SUGGESTION_COUNT = ${names.length};\n  RUNTIME_SUGGESTIONS: array[0..${names.length - 1}, 0..1] of string = (\n` +
    names.map((name) => `    (${name}, SSuggestA)`).join(",\n") +
    "\n  );\n";
  expect("clean table", check(table(["SErrorThrown", "SErrorLiteral"]), messages, suggestions, sources), []);
  expect(
    "findings",
    check(table(["SErrorThrown", "SErrorDead", "SErrorShort", "SErrorSame", "SErrorMissing"]), messages, suggestions, sources).map(
      (f) => `${f.line}: ${f.message}`,
    ),
    [
      "5: nothing throws SErrorDead ('Nobody throws this'): no engine source names it or holds its text",
      "6: SErrorShort ('%s: %s') has too little text to tell apart",
      "7: SErrorSame ('Thrown by name %s') repeats the template of line 4",
      "8: SErrorMissing is not in source/units/Goccia.Error.Messages.pas",
    ],
  );
  expect(
    "count",
    check(table(["SErrorThrown"]).replace("= 1;", "= 2;"), messages, suggestions, sources).map((f) => f.message),
    ["RUNTIME_SUGGESTION_COUNT is 2, the table has 1 rows"],
  );

  if (failures.length > 0) {
    for (const f of failures) console.error(f);
    process.exit(1);
  }
  console.log("check-runtime-suggestions self-test passed");
}

function main(): void {
  if (process.argv.includes("--self-test")) return selfTest();
  const read = (path: string) => readFileSync(join(ROOT, path), "utf8");
  const files = TREES.flatMap(sourceFiles).map((path) => ({ path, text: read(path) }));
  const findings = check(read(TABLE), catalogue(read(MESSAGES)), catalogue(read(SUGGESTIONS)), throwSources(files));
  for (const f of findings) console.error(`${TABLE}:${f.line}: ${f.message}`);
  if (findings.length > 0) {
    console.error(`${findings.length} problem(s) in GocciaRunner's suggestion table`);
    process.exit(1);
  }
  console.log(`${tableRows(read(TABLE)).length} runtime suggestions, each thrown by the engine`);
}

if (import.meta.main) main();
