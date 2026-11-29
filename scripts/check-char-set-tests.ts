#!/usr/bin/env bun
/**
 * Fails on a set test that a non-ASCII character can answer wrongly, and on a
 * SysUtils call that counts a string's index in the code page's bytes.
 *
 * FPC tests a `WideChar` against a set of `AnsiChar` by converting the character
 * through the string manager first. A character the conversion cannot map
 * becomes `'?'`: under the applications' string manager (ProcessEncoding, a
 * UTF-8 process code page) that is every character above U+007F, under FPC's
 * default one every character above U+00FF. So `C in ['/', '?', '#']` is true
 * for `ä` and for `日`, and `C in [#128..#255]` is false for `é` under a UTF-8
 * code page. `CharInSet(C, [...])` compares the code point itself and has
 * neither problem.
 *
 * The check reads every `in [ ... ]` set literal in source/ (comments and
 * strings aside) and fails on one that holds `'?'` or a character above
 * U+007F (`'é'`, `#233`, `#$E9`, a range ending above `#127`). A test whose
 * operand is a byte or an `AnsiChar`, which no conversion touches, carries a
 * `char-set:` comment on its line or the line above saying so. A named set
 * constant tested with `in` is outside the check: test those with
 * `CharInSet`, or guard the operand with `Ord(C) < 128` first.
 *
 * `LastDelimiter` and `IsDelimiter` exist only for the code page's strings: a
 * `string` passed to them is converted first, so under a UTF-8 code page the
 * index they answer counts bytes, and a character above U+007F before the
 * delimiter moves it. The check fails on every call; use StringIndex's
 * `LastCharIndex`, or a loop over the string's own characters.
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

type Finding = { line: number; message: string };

/** The code points a set literal's body names: quoted characters, `#n` and `#$h` codes, and range ends. */
function setCodes(body: string): number[] {
  const codes: number[] = [];
  const re = /'((?:[^']|'')+)'|#\$([0-9A-Fa-f]+)|#(\d+)/g;
  for (let m = re.exec(body); m !== null; m = re.exec(body)) {
    if (m[1] !== undefined) {
      const text = m[1].replace(/''/g, "'");
      for (const ch of text) codes.push(ch.codePointAt(0) ?? 0);
    } else if (m[2] !== undefined) codes.push(Number.parseInt(m[2], 16));
    else if (m[3] !== undefined) codes.push(Number.parseInt(m[3], 10));
  }
  return codes;
}

/** Every `in [ ... ]` set literal outside comments and strings, with the line it starts on. */
function setLiterals(text: string): Array<{ line: number; body: string }> {
  const found: Array<{ line: number; body: string }> = [];
  let line = 1;
  let i = 0;
  const n = text.length;
  while (i < n) {
    const c = text[i];
    if (c === "\n") {
      line++;
      i++;
    } else if (c === "/" && text[i + 1] === "/") {
      while (i < n && text[i] !== "\n") i++;
    } else if (c === "{") {
      while (i < n && text[i] !== "}") {
        if (text[i] === "\n") line++;
        i++;
      }
      i++;
    } else if (c === "(" && text[i + 1] === "*") {
      i += 2;
      while (i < n && !(text[i] === "*" && text[i + 1] === ")")) {
        if (text[i] === "\n") line++;
        i++;
      }
      i += 2;
    } else if (c === "'") {
      i++;
      while (i < n && text[i] !== "'" && text[i] !== "\n") i++;
      i++;
    } else if ((c === "i" || c === "I") && /^in\s*\[/i.test(text.slice(i, i + 64)) &&
               (i === 0 || !/[A-Za-z0-9_]/.test(text[i - 1]))) {
      const start = line;
      i = text.indexOf("[", i) + 1;
      let body = "";
      while (i < n && text[i] !== "]") {
        if (text[i] === "'") {
          let j = i + 1;
          while (j < n && !(text[j] === "'" && text[j + 1] !== "'")) j += text[j] === "'" ? 2 : 1;
          body += text.slice(i, j + 1);
          i = j + 1;
          continue;
        }
        if (text[i] === "\n") line++;
        body += text[i];
        i++;
      }
      i++;
      found.push({ line: start, body });
    } else {
      i++;
    }
  }
  return found;
}

/** The text with its comments and strings blanked (newlines kept), so a pattern matches code only. */
function codeOnly(text: string): string {
  let out = "";
  let i = 0;
  const n = text.length;
  const blank = (s: string) => s.replace(/[^\n]/g, " ");
  while (i < n) {
    const c = text[i];
    let end = i + 1;
    if (c === "/" && text[i + 1] === "/") {
      end = text.indexOf("\n", i);
      if (end < 0) end = n;
    } else if (c === "{") {
      end = text.indexOf("}", i) + 1 || n;
    } else if (c === "(" && text[i + 1] === "*") {
      end = text.indexOf("*)", i + 2);
      end = end < 0 ? n : end + 2;
    } else if (c === "'") {
      end = i + 1;
      while (end < n && text[end] !== "'" && text[end] !== "\n") end++;
      end++;
    } else {
      out += c;
      i++;
      continue;
    }
    out += blank(text.slice(i, end));
    i = end;
  }
  return out;
}

function check(text: string): Finding[] {
  const lines = text.split("\n");
  const findings: Finding[] = [];
  const code = codeOnly(text);
  for (const m of code.matchAll(/\b(LastDelimiter|IsDelimiter)\s*\(/gi)) {
    findings.push({
      line: code.slice(0, m.index).split("\n").length,
      message: `${m[1]} converts a string to the code page and counts its bytes: use LastCharIndex (StringIndex)`,
    });
  }
  for (const { line, body } of setLiterals(text)) {
    const codes = setCodes(body);
    const question = codes.includes(0x3f);
    const high = codes.some((code) => code > 0x7f);
    if (!question && !high) continue;
    const here = lines[line - 1] ?? "";
    const above = lines[line - 2] ?? "";
    if (here.includes("char-set:") || above.includes("char-set:")) continue;
    findings.push({
      line,
      message: question
        ? "a set test holding '?' matches any character the string manager cannot convert: use CharInSet"
        : "a set test holding a character above U+007F misses it under a UTF-8 code page: use CharInSet",
    });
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
  const flagged: Array<[string, string]> = [
    ["question mark", "if S[I] in ['/', '?', '#'] then"],
    ["question mark over two lines", "if (P in ['(', '[',\n  '?', '+']) then"],
    ["a code above U+007F", "while C in ['a'..'z', #128..#255] do"],
    ["a hex code above U+007F", "if C in [#$E9] then"],
    ["a quoted character above U+007F", "if C in ['é'] then"],
    ["the code of '?'", "if C in [#63] then"],
    ["LastDelimiter", "I := LastDelimiter('/', S);"],
    ["IsDelimiter", "if IsDelimiter('/', S, I) then"],
  ];
  const passing: Array<[string, string]> = [
    ["ASCII only", "if C in ['/', '#', 'a'..'z'] then"],
    ["CharInSet", "if CharInSet(C, ['/', '?', '#']) then"],
    ["a char-set comment", "// char-set: B is a byte\nif B in [Ord('?')] then"],
    ["a comment holding a set", "{ C in ['?'] } X := 1;"],
    ["a string holding a set", "S := 'C in [''?'']';"],
    ["an integer set", "if K in [1, 2, 3] then"],
    ["an identifier ending in in", "Begin_in [1]"],
    ["LastCharIndex", "I := LastCharIndex('/', S);"],
    ["LastDelimiter in a comment", "// LastDelimiter('/', S) counts bytes\nI := 0;"],
  ];
  let failures = 0;
  for (const [name, text] of flagged) {
    const found = check(text);
    if (found.length !== 1) {
      console.error(`self-test: "${name}" should be flagged once, got ${found.length}`);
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
