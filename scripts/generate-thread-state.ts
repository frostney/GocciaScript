#!/usr/bin/env bun
/**
 * Writes the thread-state registry: for each unit that declares threadvars, `<Unit>.ThreadState.inc` next to it,
 * a `ThreadStateAdd(Name, SizeOf(Name), 'Unit.Name')` per threadvar, under the conditional directives that hold
 * the declaration. The unit includes it in its initialization section, so Goccia.ThreadState knows every piece of
 * a thread's engine state by address and size: an engine image (Goccia.Clone, ADR 0274) saves and restores exactly
 * these, and a thread that changes engine (Goccia.EngineSwitch) swaps them, on every platform, native TLS included
 * (where FPC emits no threadvar tables).
 *
 * A comment before its declaration, in its threadvar section, sorts a threadvar that is not that:
 *
 *   { pre-engine: <why> }     the engine's, but a host may set it before the engine exists: it moves with its engine
 *                             and is in no image (ThreadStateAddContext)
 *   { thread-owned: <why> }   the thread's, whichever engine it runs: nothing saves it (ThreadStateAddOwned)
 *
 * and one after the word `threadvar` itself, for every threadvar of that section:
 *
 *   threadvar { thread-scratch: <why> }   what a call fills for itself and no later one reads, or puts
 *                                         back to its resting value, or a hint: nothing saves it (ThreadStateAddScratch)
 *
 * Threadvars in an include file (`{$I x.inc}`) belong to the unit
 * that includes it, under the conditions around the include.
 *
 * Usage:
 *   bun run scripts/generate-thread-state.ts            writes the includes
 *   bun run scripts/generate-thread-state.ts --check    fails when one is missing, stale or not included
 *   bun run scripts/generate-thread-state.ts --self-test
 */

import { existsSync, readFileSync, readdirSync, statSync, writeFileSync } from "node:fs";
import { basename, dirname, join, relative } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = join(dirname(fileURLToPath(import.meta.url)), "..");
const TREES = ["source/engine", "source/units", "source/shared", "source/app"];
const SUFFIX = ".ThreadState.inc";
const REGISTRY_UNIT = "Goccia.ThreadState";

/** words that end a threadvar section when they start a declaration */
const SECTION_END = new Set([
  "var", "const", "type", "threadvar", "procedure", "function", "constructor", "destructor", "implementation",
  "interface", "initialization", "finalization", "begin", "end", "resourcestring", "uses", "class", "operator",
  "property", "label", "exports", "generic",
]);
/** what may follow a procedural type's `;` and still belong to the declaration */
const CALLING = new Set(["cdecl", "stdcall", "register", "pascal", "safecall", "oldfpccall", "mwpascal", "varargs"]);

type Token = { kind: "directive" | "mark" | "string" | "word" | "symbol"; text: string };
type Mark = "pre-engine" | "thread-owned" | "thread-scratch";
export type ThreadVar = { name: string; conditions: string[]; mark: Mark | null };

const REGISTER: Record<Mark | "engine", string> = {
  engine: "ThreadStateAdd",
  "pre-engine": "ThreadStateAddContext",
  "thread-owned": "ThreadStateAddOwned",
  "thread-scratch": "ThreadStateAddScratch",
};

function tokenize(src: string): Token[] {
  const out: Token[] = [];
  let i = 0;
  const n = src.length;
  while (i < n) {
    const c = src[i];
    if (c === "{") {
      const j = src.indexOf("}", i);
      if (j < 0) throw new Error("unterminated { comment");
      const body = src.slice(i + 1, j);
      if (body.startsWith("$")) out.push({ kind: "directive", text: src.slice(i, j + 1) });
      else {
        const m = /^\s*(pre-engine|thread-owned|thread-scratch):\s*\S/.exec(body);
        if (m) out.push({ kind: "mark", text: m[1] });
      }
      i = j + 1;
    } else if (src.startsWith("(*", i)) {
      const j = src.indexOf("*)", i);
      if (j < 0) throw new Error("unterminated (* comment");
      i = j + 2;
    } else if (src.startsWith("//", i)) {
      const j = src.indexOf("\n", i);
      i = j < 0 ? n : j;
    } else if (c === "'") {
      let j = i + 1;
      for (;;) {
        const k = src.indexOf("'", j);
        if (k < 0) throw new Error("unterminated string");
        if (src[k + 1] === "'") {
          j = k + 2;
          continue;
        }
        j = k + 1;
        break;
      }
      out.push({ kind: "string", text: src.slice(i, j) });
      i = j;
    } else if (/[A-Za-z_&]/.test(c)) {
      let j = i + 1;
      while (j < n && /[A-Za-z0-9_]/.test(src[j])) j++;
      out.push({ kind: "word", text: src.slice(i, j) });
      i = j;
    } else if (/\s/.test(c)) {
      i++;
    } else {
      const two = src.slice(i, i + 2);
      if ([":=", "<>", "<=", ">=", ".."].includes(two)) {
        out.push({ kind: "symbol", text: two });
        i += 2;
      } else {
        out.push({ kind: "symbol", text: c });
        i++;
      }
    }
  }
  return out;
}

function directiveName(text: string): string {
  return (/^\{\$([A-Za-z]+)/.exec(text)?.[1] ?? "").toUpperCase();
}

function includeTarget(text: string): string | null {
  const m = /^\{\$(?:I|INCLUDE)\s+([^\s}]+)\s*\}$/i.exec(text);
  if (!m || m[1].startsWith("%")) return null;
  return m[1].replace(/^'(.*)'$/, "$1");
}

type Frame = { open: string; branches: string[] };

/** a unit's threadvars, an include's spliced in where it is included, each under the conditionals around it */
export function scanUnit(
  src: string,
  readInclude: (name: string) => string | null,
  where = "unit",
): { unit: string | null; vars: ThreadVar[] } {
  const vars: ThreadVar[] = [];
  const stack: Frame[] = [];
  let unit: string | null = null;
  const conditions = () => stack.map((f) => f.open + f.branches.join(""));
  // the section state runs through includes as the compiler reads them: an include inside a threadvar section
  // declares threadvars, and one that opens or ends a section leaves it so for the text after it
  let inSection = false;
  let mark: Mark | null = null;
  let scratch = false;

  const walk = (tokens: Token[], file: string, depth: number) => {
    if (depth > 16) throw new Error(`${file}: includes nested too deeply`);
    let i = 0;
    const directive = (t: Token): boolean => {
      if (t.kind !== "directive") return false;
      const d = directiveName(t.text);
      if (d === "IFDEF" || d === "IFNDEF" || d === "IF" || d === "IFOPT") stack.push({ open: t.text, branches: [] });
      else if (d === "ELSE" || d === "ELSEIF") {
        if (!stack.length) throw new Error(`${file}: ${t.text} without an open conditional`);
        stack[stack.length - 1].branches.push(t.text);
      } else if (d === "ENDIF" || d === "IFEND") {
        if (!stack.length) throw new Error(`${file}: ${t.text} without an open conditional`);
        stack.pop();
      } else if (d === "I" || d === "INCLUDE") {
        const name = includeTarget(t.text);
        if (name) {
          const text = readInclude(name);
          if (text !== null) walk(tokenize(text), name, depth + 1);
        }
      }
      return true;
    };
    while (i < tokens.length) {
      const t = tokens[i];
      if (directive(t)) {
        i++;
        continue;
      }
      const lower = t.kind === "word" ? t.text.toLowerCase() : "";
      if (unit === null && depth === 0 && lower === "unit") {
        const parts: string[] = [];
        i++;
        while (i < tokens.length && tokens[i].text !== ";") {
          if (tokens[i].kind === "word") parts.push(tokens[i].text);
          i++;
        }
        unit = parts.join(".");
        continue;
      }
      if (lower === "threadvar") {
        inSection = true;
        mark = null;
        scratch = tokens[i + 1]?.kind === "mark" && tokens[i + 1].text === "thread-scratch";
        if (scratch) i++;
        i++;
        continue;
      }
      if (!inSection) {
        i++;
        continue;
      }
      if (t.kind === "mark") {
        if (scratch || t.text === "thread-scratch")
          throw new Error(`${file}: a thread-scratch mark covers a whole section, right after \`threadvar\``);
        mark = t.text as Mark;
        i++;
        continue;
      }
      if (t.kind === "word" && SECTION_END.has(lower)) {
        inSection = false;
        continue;
      }
      if (t.kind !== "word") throw new Error(`${file}: unexpected ${t.text} in a threadvar section`);
      // one declaration: names, ':', the type up to the ';' at depth 0 (and a calling convention after it)
      const names: string[] = [];
      while (i < tokens.length && tokens[i].text !== ":") {
        if (tokens[i].kind === "word") names.push(tokens[i].text);
        else if (tokens[i].text !== ",") throw new Error(`${file}: unexpected ${tokens[i].text} in a threadvar name list`);
        i++;
      }
      i++;
      let level = 0;
      for (;;) {
        if (i >= tokens.length) throw new Error(`${file}: threadvar ${names.join(", ")} has no end`);
        const x = tokens[i];
        if (x.kind === "directive") throw new Error(`${file}: a directive inside threadvar ${names.join(", ")}'s type`);
        const w = x.kind === "word" ? x.text.toLowerCase() : x.text;
        if (w === "(" || w === "[" || w === "record") level++;
        else if (w === ")" || w === "]" || w === "end") level--;
        else if (w === ";" && level === 0) break;
        i++;
      }
      i++;
      while (i < tokens.length && tokens[i].kind === "word" && CALLING.has(tokens[i].text.toLowerCase())) {
        i++;
        if (tokens[i]?.text === ";") i++;
      }
      for (const name of names) vars.push({ name, conditions: conditions(), mark: scratch ? "thread-scratch" : mark });
      mark = null;
    }
  };

  walk(tokenize(src), where, 0);
  if (stack.length) throw new Error(`${where}: ${stack.length} conditional(s) left open`);
  return { unit, vars };
}

export function renderInclude(unit: string, vars: ThreadVar[]): string {
  const lines = [
    `{ generated by scripts/generate-thread-state.ts from ${unit}'s threadvars: do not edit. Goccia.ThreadState says`,
    `  what each kind is for }`,
  ];
  for (const v of vars) {
    const open = v.conditions.join("");
    const close = "{$ENDIF}".repeat(v.conditions.length);
    lines.push(`${open}${REGISTER[v.mark ?? "engine"]}(${v.name}, SizeOf(${v.name}), '${unit}.${v.name}');${close}`);
  }
  return `${lines.join("\n")}\n`;
}

function pascalFiles(dir: string): string[] {
  const out: string[] = [];
  for (const name of readdirSync(dir)) {
    const path = join(dir, name);
    if (statSync(path).isDirectory()) out.push(...pascalFiles(path));
    else if (name.endsWith(".pas")) out.push(path);
  }
  return out;
}

type Plan = { unitFile: string; unit: string; include: string; text: string; registered: number };

function plan(): { plans: Plan[]; problems: string[] } {
  const problems: string[] = [];
  const plans: Plan[] = [];
  const includeDirs = TREES.map((t) => join(ROOT, t));
  const spliced = new Set<string>();
  for (const tree of TREES) {
    for (const file of pascalFiles(join(ROOT, tree))) {
      const src = readFileSync(file, "utf8");
      if (!/\bthreadvar\b/i.test(src)) {
        const own = !/\{\$(?:I|INCLUDE)\s/i.test(src);
        if (own) continue;
      }
      const readInclude = (name: string): string | null => {
        for (const d of [dirname(file), ...includeDirs]) {
          const p = join(d, name);
          if (existsSync(p) && !name.endsWith(SUFFIX)) {
            const text = readFileSync(p, "utf8");
            if (/\bthreadvar\b/i.test(text)) spliced.add(p);
            return text;
          }
        }
        return null;
      };
      let scanned: { unit: string | null; vars: ThreadVar[] };
      try {
        scanned = scanUnit(src, readInclude, relative(ROOT, file));
      } catch (e) {
        problems.push((e as Error).message);
        continue;
      }
      if (!scanned.vars.length) continue;
      if (!scanned.unit) {
        problems.push(`${relative(ROOT, file)}: threadvars outside a unit`);
        continue;
      }
      const include = scanned.unit + SUFFIX;
      plans.push({
        unitFile: file,
        unit: scanned.unit,
        include: join(dirname(file), include),
        text: renderInclude(scanned.unit, scanned.vars),
        registered: scanned.vars.length,
      });
    }
  }
  // an include file with threadvars that no unit includes would register nothing
  for (const tree of TREES) {
    for (const name of readdirSync(join(ROOT, tree))) {
      const p = join(ROOT, tree, name);
      if (!name.endsWith(".inc") || name.endsWith(SUFFIX)) continue;
      if (/\bthreadvar\b/i.test(readFileSync(p, "utf8")) && !spliced.has(p))
        problems.push(`${relative(ROOT, p)}: threadvars in an include no unit includes`);
    }
  }
  return { plans, problems };
}

/** whether the unit's initialization section includes the registry and its implementation uses the registry unit */
function wiringProblems(p: Plan): string[] {
  const src = readFileSync(p.unitFile, "utf8");
  const out: string[] = [];
  const rel = relative(ROOT, p.unitFile);
  const init = src.search(/^initialization\b/im);
  const inc = src.indexOf(`{$I ${p.unit}${SUFFIX}}`);
  if (inc < 0 || init < 0 || inc < init) out.push(`${rel}: its initialization section must {$I ${p.unit}${SUFFIX}}`);
  if (!new RegExp(`\\b${REGISTRY_UNIT.replace(".", "\\.")}\\b`).test(src))
    out.push(`${rel}: must use ${REGISTRY_UNIT} (ThreadStateAdd)`);
  return out;
}

function selfTest(): void {
  const src = `unit A.B;
interface
threadvar
  X, Y: Integer;
  { thread-owned: the run this thread carries }
  Run: TObject;
  { pre-engine: the file source,
    set by the host }
  Files: Pointer;
{$IFDEF UNIX}
  H: procedure(P: Pointer); cdecl;
{$ELSE}
  R: record A: Integer; case Byte of 0: (B: Byte); end;
{$ENDIF}
{$I vars.inc}
  Q: Integer;
implementation
{$IF DEFINED(FOO)}
{$I part.inc}
{$ENDIF}
var G: Integer;
threadvar { thread-scratch: a pass's own }
  S1: Integer;
  { and its list }
  S2: array of Byte;
threadvar Z: array[0..3] of array of Byte;
initialization
end.`;
  const part = "threadvar\n  P1: string;\n";
  const vars = "  { thread-owned: kept across engines }\n  Kept: Pointer;\n  Pending: Pointer;\n";
  const r = scanUnit(src, (n) => (n === "part.inc" ? part : n === "vars.inc" ? vars : null));
  const got = r.vars.map((v) => `${v.name}|${v.conditions.join("")}|${v.mark ?? ""}`);
  const want = [
    "X||",
    "Y||",
    "Run||thread-owned",
    "Files||pre-engine",
    "H|{$IFDEF UNIX}|",
    "R|{$IFDEF UNIX}{$ELSE}|",
    "Kept||thread-owned",
    "Pending||",
    "Q||",
    "P1|{$IF DEFINED(FOO)}|",
    "S1||thread-scratch",
    "S2||thread-scratch",
    "Z||",
  ];
  if (r.unit !== "A.B" || JSON.stringify(got) !== JSON.stringify(want)) {
    console.error(`self-test failed:\n${r.unit}\n${got.join("\n")}`);
    process.exit(1);
  }
  const text = renderInclude("A.B", r.vars);
  if (!text.includes("{$IFDEF UNIX}{$ELSE}ThreadStateAdd(R, SizeOf(R), 'A.B.R');{$ENDIF}"))
    throw new Error(`self-test: render\n${text}`);
  if (!text.includes("ThreadStateAddOwned(Run, ") || !text.includes("ThreadStateAddScratch(S2, ") || !text.includes("ThreadStateAddContext(Files, "))
    throw new Error(`self-test: kinds\n${text}`);
  console.log("self-test passed");
}

function main(): void {
  const args = process.argv.slice(2);
  if (args.includes("--self-test")) return selfTest();
  const check = args.includes("--check");
  const { plans, problems } = plan();
  let total = 0;
  for (const p of plans) {
    total += p.registered;
    const current = existsSync(p.include) ? readFileSync(p.include, "utf8") : null;
    if (current !== p.text) {
      if (check) problems.push(`${relative(ROOT, p.include)}: stale or missing (run scripts/generate-thread-state.ts)`);
      else writeFileSync(p.include, p.text);
    }
    problems.push(...wiringProblems(p));
  }
  // an include left behind by a unit that no longer declares threadvars
  const wanted = new Set(plans.map((p) => p.include));
  for (const tree of TREES)
    for (const file of pascalFiles(join(ROOT, tree)).map((f) => f.replace(/\.pas$/, SUFFIX)))
      if (existsSync(file) && !wanted.has(file)) problems.push(`${relative(ROOT, file)}: no unit declares its threadvars`);
  if (problems.length) {
    for (const p of problems) console.error(p);
    process.exit(1);
  }
  console.log(`${plans.length} units, ${total} threadvars registered`);
}

if (basename(process.argv[1] ?? "") === basename(fileURLToPath(import.meta.url))) main();
