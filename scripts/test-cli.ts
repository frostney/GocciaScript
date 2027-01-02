#!/usr/bin/env bun
/**
 * test-cli.ts
 *
 * Common CLI options tested across all apps: stdin smoke, --help, --allow-ffi,
 * --compat-asi, --source-type, .mjs source-type inference, .cjs Script entries, imported .cjs refusals, --compat-var, --compat-loose-equality, --compat-non-strict-mode,
 * --compat-for-in-loop, --compat-while-loops, --compat-annex-b, --warning-unsupported-features,
 * --timeout, --max-instructions, --max-memory, --max-stack, --log,
 * example scripts (test-examples.ts runs the ones in folders of their own).
 */

import {
  verifyConsoleLocaleEncoding,
  verifyErrorReportEncoding,
  verifyOutputEncoding,
  verifyReportEncoding,
  verifyReporterEncoding,
  verifySourceInputEncoding,
} from "./test-cli-output-encoding";
import {
  writeFileSync,
  readFileSync,
  existsSync,
  mkdirSync,
  symlinkSync,
  linkSync,
  realpathSync,
} from "fs";
import { join, resolve } from "path";
import {
  RUNNER,
  BARE,
  REPL,
  TESTRUNNER,
  TEST262RUNNER,
  BUNDLER,
  BENCHRUNNER,
} from "./test-cli/binaries";
import { canCapMemory, containsLine, normalizeLineEndings, runLoaderJson } from "./test-cli/assertions";
import { expectGrowsLinearly, GROWTH_FACTOR, GROWTH_ROUNDS, readTimedRounds } from "./test-cli/growth";
import { assertPeakRssBelow, formatMib, type PeakRssRun, runWithPeakRss } from "./test-cli/rss";
import { mkdtemp, clean } from "./test-cli/tmpdir";
import { verifyModuleIdentity, verifyReloadedModuleRecord } from "./test-cli/module-identity";
import { $, recordSpawned, spawnSync } from "./test-cli/spawn";

verifyOutputEncoding();
verifyErrorReportEncoding();
verifyReporterEncoding();
verifyConsoleLocaleEncoding();
verifySourceInputEncoding();
verifyReportEncoding();
verifyModuleIdentity();
verifyReloadedModuleRecord();

// -- Stdin smoke (Loader) ------------------------------------------------------

console.log("Stdin smoke...");
{
  const out = await $`echo 'const x = 2 + 2; x;' | ${RUNNER} --print -`.text();
  if (!containsLine(out, "4")) throw new Error(`Expected 4 on its own line, got: ${out}`);
}

console.log("Module top-level await keeps the last value and fails only on its own awaits...");
{
  // A module entry with top-level await is an async body (ES2026
  // §16.2.1.7.3.2 ExecuteModule step 10). Its last statement's value is still
  // the run's result, and is never adopted as if the module had awaited it.
  for (const [source, expected] of [
    ["await 0; 42;", 42],
    ["await 0; ({ answer: 42 });", { answer: 42 }],
    ["await 0; const p = Promise.reject('handled'); p.catch(() => {}); p;", {}],
    ["await 0; new Promise(() => {});", {}],
    ["await 0; ({ then() { console.log('then called'); } });", {}],
  ] as const) {
    const { exitCode, json, stderr } = runLoaderJson(source, ["--source-type=module"]);
    if (exitCode !== 0 || JSON.stringify(json.files?.[0]?.result) !== JSON.stringify(expected) ||
        JSON.stringify(json.output).includes("then called"))
      throw new Error(
        `Module ${JSON.stringify(source)} should exit 0 with result ${JSON.stringify(expected)}, ` +
          `got exit ${exitCode}, result ${JSON.stringify(json.files?.[0]?.result)}, output ${JSON.stringify(json.output)}${stderr}`,
      );
  }
  const printed = await $`printf %s 'await 0; 42;' | ${RUNNER} --source-type=module --print -`.text();
  if (!containsLine(printed, "42")) throw new Error(`Expected 42 on its own line, got: ${printed}`);
  const rejected = runLoaderJson("await 0; await Promise.reject(new TypeError('rejected'));", ["--source-type=module"]);
  if (rejected.exitCode === 0 || rejected.json.error?.type !== "TypeError")
    throw new Error(`A rejected top-level await should fail with its TypeError, got exit ${rejected.exitCode}, ${JSON.stringify(rejected.json.error)}`);
}

console.log("Module code releases what a top-level statement read; only an entry keeps a completion value...");
{
  // A sandbox entry runs through the engine's module evaluation, where the
  // module's bindings live in its environment record and a read copies a
  // binding's value into a register of the module's frame. Each top-level
  // statement clears the registers it used, so a value the module read and
  // dropped is free for the next allocation under the memory limit.
  const tmp = mkdtemp("goccia-module-top-level-");
  try {
    const size = "6 * 1024 * 1024";
    const allocateAgain =
      `try { const again = new ArrayBuffer(${size}); console.log("again ok", again.byteLength); } ` +
      `catch (error) { console.log("again refused", error.name); }`;
    const shapes: Record<string, string> = {
      "awaited.mjs": `const make = async () => new ArrayBuffer(${size});\nlet buffer = await make();\n` +
        `const length = buffer.byteLength;\nbuffer = null;\n${allocateAgain}\n`,
      "not-awaited.mjs": `let buffer = new ArrayBuffer(${size});\nconst length = buffer.byteLength;\n` +
        `buffer = null;\n${allocateAgain}\n`,
    };
    for (const [name, source] of Object.entries(shapes)) {
      writeFileSync(join(tmp, name), source);
      const proc = spawnSync([resolve(RUNNER), "--sandbox", "--max-memory=10MiB", name], {
        cwd: tmp,
        stdout: "pipe",
        stderr: "pipe",
      });
      const out = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode !== 0 || !containsLine(out, "again ok 6291456"))
        throw new Error(`Sandbox module ${name} should allocate again after dropping its value, got exit ${proc.exitCode}: ${out}`);
    }

    // A script entry that imports its own file loads it as a separate module
    // (docs/engine/README.md, Script entries with imports), which keeps no
    // completion value either: its
    // expression statement's buffer is free for the allocation after it.
    writeFileSync(
      join(tmp, "self.js"),
      [
        "const first = !globalThis.selfImported;",
        "globalThis.selfImported = true;",
        'if (first) import("./self.js");',
        `first ? 0 : new ArrayBuffer(${size});`,
        `if (!first) { ${allocateAgain} }`,
      ].join("\n") + "\n",
    );
    const selfImport = spawnSync(
      [resolve(RUNNER), "--source-type=script", "--max-memory=10MiB", "self.js"],
      { cwd: tmp, stdout: "pipe", stderr: "pipe" },
    );
    const selfOut = selfImport.stdout.toString() + selfImport.stderr.toString();
    if (selfImport.exitCode !== 0 || !containsLine(selfOut, "again ok 6291456"))
      throw new Error(`A script entry's import of its own file should keep no completion value, got exit ${selfImport.exitCode}: ${selfOut}`);

    // An imported module reports no completion value; the entry's last
    // statement value is still the run's result, from the runner and from a
    // sandbox entry alike.
    writeFileSync(join(tmp, "dependency.mjs"), "export const one = 1;\n99;\n");
    writeFileSync(join(tmp, "entry.mjs"), 'import { one } from "./dependency.mjs";\n41 + one;\n');
    const runner = spawnSync([resolve(RUNNER), "--output=compact-json", "entry.mjs"], {
      cwd: tmp,
      stdout: "pipe",
      stderr: "pipe",
    });
    const result = JSON.parse(runner.stdout.toString()).files?.[0]?.result;
    if (runner.exitCode !== 0 || result !== 42)
      throw new Error(`An entry module's result should stay 42, got exit ${runner.exitCode}, result ${JSON.stringify(result)}: ${runner.stderr.toString()}`);
    const sandboxed = spawnSync(
      [resolve(RUNNER), "--sandbox", "--copy", "dependency.mjs", "--print", "entry.mjs"],
      { cwd: tmp, stdout: "pipe", stderr: "pipe" },
    );
    const printed = sandboxed.stdout.toString();
    if (sandboxed.exitCode !== 0 || !containsLine(printed, "42") || containsLine(printed, "99"))
      throw new Error(`A sandbox entry module should print 42, got exit ${sandboxed.exitCode}: ${printed}${sandboxed.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
}

console.log("REPL stdin decodes UTF-8...");
{
  const repl = spawnSync([REPL], {
    stdin: new TextEncoder().encode('"😀".length;\n'),
    stdout: "pipe",
    stderr: "pipe",
  });
  const output = repl.stdout.toString() + repl.stderr.toString();
  const hasExpectedResult = normalizeLineEndings(output)
    .split("\n")
    .some((line) => line === "2" || line === "> 2");
  if (repl.exitCode !== 0 || !hasExpectedResult)
    throw new Error(`REPL UTF-8 stdin expected UTF-16 length 2, got: ${output}`);
}

console.log("Top-level lexical TDZ...");
for (const [label, source] of [
  ["let", "let x = x;\n"],
  ["const", "const x = x;\n"],
] as const) {
  const { exitCode, json } = runLoaderJson(source);
  if (exitCode === 0) throw new Error(`Top-level ${label} self-reference should fail`);
  if (json.error?.type !== "ReferenceError")
    throw new Error(`Top-level ${label} self-reference should throw ReferenceError, got ${json.error?.type}`);
}

console.log("Stack frames locate each caller at the call it is making...");
{
  // The docs/errors.md § Stack Traces sample. Each caller frame is located at
  // its own call to the next frame, and the top level at its call to outer.
  // Every position is the one V8 (Node) prints: a call at its callee's name,
  // and the failed read at the property name.
  const source = [
    "const inner = (obj) => {",
    "  return obj.x;",
    "};",
    "const middle = (obj) => {",
    "  inner(obj);",
    "};",
    "const outer = () => {",
    "  middle(null);",
    "};",
    "try {",
    "  outer();",
    "} catch (e) {",
    "  console.log(e.stack);",
    "}",
    "",
  ].join("\n");
  const proc = spawnSync([RUNNER], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  const out = proc.stdout.toString();
  for (const frame of [
    "    at inner (<stdin>:2:14)",
    "    at middle (<stdin>:5:3)",
    "    at outer (<stdin>:8:3)",
    "    at <module> (<stdin>:11:3)",
  ]) {
    if (!containsLine(out, frame))
      throw new Error(`Stack should contain "${frame}", got: ${out}`);
  }
}

console.log("A computed static field's initializer is named from its key...");
{
  // A static field initializer runs as its own method (ES2026 §15.7.10), and
  // an anonymous function or class in it still takes its name from the
  // computed key (§8.4.5 NamedEvaluation).
  const source = [
    "const key = Symbol('sym');",
    "class Base { static greet() { return 'base'; } }",
    "class C extends Base {",
    "  static ['arrow'] = () => super.greet();",
    "  static [key] = () => 'fn';",
    "  static ['klass'] = class { static ownName = this.name; };",
    "}",
    "console.log([C.arrow.name, C.arrow(), C[key].name, C.klass.name, C.klass.ownName].join(','));",
    "const E = class extends Base {",
    "  static ['arrow'] = () => super.greet();",
    "  static [key] = () => 'fn';",
    "  static ['klass'] = class { static ownName = this.name; };",
    "};",
    "console.log([E.arrow.name, E.arrow(), E[key].name, E.klass.name, E.klass.ownName].join(','));",
    "",
  ].join("\n");
  const proc = spawnSync([RUNNER], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  // (A field initializer is parsed with neither [Yield] nor [Await], §15.7.1,
  // so a yield there is a SyntaxError rather than a suspension to name.)
  const out = proc.stdout.toString().trim().split(/\r?\n/).slice(0, 2).join("|");
  const expected = "arrow,base,[sym],klass,klass|arrow,base,[sym],klass,klass";
  if (proc.exitCode !== 0 || out !== expected)
    throw new Error(`Computed static field names expected ${expected}, got: ${proc.stdout.toString()}${proc.stderr.toString()}`);
}

console.log("A script read from stdin makes new private names each time it evaluates a class...");
{
  // ES2026 §15.7.14 ClassDefinitionEvaluation: each evaluation of a class
  // makes a new Private Name for each private identifier, so one class
  // expression evaluated twice gives two brands, whatever the source is named.
  const source = [
    "const slotsClass = () => class { #s; static has(o) { return #s in o; } };",
    "const A = slotsClass(), B = slotsClass();",
    "console.log([A.has(new A()), A.has(new B()), B.has(new A())].join(','));",
    "",
  ].join("\n");
  const proc = spawnSync([RUNNER], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  const out = proc.stdout.toString().trim().split(/\r?\n/)[0];
  if (proc.exitCode !== 0 || out !== "true,false,false")
    throw new Error(`A class evaluated twice from stdin expected two brands (true,false,false), got: ${proc.stdout.toString()}${proc.stderr.toString()}`);
}

console.log("--output=json reports where a thrown error was created...");
{
  const { exitCode, json } = runLoaderJson(
    'const fail = () => {\n  throw new TypeError("boom");\n};\nfail();\n',
  );
  if (exitCode === 0) throw new Error(`A thrown TypeError should fail the run`);
  if (json.error?.line !== 2 || json.error?.column !== 9)
    throw new Error(
      `JSON error should be located at 2:9, got ${json.error?.line}:${json.error?.column}`,
    );
}

// The `-->` header of a diagnostic, and the column of the caret in the code
// frame under it, counted from the first character after the gutter's "| ".
const codeFrameLocation = (out: string): { header: string; caretColumn: number } => {
  const lines = normalizeLineEndings(out).split("\n");
  const at = lines.findIndex((line) => line.trimStart().startsWith("--> "));
  if (at < 0) return { header: "", caretColumn: 0 };
  const caretLine = lines.slice(at + 1).find((line) => /^\s*\|\s*\^/.test(line));
  const caretColumn = caretLine
    ? caretLine.indexOf("^") - caretLine.indexOf("|") - 1
    : 0;
  return { header: lines[at].trim(), caretColumn };
};

console.log("An uncaught failed property read is located at its property name...");
{
  const tmp = mkdtemp("goccia-member-read-");
  try {
    const file = join(tmp, "member.js");
    // Node reports `obj.x` at `x`, `holder.a.b` at `b`, the property whose read
    // failed, and a computed read at its `[`.
    const cases = [
      ["const inner = (obj) => {\n  return obj.x;\n};\ninner(null);\n", 2, 14],
      ["const holder = { a: null };\nconst read = () => holder.a.b;\nread();\n", 2, 29],
      ['const holder = { a: null };\nconst read = () => holder.a["b"];\nread();\n', 2, 28],
    ] as const;
    for (const [source, line, column] of cases) {
      writeFileSync(file, source);
      const proc = spawnSync([RUNNER, file], {
        stdout: "pipe",
        stderr: "pipe",
      });
      const out = proc.stdout.toString() + proc.stderr.toString();
      const { header, caretColumn } = codeFrameLocation(out);
      if (proc.exitCode === 0 || header !== `--> ${file}:${line}:${column}` || caretColumn !== column)
        throw new Error(
          `Failed read should be located at ${line}:${column} with the caret under it, got header "${header}", caret ${caretColumn}: ${out}`,
        );
    }
  } finally {
    clean(tmp);
  }
}

console.log("A failed strict-types parameter, catch parameter or return check is located at what it checks...");
{
  const tmp = mkdtemp("goccia-strict-parameter-");
  try {
    const file = join(tmp, "param.ts");
    const cases = [
      ['const f = (x: number) => x;\nf("a");\n', 1, 12],
      ['const f = (a: string,\n  x: number) => x;\nf("s", "a");\n', 2, 3],
      ['const o = {\n  set v(x: number) {},\n};\no.v = "a";\n', 2, 9],
      // a parameter with a default, checked once the default applies
      ['const f = (a,\n  x: number = 1) => x;\nf(0, "a");\n', 2, 3],
      // a catch parameter, checked as the clause binds the caught value
      ['try {\n  throw 1;\n} catch (e: string) {\n}\n', 3, 10],
      // a return type, checked at the value returned: a return's, a concise body's
      ['const f = (x): number => {\n  return x;\n};\nf("a");\n', 2, 10],
      ['const f = (x): number =>\n  x;\nf("a");\n', 2, 3],
      // undefined, from a bare return at the statement and from the end of the body at its closing brace
      ["const f = (): number => {\n  return;\n};\nf();\n", 2, 3],
      ["const f = (): number => {\n};\nf();\n", 2, 1],
    ] as const;
    for (const [source, line, column] of cases) {
      writeFileSync(file, source);
      const proc = spawnSync([RUNNER, file, "--strict-types"], {
        stdout: "pipe",
        stderr: "pipe",
      });
      const out = proc.stdout.toString() + proc.stderr.toString();
      const { header, caretColumn } = codeFrameLocation(out);
      if (proc.exitCode === 0 || header !== `--> ${file}:${line}:${column}` || caretColumn !== column)
        throw new Error(
          `A failed type check should be located at ${line}:${column} with the caret under it, got header "${header}", caret ${caretColumn}: ${out}`,
        );
    }
    // An indexed access type is the type of the property it names.
    writeFileSync(
      file,
      'type N = { kind: "text" | "row" };\nconst f = (kind: N["kind"]) => kind;\nconsole.log(f("text"));\n',
    );
    const indexed = spawnSync([RUNNER, file, "--strict-types"], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const indexedOut = indexed.stdout.toString() + indexed.stderr.toString();
    if (indexed.exitCode !== 0 || !indexedOut.includes("text"))
      throw new Error(`An indexed access parameter should accept "text", got: ${indexedOut}`);
  } finally {
    clean(tmp);
  }
}

console.log("A failed import() is located at the import() call...");
{
  const tmp = mkdtemp("goccia-dynamic-import-missing-");
  try {
    const topLevel = join(tmp, "dyn.js");
    writeFileSync(topLevel, 'const x = 1;\nimport("./nope.js");\n');
    const inAsync = join(tmp, "dyn-async.js");
    writeFileSync(
      inAsync,
      'const load = async () => {\n  await import("./nope.js");\n};\nload();\n',
    );
    const cases = [
      [topLevel, 2, 1, '2 | import("./nope.js");'],
      [inAsync, 2, 9, '2 |   await import("./nope.js");'],
    ] as const;
    for (const [file, line, column, excerpt] of cases) {
      const proc = spawnSync([RUNNER, file], {
        stdout: "pipe",
        stderr: "pipe",
      });
      const out = proc.stdout.toString() + proc.stderr.toString();
      const { header, caretColumn } = codeFrameLocation(out);
      if (
        proc.exitCode === 0 ||
        !out.includes('Module not found: "./nope.js"') ||
        header !== `--> ${file}:${line}:${column}` ||
        caretColumn !== column ||
        !out.includes(excerpt)
      )
        throw new Error(
          `A failed import() should be located at ${line}:${column} with a code frame, got: ${out}`,
        );
      const json = spawnSync([RUNNER, file, "--output=json"], {
        stdout: "pipe",
        stderr: "pipe",
      });
      const error = JSON.parse(json.stdout.toString()).error;
      if (error?.line !== line || error?.column !== column)
        throw new Error(
          `A failed import() should report ${line}:${column} in JSON, got ${error?.line}:${error?.column}`,
        );
    }
  } finally {
    clean(tmp);
  }
}

console.log("A static import of a missing module is located at its declaration...");
{
  const tmp = mkdtemp("goccia-static-import-missing-");
  try {
    const entry = join(tmp, "entry.js");
    writeFileSync(entry, 'const y = 2;\nimport { a } from "./missing.js";\nconsole.log(a);\n');
    // A module the entry imports fails the same way, located in its own file.
    const viaDep = join(tmp, "via-dep.js");
    writeFileSync(viaDep, 'import { b } from "./dep.js";\nconsole.log(b);\n');
    const dep = join(tmp, "dep.js");
    writeFileSync(dep, '// dep\nexport { a as b } from "./missing.js";\n');
    const cases = [
      [entry, `--> ${entry}:2:1`],
      // Module requests resolve from the canonical referrer directory. On Windows
      // the native realpath expands the 8.3 components that tmpdir() may use.
      [viaDep, `--> ${realpathSync.native(dep)}:2:1`],
    ] as const;
    for (const [file, expected] of cases) {
      const proc = spawnSync([RUNNER, file], {
        stdout: "pipe",
        stderr: "pipe",
      });
      const out = proc.stdout.toString() + proc.stderr.toString();
      const { header } = codeFrameLocation(out);
      if (
        proc.exitCode === 0 ||
        !out.includes('Module not found: "./missing.js"') ||
        !out.includes("Resolved to: ") ||
        header !== expected
      )
        throw new Error(
          `A missing static import should be located at "${expected}", got: ${out}`,
        );
    }
  } finally {
    clean(tmp);
  }
}

console.log("--output=json names an uncaught private-member error's member as written...");
for (const [label, source, message] of [
  [
    "field",
    "class C {\n  #p = 1;\n  static read(o) { return o.#p; }\n}\nC.read({});\n",
    "Private field #p is not accessible",
  ],
  [
    "method",
    "class C {\n  #m() {}\n  static write(o) { o.#m = 1; }\n}\nC.write(new C());\n",
    "Private method #m is not writable",
  ],
] as const) {
  const { exitCode, json } = runLoaderJson(source);
  if (exitCode === 0) throw new Error(`An uncaught private ${label} error should fail the run`);
  if (json.error?.type !== "TypeError" || json.error?.message !== message)
    throw new Error(
      `JSON private ${label} error should be TypeError "${message}", got ${json.error?.type} "${json.error?.message}"`,
    );
}

console.log("Top-level const with a mismatched strict type...");
{
  const { exitCode, json } = runLoaderJson(
    "const limit: string = 16;\nconst read = () => limit;\nread();\n",
    ["--strict-types"],
  );
  if (exitCode === 0) throw new Error(`Mismatched top-level const type should fail`);
  if (json.error?.type !== "TypeError")
    throw new Error(`Mismatched top-level const type should throw TypeError, got ${json.error?.type}`);
}

console.log("REPL top-level const across inputs...");
{
  const repl = spawnSync([REPL], {
    stdin: new TextEncoder().encode(
      [
        "const limit = 16; const readSameInput = () => limit;",
        "const readLaterInput = () => limit + 1;",
        "const limit = 17;",
        "[readSameInput(), readLaterInput(), limit].join(\",\");",
        "",
      ].join("\n"),
    ),
    stdout: "pipe",
    stderr: "pipe",
  });
  const output = normalizeLineEndings(repl.stdout.toString() + repl.stderr.toString());
  if (repl.exitCode !== 0 || !output.includes("16,17,16"))
    throw new Error(`REPL top-level const across inputs expected 16,17,16, got: ${output}`);
  if (!output.includes("SyntaxError"))
    throw new Error(`REPL should reject redeclaring a top-level const, got: ${output}`);
}

console.log("REPL strict-types checks writes to typed top-level bindings from later inputs...");
{
  const repl = spawnSync([REPL, "--strict-types", "--compat-var", "--compat-function"], {
    stdin: new TextEncoder().encode(
      [
        'let text: string = "a"; var count: number = 1;',
        'try { text = 5; } catch (e) { console.log("let:" + e.name); }',
        'try { count = "x"; } catch (e) { console.log("var:" + e.name); }',
        'try { globalThis.count = "x"; } catch (e) { console.log("prop:" + e.name); }',
        'var count: string = "y";',
        'function count() {}',
        'globalThis.loose = 1;',
        'var loose: number = 2;',
        'delete globalThis.loose; globalThis.loose = "free"; console.log("loose:" + loose);',
        'text = "b"; count = 2; console.log("kept:" + text + count);',
        // the setter's backing store is untyped, so only the typed var's check can refuse a value; a refused
        // value never reaches the setter (calls stays at 1, from the initializer)
        'let held; let calls = 0; Object.defineProperty(globalThis, "viaSetter", { configurable: true, get() { return held; }, set(v) { calls++; held = v; } });',
        'var viaSetter: number = 2;',
        'try { viaSetter = "x"; } catch (e) { console.log("setter:" + e.name + calls); }',
        'try { Reflect.set(globalThis, "viaSetter", "x"); } catch (e) { console.log("reflect-setter:" + e.name + calls); }',
        'try { new Proxy(globalThis, {}).viaSetter = "x"; } catch (e) { console.log("proxy-setter:" + e.name + calls); }',
        'try { Object.create(globalThis).viaSetter = "x"; } catch (e) { console.log("inherited-setter:" + e.name + calls + typeof held); }',
        // the setter itself takes any value: called directly, it stores the string
        'Object.getOwnPropertyDescriptor(globalThis, "viaSetter").set.call(globalThis, "direct"); console.log("direct:" + calls + held);',
        "",
      ].join("\n"),
    ),
    stdout: "pipe",
    stderr: "pipe",
  });
  const output = normalizeLineEndings(repl.stdout.toString() + repl.stderr.toString());
  for (const expected of [
    "let:TypeError",
    "var:TypeError",
    "prop:TypeError",
    "loose:free",
    "kept:b2",
    "setter:TypeError1",
    "reflect-setter:TypeError1",
    "proxy-setter:TypeError1",
    "inherited-setter:TypeError1number",
    "direct:2direct",
  ])
    if (!output.includes(expected))
      throw new Error(`REPL strict-types across inputs expected ${expected}, got: ${output}`);
  // a later var of the name keeps the first type (its initializer is checked against it), and a function
  // declaration that would replace a number-typed var is refused before it is bound
  const typeErrors = output.split("\n").filter((line) => line.includes("Type 'string' is not assignable to type 'number'"));
  const functionErrors = output.split("\n").filter((line) => line.includes("Type 'function' is not assignable to type 'number'"));
  if (typeErrors.length < 1 || functionErrors.length !== 1)
    throw new Error(`REPL strict-types redeclarations expected TypeErrors, got: ${output}`);
}

console.log("REPL import bindings across inputs...");
{
  const tmp = mkdtemp("goccia-repl-import-");
  try {
    writeFileSync(
      join(tmp, "dep.mjs"),
      [
        "export const answer = 42;",
        "export let count = 0;",
        "export const increment = () => { count = count + 1; };",
        'export default "fallback";',
        "",
      ].join("\n"),
    );
    const repl = spawnSync([resolve(REPL)], {
      cwd: tmp,
      stdin: new TextEncoder().encode(
        [
          'import { answer, count, increment } from "./dep.mjs";',
          'import { answer as renamed } from "./dep.mjs";',
          'import fallback from "./dep.mjs";',
          'import * as ns from "./dep.mjs";',
          '[answer, renamed, fallback, ns.answer].join(",");',
          "increment();",
          '["live", count, ns.count].join(":");',
          "answer = 1;",
          "const answer = 2;",
          'import { count as renamed } from "./dep.mjs";',
          '["kept", answer, renamed].join(":");',
          "",
        ].join("\n"),
      ),
      stdout: "pipe",
      stderr: "pipe",
    });
    const output = normalizeLineEndings(repl.stdout.toString() + repl.stderr.toString());
    if (repl.exitCode !== 0 || !output.includes("42,42,fallback,42"))
      throw new Error(`REPL imports across inputs expected 42,42,fallback,42, got: ${output}`);
    if (!output.includes("live:1:1"))
      throw new Error(`REPL import binding should stay live across inputs, got: ${output}`);
    if (!output.includes("TypeError: Assignment to constant variable 'answer'"))
      throw new Error(`REPL should reject assigning to an import binding, got: ${output}`);
    if (!output.includes("SyntaxError: Identifier 'answer' has already been declared"))
      throw new Error(`REPL should reject redeclaring an imported name, got: ${output}`);
    if (!output.includes("SyntaxError: Identifier 'renamed' has already been declared"))
      throw new Error(`REPL should reject importing an already imported name again, got: ${output}`);
    if (!output.includes("kept:42:42"))
      throw new Error(`REPL import binding should survive the rejected inputs, got: ${output}`);

    // A missing export is rejected before the input runs, so the name is
    // never declared and a corrected import of it succeeds (#1274).
    const retry = spawnSync([resolve(REPL)], {
      cwd: tmp,
      stdin: new TextEncoder().encode(
        [
          'import { missing as answer } from "./dep.mjs";',
          'import { answer } from "./dep.mjs";',
          '["retried", answer].join(":");',
          "",
        ].join("\n"),
      ),
      stdout: "pipe",
      stderr: "pipe",
    });
    const retryOutput = normalizeLineEndings(retry.stdout.toString() + retry.stderr.toString());
    if (!retryOutput.includes('has no export named "missing"'))
      throw new Error(`REPL should reject a missing export, got: ${retryOutput}`);
    if (retry.exitCode !== 0 || !retryOutput.includes("retried:42"))
      throw new Error(`REPL should accept a corrected import after a missing export, got: ${retryOutput}`);
  } finally {
    clean(tmp);
  }
}

// -- Stdin smoke (TestRunner) --------------------------------------------------

console.log("Stdin smoke (TestRunner)...");
{
  const src = `test("two plus two", () => { expect(2 + 2).toBe(4); });\n`;

  // No positional argument -> stdin
  const out = await $`echo ${src} | ${TESTRUNNER} --no-progress`.text();
  if (!out.includes("Passed: 1")) throw new Error(`TestRunner stdin (no arg) expected Passed: 1, got: ${out}`);

  // Sole "-" arg -> stdin
  const outDash = await $`echo ${src} | ${TESTRUNNER} - --no-progress`.text();
  if (!outDash.includes("Passed: 1")) throw new Error(`TestRunner stdin ("-" arg) expected Passed: 1, got: ${outDash}`);
}

// -- Stdin smoke (BenchmarkRunner) ---------------------------------------------

console.log("Stdin smoke (BenchmarkRunner)...");
{
  const src = `import { bench, group } from "goccia:microbench"; group("stdin", () => { bench("sum", () => 1 + 1); });\n`;
  const out = await $`echo ${src} | ${BENCHRUNNER} --source-type=module --no-progress 2>&1`.text();
  if (!out.includes("sum")) throw new Error(`BenchmarkRunner stdin expected "sum" benchmark, got: ${out}`);

  const outDash = await $`echo ${src} | ${BENCHRUNNER} - --source-type=module --no-progress 2>&1`.text();
  if (!outDash.includes("sum")) throw new Error(`BenchmarkRunner stdin ("-" arg) expected "sum" benchmark, got: ${outDash}`);
}

// -- Stdin mixed-with-paths rejection (all three runners) ----------------------

console.log("Stdin mixed-with-paths rejection (Loader, TestRunner, BenchmarkRunner)...");
{
  const tmp = mkdtemp("goccia-stdin-mix-");
  try {
    const f = join(tmp, "x.js");
    writeFileSync(f, "1;\n");

    for (const [bin, label] of [[RUNNER, "Loader"], [TESTRUNNER, "TestRunner"], [BENCHRUNNER, "BenchmarkRunner"]] as const) {
      const proc = await $`${bin} - ${f} 2>&1`.nothrow();
      if (proc.exitCode === 0) throw new Error(`${label} should reject "-" mixed with file paths`);
      if (!proc.text().includes("stdin is supported only as the sole input"))
        throw new Error(`${label} mixed-path error missing unified message, got: ${proc.text()}`);
    }
  } finally {
    clean(tmp);
  }
}

// -- --help (all 6 apps) -------------------------------------------------------

console.log("--help (all 6 apps)...");
for (const bin of [RUNNER, BARE, REPL, TESTRUNNER, BUNDLER, BENCHRUNNER]) {
  const help = await $`${bin} --help 2>&1`.text();
  if (!help.includes("--")) throw new Error(`${bin} --help missing options`);
  if (!help.includes("--warning-unsupported-features"))
    throw new Error(`${bin} --help missing --warning-unsupported-features`);
  if (!help.includes("--deterministic[=<seed>]"))
    throw new Error(`${bin} --help missing --deterministic[=<seed>]`);
}

// -- --deterministic -----------------------------------------------------------

console.log("--deterministic (Loader + Bare)...");
{
  const source = [
    "Math.random()",
    "Math.random()",
    "Date.now()",
    "new Date().getTime()",
    "new Date(0).getHours()",
    "Temporal.Now.instant().epochNanoseconds.toString()",
    "Temporal.Now.timeZoneId()",
    "performance.timeOrigin",
    "performance.now()",
    'new Intl.DateTimeFormat("en", { year: "numeric" }).format()',
    'new Intl.DateTimeFormat("en").resolvedOptions().timeZone',
  ].join(", ");
  const expected =
    "0.8833108082136426|0.43152799704850997|0|0|0|0|UTC|0|0|1970|UTC";

  for (let run = 0; run < 2; run++) {
    const { exitCode, json, stderr } = runLoaderJson(
      `[${source}].join("|");\n`,
      ["--deterministic"],
    );
    if (exitCode !== 0)
      throw new Error(`Loader deterministic failed: ${stderr}`);
    if (json.files?.[0]?.result !== expected)
      throw new Error(
        `Loader deterministic run ${run + 1} expected ${expected}, got ${json.files?.[0]?.result}`,
      );
  }

  const bareSource =
    '[Math.random(), Math.random(), Date.now(), Temporal.Now.instant().epochNanoseconds.toString(), Temporal.Now.timeZoneId()].join("|");\n';
  const bare = spawnSync(
    [BARE, "-", "--print", "--deterministic"],
    {
      stdin: new TextEncoder().encode(bareSource),
      stdout: "pipe",
      stderr: "pipe",
    },
  );
  const bareExpected =
    "0.8833108082136426|0.43152799704850997|0|0|UTC";
  if (bare.exitCode !== 0 || bare.stdout.toString().trim() !== bareExpected)
    throw new Error(
      `Bare deterministic expected ${bareExpected}, got ${bare.stdout.toString()}${bare.stderr.toString()}`,
    );
}

console.log("--deterministic child realms use stable distinct streams...");
{
  const shadow = runLoaderJson(
    'const child = new ShadowRealm(); [Math.random(), child.evaluate("Math.random()")].join("|");\n',
    ["--deterministic", "--unsafe-shadowrealm"],
  );
  const shadowExpected = "0.8833108082136426|0.6524484863740322";
  if (shadow.exitCode !== 0 || shadow.json.files?.[0]?.result !== shadowExpected)
    throw new Error(
      `ShadowRealm deterministic expected ${shadowExpected}, got ${shadow.json.files?.[0]?.result}${shadow.stderr}`,
    );

  const bareRealmSource = [
    "const realm = $262.createRealm();",
    'print([Math.random(), realm.evalScript("Math.random()"), realm.evalScript("$262.createRealm().evalScript(\\"Math.random()\\")"), Date.now(), realm.evalScript("Date.now()"), Temporal.Now.instant(), performance.now()].join("|"));',
    "",
  ].join("\n");
  const bareRealm = spawnSync(
    [
      TEST262RUNNER,
      "--eval-host",
      "--deterministic",
    ],
    {
      stdin: new TextEncoder().encode(bareRealmSource),
      stdout: "pipe",
      stderr: "pipe",
    },
  );
  const bareRealmExpected =
    "0.8833108082136426|0.11260056966858045|0.40713339556004036|0|0|1970-01-01T00:00:00Z|0";
  if (
    bareRealm.exitCode !== 0 ||
    bareRealm.stdout.toString().trim() !== bareRealmExpected
  )
    throw new Error(
      `Test262 realm deterministic expected ${bareRealmExpected}, got ${bareRealm.stdout.toString()}${bareRealm.stderr.toString()}`,
    );
}

console.log("--deterministic=<seed> (Loader + Bare + Test262)...");
{
  // SplitMix64 as docs/host-environment.md describes the profile's streams, apart from the engine's own code
  const MASK = (1n << 64n) - 1n;
  const INCREMENT = 0x9e3779b97f4a7c15n;
  const mix = (value: bigint): bigint => {
    value = ((value ^ (value >> 30n)) * 0xbf58476d1ce4e5b9n) & MASK;
    value = ((value ^ (value >> 27n)) * 0x94d049bb133111ebn) & MASK;
    return value ^ (value >> 31n);
  };
  const draw = (seed: bigint, count: bigint): number =>
    Number(mix((seed + count * INCREMENT) & MASK) >> 11n) / 2 ** 53;
  const child = (seed: bigint): bigint => mix(seed ^ INCREMENT);

  const source = '[Math.random(), Math.random(), Date.now()].join("|");\n';
  const fromStdin = (args: string[], stdin: string) => {
    const proc = spawnSync(args, { stdin: new TextEncoder().encode(stdin), stdout: "pipe", stderr: "pipe" });
    return { exitCode: proc.exitCode, stdout: proc.stdout.toString().trim(), stderr: proc.stderr.toString() };
  };
  // Bare and Test262 parse their own arguments: one after the seed must not reset it
  const printed = new Set<string>();
  for (const seed of [0n, 1n, 42n, BigInt(Number.MAX_SAFE_INTEGER)]) {
    const flag = `--deterministic=${seed}`;
    const expected = `${draw(seed, 1n)}|${draw(seed, 2n)}|0`;
    printed.add(expected);
    const loader = runLoaderJson(source, [flag]);
    if (loader.json.files?.[0]?.result !== expected)
      throw new Error(`Loader ${flag} expected ${expected}, got ${loader.json.files?.[0]?.result}${loader.stderr}`);
    const bare = fromStdin([BARE, flag, "--print", "-"], source);
    if (bare.stdout !== expected)
      throw new Error(`Bare ${flag} expected ${expected}, got ${bare.stdout}${bare.stderr}`);
    const shadow = runLoaderJson(
      'const realm = new ShadowRealm(); [Math.random(), realm.evaluate("Math.random()")].join("|");\n',
      [flag, "--unsafe-shadowrealm"],
    );
    const shadowExpected = `${draw(seed, 1n)}|${draw(child(seed), 1n)}`;
    if (shadow.json.files?.[0]?.result !== shadowExpected)
      throw new Error(`ShadowRealm ${flag} expected ${shadowExpected}, got ${shadow.json.files?.[0]?.result}${shadow.stderr}`);
    const test262 = fromStdin([TEST262RUNNER, "--eval-host", flag, "--warning-unsupported-features"], "print(Math.random());\n");
    if (test262.stdout !== String(draw(seed, 1n)))
      throw new Error(`Test262 ${flag} expected ${draw(seed, 1n)}, got ${test262.stdout}${test262.stderr}`);
  }
  if (printed.size !== 4) throw new Error(`Each seed should print numbers of its own, got ${[...printed].join(", ")}`);

  const repl = fromStdin([REPL, "--deterministic=42"], "Math.random();\n");
  if (repl.exitCode !== 0 || !repl.stdout.includes(String(draw(42n, 1n))))
    throw new Error(`REPL --deterministic=42 expected ${draw(42n, 1n)}, got: ${repl.stdout}${repl.stderr}`);
  const bench = fromStdin(
    [BENCHRUNNER, "-", "--deterministic=42", "--no-progress"],
    `import { bench } from "goccia:microbench";\nconst drawn = Math.random();\nif (drawn !== ${draw(42n, 1n)}) throw new Error("drew " + drawn);\nbench("b", () => 1);\n`,
  );
  if (bench.exitCode !== 0)
    throw new Error(`BenchmarkRunner --deterministic=42 should draw ${draw(42n, 1n)}: ${bench.stdout}${bench.stderr}`);

  for (const [value, reason] of [
    ["", "use a non-negative whole number"],
    ["-1", "use a non-negative whole number"],
    ["1.5", "use a non-negative whole number"],
    ["true", "use a non-negative whole number"],
    ["9007199254740992", "value is too large"],
    ["99999999999999999999", "value is too large"],
  ])
    for (const args of [[RUNNER, "-"], [BARE, "-"], [TEST262RUNNER, "--eval-host"]]) {
      const proc = fromStdin([...args, `--deterministic=${value}`], "1;\n");
      const message = `Invalid value for --deterministic: ${value} (${reason})`;
      if (proc.exitCode !== 1 || !`${proc.stdout}${proc.stderr}`.includes(message))
        throw new Error(`${args[0]} should refuse seed "${value}" with "${message}", got exit ${proc.exitCode}: ${proc.stdout}${proc.stderr}`);
    }
}

console.log("--deterministic keeps timeout clock live...");
{
  const proc = spawnSync(
    [RUNNER, "--deterministic", "--compat-while-loops", "--timeout=20"],
    {
      stdin: new TextEncoder().encode("while (true) {}\n"),
      stdout: "pipe",
      stderr: "pipe",
      timeout: 5_000,
    },
  );
  const output = proc.stdout.toString() + proc.stderr.toString();
  if (proc.exitCode === 0 || !output.includes("timed out"))
    throw new Error(
      `Deterministic timeout should use the real infrastructure clock, got exit ${proc.exitCode}: ${output}`,
    );
}

// -- --allow-ffi gating ---------------------------------------------------------

console.log("--allow-ffi gating...");
{
  const { json } = runLoaderJson("typeof FFI;\n");
  if (json.files?.[0]?.result !== "undefined") throw new Error(`FFI without a grant should be "undefined", got ${json.files?.[0]?.result}`);

  const { json: jsonOn } = runLoaderJson("typeof FFI;\n", ["--allow-ffi"]);
  if (jsonOn.files?.[0]?.result !== "object") throw new Error(`FFI with --allow-ffi should be "object", got ${jsonOn.files?.[0]?.result}`);

  const { json: jsonDenied } = runLoaderJson("typeof FFI;\n", ["--allow-ffi", "--deny-ffi"]);
  if (jsonDenied.files?.[0]?.result !== "undefined") throw new Error(`FFI with --deny-ffi should be "undefined", got ${jsonDenied.files?.[0]?.result}`);
}

// -- --compat-asi (Loader + Bundler) ---------------------------------------------------

console.log("--compat-asi (Loader + Bundler)...");
{
  const tmp = mkdtemp("goccia-asi-");
  try {
    const src = join(tmp, "no-semi.js");
    writeFileSync(src, "const x = 42\nx\n");

    // Loader without --compat-asi should fail
    const noAsi = await $`${RUNNER} ${src} 2>&1`.nothrow();
    if (noAsi.exitCode === 0) throw new Error("Loader should reject without --compat-asi");
    if (!noAsi.text().includes("SyntaxError")) throw new Error("Expected SyntaxError without --compat-asi");

    const oldAsi = await $`${RUNNER} ${src} --asi 2>&1`.nothrow();
    if (oldAsi.exitCode === 0) throw new Error("Loader should reject removed --asi alias");
    if (!oldAsi.text().includes("Unknown option: --asi")) throw new Error(`Expected unknown --asi, got: ${oldAsi.text()}`);

    // Loader with --compat-asi should succeed
    const withAsi = await $`${RUNNER} --print ${src} --compat-asi 2>&1`.text();
    if (!containsLine(withAsi, "42")) throw new Error(`Expected 42 with --compat-asi, got: ${withAsi}`);

    // Bundler without --compat-asi should fail
    const bundleNoAsi = await $`${BUNDLER} ${src} 2>&1`.nothrow();
    if (bundleNoAsi.exitCode === 0) throw new Error("Bundler should reject without --compat-asi");

    const bundleOldAsi = await $`${BUNDLER} ${src} --asi 2>&1`.nothrow();
    if (bundleOldAsi.exitCode === 0) throw new Error("Bundler should reject removed --asi alias");
    if (!bundleOldAsi.text().includes("Unknown option: --asi")) throw new Error(`Expected unknown --asi, got: ${bundleOldAsi.text()}`);

    // Bundler with --compat-asi should succeed
    await $`${BUNDLER} ${src} --compat-asi`.quiet();
    if (!existsSync(join(tmp, "no-semi.gbc"))) throw new Error("Bundler --compat-asi should produce .gbc");
  } finally {
    clean(tmp);
  }
}

// -- --compat-var (Loader + Bundler + TestRunner) --------------------------------

console.log("--compat-var (Loader + Bundler + TestRunner)...");
{
  const tmp = mkdtemp("goccia-var-");
  try {
    const src = join(tmp, "use-var.js");
    writeFileSync(src, "var x = 10;\nx;\n");

    // Loader with --compat-var
    const loaderOut = await $`${RUNNER} --print ${src} --compat-var 2>&1`.text();
    if (!containsLine(loaderOut, "10")) throw new Error(`Loader --compat-var expected 10, got: ${loaderOut}`);

    // Bundler with --compat-var
    await $`${BUNDLER} ${src} --compat-var`.quiet();
    if (!existsSync(join(tmp, "use-var.gbc"))) throw new Error("Bundler --compat-var should produce .gbc");

    // TestRunner with --compat-var
    const testSrc = join(tmp, "test-var.js");
    writeFileSync(
      testSrc,
      [
        "var y = 20;",
        'describe("var", () => {',
        '  test("works", () => {',
        "    expect(y).toBe(20);",
        "  });",
        "});",
      ].join("\n") + "\n",
    );
    const trOut = await $`${TESTRUNNER} ${testSrc} --compat-var --no-progress 2>&1`.text();
    if (!trOut.includes("Passed: 1")) throw new Error(`TestRunner --compat-var expected Passed: 1, got: ${trOut}`);
  } finally {
    clean(tmp);
  }
}

// -- --compat-function + Bare loader compat parsing ----------------------------

console.log("--compat-function (Loader) + Bare loader compat parsing...");
{
  const tmp = mkdtemp("goccia-func-");
  try {
    const fnSrc = join(tmp, "use-fn.js");
    writeFileSync(fnSrc, "function f() { return 7; }\nf();\n");
    const loaderOut = await $`${RUNNER} --print ${fnSrc} --compat-function 2>&1`.text();
    if (!containsLine(loaderOut, "7")) throw new Error(`Loader --compat-function expected 7, got: ${loaderOut}`);

    // Bare loader argv path — covered here so the full test262 suite isn't the
    // only thing exercising it.  Flag combo mirrors run_test262_suite.ts.
    const bothSrc = join(tmp, "use-both.js");
    writeFileSync(bothSrc, "var x = 22;\nfunction f() { return x; }\nf();\n");
    const bareOut = await $`${BARE} --print ${bothSrc} --compat-var --compat-function 2>&1`.text();
    if (bareOut.trim() !== "22") throw new Error(`Bare --compat-var --compat-function expected 22, got: ${bareOut}`);
    const bareNoFlag = await $`${BARE} ${bothSrc} 2>&1`.nothrow();
    if (bareNoFlag.exitCode === 0) throw new Error("Bare without compat flags should reject var/function");
    if (!bareNoFlag.text().includes("SyntaxError"))
      throw new Error(`Bare without compat flags should report SyntaxError, got: ${bareNoFlag.text()}`);

    // Stdin path — the exact shape run_test262_suite.ts uses (source piped
    // into a `-` argument).  Without this, file-path is the only invocation
    // mode covered.
    const bareStdin = await $`cat ${bothSrc} | ${BARE} --print - --compat-var --compat-function 2>&1`.text();
    if (bareStdin.trim() !== "22") throw new Error(`Bare stdin --compat-var --compat-function expected 22, got: ${bareStdin}`);

    const largeGlobalSrc = join(tmp, "large-global-declarations.js");
    writeFileSync(
      largeGlobalSrc,
      [
        `var ${Array.from({ length: 260 }, (_, i) => `globalName${i}`).join(", ")};`,
        "var lateVarBinding = 4;",
        "const lateConstBinding = 1;",
        "let lateLetBinding = 2;",
        "function lateFunctionBinding() { return 3; }",
        "lateVarBinding + lateConstBinding + lateLetBinding + lateFunctionBinding();",
        "",
      ].join("\n"),
    );
    const largeGlobalOut = await $`${BARE} --print ${largeGlobalSrc} --compat-var --compat-function 2>&1`.text();
    if (largeGlobalOut.trim() !== "10")
      throw new Error(`Bare large global declarations expected 10, got: ${largeGlobalOut}`);

    const wideNames = Array.from({ length: 260 }, (_, i) => `wideName${i}`);
    const wideDirectEvalSrc = join(tmp, "wide-direct-eval.js");
    writeFileSync(
      wideDirectEvalSrc,
      [
        "function readWideLocal() {",
        ...wideNames.map((name, index) => `  let ${name} = ${index};`),
        '  return eval("wideName259");',
        "}",
        "print(readWideLocal());",
        "",
      ].join("\n"),
    );
    const wideDirectEval = spawnSync(
      [TEST262RUNNER, "--eval-host"],
      {
        stdin: readFileSync(wideDirectEvalSrc),
        stdout: "pipe",
        stderr: "pipe",
      },
    );
    const wideDirectEvalOut =
      wideDirectEval.stdout.toString() + wideDirectEval.stderr.toString();
    if (wideDirectEval.exitCode !== 0 || wideDirectEval.stdout.toString().trim() !== "259")
      throw new Error(`Test262 Runner wide direct eval expected
 259, got: ${wideDirectEvalOut}`);

    // A sloppy direct eval declares a function-level var that shadows a
    // top-level const for later reads in that function and its closures; a
    // strict one keeps its var to itself.
    const evalShadowSource = [
      "const SHADOWED = 16;",
      'const shadowedByVar = function () { eval("var SHADOWED = 5"); return SHADOWED; };',
      'const shadowedInClosure = function () { eval("var SHADOWED = 7"); return (() => SHADOWED)(); };',
      'const readByEval = function () { return eval("SHADOWED"); };',
      'const strictEval = function () { "use strict"; eval("var SHADOWED = 9"); return SHADOWED; };',
      'print([shadowedByVar(), shadowedInClosure(), readByEval(), strictEval()].join(","));',
      "",
    ].join("\n");
    const evalShadow = spawnSync(
      [TEST262RUNNER, "--eval-host"],
      {
        stdin: new TextEncoder().encode(evalShadowSource),
        stdout: "pipe",
        stderr: "pipe",
      },
    );
    const evalShadowOut =
      evalShadow.stdout.toString() + evalShadow.stderr.toString();
    if (evalShadow.exitCode !== 0 || evalShadow.stdout.toString().trim() !== "5,7,16,16")
      throw new Error(`Test262 Runner direct eval shadowing a top-level const expected 5,7,16,16, got: ${evalShadowOut}`);

    // An assignment resolves its target before the right-hand side runs
    // (ES2026 §13.15.2), so a same-named var that a direct eval declares
    // there does not redirect it: a const still in its dead zone throws the
    // ReferenceError, an initialized one the TypeError (§9.1.1.1.5 step 3).
    const evalConstTargetSource = [
      "const outcome = function (run) {",
      "  try { run(); return 'none'; } catch (e) { return e.constructor.name + ': ' + e.message; }",
      "};",
      "const results = [",
      "  outcome(function () {",
      '    const inner = function () { early = eval("var early = 5; 1"); };',
      "    inner();",
      "    const early = 0;",
      "  }),",
      "  outcome(function () {",
      '    const inner = function () { TOP_LATE = eval("var TOP_LATE = 5; 1"); };',
      "    inner();",
      "  }),",
      "  outcome(function () {",
      "    const fixed = 0;",
      '    const inner = function () { fixed = eval("var fixed = 5; 1"); };',
      "    inner();",
      "  }),",
      "];",
      "const TOP_LATE = 1;",
      'print(results.join(" | "));',
      "",
    ].join("\n");
    const evalConstTargetExpected = [
      "ReferenceError: Cannot access 'early' before initialization",
      "ReferenceError: Cannot access 'TOP_LATE' before initialization",
      "TypeError: Assignment to constant variable 'fixed'",
    ].join(" | ");
    const evalConstTarget = spawnSync(
      [TEST262RUNNER, "--eval-host"],
      {
        stdin: new TextEncoder().encode(evalConstTargetSource),
        stdout: "pipe",
        stderr: "pipe",
      },
    );
    const evalConstTargetOut =
      evalConstTarget.stdout.toString() + evalConstTarget.stderr.toString();
    if (evalConstTarget.exitCode !== 0 || evalConstTarget.stdout.toString().trim() !== evalConstTargetExpected)
      throw new Error(`Test262 Runner const assignment target across direct eval expected ${evalConstTargetExpected}, got: ${evalConstTargetOut}`);

    // A direct eval in an arrow sees the private names of the class body the
    // arrow is in, even when the arrow has no home object of its own, as in a
    // static field's array literal (ES2026 §19.2.1.1 PerformEval step 6.b).
    const evalPrivateArrowSource = [
      "const outcome = (run) => { try { return String(run()); } catch (e) { return e.name; } };",
      "class C { #x = 1; static read = () => eval('(new C()).#x'); }",
      "class I { static #u = 8; static arr = [() => eval('I.#u')]; }",
      "class K { static #k = 1; static arr = [() => eval('K.#missing')]; }",
      "const outside = [() => eval('({}).#a')];",
      "print([outcome(C.read), outcome(I.arr[0]), outcome(K.arr[0]), outcome(outside[0])].join(','));",
      "",
    ].join("\n");
    const evalPrivateArrow = spawnSync(
      [TEST262RUNNER, "--eval-host"],
      {
        stdin: new TextEncoder().encode(evalPrivateArrowSource),
        stdout: "pipe",
        stderr: "pipe",
      },
    );
    const evalPrivateArrowOut =
      evalPrivateArrow.stdout.toString() + evalPrivateArrow.stderr.toString();
    if (evalPrivateArrow.exitCode !== 0 || evalPrivateArrow.stdout.toString().trim() !== "1,8,SyntaxError,SyntaxError")
      throw new Error(`Test262 Runner direct eval of a private name in a class-body arrow expected 1,8,SyntaxError,SyntaxError, got: ${evalPrivateArrowOut}`);

    const wideCapturedBlockSrc = join(tmp, "wide-captured-block.js");
    writeFileSync(
      wideCapturedBlockSrc,
      [
        "let readWideBlock;",
        "{",
        ...wideNames.map((name, index) => `  let ${name} = ${index};`),
        `  readWideBlock = () => [${wideNames.join(", ")}];`,
        "}",
        "const wideValues = readWideBlock();",
        "wideValues[0] + wideValues[259];",
        "",
      ].join("\n"),
    );
    const wideCapturedBlockOut = await $`${BARE} --print ${wideCapturedBlockSrc} 2>&1`.text();
    if (wideCapturedBlockOut.trim() !== "259")
      throw new Error(`Bare wide captured block expected 259, got: ${wideCapturedBlockOut}`);

    const thrownObjectSrc = join(tmp, "throw-test262-object.js");
    writeFileSync(
      thrownObjectSrc,
      [
        "function Test262Error(message) {",
        "  this.message = message || '';",
        "}",
        "Test262Error.prototype.toString = function () {",
        "  return 'Test262Error: ' + this.message;",
        "};",
        "throw new Test262Error('issue 830 readable failure message');",
        "",
      ].join("\n"),
    );
    const thrownObject = await $`cat ${thrownObjectSrc} | ${BARE} - --compat-function 2>&1`.nothrow();
    const thrownObjectOut = thrownObject.text();
    if (thrownObject.exitCode === 0)
      throw new Error("Bare thrown Test262Error-style object should fail");
    if (!thrownObjectOut.includes("issue 830 readable failure message"))
      throw new Error(`Bare thrown Test262Error-style object should report its message, got: ${thrownObjectOut}`);
    if (thrownObjectOut.trim() === "[object Object]")
      throw new Error("Bare thrown Test262Error-style object should not collapse to [object Object]");

    // --compat-all regression guard: the flag was removed and must now be
    // rejected as an unknown option.
    const bareCompatAll = await $`echo 'x;' | ${BARE} --compat-all - 2>&1`.nothrow();
    const compatAllOut = bareCompatAll.stdout.toString();
    if (bareCompatAll.exitCode === 0 || !compatAllOut.includes("--compat-all"))
      throw new Error(`Bare must reject --compat-all, got exit ${bareCompatAll.exitCode}: ${compatAllOut}`);

    const bareWarningSrc = join(tmp, "warning-unsupported.js");
    writeFileSync(bareWarningSrc, "while (false) {}\n23;\n");
    const bareWarningDefault = await $`${BARE} --print ${bareWarningSrc} 2>&1`.nothrow();
    if (bareWarningDefault.exitCode === 0)
      throw new Error("Bare without warning flag should reject unsupported while");
    if (!bareWarningDefault.text().includes("SyntaxError") ||
        !bareWarningDefault.text().includes("'while' loops are not supported by default"))
      throw new Error(`Bare without warning flag should report while SyntaxError, got: ${bareWarningDefault.text()}`);

    const bareWarningFile = await $`${BARE} --print ${bareWarningSrc} --warning-unsupported-features 2>&1`.text();
    if (!bareWarningFile.includes("Warning: 'while' loops are not supported by default") ||
        !bareWarningFile.includes("23"))
      throw new Error(`Bare warning mode file path should warn and print 23, got: ${bareWarningFile}`);

    const bareWarningStdin = await $`cat ${bareWarningSrc} | ${BARE} --print - --warning-unsupported-features 2>&1`.text();
    if (!bareWarningStdin.includes("Warning: 'while' loops are not supported by default") ||
        !bareWarningStdin.includes("23"))
      throw new Error(`Bare warning mode stdin should warn and print 23, got: ${bareWarningStdin}`);

    const shadowWarningSrc = join(tmp, "shadow-warning.js");
    writeFileSync(
      shadowWarningSrc,
      [
        "const realm = new ShadowRealm();",
        "const fromEvaluate = realm.evaluate('while (false) {} 23;');",
        "const fromEval = realm.evaluate(\"eval('while (false) {} 24;')\");",
        "print(fromEvaluate + fromEval);",
        "",
      ].join("\n"),
    );
    const shadowWarningProc = spawnSync(
      [TEST262RUNNER, "--eval-host", "--warning-unsupported-features"],
      {
        stdin: readFileSync(shadowWarningSrc),
        stdout: "pipe",
        stderr: "pipe",
      },
    );
    const shadowWarningOut =
      shadowWarningProc.stdout.toString() + shadowWarningProc.stderr.toString();
    if (shadowWarningProc.exitCode !== 0 ||
        !containsLine(shadowWarningOut, "47"))
      throw new Error(`ShadowRealm child realm should inherit warning-unsupported-features, got: ${shadowWarningOut}`);

    const forSrc = join(tmp, "use-for.js");
    writeFileSync(forSrc, "let s = 0;\nfor (let i = 1; i <= 5; i++) { s = s + i; }\ns;\n");
    const forOut = await $`${BARE} --print ${forSrc} --compat-traditional-for-loop 2>&1`.text();
    if (forOut.trim() !== "15") throw new Error(`Bare --compat-traditional-for-loop expected 15, got: ${forOut}`);

    const forInSrc = join(tmp, "use-for-in.js");
    writeFileSync(forInSrc, "const obj = { a: 1, b: 2 };\nlet out = '';\nfor (const k in obj) { out = out + k; }\nout;\n");
    const forInOut = await $`${BARE} --print ${forInSrc} --compat-for-in-loop 2>&1`.text();
    if (forInOut.trim() !== "ab") throw new Error(`Bare --compat-for-in-loop expected ab, got: ${forInOut}`);

    const annexBSrc = join(tmp, "use-annex-b.js");
    writeFileSync(annexBSrc, "typeof escape === 'function' ? escape('a b') + ' ' + unescape('%41%u0042') : typeof escape;\n");
    const annexBOffOut = await $`${BARE} --print ${annexBSrc} 2>&1`.text();
    if (annexBOffOut.trim() !== "undefined") throw new Error(`Bare without --compat-annex-b expected undefined, got: ${annexBOffOut}`);
    const annexBOut = await $`${BARE} --print ${annexBSrc} --compat-annex-b 2>&1`.text();
    if (annexBOut.trim() !== "a%20b AB") throw new Error(`Bare --compat-annex-b expected a%20b AB, got: ${annexBOut}`);
    const annexBLoaderOut = await $`${RUNNER} --print ${annexBSrc} --compat-annex-b 2>&1`.text();
    if (!containsLine(annexBLoaderOut, "a%20b AB")) throw new Error(`Loader --compat-annex-b expected a%20b AB, got: ${annexBLoaderOut}`);

    const whileSrc = join(tmp, "use-while.js");
    writeFileSync(whileSrc, "let s = 0;\nlet i = 1;\nwhile (i <= 5) { s = s + i; i++; }\ns;\n");
    const whileOut = await $`${BARE} --print ${whileSrc} --compat-while-loops 2>&1`.text();
    if (whileOut.trim() !== "15") throw new Error(`Bare --compat-while-loops expected 15, got: ${whileOut}`);

    const whileLoaderOut = await $`${RUNNER} --print ${whileSrc} --compat-while-loops 2>&1`.text();
    if (!containsLine(whileLoaderOut, "15")) throw new Error(`Loader --compat-while-loops expected 15, got: ${whileLoaderOut}`);

    const looseSrc = join(tmp, "use-loose.js");
    writeFileSync(looseSrc, '"1" == 1;\n');
    const loaderLoose = await $`${RUNNER} --print ${looseSrc} --compat-loose-equality 2>&1`.text();
    if (!containsLine(loaderLoose, "true")) throw new Error(`Loader --compat-loose-equality expected true, got: ${loaderLoose}`);

    const looseTest = join(tmp, "use-loose-test.js");
    writeFileSync(looseTest, 'test("loose equality", () => { expect("1" == 1).toBe(true); });\n');
    const trLoose = await $`${TESTRUNNER} ${looseTest} --compat-loose-equality --no-progress 2>&1`.text();
    if (!trLoose.includes("Passed: 1")) throw new Error(`TestRunner --compat-loose-equality expected Passed: 1, got: ${trLoose}`);

    const looseOut = join(tmp, "loose.gbc");
    await $`${BUNDLER} ${looseSrc} --compat-loose-equality --output=${looseOut}`.quiet();
    if (!existsSync(looseOut)) throw new Error("Bundler --compat-loose-equality should compile");

    const bareLoose = await $`${BARE} --print ${looseSrc} --compat-loose-equality 2>&1`.text();
    if (bareLoose.trim() !== "true") throw new Error(`Bare --compat-loose-equality expected true, got: ${bareLoose}`);
  } finally {
    clean(tmp);
  }
}

// -- Block-level function var binding skipped on a collision -------------------
//
// ES2026 §10.2.11 FunctionDeclarationInstantiation and §16.1.7
// GlobalDeclarationInstantiation, web-compat steps (Annex B.3.2.1 and B.3.2.2
// up to ES2025): a non-strict block-level function declaration gets a var
// binding only if no parameter has its name and `var` in its place would not
// be an early error; B.3.3 puts an `if` clause's function declaration in a
// block of its own.

console.log("Block-level function var binding skipped on a collision...");
{
  const cases: [string, string, string][] = [
    ["parameter with a default", "(() => { function g(a, b = 2) { { function a() {} } return typeof a + ':' + a; } return g(1); })()", "number:1"],
    ["parameter with a default, switch case", "(() => { function g(a, b = 2) { switch (1) { case 1: function a() {} } return a; } return g(1); })()", "1"],
    ["parameter, if clause", "(() => { function h(a) { if (true) function a() {} return a; } return h(1); })()", "1"],
    ["parameter, else clause", "(() => { function h(a) { if (false) ; else function a() {} return a; } return h(1); })()", "1"],
    ["if clause without a collision", "(() => { function h() { const before = typeof q; if (true) function q() { return 7; } return before + ':' + q(); } return h(); })()", "undefined:7"],
    ["let in an enclosing block", "(() => { function f() { { let a = 1; { function a() {} } } return typeof a; } return f(); })()", "undefined"],
    ["let in an enclosing block, parameter with a default", "(() => { function f(x = 0) { { let a = 1; { function a() {} } } try { return a; } catch (e) { return e.name; } } return f(); })()", "ReferenceError"],
    ["let loop head", "(() => { function f() { for (let a of [1]) { { function a() {} } } return typeof a; } return f(); })()", "undefined"],
    ["destructured catch parameter", "(() => { function f() { try { throw {}; } catch ({ a }) { { function a() {} } } return typeof a; } return f(); })()", "undefined"],
    ["two declarations in one block both keep it", "(() => { function f() { { function a() { return 1; } function a() { return 2; } } return a(); } return f(); })()", "2"],
    ["same name in a nested block", "(() => { function f() { { function a() { return 1; } { function a() { return 2; } } } return a(); } return f(); })()", "1"],
  ];
  const source = cases
    .map(([, expression]) => `console.log(String(${expression}));`)
    .join("\n") + "\n";
  const flags = ["--compat-var", "--compat-function", "--compat-non-strict-mode"];
  const { exitCode, json } = runLoaderJson(source, flags);
  if (exitCode !== 0)
    throw new Error(`Block function cases should run, got: ${JSON.stringify(json.error)}`);
  cases.forEach(([label, , expected], index) => {
    if (json.output[index] !== expected)
      throw new Error(`Block function (${label}) expected ${expected}, got: ${json.output[index]}`);
  });

  const scriptRun = runLoaderJson(
    "const k = 1;\nif (true) function k() {}\nconsole.log(typeof k + ':' + k);\n",
    flags,
  );
  if (scriptRun.exitCode !== 0 || scriptRun.json.output[0] !== "number:1")
    throw new Error(`Script if-clause function named like a const expected number:1, got: ${JSON.stringify(scriptRun.json)}`);
}

// -- --compat-non-strict-mode (Loader + Bundler + TestRunner + Bare) -----------

console.log("--compat-non-strict-mode (Loader + Bundler + TestRunner + Bare)...");
{
  const tmp = mkdtemp("goccia-nonstrict-");
  try {
    const src = join(tmp, "use-nonstrict.js");
    writeFileSync(
      src,
      [
        "function f(a) {",
        "  if (this !== globalThis) return -1;",
        "  with ({ extra: 5 }) {",
        "    return arguments.length + extra;",
        "  }",
        "}",
        "f(1, 2);",
      ].join("\n") + "\n",
    );

    const loaderOut = await $`${RUNNER} --print ${src} --compat-function --compat-non-strict-mode --compat-arguments-object 2>&1`.text();
    if (!containsLine(loaderOut, "7")) throw new Error(`Loader --compat-non-strict-mode expected 7, got: ${loaderOut}`);

    const outPath = join(tmp, "use-nonstrict.gbc");
    await $`${BUNDLER} ${src} --output=${outPath} --compat-function --compat-non-strict-mode --compat-arguments-object`.quiet();
    if (!existsSync(outPath)) throw new Error("Bundler --compat-non-strict-mode should compile");

    const deleteSrc = join(tmp, "delete-nonstrict.js");
    writeFileSync(
      deleteSrc,
      [
        "let binding = 1;",
        "globalThis.tempDeleteName = 1;",
        "const obj = {};",
        'Object.defineProperty(obj, "fixed", { value: 1, configurable: false });',
        "(delete binding ? 1 : 0) + (delete obj.fixed ? 2 : 0) + (delete missingName ? 4 : 0) + (delete tempDeleteName ? 8 : 0);",
      ].join("\n") + "\n",
    );
    const deleteOutPath = join(tmp, "delete-nonstrict.gbc");
    await $`${BUNDLER} ${deleteSrc} --output=${deleteOutPath} --compat-non-strict-mode`.quiet();
    const bundledDeleteOut = await $`${RUNNER} --print ${deleteOutPath} --compat-non-strict-mode 2>&1`.text();
    if (!containsLine(bundledDeleteOut, "12")) throw new Error(`Bundled non-strict delete expected 12, got: ${bundledDeleteOut}`);

    const assignmentSrc = join(tmp, "assignment-nonstrict.js");
    writeFileSync(
      assignmentSrc,
      [
        "const obj = {};",
        'Object.defineProperty(obj, "fixed", { value: 1, writable: false });',
        "obj.fixed = 2;",
        "const withObj = {};",
        'Object.defineProperty(withObj, "value", { value: 1, writable: false });',
        "with (withObj) {",
        "  value = 2;",
        "}",
        "looseCreated = 3;",
        "let calledThis;",
        "const receiverObj = { x: 4, tag(strings) { return this.x; } };",
        "with (receiverObj) {",
        "  calledThis = tag``;",
        "}",
        "obj.fixed + withObj.value + looseCreated + calledThis;",
      ].join("\n") + "\n",
    );
    const assignmentOutPath = join(tmp, "assignment-nonstrict.gbc");
    await $`${BUNDLER} ${assignmentSrc} --output=${assignmentOutPath} --compat-non-strict-mode`.quiet();
    const bundledAssignmentOut = await $`${RUNNER} --print ${assignmentOutPath} --compat-non-strict-mode 2>&1`.text();
    if (!containsLine(bundledAssignmentOut, "9")) throw new Error(`Bundled non-strict assignment expected 9, got: ${bundledAssignmentOut}`);

    const moduleWithSrc = join(tmp, "module-with.js");
    writeFileSync(moduleWithSrc, "with ({ x: 1 }) { x; }\n");
    const moduleWith = await $`${RUNNER} ${moduleWithSrc} --source-type=module --compat-non-strict-mode 2>&1`.nothrow();
    const moduleWithOutput = moduleWith.text();
    if (moduleWith.exitCode === 0 || !moduleWithOutput.includes("'with' statements are not allowed in strict mode"))
      throw new Error(`Module with should fail as strict code, got: ${moduleWithOutput}`);
    const moduleWithWarning = await $`${RUNNER} ${moduleWithSrc} --source-type=module --compat-non-strict-mode --warning-unsupported-features 2>&1`.nothrow();
    const moduleWithWarningOutput = moduleWithWarning.text();
    if (moduleWithWarning.exitCode === 0 || !moduleWithWarningOutput.includes("'with' statements are not allowed in strict mode"))
      throw new Error(`Module with should remain strict even in warning mode, got: ${moduleWithWarningOutput}`);

    const testSrc = join(tmp, "test-nonstrict.js");
    writeFileSync(
      testSrc,
      [
        "function f(a) {",
        "  if (this !== globalThis) return -1;",
        "  with ({ extra: 5 }) {",
        "    return arguments.length + extra;",
        "  }",
        "}",
        'test("non-strict mode compat", () => { expect(f(1, 2)).toBe(7); });',
      ].join("\n") + "\n",
    );
    const trOut = await $`${TESTRUNNER} ${testSrc} --no-progress --compat-function --compat-non-strict-mode --compat-arguments-object 2>&1`.text();
    if (!trOut.includes("Passed: 1")) throw new Error(`TestRunner --compat-non-strict-mode expected Passed: 1, got: ${trOut}`);

    const bareOut = await $`${BARE} --print ${src} --compat-function --compat-non-strict-mode --compat-arguments-object 2>&1`.text();
    if (bareOut.trim() !== "7") throw new Error(`Bare --compat-non-strict-mode expected 7, got: ${bareOut}`);

    const staticSetterSrc = join(tmp, "static-setter-nonstrict.js");
    writeFileSync(
      staticSetterSrc,
      [
        "let captured = 0;",
        'const computed = "computed";',
        'const symbolKey = Symbol("staticSetter");',
        "class C {",
        "  static set eval(value) { captured = captured + value; }",
        "  static set arguments(value) { captured = captured + value * 10; }",
        "  static set [computed](value) { captured = captured + value * 100; }",
        "  static set [symbolKey](value) { captured = captured + value * 1000; }",
        "}",
        "C.eval = 1;",
        "C.arguments = 2;",
        "C[computed] = 3;",
        "C[symbolKey] = 4;",
        "captured;",
      ].join("\n") + "\n",
    );
    const staticSetterBareOut = await $`${BARE} --print ${staticSetterSrc} --compat-non-strict-mode 2>&1`.text();
    if (staticSetterBareOut.trim() !== "4321")
      throw new Error(`Bare static setters in non-strict mode expected 4321, got: ${staticSetterBareOut}`);

    const noFlagOut = join(tmp, "no-flag.gbc");
    const bundleNoFlag = await $`${BUNDLER} ${src} --compat-function --output=${noFlagOut} 2>&1`.nothrow();
    if (bundleNoFlag.exitCode === 0)
      throw new Error(`Bundler without --compat-non-strict-mode should fail unsupported with by default`);
    if (!bundleNoFlag.text().includes("SyntaxError") ||
        !bundleNoFlag.text().includes("'with' statements are not supported by default in GocciaScript"))
      throw new Error(`Bundler without --compat-non-strict-mode should report SyntaxError, got: ${bundleNoFlag.text()}`);
    if (existsSync(noFlagOut)) throw new Error("Bundler default failure should not write bytecode output");

    const warningOut = join(tmp, "warning-with.gbc");
    await $`${BUNDLER} ${src} --compat-function --warning-unsupported-features --output=${warningOut}`.quiet();
    if (!existsSync(warningOut)) throw new Error("Bundler --warning-unsupported-features should preserve warning recovery mode");
  } finally {
    clean(tmp);
  }
}

// -- Body var named like a parameter starts with its value ---------------------
//
// ES2026 §10.2.11 FunctionDeclarationInstantiation step 30.e.i.4: with an
// expression in the parameter list, a body var named like a parameter (or
// `arguments`) is a binding of its own that starts with that binding's value.
// These cases read the var before the body assigns it.

console.log("Body var named like a parameter starts with its value...");
{
  const cases: [string, string, string][] = [
    ["var without an initializer", "((a, f = () => a) => { var a; return [a, f()]; })(1)", "1,1"],
    ["default closure writes the parameter", "((a, f = () => { a = 7; }) => { var a; f(); return a; })(1)", "1"],
    ["defaulted parameter", "((a = 2, f = () => a) => { var a; return [a, f()]; })()", "2,2"],
    ["destructured parameter with a default", "(({ a = 0 }) => { var a; return a; })({ a: 1 })", "1"],
    ["function declaration", "(() => { function h(a, f = () => a) { var a; return a; } return h(1); })()", "1"],
    ["method", "({ m(a, f = () => a) { var a; return [a, f()]; } }).m(3)", "3,3"],
    ["var named arguments", "(() => { function g(a, f = () => arguments) { var arguments; return [arguments === f(), arguments.length]; } return g(1, undefined, 3); })()", "true,3"],
    ["unmapped arguments object", "(() => { function g(a, b = 1) { arguments[0] = 9; var a; return [a, arguments[0]]; } return g(1); })()", "1,9"],
    ["generator copies when called", "(() => { let w; function* g(a, f = (w = () => { a = 9; })) { var a; yield a; } const it = g(1); w(); return it.next().value; })()", "1"],
  ];
  const source = cases
    .map(([, expression]) => `console.log(String(${expression}));`)
    .join("\n") + "\n";
  const { exitCode, json } = runLoaderJson(source, [
    "--compat-var",
    "--compat-function",
    "--compat-arguments-object",
    "--compat-non-strict-mode",
  ]);
  if (exitCode !== 0)
    throw new Error(`Body var cases should run, got: ${JSON.stringify(json.error)}`);
  cases.forEach(([label, , expected], index) => {
    if (json.output[index] !== expected)
      throw new Error(`Body var (${label}) expected ${expected}, got: ${json.output[index]}`);
  });

  // A direct eval in the body reaches the body var; one in a default reaches
  // the parameter.
  const evalSource = [
    'function read(a, f = () => a) { var a = 5; return [eval("a"), f()]; }',
    'function write(a, f = () => a) { var a = 5; eval("a = 6"); return [a, f()]; }',
    'function inDefault(a, f = eval("() => a")) { var a = 5; return [a, f()]; }',
    'function closureWrites(a, f = () => { a = 7; }) { var a = 3; f(); return [eval("a"), a]; }',
    'function unassigned(a, f = () => a) { var a; return [eval("a"), f()]; }',
    'const shared = [read(1), write(1), inDefault(1), closureWrites(1)].map((r) => r.join(":")).join(",");',
    'print(shared);',
    'print(unassigned(1).join(":"));',
    "",
  ].join("\n");
  const evalRun = spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode(evalSource),
    stdout: "pipe",
    stderr: "pipe",
  });
  const evalOut = normalizeLineEndings(evalRun.stdout.toString()).split("\n");
  const evalAll = evalRun.stdout.toString() + evalRun.stderr.toString();
  if (evalRun.exitCode !== 0 || evalOut[0] !== "5:1,6:1,5:1,3:3")
    throw new Error(`Test262 Runner direct eval with a body var expected 5:1,6:1,5:1,3:3, got: ${evalAll}`);
  if (evalOut[1] !== "1:1")
    throw new Error(`Test262 Runner direct eval of an unassigned body var expected 1:1, got: ${evalAll}`);
}

// -- --source-type and .mjs module inference -----------------------------------

console.log("--source-type and .mjs module inference (Loader + TestRunner + Bundler)...");
{
  const tmp = mkdtemp("goccia-source-type-");
  try {
    const moduleEntry = join(tmp, "entry.mjs");
    writeFileSync(moduleEntry, "this === undefined;\n");

    const loaderMjs = await $`${RUNNER} --print ${moduleEntry} 2>&1`.text();
    if (!containsLine(loaderMjs, "true")) throw new Error(`Loader .mjs should infer module source, got: ${loaderMjs}`);

    const loaderScriptOverride = await $`${RUNNER} --print ${moduleEntry} --source-type=script 2>&1`.text();
    if (!containsLine(loaderScriptOverride, "false"))
      throw new Error(`Loader --source-type=script should override .mjs inference, got: ${loaderScriptOverride}`);

    const testModuleEntry = join(tmp, "entry-test.mjs");
    writeFileSync(
      testModuleEntry,
      [
        "const topLevelThis = this;",
        "const metaUrl = import.meta.url;",
        'test(".mjs top-level this", () => { expect(topLevelThis).toBeUndefined(); });',
        'test(".mjs import.meta", () => { expect(metaUrl.endsWith("entry-test.mjs")).toBe(true); });',
      ].join("\n") + "\n",
    );
    const testRunnerMjs = await $`${TESTRUNNER} ${testModuleEntry} --no-progress 2>&1`.text();
    if (!testRunnerMjs.includes("Passed: 2")) throw new Error(`TestRunner .mjs expected Passed: 2, got: ${testRunnerMjs}`);

    const testScriptOverride = join(tmp, "entry-test-script.mjs");
    writeFileSync(
      testScriptOverride,
      [
        "const topLevelThis = this;",
        'test(".mjs script override", () => { expect(topLevelThis === undefined).toBe(false); });',
      ].join("\n") + "\n",
    );
    const testRunnerScript = await $`${TESTRUNNER} ${testScriptOverride} --source-type=script --no-progress 2>&1`.text();
    if (!testRunnerScript.includes("Passed: 1"))
      throw new Error(`TestRunner --source-type=script expected Passed: 1, got: ${testRunnerScript}`);

    const strictModule = join(tmp, "strict-module.mjs");
    writeFileSync(strictModule, "with ({ x: 1 }) { x; }\n");
    const bundleModule = await $`${BUNDLER} ${strictModule} --compat-non-strict-mode 2>&1`.nothrow();
    const bundleModuleOutput = bundleModule.text();
    if (bundleModule.exitCode === 0 || !bundleModuleOutput.includes("'with' statements are not allowed in strict mode"))
      throw new Error(`Bundler .mjs should infer strict module source, got: ${bundleModuleOutput}`);

    const bundledScriptOut = join(tmp, "strict-module-script.gbc");
    await $`${BUNDLER} ${strictModule} --source-type=script --compat-non-strict-mode --output=${bundledScriptOut}`.quiet();
    if (!existsSync(bundledScriptOut)) throw new Error("Bundler --source-type=script should override .mjs inference and write bytecode");
  } finally {
    clean(tmp);
  }
}

// -- Entry source-type detection (#1626, ADR 0140) ---------------------------

// With no explicit source type, an entry that has a top-level import or
// export declaration or valid top-level await runs as a Module. Node.js
// prints "y" for cyc.js and "yh" for fcyc.js.
console.log("Entry source-type detection (Runner, TestRunner, BenchmarkRunner, Bundler, LoaderBare, sandbox)...");
{
  const tmp = mkdtemp("goccia-detect-module-");
  try {
    const files: Record<string, string> = {
      "cyc.js": 'import { y } from "./d.js";\nexport const h = () => "h";\nconsole.log(y);\n',
      "d.js": 'import { h } from "./cyc.js";\nexport const y = "y";\nexport const z = () => h();\n',
      "fcyc.js": 'import { y2 } from "./fd.js";\nexport function h2() { return "h"; }\nconsole.log(y2);\n',
      "fd.js": 'import { h2 } from "./fcyc.js";\nexport const y2 = "y" + h2();\n',
      "script.js": 'var scriptVar = 1;\nconsole.log(typeof globalThis.scriptVar, this === globalThis);\n',
      "dynamic.js":
        'var dynamicVar = 1;\nimport("./lib.js").then((m) => console.log(m.v, typeof globalThis.dynamicVar, this === globalThis));\n',
      "await-dynamic.js":
        'var dynamicVar = 1;\nconst m = await import("./lib.js");\nconsole.log(m.v, typeof globalThis.dynamicVar, this === globalThis);\n',
      "lib.js": 'export const v = "lib";\n',
      // A detected Module's top-level lexical declarations stay in the module
      // scope, so one may share a global's name.
      "shadow-global.js": "export {};\nconst NaN = 1;\nconsole.log(NaN);\n",
      "meta.js": "console.log(typeof import.meta.url);\n",
      "with-module.js": "with ({}) {}\nexport {};\n",
      "with-script.js": "with ({}) {}\n",
      "cycle.test.js":
        'import { readEntry } from "./cycle-peer.js";\nexport const entry = "entry";\ntest("peer reads the entry", () => { expect(readEntry()).toBe("entry"); });\n',
      "cycle-peer.js": 'import { entry } from "./cycle.test.js";\nexport const readEntry = () => entry;\n',
      "bench-cycle.js":
        'import { bench } from "goccia:microbench";\nimport { y } from "./bench-peer.js";\nexport const h = () => "h";\nconst read = y;\nbench("reads the peer", () => read + h());\n',
      "bench-peer.js": 'import { h } from "./bench-cycle.js";\nexport const y = "y";\n',
      // A top-level await using is [+Await] grammar only (ES2027 §14.3.1,
      // §14.7.5), so it selects Module too (ADR 0230); using does not.
      "await-using.js":
        'await using r = { [Symbol.asyncDispose]() { console.log("disposed"); } };\nconsole.log(this === undefined, typeof import.meta);\n',
      "for-await-using.js": "for (await using r of [null]) {}\nconsole.log(this === undefined);\n",
      "block-await-using.js": "{ await using r = null; }\nconsole.log(this === undefined);\n",
      "using.js": "using r = null;\n",
      "block-await-using.cjs": "{ await using r = null; }\n",
      "bare-await-using.js": "{ await using r = null; }\nthis === undefined;\n",
      "await-using.test.js":
        'await using r = null;\nconst topLevelThis = this;\ntest("is a Module", () => { expect(topLevelThis).toBeUndefined(); });\n',
      "bench-await-using.js":
        'await using r = null;\nconst topLevelThis = this;\nimport("goccia:microbench").then(({ bench }) => bench(`await using entry module ${topLevelThis === undefined}`, () => 1));\n',
    };
    for (const [name, source] of Object.entries(files)) writeFileSync(join(tmp, name), source);

    const run = (binary: string, args: string[]) => {
      const proc = spawnSync([resolve(binary), ...args], { cwd: tmp, stdout: "pipe", stderr: "pipe" });
      return {
        exitCode: proc.exitCode,
        stdout: normalizeLineEndings(proc.stdout.toString()),
        output: normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString()),
      };
    };
    const expectLine = (label: string, result: ReturnType<typeof run>, line: string) => {
      if (result.exitCode !== 0 || !containsLine(result.stdout, line))
        throw new Error(`${label}: expected exit 0 and the line "${line}", got exit ${result.exitCode}: ${result.output}`);
    };
    const expectFailure = (label: string, result: ReturnType<typeof run>, text: string) => {
      if (result.exitCode === 0 || !result.output.includes(text))
        throw new Error(`${label}: expected a failure mentioning ${JSON.stringify(text)}, got exit ${result.exitCode}: ${result.output}`);
    };

    expectLine("detected module entry in a cycle", run(RUNNER, ["cyc.js"]), "y");
    expectLine("detected module entry's function in a cycle",
      run(RUNNER, ["fcyc.js", "--compat-function"]), "yh");
    expectLine("detected module may bind a global's name at top level",
      run(RUNNER, ["shadow-global.js"]), "1");
    expectLine("entry without module syntax stays a Script",
      run(RUNNER, ["script.js", "--compat-var"]), "number true");
    expectLine("entry with only dynamic import() stays a Script",
      run(RUNNER, ["dynamic.js", "--compat-var"]), "lib number true");
    expectLine("top-level await import() selects a Module",
      run(RUNNER, ["await-dynamic.js", "--compat-var"]), "lib undefined false");
    expectFailure("import.meta alone stays a Script error",
      run(RUNNER, ["meta.js"]), "import.meta is only allowed in module code");
    // An explicit Script keeps today's behaviour: d.js's import of the entry
    // loads a second copy of it, which reads y in its temporal dead zone.
    expectFailure("explicit --source-type=script keeps the Script entry",
      run(RUNNER, ["cyc.js", "--source-type=script"]), "Cannot access 'y' before initialization");
    expectFailure("a detected Module is strict under --compat-non-strict-mode",
      run(RUNNER, ["with-module.js", "--compat-non-strict-mode"]),
      "'with' statements are not allowed in strict mode");

    expectLine("a top-level await using selects a Module",
      run(RUNNER, ["await-using.js"]), "true object");
    expectLine("a top-level for (await using ...) selects a Module",
      run(RUNNER, ["for-await-using.js"]), "true");
    expectLine("an await using in a top-level block selects a Module",
      run(RUNNER, ["block-await-using.js"]), "true");
    expectLine("a top-level await using is a Module under --compat-non-strict-mode",
      run(RUNNER, ["await-using.js", "--compat-non-strict-mode"]), "true object");
    expectFailure("explicit --source-type=script refuses a top-level await using",
      run(RUNNER, ["await-using.js", "--source-type=script"]),
      "'await using' is only valid in async functions and modules");
    expectFailure("explicit --source-type=script refuses an await using in a block",
      run(RUNNER, ["block-await-using.js", "--source-type=script"]),
      "'await using' is only valid in async functions and modules");
    expectFailure("a top-level using stays a Script error",
      run(RUNNER, ["using.js"]), "Using declarations are not allowed at the top level of a script");
    expectFailure("a .cjs entry refuses an await using in a block",
      run(RUNNER, ["block-await-using.cjs"]), "'await using' is only valid in async functions and modules");
    const awaitUsingBare = run(BARE, ["--print", join(tmp, "bare-await-using.js")]);
    if (awaitUsingBare.exitCode !== 0 || !containsLine(awaitUsingBare.stdout, "true"))
      throw new Error(`LoaderBare: an entry with an await using in a top-level block should be a Module: ${awaitUsingBare.output}`);
    const awaitUsingRepl = spawnSync([resolve(REPL)], {
      cwd: tmp,
      stdin: new TextEncoder().encode("{ await using r = null; }\n"),
      stdout: "pipe",
      stderr: "pipe",
    });
    if (!normalizeLineEndings(awaitUsingRepl.stdout.toString() + awaitUsingRepl.stderr.toString())
      .includes("'await using' is only valid in async functions and modules"))
      throw new Error(`REPL: a Script line should refuse an await using in a block: ${awaitUsingRepl.stdout}${awaitUsingRepl.stderr}`);
    const awaitUsingTest = run(TESTRUNNER, ["await-using.test.js", "--no-progress"]);
    if (awaitUsingTest.exitCode !== 0 || !awaitUsingTest.output.includes("Passed: 1"))
      throw new Error(`TestRunner: a test file with a top-level await using should be a Module: ${awaitUsingTest.output}`);
    const awaitUsingBench = run(BENCHRUNNER, ["bench-await-using.js", "--no-progress"]);
    if (awaitUsingBench.exitCode !== 0 || !awaitUsingBench.output.includes("await using entry module true"))
      throw new Error(`BenchmarkRunner: an entry with a top-level await using should be a Module: ${awaitUsingBench.output}`);
    expectLine("sandbox: a top-level await using selects a Module",
      run(RUNNER, ["--copy", `${tmp}=/`, "--entry=/await-using.js"]), "true object");
    const bundledAwaitUsing = run(BUNDLER, ["await-using.js", "--output=await-using.gbc"]);
    if (bundledAwaitUsing.exitCode !== 0 || !existsSync(join(tmp, "await-using.gbc")))
      throw new Error(`Bundler should bundle a detected Module with a top-level await using: ${bundledAwaitUsing.output}`);
    expectLine("Bundler: the bundled await using entry runs as a Module",
      run(RUNNER, ["await-using.gbc", "--source-type=module"]), "true object");

    const testRun = run(TESTRUNNER, ["cycle.test.js", "--no-progress"]);
    if (testRun.exitCode !== 0 || !testRun.output.includes("Passed: 1"))
      throw new Error(`TestRunner detected module test file in a cycle: ${testRun.output}`);

    const benchRun = run(BENCHRUNNER, ["bench-cycle.js", "--no-progress"]);
    if (benchRun.exitCode !== 0 || !benchRun.output.includes("reads the peer"))
      throw new Error(`BenchmarkRunner detected module entry in a cycle: ${benchRun.output}`);

    const sandboxRun = run(RUNNER, ["--copy", `${tmp}=/`, "--entry=/cyc.js"]);
    expectLine("sandbox detected module entry in a cycle", sandboxRun, "y");

    // Stdin has no file name, so its goal is detected too, as Node.js does.
    const stdinRun = spawnSync([resolve(RUNNER), "--print", "-"], {
      cwd: tmp,
      stdin: new TextEncoder().encode("export {};\nthis === undefined;\n"),
      stdout: "pipe",
      stderr: "pipe",
    });
    if (stdinRun.exitCode !== 0 || !containsLine(stdinRun.stdout.toString(), "true"))
      throw new Error(`stdin with an export should run as a Module: ${stdinRun.stdout}${stdinRun.stderr}`);

    // A REPL line is not an entry file: it stays a Script, so the lines keep
    // sharing one global environment.
    const repl = spawnSync([resolve(REPL)], {
      cwd: tmp,
      stdin: new TextEncoder().encode("export const replValue = 1; this === globalThis;\nreplValue + 1;\n"),
      stdout: "pipe",
      stderr: "pipe",
    });
    const replLines = normalizeLineEndings(repl.stdout.toString())
      .split("\n")
      .map((line) => line.replace(/^(> )+/, ""));
    if (repl.exitCode !== 0 || !replLines.includes("true") || !replLines.includes("2"))
      throw new Error(`REPL should run module syntax as a Script: ${repl.stdout}${repl.stderr}`);

    for (const [source, expected] of [
      ["export {};\nthis === undefined;\n", "true"],
      ["this === undefined;\n", "false"],
    ]) {
      const file = join(tmp, `bare-${expected}.js`);
      writeFileSync(file, source);
      const bare = run(BARE, ["--print", file]);
      if (bare.exitCode !== 0 || bare.stdout.trim() !== expected)
        throw new Error(`LoaderBare detection for ${JSON.stringify(source)} expected ${expected}, got: ${bare.output}`);
    }

    // detect asks for the default goal (#1690): it undoes a root config's
    // script for one run or, as a per-file value, for one directory, and an
    // .mjs entry stays a Module.
    expectLine("--source-type=detect detects a Module", run(RUNNER, ["cyc.js", "--source-type=detect"]), "y");
    writeFileSync(join(tmp, "script-root.json"), '{ "source-type": "script" }\n');
    expectFailure("a root config's script keeps the Script entry",
      run(RUNNER, ["cyc.js", "--config=script-root.json"]), "Cannot access 'y' before initialization");
    expectLine("--source-type=detect overrides a root config's script",
      run(RUNNER, ["cyc.js", "--config=script-root.json", "--source-type=detect"]), "y");
    mkdirSync(join(tmp, "detected"));
    for (const name of ["cyc.js", "d.js"]) writeFileSync(join(tmp, "detected", name), files[name]);
    writeFileSync(join(tmp, "detected", "goccia.json"), '{ "source-type": "detect" }\n');
    expectLine("a per-file detect overrides a root config's script",
      run(RUNNER, ["detected/cyc.js", "--config=script-root.json"]), "y");
    writeFileSync(join(tmp, "plain.mjs"), "console.log(this === undefined);\n");
    expectLine("--source-type=detect keeps an .mjs entry a Module",
      run(RUNNER, ["plain.mjs", "--source-type=detect"]), "true");
    expectLine("--source-type=detect keeps a Script entry without module syntax",
      run(RUNNER, ["script.js", "--compat-var", "--source-type=detect"]), "number true");
    const detectedBare = run(BARE, ["--print", "--source-type=detect", join(tmp, "bare-true.js")]);
    if (detectedBare.exitCode !== 0 || detectedBare.stdout.trim() !== "true")
      throw new Error(`LoaderBare --source-type=detect should detect a Module, got: ${detectedBare.output}`);
    const detectedHost = spawnSync([resolve(TEST262RUNNER), "--eval-host", "--source-type=detect"], {
      cwd: tmp,
      stdin: new TextEncoder().encode("export {};\nprint(this === undefined);\n"),
      stdout: "pipe",
      stderr: "pipe",
    });
    if (detectedHost.exitCode !== 0 || !containsLine(normalizeLineEndings(detectedHost.stdout.toString()), "true"))
      throw new Error(`Test262 --eval-host --source-type=detect should detect a Module: ${detectedHost.stdout}${detectedHost.stderr}`);
    const invalidRun = run(RUNNER, ["cyc.js", "--source-type=auto"]);
    expectFailure("an invalid --source-type lists detect", invalidRun, "valid: script, module, detect");

    expectFailure("Bundler: a detected Module is strict",
      run(BUNDLER, ["with-module.js", "--compat-non-strict-mode", "--output=with-module.gbc"]),
      "'with' statements are not allowed in strict mode");
    const bundledScript = run(BUNDLER, ["with-script.js", "--compat-non-strict-mode", "--output=with-script.gbc"]);
    if (bundledScript.exitCode !== 0 || !existsSync(join(tmp, "with-script.gbc")))
      throw new Error(`Bundler should bundle a detected Script with a with statement: ${bundledScript.output}`);
  } finally {
    clean(tmp);
  }
}

// -- A .cjs entry is always a Script (#1690, ADR 0212) --------------------------

// Node.js makes a .cjs file CommonJS whatever else asks, and rejects ES module
// syntax in it. A .cjs entry is a Script in every host, whatever --source-type
// or a config says, and an import or export declaration in it is a SyntaxError.
console.log("A .cjs entry is always a Script (Runner, TestRunner, BenchmarkRunner, Bundler, LoaderBare, sandbox)...");
{
  const tmp = mkdtemp("goccia-cjs-script-");
  try {
    const files: Record<string, string> = {
      "script.cjs": "var scriptVar = 1;\nconsole.log(typeof globalThis.scriptVar, this === globalThis);\n",
      "export.cjs": "const a = 1;\nexport { a };\nconsole.log(a);\n",
      "import.cjs": 'const a = 1;\n  import { v } from "./lib.js";\nconsole.log(v);\n',
      "reexport.cjs": 'export * from "./lib.js";\n',
      "dynamic.cjs": 'import("./lib.js").then((m) => console.log(m.v, this === globalThis));\n',
      "await.cjs": 'const m = await import("./lib.js");\nconsole.log(m.v);\n',
      "await-division.cjs": "let await = 10;\nawait /= 2;\nlet x = 0;\nawait / (x = 5) / 2;\nlet g = 2;\nconsole.log(await, x, await /x/g);\n",
      "lib.js": 'export const v = "lib";\n',
      "entry.test.cjs": 'const topLevelThis = this;\ntest(".cjs test file is a Script", () => { expect(topLevelThis === globalThis).toBe(true); });\n',
      "export.test.cjs": 'export const x = 1;\ntest("never runs", () => {});\n',
      "bare.cjs": "this === globalThis;\n",
      "erased-export.cjs": 'export function f() {}\nconsole.log("ran");\n',
      "type-import.cjs": 'import type { T } from "./lib.js";\nconsole.log("ran");\n',
      "jsx-export.cjs": "const el = <div />; export {};\n",
      "decorated-export.cjs": "const d = (c) => c;\n@d export class C {}\n",
      "bench-import.cjs": 'import { bench } from "goccia:microbench";\nbench("never runs", () => 1);\n',
      "bench-dynamic.cjs": 'import("goccia:microbench").then(({ bench }) => bench("cjs dynamic bench", () => 1));\n',
    };
    for (const [name, source] of Object.entries(files)) writeFileSync(join(tmp, name), source);
    const configDir = join(tmp, "module-config");
    mkdirSync(configDir);
    writeFileSync(join(configDir, "goccia.json"), '{ "source-type": "module" }\n');
    writeFileSync(join(configDir, "script.cjs"), "console.log(this === globalThis);\n");
    writeFileSync(join(configDir, "export.cjs"), "export {};\n");

    const run = (binary: string, args: string[], cwd = tmp) => {
      const proc = spawnSync([resolve(binary), ...args], { cwd, stdout: "pipe", stderr: "pipe" });
      return {
        exitCode: proc.exitCode,
        stdout: normalizeLineEndings(proc.stdout.toString()),
        output: normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString()),
      };
    };
    const expectLine = (label: string, result: ReturnType<typeof run>, line: string) => {
      if (result.exitCode !== 0 || !containsLine(result.stdout, line))
        throw new Error(`${label}: expected exit 0 and the line "${line}", got exit ${result.exitCode}: ${result.output}`);
    };
    const expectFailure = (label: string, result: ReturnType<typeof run>, ...texts: string[]) => {
      if (result.exitCode === 0 || !texts.every((text) => result.output.includes(text)))
        throw new Error(`${label}: expected a failure mentioning ${JSON.stringify(texts)}, got exit ${result.exitCode}: ${result.output}`);
    };
    const exportRefused = "A .cjs file is always a Script, and an export declaration belongs to a module";
    const importRefused = "A .cjs file is always a Script, and an import declaration belongs to a module";

    expectLine("a .cjs entry without module syntax is a Script", run(RUNNER, ["script.cjs", "--compat-var"]), "number true");
    expectFailure("an export declaration in a .cjs entry", run(RUNNER, ["export.cjs"]), exportRefused, "export.cjs:2:1");
    expectFailure("an import declaration in a .cjs entry", run(RUNNER, ["import.cjs"]), importRefused, "import.cjs:2:3");
    expectFailure("a re-export in a .cjs entry", run(RUNNER, ["reexport.cjs"]), exportRefused);
    expectFailure("--source-type=module does not make a .cjs entry a Module",
      run(RUNNER, ["export.cjs", "--source-type=module"]), exportRefused);
    expectFailure("--source-type=script keeps refusing module syntax in a .cjs entry",
      run(RUNNER, ["export.cjs", "--source-type=script"]), exportRefused);
    expectFailure("--source-type=detect does not detect a .cjs entry as a Module",
      run(RUNNER, ["export.cjs", "--source-type=detect"]), exportRefused);
    expectLine("a config's source-type module does not make a .cjs entry a Module",
      run(RUNNER, ["script.cjs"], configDir), "true");
    expectFailure("a config's source-type module keeps refusing module syntax in a .cjs entry",
      run(RUNNER, ["export.cjs"], configDir), exportRefused);
    // The parse notes the declaration before it parses it, so one it erases is refused too
    expectFailure("an export declaration that warning recovery skips",
      run(RUNNER, ["erased-export.cjs", "--warning-unsupported-features"]), exportRefused, "erased-export.cjs:1:1");
    expectFailure("a type-only import declaration", run(RUNNER, ["type-import.cjs"]), importRefused, "type-import.cjs:1:1");
    expectFailure("an export after JSX on its line, at its column as written",
      run(RUNNER, ["jsx-export.cjs"]), exportRefused, "jsx-export.cjs:1:21");
    expectFailure("a decorated export declaration", run(RUNNER, ["decorated-export.cjs"]), exportRefused);
    expectLine("import() works in a .cjs entry", run(RUNNER, ["dynamic.cjs"]), "lib true");
    // Detection would make a .js entry with top-level await a Module; a .cjs entry stays a Script, where await is an
    // identifier outside async functions.
    const awaited = run(RUNNER, ["await.cjs"]);
    if (awaited.exitCode === 0 || !awaited.output.includes("SyntaxError"))
      throw new Error(`top-level await in a .cjs entry should be a SyntaxError, got exit ${awaited.exitCode}: ${awaited.output}`);
    expectLine("a .cjs entry parses top-level await before `/` and `/=` as division",
      run(RUNNER, ["await-division.cjs"]), "5 5 0.5");

    const testRun = run(TESTRUNNER, ["entry.test.cjs", "--no-progress"]);
    if (testRun.exitCode !== 0 || !testRun.output.includes("Passed: 1"))
      throw new Error(`TestRunner should run a .cjs test file as a Script: ${testRun.output}`);
    expectFailure("TestRunner: an export declaration in a .cjs test file",
      run(TESTRUNNER, ["export.test.cjs", "--no-progress"]), exportRefused);

    expectFailure("BenchmarkRunner: an import declaration in a .cjs entry",
      run(BENCHRUNNER, ["bench-import.cjs", "--no-progress"]), importRefused);
    const benchRun = run(BENCHRUNNER, ["bench-dynamic.cjs", "--no-progress"]);
    if (benchRun.exitCode !== 0 || !benchRun.output.includes("cjs dynamic bench"))
      throw new Error(`BenchmarkRunner should run a .cjs entry as a Script: ${benchRun.output}`);

    expectFailure("Bundler: an export declaration in a .cjs entry",
      run(BUNDLER, ["export.cjs", "--source-type=module", "--output=export.gbc"]), exportRefused);
    const bundled = run(BUNDLER, ["script.cjs", "--compat-var", "--output=script.gbc"]);
    if (bundled.exitCode !== 0 || !existsSync(join(tmp, "script.gbc")))
      throw new Error(`Bundler should compile a .cjs entry as a Script: ${bundled.output}`);
    expectLine("a .cjs entry's bytecode runs as a Script", run(RUNNER, ["script.gbc", "--compat-var"]), "number true");

    expectFailure("LoaderBare: an export declaration in a .cjs entry",
      run(BARE, ["export.cjs", "--source-type=module"]), exportRefused);
    // --source-name names stdin, so it cannot give a named .cjs file another extension
    expectFailure("LoaderBare: --source-name leaves a named .cjs entry a Script",
      run(BARE, ["export.cjs", "--source-name=renamed.js", "--source-type=module"]), exportRefused, "export.cjs:2:1");
    const bare = run(BARE, ["--print", "--source-type=module", "bare.cjs"]);
    if (bare.exitCode !== 0 || bare.stdout.trim() !== "true")
      throw new Error(`LoaderBare should run a .cjs entry as a Script: ${bare.output}`);

    expectFailure("sandbox: an export declaration in a .cjs entry",
      run(RUNNER, ["--copy", `${tmp}=/`, "--entry=/export.cjs"]), exportRefused);
  } finally {
    clean(tmp);
  }
}

// -- An imported .cjs file is refused as CommonJS (#2414) -----------------------

// .cjs names CommonJS whatever the file holds, and GocciaScript loads no
// CommonJS. An import of one fails to resolve, with the specifier in the
// message, in every host and through every specifier kind; the file never runs.
// An import with a text or bytes type reads it without running it (ADR 0223).
console.log("An imported .cjs file is refused as CommonJS, and loads as text or bytes (Runner, TestRunner, bytecode, LoaderBare, sandbox)...");
{
  const tmp = mkdtemp("goccia-cjs-import-");
  try {
    const files: Record<string, string> = {
      "lib.cjs": 'console.log("lib.cjs ran");\nexport const v = 1;\n',
      "plain.cjs": 'console.log("plain.cjs ran");\n',
      "relative.mjs": 'import { v } from "./lib.cjs";\nconsole.log(v);\n',
      "side-effect.mjs": 'import "./plain.cjs";\nconsole.log("after");\n',
      "aliased.mjs": 'import { v } from "legacy";\nconsole.log(v);\n',
      "dynamic.mjs": 'import("./lib.cjs").catch((e) => console.log(e.message));\n',
      "imports.json": '{ "imports": { "legacy": "./lib.cjs" } }\n',
      "lib.test.js": 'import { v } from "./lib.cjs";\ntest("never runs", () => { expect(v).toBe(1); });\n',
      // a typed import runs nothing, so it still reads a .cjs file (ADR 0223)
      "typed.mjs": 'import t from "./lib.cjs" with { type: "text" };\n' +
        'import b from "./lib.cjs" with { type: "bytes" };\nconsole.log("typed", t.length, b.byteLength);\n',
      "typed.test.js": 'import t from "./lib.cjs" with { type: "text" };\n' +
        'import b from "./lib.cjs" with { type: "bytes" };\n' +
        'test("typed .cjs imports", () => { expect(t.startsWith("console.log")).toBe(true); expect(b.byteLength).toBe(t.length); });\n',
    };
    for (const [name, source] of Object.entries(files)) writeFileSync(join(tmp, name), source);
    writeFileSync(join(tmp, "absolute.mjs"), `import { v } from ${JSON.stringify(join(tmp, "lib.cjs"))};\nconsole.log(v);\n`);

    const run = (binary: string, args: string[]) => {
      const proc = spawnSync([resolve(binary), ...args], { cwd: tmp, stdout: "pipe", stderr: "pipe" });
      return {
        exitCode: proc.exitCode,
        stdout: normalizeLineEndings(proc.stdout.toString()),
        output: normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString()),
      };
    };
    const refusal = (specifier: string) => `Module "${specifier}" is a CommonJS file; GocciaScript loads only ES modules`;
    const expectRefused = (label: string, result: ReturnType<typeof run>, ...texts: string[]) => {
      if (result.exitCode === 0 || !texts.every((text) => result.output.includes(text)) ||
          result.output.includes(" ran") || result.output.includes("SyntaxError"))
        throw new Error(`${label}: expected a refusal mentioning ${JSON.stringify(texts)} and no run of the file, ` +
          `got exit ${result.exitCode}: ${result.output}`);
    };

    // the host line names the file the specifier resolved to
    expectRefused("a relative import", run(RUNNER, ["relative.mjs"]), refusal("./lib.cjs"), "Resolved to: ");
    expectRefused("a side-effect import of a plain script", run(RUNNER, ["side-effect.mjs"]), refusal("./plain.cjs"));
    expectRefused("an absolute import", run(RUNNER, ["absolute.mjs"]), refusal(join(tmp, "lib.cjs")));
    expectRefused("an --alias to a .cjs file", run(RUNNER, ["aliased.mjs", "--alias", "legacy=./lib.cjs"]),
      refusal("legacy"));
    expectRefused("an import map entry to a .cjs file", run(RUNNER, ["aliased.mjs", "--import-map=imports.json"]),
      refusal("legacy"));
    const dynamic = run(RUNNER, ["dynamic.mjs"]);
    if (dynamic.exitCode !== 0 || !containsLine(dynamic.stdout, refusal("./lib.cjs")) || dynamic.output.includes(" ran"))
      throw new Error(`import() of a .cjs file should reject catchably, got exit ${dynamic.exitCode}: ${dynamic.output}`);

    expectRefused("TestRunner: a test file importing a .cjs file", run(TESTRUNNER, ["lib.test.js", "--no-progress"]),
      refusal("./lib.cjs"));
    // the bundler compiles one file and leaves its imports to the run, which refuses the .cjs file
    const bundled = run(BUNDLER, ["relative.mjs", "--output=relative.gbc"]);
    if (bundled.exitCode !== 0 || !existsSync(join(tmp, "relative.gbc")))
      throw new Error(`Bundler should compile an entry that imports a .cjs file: ${bundled.output}`);
    expectRefused("bytecode importing a .cjs file", run(RUNNER, ["relative.gbc"]), refusal("./lib.cjs"));
    expectRefused("LoaderBare: an entry importing a .cjs file", run(BARE, ["relative.mjs"]), refusal("./lib.cjs"));
    expectRefused("sandbox: a relative import", run(RUNNER, ["--copy", `${tmp}=/`, "--entry=/relative.mjs"]),
      refusal("./lib.cjs"));

    // text and bytes imports of the same file load it, unrun, in every host that loads modules
    const typedLine = `typed ${files["lib.cjs"].length} ${files["lib.cjs"].length}`;
    const expectTyped = (label: string, result: ReturnType<typeof run>) => {
      if (result.exitCode !== 0 || !containsLine(result.stdout, typedLine) || result.output.includes(" ran"))
        throw new Error(`${label}: expected ${JSON.stringify(typedLine)} and no run of the file, ` +
          `got exit ${result.exitCode}: ${result.output}`);
    };
    expectTyped("a static typed import", run(RUNNER, ["typed.mjs"]));
    const typedBundle = run(BUNDLER, ["typed.mjs", "--output=typed.gbc"]);
    if (typedBundle.exitCode !== 0 || !existsSync(join(tmp, "typed.gbc")))
      throw new Error(`Bundler should compile an entry with typed .cjs imports: ${typedBundle.output}`);
    expectTyped("bytecode with a static typed import", run(RUNNER, ["typed.gbc"]));
    expectTyped("sandbox: a static typed import", run(RUNNER, ["--copy", `${tmp}=/`, "--entry=/typed.mjs"]));
    const typedTest = run(TESTRUNNER, ["typed.test.js", "--no-progress"]);
    if (typedTest.exitCode !== 0 || !typedTest.output.includes("Passed: 1") || typedTest.output.includes(" ran"))
      throw new Error(`TestRunner should load typed .cjs imports: ${typedTest.output}`);

    // The file decides, not its name: a .js symlink to a .cjs file is refused and a .cjs symlink to an ES module
    // loads, as Node.js judges the real path. Some filesystems refuse symlinks; skip rather than false-fail there.
    let linked = false;
    try {
      writeFileSync(join(tmp, "real.mjs"), "export const v = 2;\n");
      symlinkSync(join(tmp, "lib.cjs"), join(tmp, "shim.js"));
      symlinkSync(join(tmp, "real.mjs"), join(tmp, "alias.cjs"));
      linked = true;
    } catch {
      // symlinks unavailable here
    }
    if (linked) {
      writeFileSync(join(tmp, "shim.mjs"), 'import { v } from "./shim.js";\nconsole.log(v);\n');
      writeFileSync(join(tmp, "via-alias.mjs"), 'import { v } from "./alias.cjs";\nconsole.log("alias", v);\n');
      expectRefused("a .js symlink to a .cjs file", run(RUNNER, ["shim.mjs"]), refusal("./shim.js"));
      const viaAlias = run(RUNNER, ["via-alias.mjs"]);
      if (viaAlias.exitCode !== 0 || !containsLine(viaAlias.stdout, "alias 2"))
        throw new Error(`a .cjs symlink to an ES module should load, got exit ${viaAlias.exitCode}: ${viaAlias.output}`);
    }
  } finally {
    clean(tmp);
  }
}

// -- --timeout (Loader: infinite loop) ------------------------------------------

console.log("--timeout...");
{
  const loop = "const iterable = { [Symbol.iterator]: () => ({ next: () => ({ done: false, value: 1 }) }) }; for (const x of iterable) { }\n";
  const { exitCode, json } = runLoaderJson(loop, ["--timeout=50"], { timeout: 10_000 });
  if (exitCode !== 1) throw new Error(`Timeout exit code should be 1, got ${exitCode}`);
  if (json.error?.type !== "TimeoutError") throw new Error(`Expected TimeoutError, got ${json.error?.type}`);
}

// -- --timeout with exactly one place left to notice it ---------------------------
//
// The deadline is polled from several places: backward jumps and calls in the
// bytecode loop, the entry of a native-to-bytecode call, and every value
// allocation. Each fixture below leaves one of them as the only poll that
// runs, so that removing it stops the script from timing out.

{
  // Function-local int32 arithmetic stays in registers, so the loops allocate
  // nothing and call nothing. (At the top level the counter would be a global
  // binding, and each new value an allocation.) The recursive calls return
  // numbers that fit a register and allocate nothing either.
  const onePoll: Array<[string, string, string[]]> = [
    ["backward jump", "const spin = () => { let i = 0; while (true) { i = (i + 1) | 0; } }; spin();\n", ["--compat-while-loops"]],
    ["backward conditional jump", "const spin = () => { let i = 0; do { i = (i + 1) | 0; } while (true); }; spin();\n", ["--compat-while-loops"]],
    ["call", "const fib = (n) => n < 2 ? n : fib(n - 1) + fib(n - 2); fib(45);\n", []],
    ["method call", "const o = { fib(n) { return n < 2 ? n : o.fib(n - 1) + o.fib(n - 2); } }; o.fib(45);\n", []],
    // A native consumer drives a bytecode `next` that returns the same result
    // object every time: nothing is allocated, no jump goes backward and no
    // bytecode call is made, so only the poll at the native-to-bytecode entry
    // is left. Set keeps one element, so memory does not grow.
    ["native-to-bytecode entry", "const res = { done: false, value: 0 }; const it = { [Symbol.iterator]() { return this; }, next: () => res }; new Set(it);\n", []],
    // The same through a bound function with nine bound arguments, which
    // enters through the heap-argument path.
    ["native-to-bytecode entry with heap arguments", "const res = { done: false, value: 0 }; const f = (a, b, c, d, e, g, h, i, j) => res; const it = { [Symbol.iterator]() { return this; }, next: f.bind(null, 1, 2, 3, 4, 5, 6, 7, 8, 9) }; new Set(it);\n", []],
    // split() builds four million strings inside one native call that has no
    // poll of its own; the poll in the value allocation is what ends it.
    // Without that poll the call completes, in well over a second.
    ["value allocation", 'const parts = "ab,".repeat(4000000).split(","); parts.length;\n', []],
  ];
  for (const [what, source, flags] of onePoll) {
    console.log(`--timeout (only the ${what} poll is left)...`);
    const { exitCode, json } = runLoaderJson(source, ["--timeout=50", ...flags], { timeout: 10_000 });
    if (exitCode !== 1) throw new Error(`Timeout through the ${what} poll: exit code should be 1, got ${exitCode}`);
    if (json.error?.type !== "TimeoutError") throw new Error(`Timeout through the ${what} poll: expected TimeoutError, got ${json.error?.type}`);
  }
}

// -- --timeout inside long-running NATIVE operations ----------------------------
//
// A single JS statement can stall inside one native call (dense hole-fill for
// a huge array index, or a backtracking regex scan over a long subject).  The
// deadline must interrupt those loops too, not just the dispatch loop between
// JS-level steps.  Keep the regex fixture away from raw negative-scan
// prefilters: those are supposed to complete quickly.

const regexTimeoutScan = 'const s = "a".repeat(2000000); /a*b/.test(s);\n';

console.log("--timeout (native sparse-array fill)...");
{
  // Far single-index writes route to sparse storage and complete instantly;
  // the Array constructor still materializes dense holes, so it stalls.
  // --max-memory=0 lifts the budget: 2**30 pointers is exactly the 8 GiB
  // default cap, so the allocation gate would otherwise refuse the request
  // up front and this would assert the memory limit instead of the deadline.
  // The stall is still bounded — hole extension polls the deadline as it
  // grows, so only the fraction allocated within 50ms is ever committed.
  const fill = "const x = new Array(2 ** 30); x.length;\n";
  const { exitCode, json } = runLoaderJson(fill, ["--timeout=50", "--max-memory=0"], { timeout: 10_000 });
  // An engine that keeps the holes sparse makes the array at once: nothing to stall.
  const completed = exitCode === 0 && json.files?.[0]?.result === 2 ** 30;
  if (!completed && exitCode !== 1) throw new Error(`Array-fill timeout exit code should be 1, got ${exitCode}`);
  if (!completed && json.error?.type !== "TimeoutError") throw new Error(`Expected TimeoutError, got ${json.error?.type}`);
}

console.log("--timeout and --max-instructions (Array.prototype.fill over a length above 2**31 - 1)...");
if (!canCapMemory) {
  console.log("  skipped: no process memory cap on this platform");
} else {
  // A length above 2**31 - 1 takes fill's sparse path, which assigns every
  // index as a property. That loop is bound only by the JS-controlled length,
  // so the deadline and the instruction budget have to reach it
  // (PollInterrupt, docs/engine/limits-in-built-ins.md).
  const cases: [string, string][] = [
    ["an Array", "const a = new Array(2 ** 31 + 10);\na.fill(1);\n0;\n"],
    ["an array-like", "Array.prototype.fill.call({ length: 2 ** 40 }, 1);\n0;\n"],
  ];
  for (const [label, source] of cases) {
    const timed = runLoaderJson(source, ["--timeout=100", "--max-memory=0"], { timeout: 10_000, memoryCapMiB: 1024 });
    if (timed.exitCode !== 1) throw new Error(`fill over ${label}: --timeout exit code should be 1, got ${timed.exitCode}`);
    if (timed.json.error?.type !== "TimeoutError") throw new Error(`fill over ${label}: expected TimeoutError, got ${timed.json.error?.type}`);
    const counted = runLoaderJson(source, ["--max-instructions=1000", "--max-memory=0"], { timeout: 10_000, memoryCapMiB: 1024 });
    if (counted.exitCode !== 1) throw new Error(`fill over ${label}: --max-instructions exit code should be 1, got ${counted.exitCode}`);
    if (counted.json.error?.type !== "InstructionLimitError") throw new Error(`fill over ${label}: expected InstructionLimitError, got ${counted.json.error?.type}`);
  }
}

console.log("--max-instructions (native loops over a huge array)...");
if (!canCapMemory) {
  console.log("  skipped: no process memory cap on this platform");
} else {
  // These loops used to poll only the deadline (through the per-element reads
  // or the allocations they make), so an instruction budget could not end
  // them: a native loop's poll (PollInterrupt) charges the budget and checks the deadline.
  const huge = "const a = new Array(2 ** 31 + 10);\n";
  const cases: [string, string][] = [
    ["the dense Array constructor", "const a = new Array(2 ** 28);\n0;\n"],
    ["join", `${huge}a.join();\n0;\n`],
    ["reverse", `${huge}a.reverse();\n0;\n`],
    ["sort", `${huge}a.sort();\n0;\n`],
    ["map", `${huge}a.map(() => 1);\n0;\n`],
    ["shift", `${huge}a.shift();\n0;\n`],
    ["copyWithin", `${huge}a.copyWithin(0, 1);\n0;\n`],
    ["Array.from", `${huge}Array.from(a);\n0;\n`],
    ["spread", `${huge}const b = [...a];\n0;\n`],
  ];
  for (const [label, source] of cases) {
    const { exitCode, json } = runLoaderJson(source, ["--max-instructions=1000", "--max-memory=0"], { timeout: 10_000, memoryCapMiB: 1024 });
    // An engine that keeps the holes sparse (making, shifting or moving only
    // the elements present) has no loop over them to end: finishing within the
    // budget is right too. Anything else (a memory fault, a hang) is not.
    if (exitCode === 0) continue;
    if (exitCode !== 1) throw new Error(`${label}: --max-instructions exit code should be 1, got ${exitCode}`);
    if (json.error?.type !== "InstructionLimitError") throw new Error(`${label}: expected InstructionLimitError, got ${json.error?.type}`);
  }
}

console.log("--max-instructions (a URL host's Punycode encoding)...");
{
  // Encoding a label takes a pass over it for each code point value it holds,
  // and each pass is a unit of native work: a label of 3,000 different code
  // points trips a budget of 1,000, one of 3,000 copies of a code point does
  // not. The label is a literal, so building it costs no instructions.
  const distinct = Array.from({ length: 3000 }, (_, i) => String.fromCharCode(0x4e00 + i)).join("");
  const repeated = "\u4e00".repeat(3000);
  const budget = ["--max-instructions=1000"];
  const control = runLoaderJson(`new URL("https://${repeated}/");\n0;\n`, budget, { timeout: 10_000 });
  if (control.exitCode !== 0) throw new Error(`a URL host of one repeated code point should stay within --max-instructions=1000, got exit ${control.exitCode}: ${JSON.stringify(control.json.error)}`);
  const run = runLoaderJson(`new URL("https://${distinct}/");\n0;\n`, budget, { timeout: 10_000 });
  if (run.exitCode !== 1 || run.json.error?.type !== "InstructionLimitError") throw new Error(`a URL host of 3,000 different code points should end with InstructionLimitError, got exit ${run.exitCode}: ${JSON.stringify(run.json.error)}`);
}

console.log("--max-instructions (Object.groupBy and Map.groupBy over many groups)...");
{
  // Each value finds its group through a Map, not a search of the keys seen
  // so far: 4,000 values in 4,000 groups take under 1,000,000 units in both
  // calls, where the search took more than 50,000,000.
  const source = [
    "const items = Array.from({ length: 4000 }, (_, i) => i);",
    "Object.groupBy(items, (i) => \"k\" + i);",
    "Map.groupBy(items, (i) => i);",
    "0;",
    "",
  ].join("\n");
  const run = runLoaderJson(source, ["--max-instructions=2000000"], { timeout: 30_000 });
  if (run.exitCode !== 0) throw new Error(`groupBy over 4,000 groups should stay within --max-instructions=2000000, got exit ${run.exitCode}: ${JSON.stringify(run.json.error)}`);
}

console.log("Map and Set lookups of BigInt keys (a constant expected number of comparisons per key)...");
{
  // A BigInt key is hashed by its value, its limb count and its sign, so each
  // insertion and lookup compares it with a constant expected number of keys,
  // and a pass over n keys of a bounded size takes time linear in n. With
  // every BigInt in one bucket each lookup compared with the keys before it
  // (8,000 keys took about 8 s), and a hash that ignored low zero limbs put
  // powers of two into 32 buckets (16,000 of them took about 4 s). Map
  // lookups are native work the instruction budget does not see, so no count
  // can stand in for the time: each check times one pass over 2,000 keys
  // against eight over 250 in one process (scripts/test-cli/growth.ts). A
  // pass builds a Map or a Set of the keys and looks each one up; the keys
  // are made before the clock starts, and on an arm64 Mac the table's work is
  // about 97 per cent of a pass, the loop around it the rest. On the macOS
  // Intel runner, in 628 checks of the keys and 627 of the powers on the
  // current engine, 120 of each alone and the rest beside the CLI checks, the
  // larger pass took at most 1.30 and 1.51 times as long as the smaller ones,
  // by the fastest of each in the first nine rounds, and at most 2.61 and
  // 1.53 over any nine consecutive rounds of 25. The one-bucket hash took at
  // least 7.54 times as long on the keys (39 checks), and the hash that
  // ignored low zero limbs at least 5.44 times on the powers by the first
  // nine rounds and 5.17 over any nine (314 checks), so the bounds are 4 and
  // 2.8. That hash leaves the keys linear (at most 1.34 in 39 checks), so
  // each regression has a check of its own. The old check's one run spent 140
  // to 750 ms executing there, against its fixed 2,000 ms.
  const tmp = mkdtemp("goccia-bigint-keys-");
  try {
    const timeout = 120_000;
    // 2,000 keys, each but 0n of three limbs, which the one-bucket hash put
    // together.
    expectGrowsLinearly("Map and Set lookups of BigInt keys", tmp, {
      source: [
        "const prepare = (size) => {",
        "  const keys = Array.from({ length: size }, (_, i) => BigInt(i) << 64n);",
        "  return { keys, entries: keys.map((k, i) => [k, i]) };",
        "};",
        "const work = ({ keys, entries }) => {",
        "  const map = new Map(entries);",
        "  const set = new Set(keys);",
        "  let found = 0;",
        "  for (const k of keys) found += map.get(k) >= 0 && set.has(k) ? 1 : 0;",
        "  if (found !== keys.length) throw new Error(\"found \" + found + \" of \" + keys.length + \" keys\");",
        "};",
      ].join("\n"),
      unit: "keys",
      run: "pass",
      runs: "passes",
    }, 250, { bound: 4, timeout });
    // 2,000 powers of two, whose one set limb takes 32 values: a hash that
    // ignores low zero limbs puts them into 32 buckets. A power's limbs grow
    // with the size, so hashing and comparing one takes longer at the larger
    // size and the current engine's pass grows faster than linearly here too,
    // though far below what the 32 buckets cost.
    expectGrowsLinearly("Set lookups of BigInt powers of two", tmp, {
      source: [
        "const prepare = (size) => Array.from({ length: size }, (_, i) => 1n << BigInt(i));",
        "const work = (powers) => {",
        "  const set = new Set(powers);",
        "  let found = 0;",
        "  for (const k of powers) found += set.has(k) ? 1 : 0;",
        "  if (found !== powers.length) throw new Error(\"found \" + found + \" of \" + powers.length + \" powers\");",
        "};",
      ].join("\n"),
      unit: "powers of two",
      run: "pass",
      runs: "passes",
    }, 250, { bound: 2.8, timeout });
  } finally {
    clean(tmp);
  }
}

console.log("BigInt texts, nested joins and formatToParts (time that follows the size)...");
{
  // Each once took time with the square of its size: a BigInt's text with a
  // division of the whole number for each digit (#3649), and its reading with
  // a multiplication for each (#3649), the join of a nested array with a
  // comparison against every array around it (#3599), and a list's parts with
  // a look at every part for each (#3650). A power-of-two radix is now
  // linear, and so are the join and the parts. The other radixes split the
  // number in two and multiply by Karatsuba's method, which nears n^1.58 on
  // long numbers; one of 16 limbs, about 154 digits, or fewer is not split.
  // On x86-64 Linux most runs give 3.6 to 4.2 for toString(10) and 4.1 to 4.6
  // for BigInt(text); dividing or multiplying the whole number for each digit
  // gave 7.6 and 7.0 or more. The nested join gives 1.1 to 2.6, and gave 5.4
  // or more.
  const tmp = mkdtemp("goccia-native-growth-");
  try {
    const timeout = 120_000;
    const text = (radix: number) => ({
      source: [
        "const prepare = (size) => 3n ** BigInt(size);",
        `const work = (value) => { if (value.toString(${radix}).length < 9) throw new Error("too short"); };`,
      ].join("\n"),
      unit: "powers of three", run: "text", runs: "texts",
    });
    expectGrowsLinearly("BigInt toString(2)", tmp, text(2), 10_000, { bound: 2.8, timeout });
    expectGrowsLinearly("BigInt toString(32)", tmp, text(32), 10_000, { bound: 2.8, timeout });
    expectGrowsLinearly("BigInt toString(10)", tmp, text(10), 20_000, { bound: 6.2, timeout });
    expectGrowsLinearly("BigInt(text)", tmp, {
      source: 'const prepare = (size) => "7".repeat(size);\nconst work = (text) => BigInt(text);',
      unit: "digits", run: "conversion", runs: "conversions",
    }, 10_000, { bound: 6.5, timeout });
    expectGrowsLinearly("the join of a nested array", tmp, {
      source: [
        "const prepare = (size) => Array.from({ length: size }).reduce((inner) => [inner], [1]);",
        'const work = (nested) => { if (nested.join() !== "1") throw new Error("joined wrong"); };',
      ].join("\n"),
      unit: "levels", run: "join", runs: "joins",
    }, 2_000, { bound: 4, timeout });
    expectGrowsLinearly("Intl.ListFormat formatToParts", tmp, {
      source: [
        'const format = new Intl.ListFormat("en");',
        'const prepare = (size) => Array.from({ length: size }, (_, i) => "x" + i);',
        'const work = (items) => { if (format.formatToParts(items).length !== items.length * 2 - 1) throw new Error("parts missing"); };',
      ].join("\n"),
      unit: "items", run: "call", runs: "calls",
    }, 500, { bound: 2.8, timeout });
  } finally {
    clean(tmp);
  }
}

console.log("Symbols and private names with one description (time that follows the count)...");
{
  // A symbol's key and a class's private name had the hash of their
  // description, so those with one description all started at one place of a
  // shape's tables, and each lookup walked over the others (#4127). The
  // first two checks find symbols with one description: as the keys of one
  // object, and as the first key of an object each, which its shape's
  // transitions find. The third makes the names: a class evaluated again and
  // again puts a new #k on one object. On x86-64 Linux, by both readings of
  // scripts/test-cli/growth.ts, the fixed engine gave at most 1.3, 2.1 and
  // 1.3, and with the hash of the description it gave 7.1, 6.6 and 5.7 or more.
  const tmp = mkdtemp("goccia-symbol-keys-");
  try {
    const timeout = 120_000;
    const unit = "symbols";
    expectGrowsLinearly("symbols with one description as the keys of one object", tmp, {
      source: [
        'const prepare = (size) => Array.from({ length: size }, () => Symbol("k"));',
        "const work = (keys) => {",
        "  const object = {};",
        "  for (const key of keys) object[key] = 1;",
        "  let found = 0;",
        "  for (const key of keys) found += object[key];",
        '  if (found !== keys.length) throw new Error("found " + found + " of " + keys.length + " symbols");',
        "};",
      ].join("\n"),
      unit, run: "pass", runs: "passes",
    }, 2_000, { bound: 3, timeout });
    expectGrowsLinearly("an object for each of the symbols with one description", tmp, {
      source: [
        "const prepare = (size) => {",
        '  const keys = Array.from({ length: size }, () => Symbol("k"));',
        "  // the size's own first key gives it a shape of its own to start from, and",
        "  // the objects are kept, so that its transitions are there when the clock starts",
        '  const own = "of" + size;',
        "  return { keys, own, kept: keys.map((key) => ({ [own]: 0, [key]: 1 })) };",
        "};",
        "const work = ({ keys, own }) => {",
        "  let found = 0;",
        "  for (const key of keys) found += { [own]: 0, [key]: 1 }[key];",
        '  if (found !== keys.length) throw new Error("found " + found + " of " + keys.length + " symbols");',
        "};",
      ].join("\n"),
      unit, run: "pass", runs: "passes",
    }, 2_000, { bound: 3.6, timeout });
    expectGrowsLinearly("private names with one description on one object", tmp, {
      source: [
        "class Base { constructor(object) { return object; } }",
        "const prepare = (size) => Array.from({ length: size }, (_, i) => i);",
        "const work = (values) => {",
        "  const object = {};",
        "  for (const value of values) {",
        "    class Stamp extends Base { #k = value; static read(from) { return from.#k; } }",
        "    new Stamp(object);",
        '    if (Stamp.read(object) !== value) throw new Error("another class\'s #k");',
        "  }",
        "};",
      ].join("\n"),
      unit: "names", run: "pass", runs: "passes",
    }, 4_000, { bound: 3, timeout });
  } finally {
    clean(tmp);
  }
}

console.log("Objects that each have another first key (time that follows the count)...");
{
  // Each such object adds a transition to one shape, which was looked for
  // twice: through the shape's table of them, and then by a walk over all of
  // them (#4140). Every pass starts from a first key of its own, whose shape
  // has no transitions yet, and adds as many as its size says. On x86-64 Linux, by both readings of
  // scripts/test-cli/growth.ts, the fixed engine gave at most 1.4, and with
  // the walk it gave 4.7 or more.
  const tmp = mkdtemp("goccia-first-keys-");
  try {
    expectGrowsLinearly("objects that each have another first key", tmp, {
      source: [
        "let passes = 0;",
        "const prepare = (size) => Array.from({ length: size }, (_, i) => i);",
        "const work = (values) => {",
        "  passes++;",
        '  const own = "pass" + passes;',
        '  const objects = values.map((value) => ({ [own]: 0, ["k" + value]: value }));',
        "  const last = values.length - 1;",
        '  if (objects[last]["k" + last] !== last) throw new Error("the last object has another value");',
        "};",
      ].join("\n"),
      unit: "objects", run: "pass", runs: "passes",
    }, 2_000, { bound: 2.6, timeout: 120_000 });
  } finally {
    clean(tmp);
  }
}

console.log("Classes of many private names (time that follows the count)...");
{
  // A class's private names were each checked against every name declared
  // before them: by the parser's early-error check, the compiler's own, the
  // compiler's list of the class's private keys and its match of each field
  // with its element, so a class of n private names took time in n squared
  // (test262's start-unicode-*-class tests declare some 8,000 in one class and
  // took up to 8 s). Each module holds one class, imported once, so that each
  // run compiles it. On x86-64 Linux the fixed engine gave 1.0 to 1.7 for
  // fields, methods and getter and setter pairs, and the walks gave 6.5 or
  // more, by both readings of scripts/test-cli/growth.ts.
  const tmp = mkdtemp("goccia-private-names-");
  try {
    const mods = join(tmp, "mods");
    mkdirSync(mods);
    const small = 500;
    const shapes: Record<string, (i: number) => string> = {
      fields: (i) => `#p${i};`,
      methods: (i) => `#m${i}() {}`,
      "getter and setter pairs": (i) => `get #a${i}() { return 1; } set #a${i}(v) {}`,
    };
    for (const [shape, element] of Object.entries(shapes)) {
      const files: Record<number, string[]> = {};
      // the warm-up and GROWTH_FACTOR imports a round of the smaller size, one a round of the larger
      for (const [size, copies] of [[small, 1 + GROWTH_ROUNDS * GROWTH_FACTOR], [small * GROWTH_FACTOR, GROWTH_ROUNDS]]) {
        const text = `export class C {\n  ${Array.from({ length: size }, (_, i) => element(i)).join("\n  ")}\n}\n`;
        files[size] = Array.from({ length: copies }, (_, copy) => {
          const file = `${shape.replaceAll(" ", "-")}-${size}-${copy}.js`;
          writeFileSync(join(mods, file), text);
          return `./mods/${file}`;
        });
      }
      expectGrowsLinearly(`a class of private ${shape}`, tmp, {
        source: `const files = ${JSON.stringify(files)};
const prepare = (size) => ({ files: files[size], next: 0 });
const work = async (input) => {
  const ns = await import(input.files[input.next]);
  input.next = input.next + 1;
  if (typeof new ns.C() !== "object") throw new Error("the class should construct");
};`,
        unit: "names",
        run: "import",
        runs: "imports",
        args: [`--allow-read=${tmp}`],
        async: true,
      }, small, { bound: 3.4, timeout: 300_000 });
    }
  } finally {
    clean(tmp);
  }
}
{
  // The pre-parser, which only an unrestricted profile runs (test262's host
  // has one, GocciaRunner's restricted default does not), checked each private
  // name against the class's earlier ones too. That scan only compares atoms,
  // so it outweighs compiling the class only from tens of thousands of names:
  // on x86-64 Linux the fixed engine gave 1.0 to 1.5 here by both readings,
  // and the scan 3.3 to 4.8.
  const tmp = mkdtemp("goccia-private-names-preparse-");
  try {
    const mods = join(tmp, "mods");
    mkdirSync(mods);
    const small = 8000;
    const files: Record<number, string[]> = {};
    for (const [size, copies] of [[small, 1 + GROWTH_ROUNDS * GROWTH_FACTOR], [small * GROWTH_FACTOR, GROWTH_ROUNDS]]) {
      const text = `export class C {\n  ${Array.from({ length: size }, (_, i) => `#p${i};`).join("\n  ")}\n}\n`;
      files[size] = Array.from({ length: copies }, (_, copy) => {
        const file = `fields-${size}-${copy}.js`;
        writeFileSync(join(mods, file), text);
        return `./mods/${file}`;
      });
    }
    expectGrowsLinearly("a class of private fields on the test262 host", tmp, {
      source: `const files = ${JSON.stringify(files)};
const prepare = (size) => ({ files: files[size], next: 0 });
const work = async (input) => {
  const ns = await import(input.files[input.next]);
  input.next = input.next + 1;
  if (typeof new ns.C() !== "object") throw new Error("the class should construct");
};`,
      unit: "names",
      run: "import",
      runs: "imports",
      async: true,
    }, small, { bound: 2.5, timeout: 300_000, test262Host: true });
  } finally {
    clean(tmp);
  }
}

console.log("Closures over many variables (time that follows the count)...");
{
  // The engine keeps the captured variables of running functions in the order
  // of their places on the stack. A variable captured below others moved all
  // of those up, so closures that name n variables in another order took time
  // in n squared: one closure that names two groups of them in turn, as the
  // initializer of a class of private methods does, all inside one instruction
  // (#4098), or one closure for each, from the last to the first (#4100). On
  // x86-64 Linux the fixed engine gave 1.2 to 1.8 and 0.9 to 1.8, and the moves
  // gave 7.4 to 11.1 and 6.7 to 9.4. The largest size has 64,000 variables,
  // and a function can have about 65,000.
  const tmp = mkdtemp("goccia-closure-captures-");
  try {
    const small = 4_000;
    const maker = (size: number) => {
      const indexes = Array.from({ length: size }, (_, i) => i);
      return `export const make = () => {
  let ${["a", "b"].map((group) => indexes.map((i) => `${group}${i} = ${i}`).join(", ")).join(",\n    ")};
  return () => { ${indexes.map((i) => `a${i}; b${i};`).join(" ")} return a1 + b1; };
};\n`;
    };
    for (const size of [small, small * GROWTH_FACTOR]) writeFileSync(join(tmp, `make-${size}.js`), maker(size));
    expectGrowsLinearly("a closure over two groups of variables in turn", tmp, {
      source: `import { make as makeSmall } from "./make-${small}.js";
import { make as makeLarge } from "./make-${small * GROWTH_FACTOR}.js";
const prepare = (size) => {
  const make = size === ${small} ? makeSmall : makeLarge;
  if (make()() !== 2) throw new Error("the closure should read its variables");
  return make;
};
const work = (make) => make();`,
      unit: "pairs of variables",
      run: "closure",
      runs: "closures",
    }, small, { bound: 3.6, timeout: 300_000 });
    for (const size of [small, small * GROWTH_FACTOR]) {
      const indexes = Array.from({ length: size }, (_, i) => i);
      writeFileSync(join(tmp, `each-${size}.js`), `export const each = () => {
  let ${indexes.map((i) => `v${i} = ${i}`).join(", ")};
  let last;
  ${indexes.map((i) => `last = () => v${size - 1 - i};`).join("\n  ")}
  return last;
};\n`);
    }
    expectGrowsLinearly("a closure for each variable, from the last to the first", tmp, {
      source: `import { each as eachSmall } from "./each-${small}.js";
import { each as eachLarge } from "./each-${small * GROWTH_FACTOR}.js";
const prepare = (size) => {
  const each = size === ${small} ? eachSmall : eachLarge;
  if (each()() !== 0) throw new Error("the last closure should read the first variable");
  return each;
};
const work = (each) => each();`,
      unit: "variables",
      run: "function",
      runs: "functions",
    }, small, { bound: 3.6, timeout: 300_000 });
  } finally {
    clean(tmp);
  }
}

console.log("Intl.DateTimeFormat keeps its formatter open between calls...");
{
  // A format opened an ICU formatter and closed it again on every call:
  // 0.3 to 0.8 ms, where a format with an open one takes tens of microseconds,
  // so test262's compare-to-temporal.js, about 15,000 formatToParts calls,
  // took 7 s. The engine now keeps the last eight formatters it opened.
  // Formatting with one set of options is timed against formatting with nine
  // in turn, which the eight kept never hold, in one process and in rounds
  // that alternate which goes first (as scripts/test-cli/growth.ts times
  // sizes): reopening on every call gave a ratio near 1, and keeping the
  // formatter 0.1 or less on x86-64 Linux.
  const tmp = mkdtemp("goccia-date-formatters-");
  try {
    const path = join(tmp, "formatters.js");
    writeFileSync(path, `const fields = { year: "numeric", month: "numeric", day: "numeric", hour: "numeric" };
const one = new Intl.DateTimeFormat("en-US", { ...fields, timeZone: "UTC" });
const nine = Array.from({ length: 9 }, (_, i) => new Intl.DateTimeFormat("en-US", { ...fields, timeZone: "Etc/GMT-" + (i + 1) }));
const calls = Array.from({ length: 90 }, (_, i) => i);
const read = (formatters) => {
  const start = performance.now();
  for (const i of calls) formatters[i % formatters.length].formatToParts(i * 86400000);
  return performance.now() - start;
};
read([one]);
read(nine);
const rounds = [];
for (const round of Array.from({ length: 9 }, (_, i) => i)) {
  if (round % 2 === 0) { const kept = read([one]); rounds.push([kept, read(nine)]); }
  else { const reopened = read(nine); rounds.push([read([one]), reopened]); }
}
console.log(JSON.stringify(rounds));
`);
    const rounds = readTimedRounds("formats", [path], { timeout: 120_000 });
    const kept = Math.min(...rounds.map((round) => round[0]));
    const reopened = Math.min(...rounds.map((round) => round[1]));
    const ratio = kept / reopened;
    const times = `fastest of ${rounds.length} rounds: 90 formats with one formatter ${kept.toFixed(2)} ms, ` +
      `with nine in turn ${reopened.toFixed(2)} ms`;
    const each = `each round's two in ms: ${JSON.stringify(rounds.map((round) => round.map((time) => Number(time.toFixed(2)))))}`;
    if (!(kept > 0 && reopened > 0)) throw new Error(`the clock did not measure the formats; ${times}; ${each}`);
    if (!(ratio <= 0.4))
      throw new Error(`formats with one formatter should not open it again for each call: they took ${ratio.toFixed(2)} ` +
        `times as long as formats with nine in turn, over the bound of 0.4; ${times}; ${each}`);
    console.log(`  formats with one formatter took ${ratio.toFixed(2)} times as long as with nine in turn (bound 0.4); ${times}`);
  } finally {
    clean(tmp);
  }
}

console.log("--max-instructions (native work counted once, and by what it covers)...");
{
  // Work that already counts itself is not charged a second time by the poll.
  const json = 'JSON.parse("[" + "1,".repeat(1999) + "1]");\n';
  const parsed = runLoaderJson(json, ["--max-instructions=6500"], { timeout: 10_000 });
  if (parsed.exitCode !== 0) throw new Error(`JSON.parse under --max-instructions=6500 should succeed, got exit ${parsed.exitCode}: ${JSON.stringify(parsed.json.error)}`);
  // A fill and a spread through the iterator protocol are charged for the
  // elements they walk. The setup alone stays within the budget (a short
  // hole extension is not charged), so the operation is what trips it.
  const operations: [string, string, string, number][] = [
    ["fill of an array-like", "const o = { length: 1000 };\n", "Array.prototype.fill.call(o, 1);\n0;\n", 500],
    ["fill of an array", "const a = new Array(1000);\n", "a.fill(1);\n0;\n", 500],
    ["fill of one index at a batch boundary", "const o = { length: 1000 };\n", "Array.prototype.fill.call(o, 1, 255, 256);\n0;\n", 100],
    [
      "spread through an own Symbol.iterator",
      "const a = new Array(1000);\na[Symbol.iterator] = Array.prototype[Symbol.iterator];\n",
      "const b = [...a];\n0;\n",
      500,
    ],
  ];
  for (const [label, setup, operation, limit] of operations) {
    const budget = [`--max-instructions=${limit}`];
    const alone = runLoaderJson(setup, budget, { timeout: 10_000 });
    if (alone.exitCode !== 0) throw new Error(`${label}: its setup alone should stay within --max-instructions=${limit}, got exit ${alone.exitCode}`);
    const run = runLoaderJson(setup + operation, budget, { timeout: 10_000 });
    const trips = run.exitCode === 1 && run.json.error?.type === "InstructionLimitError";
    // One index is one write: it must not be charged a whole batch.
    if (label === "fill of one index at a batch boundary") {
      if (run.exitCode !== 0) throw new Error(`${label}: one write should stay within --max-instructions=${limit}, got exit ${run.exitCode}`);
    } else if (!trips) {
      throw new Error(`${label}: should end with InstructionLimitError, got exit ${run.exitCode}`);
    }
  }
}

console.log("--max-instructions (a far accessor index on an array)...");
{
  // The holes are extended before the descriptor is published, so the raise
  // of a poll there finds nothing the array owns (it used to free a
  // descriptor the array still held and fault).
  const define = "const a = [];\nObject.defineProperty(a, 100000, { get: () => 1, configurable: true });\na.length;\n";
  // An engine that keeps the index sparse extends no holes and finishes
  // within the budget; one that extends them must end with the limit, not a fault.
  for (const [flag, type] of [["--max-instructions=1000", "InstructionLimitError"]]) {
    const { exitCode, json } = runLoaderJson(define, [flag], { timeout: 10_000 });
    if (exitCode === 0) continue;
    if (exitCode !== 1 || json.error?.type !== type) throw new Error(`defineProperty at a far index under ${flag} should end with ${type} or finish, got exit ${exitCode}: ${JSON.stringify(json.error)}`);
  }
}

console.log("--max-instructions (drop skip through next())...");
{
  const setup = "const it = Array.prototype.values.call({ length: 5000 }).drop(4999);\n";
  const drop = setup + "it.next();\n0;\n";
  const alone = runLoaderJson(setup, ["--max-instructions=1000"], { timeout: 10_000 });
  if (alone.exitCode !== 0) throw new Error(`drop setup alone should succeed, got exit ${alone.exitCode}`);
  const { exitCode, json } = runLoaderJson(drop, ["--max-instructions=1000"], { timeout: 10_000 });
  if (exitCode !== 1 || json.error?.type !== "InstructionLimitError") throw new Error(`drop skip through next() should end with InstructionLimitError, got exit ${exitCode}`);
}

console.log("--max-instructions (an iterator object over a bound native next)...");
{
  // The consumer's step is charged however the next method is reached.
  const setup = "const src = Array.prototype.values.call({ length: 1000 });\nconst it = { next: src.next.bind(src), [Symbol.iterator]() { return this; } };\n";
  const alone = runLoaderJson(setup, ["--max-instructions=500"], { timeout: 10_000 });
  if (alone.exitCode !== 0) throw new Error(`bound-next setup alone should succeed, got exit ${alone.exitCode}`);
  for (const [label, body] of [["spread", "const b = [...it];\n0;\n"], ["a destructuring pattern", "const [...r] = it;\n0;\n"]]) {
    const { exitCode, json } = runLoaderJson(setup + body, ["--max-instructions=500"], { timeout: 10_000 });
    if (exitCode !== 1 || json.error?.type !== "InstructionLimitError") throw new Error(`${label} over a bound native next should end with InstructionLimitError, got exit ${exitCode}: ${JSON.stringify(json.error)}`);
  }
}

console.log("--max-instructions (Iterator.prototype.toArray over a native iterator)...");
{
  const setup = "const it = Array.prototype.values.call({ length: 5000 });\n";
  const alone = runLoaderJson(setup, ["--max-instructions=1000"], { timeout: 10_000 });
  if (alone.exitCode !== 0) throw new Error(`toArray setup alone should succeed, got exit ${alone.exitCode}`);
  const { exitCode, json } = runLoaderJson(setup + "it.toArray();\n0;\n", ["--max-instructions=1000"], { timeout: 10_000 });
  if (exitCode !== 1 || json.error?.type !== "InstructionLimitError") throw new Error(`toArray over a native iterator should end with InstructionLimitError, got exit ${exitCode}`);
}

console.log("--timeout (native regex scan)...");
{
  const { exitCode, json } = runLoaderJson(regexTimeoutScan, ["--timeout=50"], { timeout: 10_000 });
  if (exitCode !== 1) throw new Error(`Regex-scan timeout exit code should be 1, got ${exitCode}`);
  if (json.error?.type !== "TimeoutError") throw new Error(`Expected TimeoutError, got ${json.error?.type}`);
}

console.log("--timeout (regex compile)...");
{
  // Each nested class goes over all 3,900 members once more, so the whole
  // pattern takes about half a minute to compile. Only a compile that looks at
  // the deadline as it goes ends with the TimeoutError in the 10 seconds the
  // loader has here.
  const compile = `
const members = Array.from({ length: 3900 }, (_, i) => String.fromCodePoint(0x4e00 + 2 * i)).join("");
const nested = "[".repeat(1000) + "[" + members + "]" + "--a]".repeat(1000);
new RegExp(nested.repeat(1000), "v");
`;
  const { exitCode, json } = runLoaderJson(compile, ["--timeout=500"], { timeout: 10_000 });
  if (exitCode !== 1) throw new Error(`Regex-compile timeout exit code should be 1, got ${exitCode}`);
  if (json.error?.type !== "TimeoutError") throw new Error(`Expected TimeoutError, got ${json.error?.type}`);
}

// -- --timeout must escape promise boundaries (dynamic import) ------------------
//
// The deadline abort must not be convertible into a JS-catchable rejection:
// a module that stalls inside import() previously surfaced as a caught
// rejection and the script "succeeded" with exit 0, defeating --timeout.

{
  console.log("--timeout (dynamic import stall)...");
  const tmp = mkdtemp("goccia-timeout-import-");
  try {
    const dep = join(tmp, "dep.js");
    writeFileSync(dep, `${regexTimeoutScan}export const ready = true;\n`);
    const main = join(tmp, "main.js");
    writeFileSync(main, 'import("./dep.js").then(() => console.log("LOADED")).catch((e) => console.log("CAUGHT: " + e));\n');
    const proc = spawnSync(
      [RUNNER, main, "--output=json", "--timeout=100"],
      { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
    );
    const json = JSON.parse(proc.stdout.toString());
    if (proc.exitCode !== 1) throw new Error(`Dynamic-import timeout exit code should be 1, got ${proc.exitCode}`);
    if (json.error?.type !== "TimeoutError") throw new Error(`Expected TimeoutError, got ${json.error?.type}`);
    const printed = (json.stdout ?? "") + proc.stdout.toString();
    if (printed.includes("CAUGHT")) throw new Error(`Timeout was swallowed by JS .catch()`);
  } finally {
    clean(tmp);
  }
}

// -- --max-instructions (Loader: infinite loop) ---------------------------------

console.log("--max-instructions...");
{
  const loop = "const iterable = { [Symbol.iterator]: () => ({ next: () => ({ done: false, value: 1 }) }) }; for (const x of iterable) { }\n";
  const { exitCode, json } = runLoaderJson(loop, ["--max-instructions=500"], { timeout: 10_000 });
  if (exitCode !== 1) throw new Error(`Instruction limit exit code should be 1, got ${exitCode}`);
  if (json.error?.type !== "InstructionLimitError") throw new Error(`Expected InstructionLimitError, got ${json.error?.type}`);
}

// -- super-constructor resolution terminates without the sandbox limits --------
//
// ES2026 §13.3.7.3 GetSuperConstructor resolves super() through the
// constructor's [[Prototype]]. A resolver that fell back to the declared
// superclass when that hop landed on a non-constructor walked the union of two
// relations: each is acyclic on its own, their union is not. The union spun
// forever inside one native call, so neither --timeout nor --max-instructions
// could interrupt it. It has to terminate on its own.

const retargetCycle =
  "class Base { b = 1; }\n" +
  "class Middle extends Base { m = 2; }\n" +
  "class Leaf extends Middle { l = 3; }\n" +
  "Object.setPrototypeOf(Leaf, {});\n" +
  "Object.setPrototypeOf(Middle, Leaf);\n" +
  "new Leaf();\n";

{
  console.log("super-constructor cycle terminates...");
  const { exitCode, json } = runLoaderJson(retargetCycle, [], { timeout: 20_000 });
  if (exitCode !== 1) throw new Error(`Retarget cycle exit code should be 1, got ${exitCode}`);
  if (json.error?.type !== "TypeError") {
    throw new Error(`Expected TypeError for the retarget cycle, got ${json.error?.type}`);
  }
  // The instruction limit must not change the outcome for this program: it
  // terminates on its own, so the TypeError is reported either way.
  const bounded = runLoaderJson(retargetCycle, ["--max-instructions=5000000"], { timeout: 20_000 });
  if (bounded.json.error?.type !== "TypeError") {
    throw new Error(`Retarget cycle should still be a TypeError under a limit, got ${bounded.json.error?.type}`);
  }
}

// -- --max-memory (Loader) ------------------------------------------------------

console.log("--max-memory (default positive)...");
{
  const { json } = runLoaderJson("Goccia.gc.maxBytes\n", ["--compat-asi"]);
  if (typeof json.files?.[0]?.result !== "number" || json.files[0].result <= 0) throw new Error(`Default maxBytes should be positive, got ${json.files?.[0]?.result}`);
}

console.log("--max-memory (override)...");
{
  const { json } = runLoaderJson("Goccia.gc.maxBytes\n", ["--max-memory=5000000", "--compat-asi"]);
  if (json.files?.[0]?.result !== 5000000) throw new Error(`Override maxBytes should be 5000000, got ${json.files?.[0]?.result}`);
}

console.log("--max-memory (OOM triggers RangeError)...");
{
  // Leave room for the live heap, native startup storage and the result's
  // element slots. The native storage includes the engine's own atoms and
  // shapes, which count against the limit (about 1.5 MB at startup) but not
  // in bytesAllocated. The mapped element objects, about 48 bytes each past
  // their slots, exhaust the margin.
  const ELEMENTS = 200_000;
  const POINTER_BYTES = 8;
  const MARGIN_BYTES = 4 * 1024 * 1024;
  const probe = await $`echo 'Goccia.gc(); console.log(Goccia.gc.bytesAllocated);' | ${RUNNER} --compat-asi 2>/dev/null`.quiet().nothrow();
  const liveBytes = Number.parseInt(probe.text().trim().split("\n")[0], 10);
  if (probe.exitCode !== 0 || !Number.isFinite(liveBytes) || liveBytes <= 0) {
    throw new Error(`Could not measure the live heap: exit ${probe.exitCode}, ${probe.text()}`);
  }
  const maxMemory = liveBytes + ELEMENTS * POINTER_BYTES + MARGIN_BYTES;
  const res = await $`echo ${`Array.from({length:${ELEMENTS}},(_,i)=>{ if (i===0) console.log('mapper started'); return {x:i}; });`} | ${RUNNER} --max-memory=${maxMemory} --compat-asi 2>&1`.quiet().nothrow();
  const out = res.text();
  if (res.exitCode !== 1) throw new Error(`OOM exit code should be 1, got ${res.exitCode}`);
  if (!containsLine(out, "mapper started")) throw new Error(`OOM should occur during mapping: ${out}`);
  if (!out.includes("RangeError")) throw new Error(`OOM output should contain RangeError: ${out}`);
  if (out.includes("memory budget")) throw new Error(`OOM should be refused at the next safe point, not by a growth gate: ${out}`);
}

console.log("--max-memory (array copy storage is reserved before copying)...");
{
  const cases = {
    toSpliced: "Array.prototype.toSpliced.call(input, 0, 0)",
    toReversed: "Array.prototype.toReversed.call(input)",
    toSorted: "Array.prototype.toSorted.call(input)",
    with: "Array.prototype.with.call(input, 1, 0)",
    from: "Array.from(input)",
  };
  const dir = mkdtemp("goccia-array-copy-budget-");
  try {
    const path = join(dir, "copy.js");
    // The getter stops an unguarded copy at its first read. Test lengths on both
    // sides of the dense storage threshold without building a large sparse array.
    for (const length of [4 * 1024 * 1024, 64 * 1024 * 1024 + 1]) {
      for (const [name, copy] of Object.entries(cases)) {
        writeFileSync(path, `
const input = {
  length: ${length},
  get 0() { throw new Error('copy read an index'); },
  get [${length - 1}]() { throw new Error('copy read an index'); },
};
${copy};
`);
        const label = `${name} with ${length} slots`;
        const run = await runWithPeakRss([RUNNER, "--max-memory=16MiB", "--timeout=10000", path]);
        if (run.exitCode !== 1 || !run.output.includes("RangeError") ||
            !run.output.includes("Allocation failed: GC heap size exceeds the configured memory limit") ||
            run.output.includes("Error: copy read an index"))
          throw new Error(`${label} should be refused before the first indexed read: ${run.output}`);
        assertPeakRssBelow(run, label, 40 * 1024 * 1024);
      }
    }
  } finally {
    clean(dir);
  }
}

console.log("--max-memory (TextDecoder's copy of a SharedArrayBuffer counts with the text it decodes to)...");
{
  // Decoded as latin1, N bytes make 2N bytes of text, and TextDecoder decodes a
  // SharedArrayBuffer from an N-byte copy. Under 48 MiB, 13 MiB of input and its
  // text (39 MiB) fit with the engine's baseline only while the copy goes
  // uncounted; with it they need 52 MiB. A separate process: the buffer's block
  // counts against every engine in the process, as a test file's would against
  // the test runner's parallel workers.
  const MiB = 1024 * 1024;
  const dir = mkdtemp("goccia-textdecoder-shared-copy-");
  try {
    const path = join(dir, "decode.js");
    writeFileSync(path, `
const decode = (label, size) => {
  Goccia.gc();
  try {
    return new TextDecoder(label).decode(new Uint8Array(new SharedArrayBuffer(size)).fill(0x41)).length;
  } catch (error) {
    return error instanceof RangeError ? "RangeError" : String(error);
  }
};
const results = [decode("latin1", ${13 * MiB}), decode("utf-8", ${13 * MiB}), decode("utf-16le", ${17 * MiB})];
for (const _ of [1, 2, 3]) results.push(decode("latin1", ${6 * MiB}), decode("utf-16le", ${6 * MiB}));
console.log(JSON.stringify(results));
`);
    const res = await $`${RUNNER} --max-memory=48MiB --timeout=30000 ${path} 2>&1`.quiet().nothrow();
    const out = res.text();
    const expected = JSON.stringify(["RangeError", "RangeError", "RangeError",
      ...[1, 2, 3].flatMap(() => [6 * MiB, 3 * MiB])]);
    if (res.exitCode !== 0 || !containsLine(out, expected))
      throw new Error(`A shared decode's copy should be charged until it is freed, expected ${expected}: ${out}`);
  } finally {
    clean(dir);
  }
}

console.log("--max-memory (memory outside the heap is charged; sized allocations are refused before they are made)...");
{
  // Each script grows memory the collected heap did not count before #1173:
  // atoms and dictionary shapes for array indices past the dense limit and
  // for fresh string keys, permanent symbols, and the text buffers of native
  // string builders; or asks for one allocation larger than the limit (an
  // array's elements, a built string, a sparse copy). Each must be refused
  // with a catchable RangeError while the process stays within twice the
  // ceiling above an idle run: before the fix they peaked at 3 to 30 times it.
  const ceiling = 64 * 1024 * 1024;
  const cases: Record<string, string> = {
    "sparse fill": "new Array(2e8).fill(0);",
    "fresh string keys": "const o = {}; let i = 0; while (i < 5e7) { o['k' + i] = 0; i++; }",
    "symbols": "const a = []; let i = 0; while (i < 5e7) { a.push(Symbol()); i++; }",
    "dense holes": "new Array(6e7);",
    "length setter": "const a = []; a.length = 6e7;",
    "padEnd": "''.padEnd(5e8, 'ab');",
    "repeat": "'ab'.repeat(2.5e8);",
    "join": "new Array(2e8).join('ab');",
    "JSON.stringify": "JSON.stringify(new Array(1e8));",
    "replaceAll": "'a'.repeat(1e6).replaceAll('a', 'b'.repeat(500));",
    "sparse copy": "Array.prototype.toSpliced.call({ length: 7e7 }, 0, 0);",
    "repeated $' substitutions": "('a' + 'b'.repeat(1e6)).replace('a', \"$'\".repeat(50));",
    "escaped JSON scalar": "JSON.stringify('\\0'.repeat(1e7));",
    "replaceAll through its own callback": "const s = 'a'.repeat(1e6); let d = 0; const f = () => { d++; if (d < 20) s.replaceAll('a', f); throw new Error('stop'); }; s.replaceAll('a', f);",
  };
  const permanent = new Set(["sparse fill", "fresh string keys", "symbols"]);
  const dir = mkdtemp("goccia-native-charge-");
  try {
    const path = join(dir, "grow.js");
    // The bound is above an idle run of the same binary, so that it does not
    // depend on how much a platform's runtime and allocator hold before the
    // script starts: on Linux x64 the cases measure 1.0 to 1.5 times the
    // ceiling above an idle run's ~20 MB.
    writeFileSync(path, "console.log('idle');\n");
    const idleRun = await runWithPeakRss([RUNNER, `--max-memory=${ceiling}`, path]);
    if (idleRun.exitCode !== 0) throw new Error(`An idle run failed (exit ${idleRun.exitCode}):\n${idleRun.output}`);
    const bound = (idleRun.peakRssBytes ?? 0) + 2 * ceiling;
    for (const [label, body] of Object.entries(cases)) {
      writeFileSync(path, `let caught = 'none';\ntry {\n${body}\n} catch (e) { caught = e.name; }\nconsole.log('caught', caught);\n`);
      const run = await runWithPeakRss([RUNNER, `--max-memory=${ceiling}`, "--compat-while-loops", "--timeout=60000", path]);
      // Keys and symbols live as long as the engine: once they fill the
      // limit, the next collection refuses again, which can land after the
      // catch. Those runs may end with that refusal uncaught.
      const refusedAgain = permanent.has(label) && run.exitCode === 1 &&
        run.output.includes("Allocation failed: GC heap size exceeds the configured memory limit");
      if (!refusedAgain && (run.exitCode !== 0 || !run.output.includes("caught RangeError")))
        throw new Error(`${label} should be refused with a catchable RangeError: exit ${run.exitCode}, ${run.output}`);
      assertPeakRssBelow(run, `${label}, above an idle run`, bound);
    }
    // Retrying with fresh keys after each refusal: the keys live as long as
    // the engine, so a later refusal can come inside a catch handler, even the
    // first, and end the run; or each round is refused and caught, and the run
    // ends. Either way the process stays bounded instead of growing each round
    // (8 rounds reached 1.65 GB at 16 MiB before #1173).
    writeFileSync(path, [
      "let base = 1e8; let r = 0;",
      "while (r < 8) {",
      "  try { const a = []; a.length = 4e9; let i = 0; while (i < 5e7) { a[base + i] = 0; i++; } } catch (e) { console.log('round', r, e.message); }",
      "  base += 5e7; r++;",
      "}",
      "console.log('done');",
      "",
    ].join("\n"));
    const retry = await runWithPeakRss([RUNNER, `--max-memory=${ceiling}`, "--compat-while-loops", "--timeout=60000", path]);
    const everyRoundCaught = retry.exitCode === 0 && retry.output.includes("done") &&
      [0, 1, 2, 3, 4, 5, 6, 7].every((r) =>
        retry.output.includes(`round ${r} Allocation failed: GC heap size exceeds the configured memory limit`));
    // (an uncaught refusal is reported with its name, which no caught round's line has)
    const endedByRefusal = retry.exitCode === 1 &&
      retry.output.includes("RangeError: Allocation failed: GC heap size exceeds the configured memory limit");
    if (!everyRoundCaught && !endedByRefusal)
      throw new Error(`Retries with fresh sparse keys should each be refused: exit ${retry.exitCode}, ${retry.output}`);
    assertPeakRssBelow(retry, "retry with fresh sparse keys, above an idle run", bound);
    // Freezing a wide object changes each attribute in turn, a new shape each
    // time and no heap cell: it completes, and the shapes it drops are
    // collected on the way instead of piling up (543 MB at 16 MiB before).
    writeFileSync(path, "const o = {}; for (const i of Array.from({ length: 4000 }, (_, i) => i)) o['p' + i] = i; Object.freeze(o); console.log('frozen', Object.isFrozen(o));\n");
    const freeze = await runWithPeakRss([RUNNER, `--max-memory=${ceiling}`, "--timeout=60000", path]);
    if (freeze.exitCode !== 0 || !freeze.output.includes("frozen true"))
      throw new Error(`Freezing a wide object should complete: exit ${freeze.exitCode}, ${freeze.output}`);
    assertPeakRssBelow(freeze, "freezing a wide object, above an idle run", bound);
    // A refusal made before the allocation carries the suggestion the refusal
    // at a safe point does.
    writeFileSync(path, "''.padEnd(5e8, 'ab');\n");
    const early = spawnSync([RUNNER, `--max-memory=${ceiling}`, path], { stdout: "pipe", stderr: "pipe", timeout: 60_000 });
    const earlyOut = early.stdout.toString() + early.stderr.toString();
    if (early.exitCode !== 1 || !earlyOut.includes("Allocation failed: GC heap size exceeds the configured memory limit") ||
        !earlyOut.includes("Suggestion: call Goccia.gc() to free unreachable objects, or increase the limit with --max-memory"))
      throw new Error(`An early refusal should print the memory limit's suggestion: exit ${early.exitCode}, ${earlyOut}`);
  } finally {
    clean(dir);
  }
}

console.log("--max-memory (Blob bytes are charged and given back)...");
{
  // A Blob holds its bytes natively, reserved against the limit for its life
  // (Goccia.Values.BlobValue). Over the limit, new Blob is the catchable
  // RangeError, measured before the bytes are allocated, so a part repeated
  // many times cannot build a native buffer past the limit first, and a
  // repeated string is charged by the bytes it adds, not once more per
  // element. The list of parts is charged as it grows, so an iterator that
  // never ends is refused by the limit too. Blobs that become garbage give
  // their reservation back, so many of them in turn fit under one limit.
  const source = [
    "const chunk = new Uint8Array(1 << 20);",
    "const one = new Blob([chunk]);",
    "const out = [];",
    "const tryIt = (fn) => { try { fn(); out.push('ok'); } catch (e) { out.push(e.constructor.name); } };",
    "tryIt(() => new Blob(Array(200).fill(chunk)));",
    "tryIt(() => new Blob(Array(1000).fill(one)));",
    "const s = 'x'.repeat(1 << 20);",
    "tryIt(() => new Blob(Array(500).fill(s)));",
    "tryIt(() => new Blob(Array(25).fill(s)));",
    "let total = 0;",
    "for (const _ of Array(300).keys()) { total += new Blob([chunk]).slice(1).size; }",
    "out.push(total);",
    "console.log(out.join(','));",
    "",
  ].join("\n");
  const res = await $`echo ${source} | ${RUNNER} --max-memory=67108864 --timeout=60000 2>&1`.quiet().nothrow();
  const out = res.text();
  if (res.exitCode !== 0) throw new Error(`Blob memory probe should exit 0, got ${res.exitCode}: ${out}`);
  if (!out.includes(`RangeError,RangeError,RangeError,ok,${300 * ((1 << 20) - 1)}`)) {
    throw new Error(`Blob memory probe: over the limit should be RangeError and garbage Blobs should fit in turn: ${out}`);
  }
  // The endless iterator runs under a smaller limit, which it reaches sooner.
  const endless = [
    "const empty = new Blob();",
    "try { new Blob({ [Symbol.iterator]: () => ({ next: () => ({ done: false, value: empty }) }) }); console.log('ok'); }",
    "catch (e) { console.log(e.constructor.name); }",
    "",
  ].join("\n");
  const endlessRes = await $`echo ${endless} | ${RUNNER} --max-memory=16777216 --timeout=60000 2>&1`.quiet().nothrow();
  if (endlessRes.exitCode !== 0 || !endlessRes.text().includes("RangeError")) {
    throw new Error(`Blob memory probe: an endless iterator of parts should be refused by the limit: ${endlessRes.text()}`);
  }
}

// The largest buffer that fits under the limit, to 16 KiB, as `lo`. Each try clears its own reference to the
// buffer it made and collects before it returns, so the buffer is freed inside the try rather than left in old
// space for the loop's next allocation or the padding below, and any safe-point refusal lands inside the try.
// A small sacrificial array drops one buffer on each refusal, so that the script holds less at each than at the one
// before: every refusal then starts a new row (ADR 0423), and the test code that follows is not near the eighth.
const ROOM_PROBE = `
const _probeResets = Array.from({ length: 16 }, () => new ArrayBuffer(256));
Goccia.gc();
const fits = (bytes) => {
  try { let buffer = new ArrayBuffer(bytes); buffer = null; Goccia.gc(); return true; }
  catch { _probeResets.pop(); Goccia.gc(); return false; }
};
let lo = 0;
let hi = Goccia.gc.maxBytes;
for (const _ of Array.from({ length: 40 })) {
  if (hi - lo <= 16 * 1024) break;
  const mid = Math.floor((lo + hi) / 2);
  if (fits(mid)) lo = mid; else hi = mid;
}
_probeResets.length = 0;
Goccia.gc();`;

// The refused run's peak resident memory stays within REFUSAL_MARGIN of a
// control run: the same script without the refused operation, on the same
// binary and runner. An absolute ceiling held no margin on a runner whose idle
// run is larger (macOS arm64, #2616). The margin is far below what each refused
// operation commits when it is not refused (13 to 37 MiB on Linux x64), so a
// refusal that comes after the operation's memory is committed fails; it is
// above the runs' own variation (up to about 2 MiB between a run and its
// control), so it cannot see finer than that: a check made just after one
// growth step (about 1 MiB here) instead of before it passes.
// The measurements are printed, for comparing runners.
const REFUSAL_MARGIN = 8 * 1024 * 1024;
async function assertRefusedBeforeCommitted(run: PeakRssRun, controlArgv: string[], label: string): Promise<void> {
  // where peak RSS cannot be measured (Windows), the helper says the check is the refusal only
  if (run.method === "unsupported") {
    assertPeakRssBelow(run, label, Number.POSITIVE_INFINITY);
    return;
  }
  const control = await runWithPeakRss(controlArgv);
  if (control.exitCode !== 0) throw new Error(`The control run for ${label} failed (exit ${control.exitCode}):\n${control.output}`);
  if (control.peakRssBytes === null)
    throw new Error(`The control run for ${label} could not be measured (${control.method})`);
  if (run.peakRssBytes !== null)
    console.log(`  ${label}: peak ${formatMib(run.peakRssBytes)}, control ${formatMib(control.peakRssBytes)}`);
  assertPeakRssBelow(run, `${label}, above its control run`, control.peakRssBytes + REFUSAL_MARGIN);
}

console.log("--max-memory (compiled RegExp storage shares the allocation budget)...");
{
  const dir = mkdtemp("goccia-regexp-budget-");
  const pattern = "a".repeat(32 * 1024);
  const expressions = {
    control: `pattern === ${JSON.stringify(pattern)}`,
    constructor: "new RegExp(pattern)",
    literal: `/${pattern}/`,
  };
  try {
    const path = join(dir, "regexp.js");
    // The room left with no compiled RegExp, measured: the largest buffer that
    // fits, to 16 KiB. The engine's own keys and shapes count against the
    // limit beside bytesAllocated, so it is not read from that. No reference
    // to a buffer it made outlives its try (ROOM_PROBE).
    writeFileSync(path, `
const pattern = ${JSON.stringify(pattern)};
if (!(${expressions.control})) throw new Error('expected a match');
Goccia.gc();
${ROOM_PROBE}
console.log('fits', lo);
`);
    const control = spawnSync([RUNNER, "--max-memory=16MiB", "--timeout=10000", path], { stdout: "pipe", stderr: "pipe" });
    const controlOut = control.stdout.toString() + control.stderr.toString();
    const fits = Number(/^fits (\d+)$/m.exec(controlOut)?.[1]);
    if (control.exitCode !== 0 || !Number.isFinite(fits) || fits <= 0)
      throw new Error(`The control run should measure the room left: ${controlOut}`);
    // A buffer that fits without a compiled RegExp is refused while a live
    // RegExp keeps one cached, before its bytes are committed. (A RegExp the
    // script dropped frees its pattern at the next major collection:
    // tests/built-ins/Goccia/gc/native-memory/regexp-patterns.js.)
    // The control leaves out the buffer, which would add the ~14 MiB that fit.
    const controlPath = join(dir, "control.js");
    for (const [name, regexp] of Object.entries(expressions)) {
      if (name === "control") continue;
      const script = (allocate: string) => `
const pattern = ${JSON.stringify(pattern)};
const re = ${regexp};
if (!re.test(pattern)) throw new Error('expected a match');
Goccia.gc();
${allocate}
console.log('buffer allocated', re.source.length);
`;
      writeFileSync(path, script(`new ArrayBuffer(${fits});`));
      writeFileSync(controlPath, script(""));
      const run = await runWithPeakRss([RUNNER, "--max-memory=16MiB", "--timeout=10000", path]);
      if (run.exitCode !== 1 || !run.output.includes("RangeError") || !run.output.includes("memory limit of"))
        throw new Error(`The buffer should be refused while the ${name} program is cached: ${run.output}`);
      await assertRefusedBeforeCommitted(run, [RUNNER, "--max-memory=16MiB", "--timeout=10000", controlPath],
        `RegExp ${name} budget refusal`);
    }
    // Each operation needs far more workspace than the limit, from a short
    // pattern, so the refusal comes from the compiler's or the matcher's own
    // workspace checks rather than the charge for the pattern's text: a counted
    // repetition is unrolled to two million instructions, and /^(a)*$/ backtracks
    // through a 1 MiB input. Unrefused, they peak 29 (compile) and 37 MiB (match)
    // above an idle run on Linux x64. The input is made first, then the padding
    // leaves 1 MiB of what fits (measured: the engine's own keys and shapes count
    // against the limit too). A literal is compiled with the script, before the
    // padding exists. Each control keeps the input and the padding and leaves out
    // the RegExp operation (for the literal, a string literal of its source).
    const unrolled = "(?:a{1000}){2000}";
    // 60,000 members, no two next to each other, are as many ranges
    const longClass = `[${Array.from({ length: 60_000 }, (_, i) => String.fromCodePoint(0x10000 + 2 * i)).join("")}]`;
    const operations: Record<string, { input: string; operation: string; control: string }> = {
      compile: {
        input: `const source = ${JSON.stringify(unrolled)};`,
        operation: "console.log(new RegExp(source).source.length);",
        control: "console.log(source.length);",
      },
      "compile literal": {
        input: "",
        operation: `console.log(/${unrolled}/.source.length);`,
        control: `console.log(${JSON.stringify(unrolled)}.length);`,
      },
      "compile of a long class": {
        input: `const source = ${JSON.stringify(longClass)};`,
        operation: 'console.log(new RegExp(source, "u").source.length);',
        control: "console.log(source.length);",
      },
      match: {
        input: `const re = /^(a)*$/; const input = "a".repeat(${1024 * 1024});`,
        operation: "console.log(re.test(input));",
        control: "console.log(re.source, input.length);",
      },
    };
    for (const [name, { input, operation, control }] of Object.entries(operations)) {
      const script = (body: string) => `
${input}
${ROOM_PROBE}
const padding = new ArrayBuffer(Math.max(lo - 1024 * 1024, 0));
${body}
console.log(padding.byteLength);
`;
      writeFileSync(path, script(operation));
      writeFileSync(controlPath, script(control));
      const run = await runWithPeakRss([RUNNER, "--max-memory=4MiB", "--timeout=10000", path]);
      if (run.exitCode !== 1 || !run.output.includes("RangeError") ||
          !run.output.includes("Allocation failed: GC heap size exceeds the configured memory limit"))
        throw new Error(`RegExp ${name} should report a memory-limit RangeError: ${run.output}`);
      await assertRefusedBeforeCommitted(run, [RUNNER, "--max-memory=4MiB", "--timeout=10000", controlPath],
        `RegExp ${name} workspace refusal`);
    }
    // The matcher's table of lazy loops (about 340 bytes for each, in a table
    // that doubles). Both patterns are short: counted repetitions unroll them.
    const withRoom = (roomMib: number, body: string) => `
${ROOM_PROBE}
const padding = new ArrayBuffer(lo - ${roomMib} * 1024 * 1024);
${body}
console.log(padding.byteLength);
`;
    const compile = (source: string) => `console.log(new RegExp(${JSON.stringify(source)}).source.length);`;
    const argv = (script: string) => [RUNNER, "--max-memory=32MiB", "--timeout=10000", script];
    const assertRefused = (run: PeakRssRun, label: string) => {
      if (run.exitCode !== 1 || !run.output.includes("RangeError") ||
          !run.output.includes("Allocation failed: GC heap size exceeds the configured memory limit"))
        throw new Error(`${label} should report a memory-limit RangeError: ${run.output}`);
    };
    // The table alone is over the room, and is refused before it grows past it:
    // unrefused it grows to 21 MiB.
    writeFileSync(path, withRoom(8, compile("(?:a*?b){33000}")));
    writeFileSync(controlPath, withRoom(8, ""));
    const lazyLoops = await runWithPeakRss(argv(path));
    assertRefused(lazyLoops, "A RegExp with many lazy loops");
    await assertRefusedBeforeCommitted(lazyLoops, argv(controlPath), "RegExp lazy loop table refusal");
    // The table is made first, and what the rest of the analysis makes beside it
    // is over the room only together with it. On Linux x64 the pattern needs
    // 22.7 MiB, and would pass from 19 MiB on if the table were not counted.
    const starts = Array.from({ length: 100 }, (_, i) => `${String.fromCharCode(0x9c + i)}1`).join("|");
    const beside = compile(`(?:a*?b){8200}(?:x*(?:${starts})){700}`);
    writeFileSync(path, withRoom(21, beside));
    assertRefused(await runWithPeakRss(argv(path)), "A RegExp whose lazy loops leave too little room for the rest");
    writeFileSync(path, withRoom(26, beside));
    const fitting = await runWithPeakRss(argv(path));
    if (fitting.exitCode !== 0) throw new Error(`The same RegExp should compile with more room: ${fitting.output}`);
  } finally {
    clean(dir);
  }
}

console.log("--max-memory (sized reservations account for cell headers, wrappers, and cold shapes at the exact boundary)...");
{
  const dir = mkdtemp("goccia-buffer-reserve-boundary-");
  try {
    const path = join(dir, "boundary.js");
    // Locate the exact allocation boundary under --max-memory=16MiB for warmed and cold constructors, then step
    // across it. Running Goccia.gc() while `b` is still live promotes wrapper TObj cells into old space so missing
    // TBytesCell headers, alignment, wrapper ObjectCellBytes, or post-HeapReserve cold RootShapeFor charges arm a
    // deferred safe-point refusal that escapes the try and throws at noop() (#2617).
    const cases = [
      { name: "ArrayBuffer", setup: "", expr: (n: number) => `new ArrayBuffer(${n})`, max: 16 * 1024 * 1024, step: 4, span: 64 },
      { name: "Uint8Array", setup: "", expr: (n: number) => `new Uint8Array(${n})`, max: 16 * 1024 * 1024, step: 4, span: 64 },
      { name: "Float64Array", setup: "", expr: (n: number) => `new Float64Array(${n})`, max: 2 * 1024 * 1024, step: 1, span: 12 },
      { name: "SharedArrayBuffer", setup: "", expr: (n: number) => `new SharedArrayBuffer(${n})`, max: 16 * 1024 * 1024, step: 4, span: 64 },
      { name: "Array", setup: "", expr: (n: number) => `new Array(${n})`, max: 2 * 1024 * 1024, step: 1, span: 12 },
      { name: "SubArray", setup: "class SubArray extends Array {}", expr: (n: number) => `new SubArray(${n})`, max: 2 * 1024 * 1024, step: 1, span: 12 },
    ] as const;
    // Measure approximate headroom once in a single process so each constructor only binary-searches a +/- 256 KiB
    // band around the real boundary rather than all of [0, 16 MiB].
    writeFileSync(path, `${ROOM_PROBE}\nconsole.log('approx', lo);\n`);
    const approxRun = spawnSync([RUNNER, "--max-memory=16MiB", "--timeout=10000", path], { stdout: "pipe", stderr: "pipe" });
    const approxOut = approxRun.stdout.toString() + approxRun.stderr.toString();
    const approxBytes = Number(/^approx (\d+)$/m.exec(approxOut)?.[1]);
    if (approxRun.exitCode !== 0 || !Number.isFinite(approxBytes) || approxBytes <= 0)
      throw new Error(`Approximate headroom probe should succeed: ${approxOut}`);
    for (const c of cases) {
      const makeScript = (n: number) => `
${c.setup}
const noop = () => {};
let tag = "refused";
Goccia.gc();
try { let b = ${c.expr(n)}; Goccia.gc(); b = null; tag = "ok"; } catch {}
noop();
console.log(tag);
`;
      const scale = c.max === 16 * 1024 * 1024 ? 1 : 8;
      const band = Math.floor((256 * 1024) / scale);
      const initLo = Math.max(0, Math.floor(approxBytes / scale) - band);
      const initHi = Math.min(c.max, Math.floor(approxBytes / scale) + band);
      let lo = initLo;
      let hi = initHi;
      while (hi - lo > 1) {
        const mid = Math.floor((lo + hi) / 2);
        writeFileSync(path, makeScript(mid));
        const probe = spawnSync([RUNNER, "--max-memory=16MiB", "--timeout=10000", path], { stdout: "pipe", stderr: "pipe" });
        const out = probe.stdout.toString() + probe.stderr.toString();
        if (probe.exitCode !== 0)
          throw new Error(`${c.name} boundary search should not fail outside try at ${mid}: ${out}`);
        if (/^ok$/m.test(out)) lo = mid; else hi = mid;
      }
      if (lo <= initLo || lo >= initHi)
        throw new Error(`${c.name} boundary ${lo} should lie strictly inside (${initLo}, ${initHi})`);
      for (let sz = Math.max(0, lo - 4 * c.step); sz <= lo + c.span; sz += c.step) {
        writeFileSync(path, makeScript(sz));
        const run = spawnSync([RUNNER, "--max-memory=16MiB", "--timeout=10000", path], { stdout: "pipe", stderr: "pipe" });
        const out = run.stdout.toString() + run.stderr.toString();
        if (run.exitCode !== 0 || !/^(ok|refused)$/m.test(out))
          throw new Error(`${c.name}(${sz}) near boundary ${lo} must not arm a deferred refusal outside try: ${out}`);
      }
    }
  } finally {
    clean(dir);
  }
}

console.log("--max-memory (a match's storage collects garbage before it is refused)...");
{
  // The heap is full of dead arrays when the match starts. A match reads its
  // subject in place and cannot collect, so its backtracking storage stops
  // the match, the engine collects, and the match runs again. Measured at
  // 8 MiB: without the collection the match is refused from 35,000 repetitions
  // up to 80,000; with it, it matches up to 60,000.
  const dir = mkdtemp("goccia-regexp-growth-");
  try {
    const path = join(dir, "growth.js");
    writeFileSync(path, `
const subject = "ab".repeat(45000);
const re = /^(a|ab)*$/;
let keep = null;
for (const i of Array.from({ length: 300 }, (_, k) => k)) keep = new Array(4000).fill(i);
keep = null;
console.log(re.test(subject));
`);
    const run = spawnSync([RUNNER, "--max-memory=8MiB", "--timeout=20000", path], { stdout: "pipe", stderr: "pipe" });
    const output = run.stdout.toString() + run.stderr.toString();
    if (run.exitCode !== 0 || !/^true$/m.test(output))
      throw new Error(`A match on a heap full of garbage should collect and match: exit ${run.exitCode}: ${output}`);
  } finally {
    clean(dir);
  }
}

console.log("--max-memory (peak resident memory stays near the ceiling)...");
if (process.platform === "linux") {
  // BytesAllocated charges each value its InstanceSize, well under half of
  // what the heap manager actually hands out, so a ceiling compared only
  // against it let collectable garbage grow to about six times the ceiling
  // before a collection ran (#1442). The collector now also triggers on the
  // heap manager's in-use total (ADR 0129). Both scripts keep little alive and
  // churn garbage far past the ceiling: a flat loop of short-lived objects and
  // arrays, and Promise jobs drained in batches. Linux only.
  //
  // The third drops 300 arrays made by `new Array(100000)`: about two
  // registrations for 800 KB of element storage each, which is gated but not
  // charged. With the heap sampled only every 1,024 registrations it reached
  // 340 MiB resident with no collection (#1747); the gated growth now samples
  // the heap as it is reported (ADR 0145).
  const ceiling = 64 * 1024 * 1024;
  // Bun's resourceUsage.maxRSS is getrusage's ru_maxrss, which Linux reports
  // in KiB; Bun 1.3 passes that through and Bun 1.4 converts it to bytes. The
  // two readings cannot be confused for these runs: the runner alone is
  // resident for more than 8 MB, and neither script comes near 8 GB (8 million
  // KiB) even with no collection at all.
  const peakBytes = (maxRSS: number) => (maxRSS < 8_000_000 ? maxRSS * 1024 : maxRSS);
  const scripts = {
    flat: [
      "let n = 0;",
      "for (const _ of Array.from({ length: 250000 })) { n += Reflect.ownKeys({ x: 1 }).length; }",
      "console.log('n', n);",
      "",
    ].join("\n"),
    promise: [
      "const N = 10000;",
      "const noop = () => {};",
      "const idx = Array.from({ length: N }, (_, i) => i);",
      "const time = async (fn) => { for (const _ of [0, 1, 2, 3, 4]) { idx.forEach(fn); await null; } };",
      "await time((i) => { Promise.resolve(i).then(noop); });",
      "await time((i) => { Promise.reject(i).catch(noop); });",
      "const thrower = async () => { throw 1; }; await time(() => { thrower().catch(noop); });",
      "const ok = async () => 1; await time(() => { ok().then(noop); });",
      "console.log('n', idx.length * 25);",
      "",
    ].join("\n"),
    holes: [
      "let last = null;",
      "for (const _ of Array.from({ length: 300 })) { last = new Array(100000); }",
      "console.log('n', last.length);",
      "",
    ].join("\n"),
  };
  const expected = { flat: "n 250000", promise: "n 250000", holes: "n 100000" };
  const dir = mkdtemp("goccia-rss-");
  try {
    for (const [name, src] of Object.entries(scripts)) {
      const path = join(dir, `${name}.js`);
      writeFileSync(path, src);
      const proc = spawnSync([RUNNER, path, `--max-memory=${ceiling}`], {

        stdout: "pipe",
        stderr: "pipe",
        timeout: 120_000,
      });
      const out = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode !== 0 || !out.includes(expected[name as keyof typeof expected]))
        throw new Error(`${name} at --max-memory=${ceiling} should complete, got exit ${proc.exitCode}: ${out}`);
      const maxRSS = proc.resourceUsage?.maxRSS;
      if (typeof maxRSS !== "number" || maxRSS <= 0)
        throw new Error(`${name}: Bun reported no peak RSS for the child`);
      if (peakBytes(maxRSS) >= 2 * ceiling)
        throw new Error(`${name} peaked at ${peakBytes(maxRSS)} bytes resident, at or above twice the ${ceiling}-byte ceiling`);
    }
  } finally {
    clean(dir);
  }
} else {
  console.log("  skipped: peak RSS is asserted on Linux only");
}

console.log("--max-memory (a small live set collects as the heap grows under a far ceiling)...");
{
  // #1749: both ceiling triggers sit one pressure reserve below the ceiling,
  // so under a large ceiling a script that keeps 1,000 small objects alive
  // grew towards it before its first collection: no collection and 1.6 GiB
  // resident at 2 GiB. The heap trigger now also fires once the heap has
  // grown to four times what the last collection left, and by at least
  // 64 MiB (ADR 0145). This shorter run is checked for collections
  // everywhere and for peak resident memory on Linux, where Bun reports it:
  // before the growth trigger it made no collection and peaked near
  // 490 MiB, with it 6 collections and about 82 MiB.
  const src = [
    "const outer = Array.from({ length: 600 }, (_, k) => k);",
    "const inner = Array.from({ length: 1000 }, (_, k) => k);",
    "let batch = [];",
    "for (const i of outer) {",
    "  batch = [];",
    "  for (const j of inner) batch.push({ s: 'x' + (i * 1000 + j) });",
    "}",
    "console.log('kept', batch.length);",
    "",
  ].join("\n");
  const MAX_PEAK_BYTES = 150 * 1024 * 1024;
  const dir = mkdtemp("goccia-growth-");
  try {
    const path = join(dir, "growth.js");
    writeFileSync(path, src);
    const proc = spawnSync([RUNNER, path, "--max-memory=2GiB", "--output=json"], {
      stdout: "pipe",
      stderr: "pipe",
      timeout: 120_000,
    });
    const out = proc.stdout.toString();
    if (proc.exitCode !== 0 || !out.includes("kept 1000"))
      throw new Error(`Growth run at --max-memory=2GiB should complete, got exit ${proc.exitCode}: ${out}${proc.stderr.toString()}`);
    const collections = JSON.parse(out).memory?.gc?.collections;
    if (typeof collections !== "number" || collections < 1)
      throw new Error(`A small live set under a far ceiling should collect as the heap grows, got ${collections} collections`);
    if (process.platform === "linux") {
      const maxRSS = proc.resourceUsage?.maxRSS;
      if (typeof maxRSS !== "number" || maxRSS <= 0)
        throw new Error("Growth run: Bun reported no peak RSS for the child");
      // ru_maxrss in KiB under Bun 1.3, bytes under Bun 1.4; see above.
      const peak = maxRSS < 8_000_000 ? maxRSS * 1024 : maxRSS;
      if (peak >= MAX_PEAK_BYTES)
        throw new Error(`Growth run peaked at ${peak} bytes resident, at or above ${MAX_PEAK_BYTES}`);
    }
  } finally {
    clean(dir);
  }
}

console.log("--max-memory (an import refused at the ceiling reports the refusal, not an unknown module)...");
{
  // Resolving goccia:jsonl asks the modules prelude's registry, which
  // allocates. Under a ceiling the host's set-up already nearly fills, that
  // call is refused, and the lookup used to drop the error and answer "no
  // such module": the import then failed as a bare specifier that cannot be
  // resolved. The refusal is the import's error, and keeps its name. How much
  // the set-up leaves depends on the target (a 32-bit build's objects are
  // smaller) and on what it sets up eagerly (ADR 0267 defers the host
  // modules), so the ceilings step through 512 KiB to 2 MiB.
  const tmp = mkdtemp("goccia-import-refused-");
  try {
    const file = join(tmp, "import-jsonl.mjs");
    writeFileSync(file, 'import * as JSONLNS from "goccia:jsonl";\nconsole.log("loaded", typeof JSONLNS);\n');
    let refused = 0;
    const ceilings = Array.from({ length: 13 }, (_, i) => 524_288 + i * 131_072);
    for (const maxMemory of [...ceilings, 67_108_864]) {
      const proc = spawnSync([RUNNER, `--max-memory=${maxMemory}`, file], { stdout: "pipe", stderr: "pipe", timeout: 60_000 });
      const out = proc.stdout.toString() + proc.stderr.toString();
      if (out.includes("Cannot resolve bare module specifier"))
        throw new Error(`An import of goccia:jsonl at --max-memory=${maxMemory} reported an unknown module: ${out}`);
      if (proc.exitCode === 0) {
        if (!out.includes("loaded object"))
          throw new Error(`An import of goccia:jsonl at --max-memory=${maxMemory} exited 0 without loading it: ${out}`);
      } else if (!out.includes("RangeError")) {
        throw new Error(`An import of goccia:jsonl at --max-memory=${maxMemory} failed without a RangeError (exit ${proc.exitCode}): ${out}`);
      } else refused++;
    }
    if (refused === 0)
      throw new Error("No import of goccia:jsonl was refused, so the check proved nothing about a refused lookup");
  } finally {
    clean(tmp);
  }
}

console.log("--max-memory (own-key enumeration survives a mid-loop collection)...");
{
  // Enumerating a large property map allocates one string per key, and every
  // string allocation is charged against the ceiling — so it is a GC safe
  // point. The half-built result array must stay rooted across the loop or the
  // collection sweeps it and the builtin writes through a dangling pointer
  // (bus error / nil dereference, depending on build flags).
  const src = [
    "const outer = Array.from({ length: 30 }, (_, i) => i);",
    "const inner = Array.from({ length: 1000 }, (_, i) => i);",
    "const o = {};",
    "for (const a of outer) { for (const b of inner) { o['k' + (a * 1000 + b)] = b; } }",
    "const total = Object.keys(o).length + Object.values(o).length + Object.entries(o).length +",
    "  Object.getOwnPropertyNames(o).length + Reflect.ownKeys(o).length;",
    "console.log('total', total);",
    "total;",
    "",
  ].join("\n");

  // The window in which a collection lands mid-enumeration moves with the
  // build's object sizes, so sweep limits rather than pinning one value.
  for (const maxMemory of [1_048_576, 1_572_864, 2_097_152, 3_145_728, 8_388_608]) {
    const proc = spawnSync([RUNNER, `--max-memory=${maxMemory}`, "--compat-asi"], {
      stdin: new TextEncoder().encode(src),
      stdout: "pipe",
      stderr: "pipe",
      timeout: 60_000,
    });
    const out = proc.stdout.toString() + proc.stderr.toString();
    // The engine has two memory limiters and they surface differently, which is
    // why the clauses below excuse one text and reject every other fatal. A
    // charged allocation (string payload, buffer) raises a script-catchable
    // RangeError. The growth gate (RequireNativeBytes, Goccia.MemoryLimit.pas)
    // raises TGocciaMemoryLimitError, which is deliberately opaque to the guest:
    // every boundary re-raises it, it escapes to the host, and the loader reports
    // it as "Fatal error: ... would exceed the memory budget" with exit 1. That
    // text is a refusal by design, not a crash — do not tighten these clauses
    // into failures. Any other fatal — bus error, access violation, nil object
    // check — is the heap corruption this test guards against.
    if (out.includes("Fatal error") && !out.includes("would exceed the memory budget"))
      throw new Error(`Own-key enumeration at --max-memory=${maxMemory} crashed: ${out}`);
    if (proc.exitCode !== 0 && !out.includes("RangeError") && !out.includes("would exceed the memory budget"))
      throw new Error(`Own-key enumeration at --max-memory=${maxMemory} failed without a clean refusal (exitCode=${proc.exitCode}): ${out}`);
    // A run that completes under pressure must also have enumerated
    // correctly — a wrong count here is silent heap corruption.
    if (proc.exitCode === 0 && !out.includes("total 150000"))
      throw new Error(`Own-key enumeration at --max-memory=${maxMemory} completed with wrong total: ${out}`);
  }

  // With headroom the enumeration must complete and return every key.
  const { exitCode, json, stderr } = runLoaderJson(src, ["--max-memory=134217728", "--compat-asi"], { timeout: 60_000 });
  if (exitCode !== 0) throw new Error(`Own-key enumeration exit code should be 0, got ${exitCode}: ${JSON.stringify(json)}${stderr}`);
  if (json.files?.[0]?.result !== 150000) throw new Error(`Own-key enumeration should return 150000, got ${json.files?.[0]?.result}`);
}

// Parking is measured, never assumed. A fixed ballast cap fails silently in
// both directions: at a tight ceiling the loop stops while the budget still has
// room to spare, and at a wide one the cap runs out long before the ceiling is
// in reach — either way the probe runs unparked and passes without ever entering
// the window it exists to test. This grows ballast in bounded passes, collecting
// between them so each measurement counts live bytes only, and reports the
// outcome for the assertions to insist on.
//
// Shared by every parked-heap block below (parser probes, parse ceiling, parse
// gate, stringify gate) so the calibration is defined once: they differ only in
// the slack they park at, which is measured per block and passed in here.
const parkingPreamble = (slackTarget: number): string[] => [
  `const SLACK = ${slackTarget};`,
  // Sized from the ceiling so it cannot run out, and materialised before the
  // first measurement so it counts as baseline live set instead of quietly
  // defeating the parking it is driving.
  "const iters = Array.from({ length: Math.ceil(Goccia.gc.maxBytes / 4096) + 64 }, (_, j) => j);",
  "const ballast = [];",
  "let slack = Goccia.gc.maxBytes;",
  "Goccia.gc();",
  // Each pass adds only live ballast and then collects, so the post-collection
  // slack falls monotonically and a handful of passes converges. Measuring
  // before the collection is what let the old loop stop early: it was reading
  // garbage the next collection would hand straight back.
  //
  // The push threshold sits one ballast chunk below the target because each
  // collection hands back a little transient garbage: pushing to exactly SLACK
  // lets the post-collection measurement bounce back just above it and stall
  // there for every remaining pass (CI stalled 116 bytes short of a 600000
  // target this way — the baseline live set differs per platform, so the
  // convergence point does too). The pass cap is a generous termination bound,
  // not a calibration: parking breaks out early on the first pass that lands.
  "for (const pass of Array.from({ length: 32 }, (_, p) => p)) {",
  "  for (const i of iters) {",
  "    if (Goccia.gc.maxBytes - Goccia.gc.bytesAllocated <= SLACK - 8192) break;",
  '    ballast.push("x".repeat(4096));',
  "  }",
  "  Goccia.gc();",
  "  slack = Goccia.gc.maxBytes - Goccia.gc.bytesAllocated;",
  "  if (slack <= SLACK) break;",
  "}",
  // Every caller asserts on "parked true"; the trailing numbers are diagnostics
  // for when a calibration drifts and the assertion starts failing.
  'console.log("parked", slack <= SLACK, "slack", slack, "ballast", ballast.length);',
];

console.log("--max-memory (builtin result builders survive mid-build collections)...");
{
  // Same defect class as own-key enumeration: any builtin that fills a result
  // container across string allocations (each charged against the ceiling and
  // therefore a GC safe point) must keep that container rooted. This exercises
  // the CSV/TSV parsers and revivers, URLSearchParams, RegExp match arrays,
  // and the Intl resolved-options/parts builders under a sweep of limits.
  const src = [
    'import * as CSVNS from "goccia:csv"; const CSV = CSVNS.CSV ?? CSVNS;',
    'import * as TSVNS from "goccia:tsv"; const TSV = TSVNS.TSV ?? TSVNS;',
    'const rows = Array.from({ length: 3000 }, (_, i) => "a" + i + ",b" + i + ",c" + i).join("\\n");',
    'const parsedCsv = CSV.parse("h1,h2,h3\\n" + rows);',
    'const trows = Array.from({ length: 3000 }, (_, i) => "a" + i + "\\tb" + i).join("\\n");',
    'const params = new URLSearchParams(Array.from({ length: 2000 }, (_, i) => "k=v" + i).join("&"));',
    'const m = "x123y456z".match(/(?<a>\\d+)y(?<b>\\d+)/d);',
    "const total = parsedCsv.length +",
    '  CSV.parse("h1,h2,h3\\n" + rows, {}, (k, v) => v).length +',
    '  CSV.parseChunk("h1,h2,h3\\n" + rows, {}, 0, -1).values.length +',
    '  TSV.parse("h1\\th2\\n" + trows).length +',
    '  params.getAll("k").length + [...params.entries()].length +',
    "  m.indices.groups.b[0] +",
    '  Intl.getCanonicalLocales(["en-US", "de-DE"]).length +',
    '  new Intl.PluralRules("en").resolvedOptions().pluralCategories.length +',
    '  new Intl.ListFormat("en").formatToParts(["a", "b", "c"]).length;',
    "console.log('total', total);",
    "",
  ].join("\n");
  const tmp = mkdtemp("goccia-memroot-");
  const srcPath = join(tmp, "sweep.mjs");
  writeFileSync(srcPath, src);
  try {
    for (const maxMemory of [1_048_576, 1_572_864, 2_097_152, 3_145_728, 8_388_608, 67_108_864]) {
      const proc = spawnSync([RUNNER, `--max-memory=${maxMemory}`, srcPath], {
        stdout: "pipe",
        stderr: "pipe",
        timeout: 120_000,
      });
      const out = proc.stdout.toString() + proc.stderr.toString();
      // Budget-text fatal = the uncatchable growth gate refusing; see the
      // two-limiter note on the own-key enumeration sweep above.
      if (out.includes("Fatal error") && !out.includes("would exceed the memory budget"))
        throw new Error(`Builder sweep at --max-memory=${maxMemory} crashed: ${out}`);
      if (proc.exitCode !== 0 && !out.includes("RangeError") && !out.includes("would exceed the memory budget"))
        throw new Error(`Builder sweep at --max-memory=${maxMemory} failed without a clean refusal (exitCode=${proc.exitCode}): ${out}`);
      if (proc.exitCode === 0 && !out.includes("total 16014"))
        throw new Error(`Builder sweep at --max-memory=${maxMemory} completed with wrong total: ${out}`);
    }

    // With headroom the builders must complete and produce the exact total —
    // an all-RangeError sweep would otherwise verify nothing.
    {
      const proc = spawnSync([RUNNER, "--max-memory=134217728", srcPath], {
        stdout: "pipe",
        stderr: "pipe",
        timeout: 120_000,
      });
      const out = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode !== 0)
        throw new Error(`Builder sweep headroom run should exit 0, got ${proc.exitCode}: ${out}`);
      if (!out.includes("total 16014"))
        throw new Error(`Builder sweep headroom run should report total 16014: ${out}`);
    }

    // Second wave of the same defect class, in builders the first sweep does not
    // reach: the JSONL chunk-result object and its error object, the JSON5
    // reviver context/holder plus the replacer's partially built copies, and the
    // Promise.allSettled entries — each is filled across a string allocation or
    // a property write, and each of those is charged against the ceiling and so
    // is a collecting safe point.
    const wave2Src = [
      'import * as JSONLNS from "goccia:jsonl"; const JSONL = JSONLNS.JSONL ?? JSONLNS;',
      'import * as JSON5NS from "goccia:json5"; const JSON5 = JSON5NS.JSON5 ?? JSON5NS;',
      'const lines = Array.from({ length: 800 }, (_, i) => \'{"k":"v\' + i + \'","n":\' + i + \'}\').join("\\n");',
      'const chunk = JSONL.parseChunk(lines + "\\n");',
      // An unterminated record makes parseChunk build the SyntaxError object too.
      "const badChunk = JSONL.parseChunk('{\"k\":1}\\n{\"k\":\\n');",
      'const json5Text = "{" + Array.from({ length: 500 }, (_, i) => "k" + i + ": \'v" + i + "\'").join(", ") + "}";',
      "const revived = JSON5.parse(json5Text, (k, v) => v);",
      'const nested = JSON5.parse("[" + Array.from({ length: 400 }, (_, i) => "{a: " + i + "}").join(", ") + "]", (k, v) => v);',
      "const replaced = JSON5.stringify(nested, (k, v) => v);",
      "const sync = chunk.values.length + badChunk.values.length +",
      "  (badChunk.error === null ? 0 : 1) + Object.keys(revived).length +",
      "  nested.length + replaced.length;",
      // The inputs that reject carry a handler from the moment they exist.
      // Without one, the sweep's verdict depended on where the ceiling
      // landed, not on whether it surfaced as a RangeError. A refused
      // allocation inside allSettled's iteration is a catchable RangeError
      // (a refusal at the next safe point, docs/errors.md), so PerformPromiseAllSettled
      // ends abruptly and allSettled rejects with it (ES2026 §27.2.4.2 step
      // 8.b, IfAbruptRejectPromise). The inputs past that point never get
      // allSettled's handlers, and the runner fails a run with its oldest
      // unhandled rejection, which was one of those guest Errors ("Error:
      // e401" at 1.5 MiB), older than the RangeError. allSettled still
      // subscribes to every input it reaches, so its rejected entries are
      // still built.
      "const ignore = () => {};",
      "Promise.allSettled(Array.from({ length: 500 }, (_, i) => {",
      '  if (i % 2 === 0) return Promise.resolve("v" + i);',
      '  const rejected = Promise.reject(new Error("e" + i));',
      "  rejected.catch(ignore);",
      "  return rejected;",
      "})).then((rs) => {",
      "  console.log('total', sync + rs.length +",
      '    rs.filter((r) => r.status === "fulfilled").length +',
      '    rs.filter((r) => r.status === "rejected").length);',
      "});",
      "",
    ].join("\n");
    const wave2Path = join(tmp, "sweep-wave2.mjs");
    writeFileSync(wave2Path, wave2Src);
    let rangeErrorRefusals = 0;
    for (const maxMemory of [1_048_576, 1_572_864, 2_097_152, 3_145_728, 8_388_608, 67_108_864]) {
      const proc = spawnSync([RUNNER, `--max-memory=${maxMemory}`, wave2Path], {
        stdout: "pipe",
        stderr: "pipe",
        timeout: 120_000,
      });
      const out = proc.stdout.toString() + proc.stderr.toString();
      // Budget-text fatal = the uncatchable growth gate refusing, as above.
      if (out.includes("Fatal error") && !out.includes("would exceed the memory budget"))
        throw new Error(`Wave-2 builder sweep at --max-memory=${maxMemory} crashed: ${out}`);
      if (proc.exitCode !== 0 && !out.includes("RangeError") && !out.includes("would exceed the memory budget"))
        throw new Error(`Wave-2 builder sweep at --max-memory=${maxMemory} failed without a clean refusal (exitCode=${proc.exitCode}): ${out}`);
      if (proc.exitCode === 0 && !out.includes("total 5793"))
        throw new Error(`Wave-2 builder sweep at --max-memory=${maxMemory} completed with wrong total: ${out}`);
      if (proc.exitCode !== 0 && out.includes("RangeError")) rangeErrorRefusals++;
    }
    // The counterpart of the headroom run below: a sweep in which nothing is
    // refused says nothing about how a refusal surfaces.
    if (rangeErrorRefusals === 0)
      throw new Error(`Wave-2 builder sweep never refused with a RangeError, so it proved nothing about the ceiling`);

    // As above, one guaranteed-success run so an all-refusals sweep cannot
    // pass vacuously.
    const proc = spawnSync([RUNNER, "--max-memory=134217728", wave2Path], {
      stdout: "pipe",
      stderr: "pipe",
      timeout: 120_000,
    });
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode !== 0)
      throw new Error(`Wave-2 builder sweep headroom run should exit 0, got ${proc.exitCode}: ${out}`);
    if (!out.includes("total 5793"))
      throw new Error(`Wave-2 builder sweep headroom run should report total 5793: ${out}`);

    // A ceiling sweep only lands in the collecting window by luck: the pressure
    // collection runs inside the allocation that would cross the ceiling, so the
    // heap has to already sit right below it. This shape parks it there on
    // purpose — ballast is grown until the remaining budget is a fixed slack,
    // after which nearly every builder allocation collects — and then keeps the
    // reviver/replacer results alive so a swept container's slot is reused (that
    // reuse is what turns the dangling pointer into an observable fault). With
    // the JSON5 holder/context/copy roots removed this faults within seconds
    // ("Object reference is Nil", "Invalid type cast"); with them it either
    // completes or refuses cleanly.
    const parkedSrc = [
      'import * as JSON5NS from "goccia:json5"; const JSON5 = JSON5NS.JSON5 ?? JSON5NS;',
      "const ballast = [];",
      "for (const i of Array.from({ length: 20000 }, (_, j) => j)) {",
      "  if (Goccia.gc.maxBytes - Goccia.gc.bytesAllocated <= 262144) break;",
      '  ballast.push("x".repeat(2048));',
      "}",
      "const kept = [];",
      "let n = 0;",
      "for (const i of Array.from({ length: 600 }, (_, j) => j)) {",
      "  const revived = JSON5.parse(\"{a: 1, b: 'two'}\", (k, v) => v);",
      "  const text = JSON5.stringify({ a: 1, b: [2, 3] }, (k, v) => v);",
      "  kept.push(revived, text);",
      "  n += Object.keys(revived).length + text.length;",
      "}",
      "console.log('parked', n, ballast.length > 0, kept.length);",
      "",
    ].join("\n");
    const parkedPath = join(tmp, "sweep-parked.mjs");
    writeFileSync(parkedPath, parkedSrc);
    for (const maxMemory of [2_097_152, 3_145_728, 4_194_304]) {
      const proc = spawnSync([RUNNER, `--max-memory=${maxMemory}`, parkedPath], {
        stdout: "pipe",
        stderr: "pipe",
        timeout: 180_000,
      });
      const out = proc.stdout.toString() + proc.stderr.toString();
      // A parked heap makes the growth gate far more likely to be the limiter
      // that fires, and its refusal is uncatchable by design: the budget text is
      // a legitimate outcome here, anything else fatal is not. See the
      // two-limiter note on the own-key enumeration sweep above.
      if (out.includes("Fatal error") && !out.includes("would exceed the memory budget"))
        throw new Error(`Parked-heap builder run at --max-memory=${maxMemory} crashed: ${out}`);
      if (proc.exitCode !== 0 && !out.includes("RangeError") && !out.includes("would exceed the memory budget"))
        throw new Error(`Parked-heap builder run at --max-memory=${maxMemory} failed without a clean refusal (exitCode=${proc.exitCode}): ${out}`);
      if (proc.exitCode === 0 && !out.includes("parked 9000 true 1200"))
        throw new Error(`Parked-heap builder run at --max-memory=${maxMemory} completed with wrong result: ${out}`);
    }

    // The same defect class in the recursive parsers, which build their trees in
    // plain Pascal fields and locals (JSON's visitor stack, YAML's key/value
    // locals and anchor map, JSONL's record accumulator, TOML's node tree) that
    // the collector cannot see. The shape below parks the heap right under the
    // ceiling with no other garbage available, so the parse crosses the ceiling
    // partway through and the only thing the pressure collection can free is the
    // in-progress tree itself — after which the parse keeps writing into swept
    // containers and the remaining values reuse their memory.
    //
    // The parse is wrapped in try/catch because a refused allocation surfaces as a
    // catchable JS RangeError. A crash used to be indistinguishable from a clean
    // refusal — both arrived as a caught SyntaxError, because the builtins
    // converted every exception out of the parser into one — so the assertions
    // read the whole line rather than just its shape.
    const USE_AFTER_FREE_SIGNATURES = [
      "Access violation",
      "Invalid type cast",
      "Object reference is Nil",
      "SIGSEGV",
      "Segmentation fault",
      "EAccessViolation",
      // FPC runtime errors for a nil-object call and an invalid typecast, as
      // reported when no handler formats them.
      "Runtime error 210",
      "Runtime error 216",
      "Runtime error 219",
      "Runtime error 204",
    ];

    // A refusal whose message is empty: the shape a blanket `on E: Exception`
    // handler produces when it relabels an engine failure, since the Pascal
    // Message of a thrown JS value is empty by construction. `SyntaxError: ` with
    // nothing after it is a resource ceiling the guest can mistake for bad input,
    // so it is a failure, not a refusal.
    const EMPTY_REFUSAL = /^refused \S+ ::\s*$/m;

    // `expect` is the exact line the parse must produce when it completes.
    // "ok " on its own proves nothing: a container that was swept and had its
    // memory reused almost always yields silently wrong data rather than a crash,
    // so every length and count is read back and compared.
    const parserProbes: Array<{
      name: string;
      setup: string[];
      parse: string;
      check: string;
      expect: string;
    }> = [
      {
        name: "json-flat",
        setup: [
          'const doc = "[" + Array.from({ length: 1200 }, (_, i) => \'"\' + S + i + \'"\').join(",") + "]";',
        ],
        parse: "JSON.parse(doc)",
        check: "'ok', b.length, b[0].length, b[600].length, b[1199].length",
        expect: "ok 1200 201 203 204",
      },
      {
        name: "json-nested",
        setup: [
          'const doc = "[" + Array.from({ length: 400 }, (_, i) => \'{"a":"\' + S + i + \'","b":["\' + S + \'","\' + S + \'"]}\').join(",") + "]";',
        ],
        parse: "JSON.parse(doc)",
        check: "'ok', b.length, b[0].a.length, b[399].b[1].length",
        expect: "ok 400 201 200",
      },
      {
        name: "json5",
        setup: [
          'import * as JSON5NS from "goccia:json5"; const JSON5 = JSON5NS.JSON5 ?? JSON5NS;',
          'const doc = "[" + Array.from({ length: 1200 }, (_, i) => "\'" + S + i + "\'").join(",") + "]";',
        ],
        parse: "JSON5.parse(doc)",
        check: "'ok', b.length, b[0].length, b[600].length, b[1199].length",
        expect: "ok 1200 201 203 204",
      },
      {
        // The JSONL accumulator: one array collecting every parsed record while
        // each line's parse builds strings that can collect. Only the caller's
        // hand-off window was rooted, not the loop that fills it.
        name: "jsonl-chunk",
        setup: [
          'import * as JSONLNS from "goccia:jsonl"; const JSONL = JSONLNS.JSONL ?? JSONLNS;',
          'const doc = Array.from({ length: 400 }, (_, i) => \'{"a":"\' + S + \'","b":"\' + S + i + \'"}\').join("\\n") + "\\n";',
        ],
        parse: "JSONL.parseChunk(doc)",
        check: "'ok', b.values.length, b.values[0].a.length, b.values[399].b.length, b.done, b.error === null",
        expect: "ok 400 200 203 true true",
      },
      {
        // The same accumulator reached through the whole-input entry point, which
        // returns the array directly instead of a chunk record.
        name: "jsonl-parse",
        setup: [
          'import * as JSONLNS from "goccia:jsonl"; const JSONL = JSONLNS.JSONL ?? JSONLNS;',
          'const doc = Array.from({ length: 400 }, (_, i) => \'{"a":"\' + S + \'","b":"\' + S + i + \'"}\').join("\\n") + "\\n";',
        ],
        parse: "JSONL.parse(doc)",
        check: "'ok', b.length, b[0].a.length, b[399].b.length",
        expect: "ok 400 200 203",
      },
      {
        name: "yaml-block-and-flow",
        setup: [
          'import * as YAMLNS from "goccia:yaml"; const YAML = YAMLNS.YAML ?? YAMLNS;',
          'const doc = Array.from({ length: 300 }, (_, i) => "k" + i + ":\\n  a: \'" + S + i + "\'\\n  b: [\'" + S + "\', \'" + S + "\']\\n  c:\\n    - \'" + S + "\'\\n    - \'" + S + "\'").join("\\n") + "\\n";',
        ],
        parse: "YAML.parse(doc)",
        check: "'ok', Object.keys(b).length, b.k0.a.length, b.k299.b[1].length, b.k299.c[1].length",
        expect: "ok 300 201 200 200",
      },
      {
        // Explicit `? key` / `: value` entries: the key survives a full nested
        // node parse before it is canonicalised, and the value survives the
        // canonicalisation. Long keys make both windows wide.
        name: "yaml-explicit-keys",
        setup: [
          'import * as YAMLNS from "goccia:yaml"; const YAML = YAMLNS.YAML ?? YAMLNS;',
          'const K = "k".repeat(200);',
          'const doc = Array.from({ length: 200 }, (_, i) => "? " + K + i + "\\n:\\n  - \'" + S + "\'\\n  - \'" + S + "\'").join("\\n") + "\\n";',
        ],
        parse: "YAML.parse(doc)",
        check: "'ok', Object.keys(b).length, b[K + 0].length, b[K + 199][1].length",
        expect: "ok 200 2 200",
      },
      {
        // Anchors and aliases specifically: a value referenced only by the anchor
        // map is invisible to the collector without a root over that map.
        name: "yaml-anchors",
        setup: [
          'import * as YAMLNS from "goccia:yaml"; const YAML = YAMLNS.YAML ?? YAMLNS;',
          'const doc = Array.from({ length: 250 }, (_, i) => "a" + i + ": &anc" + i + "\\n  x: \'" + S + i + "\'\\n  y: [\'" + S + "\', \'" + S + "\']\\nb" + i + ": *anc" + i + "\\nc" + i + ":\\n  <<: *anc" + i + "\\n  z: \'" + S + i + "\'").join("\\n") + "\\n";',
        ],
        parse: "YAML.parse(doc)",
        check: "'ok', Object.keys(b).length, b.a0.x.length, b.b249.y[1].length, b.c249.z.length, b.c249.x.length",
        expect: "ok 750 201 200 203 203",
      },
      {
        name: "toml",
        setup: [
          'import * as TOMLNS from "goccia:toml"; const TOML = TOMLNS.TOML ?? TOMLNS;',
          'const doc = Array.from({ length: 300 }, (_, i) => "k" + i + \' = "\' + S + i + \'"\\narr\' + i + \' = ["\' + S + \'", "\' + S + \'"]\\ninl\' + i + \' = { x = "\' + S + \'", y = "\' + S + \'" }\').join("\\n") + "\\n";',
        ],
        parse: "TOML.parse(doc)",
        check: "'ok', Object.keys(b).length, b.k0.length, b.arr299[1].length, b.inl299.y.length",
        expect: "ok 900 201 200 200",
      },
    ];

    // Shared verdict for every parked-parse run. `requireParked` is off only for
    // the headroom run, which deliberately carries no ballast. `requireExpect`
    // is on for the calibrated window run, where a refusal is not an acceptable
    // outcome — see there.
    const assertProbeRun = (
      label: string,
      out: string,
      exitCode: number | null,
      expect: string,
      requireParked: boolean,
      requireExpect: boolean,
    ): void => {
      const signature = USE_AFTER_FREE_SIGNATURES.find((text) => out.includes(text));
      if (signature) throw new Error(`${label} hit a use-after-free (${signature}): ${out}`);
      if (out.includes("Fatal error") && !out.includes("would exceed the memory budget"))
        throw new Error(`${label} crashed: ${out}`);
      if (requireParked && !out.includes("parked true"))
        throw new Error(
          `${label} never got the heap under the ceiling, so it exercised no collecting window: ${out}`,
        );
      if (EMPTY_REFUSAL.test(out))
        throw new Error(
          `${label} refused with an empty message — an engine failure relabelled as a syntax error: ${out}`,
        );
      if (out.includes("refused ") && !out.includes("refused RangeError"))
        throw new Error(
          `${label} refused with something other than the RangeError a memory ceiling raises: ${out}`,
        );
      if (requireExpect) {
        // No `|| refused` escape: this run is calibrated to finish, and a
        // refusal means the calibration drifted rather than that the ceiling
        // did its job. Accepting one here would silently retire the only check
        // that reads the parsed values back under collection pressure.
        if (exitCode !== 0 || !out.includes(expect))
          throw new Error(
            `${label} did not complete with "${expect}" while parked (exitCode=${exitCode}): ${out}`,
          );
        return;
      }
      if (exitCode !== 0 && !out.includes("RangeError") && !out.includes("would exceed the memory budget"))
        throw new Error(`${label} failed without a clean refusal (exitCode=${exitCode}): ${out}`);
      if (exitCode === 0 && !out.includes(expect) && !out.includes("refused RangeError"))
        throw new Error(`${label} produced neither "${expect}" nor a clean refusal: ${out}`);
    };

    for (const probe of parserProbes) {
      const buildSrc = (preamble: string[]): string =>
        [
          ...probe.setup.filter((line) => line.startsWith("import ")),
          'const S = "s".repeat(200);',
          ...probe.setup.filter((line) => !line.startsWith("import ")),
          ...preamble,
          "try {",
          `  const b = ${probe.parse};`,
          `  console.log(${probe.check});`,
          "} catch (e) {",
          "  console.log('refused', e.name, '::', e.message);",
          "}",
          "",
        ].join("\n");

      // A sweep of ceilings across the parse. The limit refuses at the
      // next back edge or call after a full collection leaves the heap over it
      // (ADR 0185), so each run either completes, and every value has to read
      // back exactly, or ends in that RangeError; never a crash, a use after
      // free or an empty message. The old collector's parked-heap windows
      // measured its pressure reserve, which the engine does not have; its rooting
      // under collection is checked by GC stress (gc-stress.yml: every test
      // file with a 16 KB nursery and the heap verified after each collection).
      for (const maxMemory of [4_194_304, 6_291_456, 8_388_608, 12_582_912]) {
        const sweepPath = join(tmp, `parser-sweep-${probe.name}-${maxMemory}.mjs`);
        writeFileSync(sweepPath, buildSrc([]));
        const proc = spawnSync([RUNNER, `--max-memory=${maxMemory}`, sweepPath], {
          stdout: "pipe",
          stderr: "pipe",
          timeout: 180_000,
        });
        assertProbeRun(
          `Ceiling-sweep ${probe.name} parse at --max-memory=${maxMemory}`,
          proc.stdout.toString() + proc.stderr.toString(),
          proc.exitCode,
          probe.expect,
          false,
          false,
        );
      }

      // One run with room to spare and no ballast at all, so a probe that only
      // ever refuses cannot pass vacuously: the parse has to complete and every
      // value has to read back exactly.
      {
        const headroomPath = join(tmp, `parser-headroom-${probe.name}.mjs`);
        writeFileSync(headroomPath, buildSrc([]));
        const proc = spawnSync([RUNNER, "--max-memory=134217728", headroomPath], {
          stdout: "pipe",
          stderr: "pipe",
          timeout: 180_000,
        });
        const out = proc.stdout.toString() + proc.stderr.toString();
        if (proc.exitCode !== 0)
          throw new Error(`Headroom ${probe.name} run should exit 0, got ${proc.exitCode}: ${out}`);
        if (!out.includes(probe.expect))
          throw new Error(`Headroom ${probe.name} run should report "${probe.expect}": ${out}`);
      }
    }
  } finally {
    clean(tmp);
  }
}

// A refused allocation is a catchable RangeError at the next back edge
// or call (ADR 0185), so a script can drop what it holds and go on. A ceiling
// the guest can catch must still not be one it can ignore in a loop: a script
// that catches every refusal and keeps what it allocated ends, after eight
// refusals in a row that free nothing, with the uncatchable MemoryLimitError.
// Each shape below catches the refusal in a different place: the guest's own
// try/catch, an async function, a promise executor, Promise.all's and
// Promise.race's iteration, an async generator's finally run by
// `for await ... break`, and an async generator's own await.
//
// A shape has to catch the refusal at every await it reaches, or the run can
// end without the error: in an async generator `yield` awaits its operand
// (ES2026 §27.5.3.7 Yield), and a refusal met where a job resumes the
// generator from that await is thrown at the `yield`. Uncaught there it ends
// the generator, every later next() answers done, and the script, whose
// `keep` no longer grows, exits 0 (#2956). So the await shape catches around
// its `yield` as well as around its own await.
{
  const hold = 'for (const j of Array(1000).keys()) keep.push({ j, s: "x" + j });';
  const loop = "for (const _ of Array(100000).keys())";
  const shapes: Array<[string, string]> = [
    ["sync try/catch", `const keep = []; ${loop} { try { ${hold} } catch (e) {} }\n`],
    [
      "async function body",
      `const keep = []; const grow = async () => { ${hold} }; const main = async () => { ${loop} { try { await grow(); } catch (e) {} } }; main();\n`,
    ],
    [
      "promise executor",
      `const keep = []; const main = async () => { ${loop} { try { await new Promise((r) => { ${hold} r(); }); } catch (e) {} } }; main();\n`,
    ],
    [
      "Promise.all iterator allocation",
      `const keep = []; const it = { [Symbol.iterator]: () => ({ next: () => { ${hold} return { done: true }; } }) }; const main = async () => { ${loop} { try { await Promise.all(it); } catch (e) {} } }; main();\n`,
    ],
    [
      "Promise.race iterator allocation",
      `const keep = []; let n = 0; const it = { [Symbol.iterator]: () => { n = 0; return { next: () => { ${hold} return n++ ? { done: true } : { done: false, value: 1 }; } }; } }; const main = async () => { ${loop} { try { await Promise.race(it); } catch (e) {} } }; main();\n`,
    ],
    [
      "async generator return/finally",
      `const keep = []; const obj = { async *g() { try { yield 1; } finally { ${hold} } } }; const main = async () => { ${loop} { try { for await (const v of obj.g()) { break; } } catch (e) {} } }; main();\n`,
    ],
    [
      "async generator await",
      `const keep = []; const grow = async () => { ${hold} }; const obj = { async *g() { ${loop} { let r; try { r = await grow(); } catch (e) { r = 0; } if (r === "WRONG") throw new Error("an await resumed with the next request's value"); try { yield r; } catch (e) { if (!(e instanceof RangeError)) throw e; } } } }; const main = async () => { const it = obj.g(); ${loop} { try { await it.next("WRONG"); } catch (e) { if (!(e instanceof RangeError)) throw e; } } }; main();\n`,
    ],
  ];

  // Where a refusal lands, and which kind it is, depends on the heap's accounting to the byte, so one limit proves
  // little. A refusal met where a job resumes an async function or an async generator at an await, before its frame
  // is back, escaped its try/catch as an uncaught RangeError at some limits only (#2330); at others every refusal the
  // sync loop and the finally shape meet is a reservation's, which counts toward the eight too (#2355, ADR 0210). So
  // every shape runs at several limits; each run takes about a second.
  const limits = [10_000_000, 14_000_000, 16_777_216, 16_900_000, 23_000_000, 29_000_000, 32_000_000];
  for (const [shape, src] of shapes) {
    for (const limit of limits) {
      console.log(`--max-memory=${limit} (a refusal caught in a loop still ends the run: ${shape})...`);
      const { exitCode, json } = runLoaderJson(src, [`--max-memory=${limit}`], { timeout: 120_000 });
      if (exitCode !== 1)
        throw new Error(`Memory limit refusal (${shape}, ${limit}) should exit 1, got ${exitCode}: ${JSON.stringify(json)}`);
      if (json.error?.type !== "MemoryLimitError")
        throw new Error(`Memory limit refusal (${shape}, ${limit}) should report MemoryLimitError, got ${json.error?.type}`);
    }
  }

  // A reservation that does not fit after a collection that ended within the limit is a refusal like any other: the
  // script keeps the heap near the limit and keeps asking for 1 MiB, which an empty heap would hold, so the row of
  // refusals ends the run, naming the request. Goccia.gc() in the catch frees nothing, so it does not undo the row.
  const fill = "const keep = []; for (const _ of Array(100000).keys()) { try { keep.push(new Uint8Array(65536)); } catch (e) { break; } }";
  for (const [limit, recover] of [[16_777_216, ""], [33_554_432, ""], [16_777_216, "Goccia.gc();"]] as const) {
    console.log(`--max-memory=${limit} (a refused reservation that frees nothing counts toward the end${recover ? ", with " + recover : ""})...`);
    const src = `${fill} for (const _ of Array(100).keys()) { try { new Uint8Array(1048576); } catch (e) { ${recover} } } console.log("ran on");\n`;
    const { exitCode, json } = runLoaderJson(src, [`--max-memory=${limit}`], { timeout: 120_000 });
    if (exitCode !== 1 || json.error?.type !== "MemoryLimitError")
      throw new Error(`Refused reservations (${limit}) should end the run with MemoryLimitError, got ${exitCode}: ${JSON.stringify(json)}`);
    const want = `An allocation of 1048576 bytes does not fit under the memory limit of ${limit} bytes`;
    if (json.error?.message !== want)
      throw new Error(`Refused reservations (${limit}) should report "${want}", got "${json.error?.message}"`);
  }

  // The row's length, exactly. After the fill, one block dropped and a collection that frees it start a row of
  // their own (the fill's refusal may have left the heap over the limit); then seven refused 1 MiB requests leave the
  // run going, also once the script has dropped everything and filled the heap again, and the eighth ends it.
  for (const [count, ends] of [[7, false], [8, true]] as const) {
    console.log(`--max-memory (the row of refusals: ${count} ${ends ? "end" : "leave"} the run)...`);
    // keep is read after the requests, so the block's own keep holds its blocks while they are refused (ADR 0394)
    const row = `keep.pop(); Goccia.gc(); for (const _ of Array(${count}).keys()) { try { new Uint8Array(1048576); } catch (e) {} } keep.length;`;
    const src = ends
      ? `${fill} ${row} console.log("ran on");\n`
      : `${fill} ${row} keep.length = 0; Goccia.gc(); { ${fill} ${row} } console.log("ran on");\n`;
    const { exitCode, json } = runLoaderJson(src, ["--max-memory=16777216"], { timeout: 120_000 });
    const ranOn = JSON.stringify(json.output ?? []).includes("ran on");
    if (ends && (exitCode !== 1 || json.error?.type !== "MemoryLimitError" || ranOn))
      throw new Error(`Eight refused reservations in a row should end the run, got exit ${exitCode}: ${JSON.stringify(json)}`);
    if (!ends && (exitCode !== 0 || json.error || !ranOn))
      throw new Error(`Seven refused reservations in a row should leave the run going, got exit ${exitCode}: ${JSON.stringify(json)}`);
  }

  // The same row, whichever built-in refuses and whether or not the script collects in its catch (#3915, ADR 0423):
  // what a built-in holds of its own when it is refused, what it collects on its way there and the closure each round
  // makes are not the script's to let go of. Seven leave the run going and the eighth ends it. The fill leaves 1 MiB.
  {
    const setup = `const nums = Array.from({ length: 200000 }, (_, i) => i); const big = "abcdefgh".repeat(16384); const parts = Array(24).fill(big); const text = JSON.stringify(Array(100000).fill({ a: 1 })); const source = "return /" + "ab".repeat(100000) + "/;"; ${fill} keep.length -= 16; Goccia.gc();`;
    // (Two in turn: the one may leave a few bytes less than the other, which starts the row again once.)
    const refused: Array<[string, string, number?]> = [
      ["new Uint8Array", "new Uint8Array(3000000)"],
      ["join", "parts.join('-')"],
      ["JSON.stringify", "JSON.stringify(parts)"],
      ["repeat", "big.repeat(24)"],
      ["map", "nums.map((x) => ({ x }))"],
      ["concat", "nums.concat(nums, nums)"],
      ["Array.from", "Array.from(nums.values())"],
      ["JSON.parse", "JSON.parse(text)"],
      ["split", "text.split('')"],
      ["structuredClone", "structuredClone(nums)"],
      ["encodeURIComponent", "encodeURIComponent(text)"],
      ["replaceAll", "text.replaceAll(',', '; and then ')"],
      ["a callback's join", "[1].map(() => parts.join('-'))"],
      ["console.log", "console.log(parts.slice(0, 12))"],
      ["an iterator's toArray", "nums.values().toArray()"],
      ["a function's first call, which compiles its regular expression", `(() => /${"ab".repeat(100000)}/)()`],
      ["new Function of a regular expression", "new Function(source)"],
      ["an iterator helper's toArray", "nums.values().map((x) => x + 1).toArray()"],
      ["join and new Uint8Array in turn", "round % 2 ? parts.join('-') : new Uint8Array(3000000)", 9],
    ];
    for (const [name, call, last = 8] of refused) {
      for (const recover of ["", "Goccia.gc();"]) {
        console.log(`--max-memory (the row of refusals: ${name}${recover ? ", with " + recover : ""})...`);
        for (const [count, ends] of [[7, false], [last, true]] as const) {
          const src = `${setup} let caught = 0; for (const round of Array(${count}).keys()) { try { (() => ${call})(); } catch (e) { caught++; ${recover} } } console.log("ran on", caught, keep.length > 0);\n`;
          const { exitCode, json } = runLoaderJson(src, ["--max-memory=16777216", "--unsafe-function-constructor"], { timeout: 120_000 });
          const printed = JSON.stringify(json.output ?? json.stdout ?? json);
          if (ends && (exitCode !== 1 || json.error?.type !== "MemoryLimitError" || printed.includes("ran on")))
            throw new Error(`The eighth refusal of ${name} should end the run, got exit ${exitCode}: ${printed}`);
          if (!ends && (exitCode !== 0 || !printed.includes("ran on 7 true")))
            throw new Error(`Seven refusals of ${name} should leave the run going, got exit ${exitCode}: ${printed}`);
        }
      }
    }

    // Nor does the row start again with what a script makes around each refusal: the error it keeps until the next one,
    // however deep the stack that its text names, a shared buffer of one byte, or the promises of a round. A list that
    // grows drops its old elements each time, and has let go of nothing. (A refusal at a safe point, as `map` meets,
    // is where a few bytes count.)
    const map = "nums.map((x) => ({ x }))";
    const each = (body: string, after = "") => `for (const round of Array(40).keys()) { try { ${body} } catch (e) { caught++; ${after} RECOVER } }`;
    const deep = `class Deep { odd(n) { return n === 0 ? ${map} : this.even(n - 1); } even(n) { return n === 0 ? ${map} : this.odd(n - 1); } } const deep = new Deep();`;
    const keeps: Array<[string, string]> = [
      ["the last error", each(`${map};`, "last = e;")],
      ["the last error, as another's cause", each(`${map};`, "last = new Error('load failed', { cause: e });")],
      ["the last error, from 400 calls deep", `${deep} ${each("deep.odd(400);", "last = e;")}`],
      ["a shared buffer of one byte in each round", each(`const shared = new SharedArrayBuffer(1); ${map}; last = shared;`)],
      ["the last error of a join, as another's cause with a text of two lengths in turn", each("parts.join('-');", "last = new Error('x'.repeat(round % 2 ? 10 : 500), { cause: e });")],
      ["the last error of a join, from two depths in turn", `${deep.replaceAll(map, "parts.join('-')")} ${each("deep.odd(round % 2 ? 3 : 90);", "last = e;")}`],
      ["what a rejection's callback is told", "const work = nums.map.bind(nums, (x) => ({ x })); for (const round of Array(40).keys()) await Promise.resolve().then(work).then(() => {}, () => { caught++; RECOVER });"],
      ["what a job in a new promise is refused", each(`await new Promise((done, fail) => queueMicrotask(() => { try { ${map}; done(); } catch (e) { fail(e); } }));`)],
      ["the properties of objects that grow", "const objects = Array.from({ length: 3000 }, () => ({})); for (const a of Array(300).keys()) { try { for (const o of objects) { try { o['k' + a] = [a]; } catch (e) { caught++; RECOVER } } } catch (e) { caught++; } } last = objects;"],
      ["a list that grows", "const list = []; for (const a of Array(40).keys()) { try { for (const b of Array(2000).keys()) { try { for (const c of Array(2000).keys()) list.push({ c }); } catch (e) { caught++; RECOVER } } } catch (e) { caught++; } } last = list;"],
    ];
    for (const [name, body] of keeps) {
      for (const recover of ["", "Goccia.gc();"]) {
        console.log(`--max-memory (the row of refusals goes on: ${name}${recover ? ", with " + recover : ""})...`);
        const src = `${setup} let caught = 0; let last; ${body.replace("RECOVER", recover)} console.log("ran on", caught, keep.length > 0, typeof last);\n`;
        const { exitCode, json } = runLoaderJson(src, ["--max-memory=16777216", "--source-type=module"], { timeout: 120_000 });
        const printed = JSON.stringify(json.output ?? json.stdout ?? json);
        if (exitCode !== 1 || json.error?.type !== "MemoryLimitError" || printed.includes("ran on"))
          throw new Error(`A script that keeps everything but ${name} should end, got exit ${exitCode}: ${printed}`);
      }
    }

    // A script that lets go starts the count again: what it built itself when it is refused, an entry of a cache that
    // is full, or a little less each time than at the refusal before.
    const small = "const small = Array.from({ length: 40 }, () => new ArrayBuffer(256));";
    const ballast = "const keep = [1]; let ballast = null; const ask = () => { ballast = null; Goccia.gc(); ballast = new Array(900000).fill(1.5); return new ArrayBuffer(11534336); };";
    const goesOn: Array<[string, string, string?]> = [
      ["a list of buffers it built", "try { const list = []; for (const _ of Array(1000).keys()) list.push(new ArrayBuffer(65536)); } catch (e) { caught++; RECOVER }"],
      ["a list of objects it built", "try { const list = []; for (const j of Array(1000).keys()) for (const k of Array(1000).keys()) list.push({ j, k }); } catch (e) { caught++; RECOVER }"],
      ["a string it built", "try { let s = ''; for (const j of Array(1000).keys()) for (const k of Array(1000).keys()) s += 'abcdefgh' + k; } catch (e) { caught++; RECOVER }"],
      ["an async function's list", "try { await (async () => { const list = []; for (const _ of Array(1000).keys()) list.push(new ArrayBuffer(65536)); })(); } catch (e) { caught++; RECOVER }"],
      ["a cache's oldest entry", "for (const _ of Array(20).keys()) { try { keep.push(new Uint8Array(65536)); } catch (e) { caught++; keep.shift(); RECOVER } }"],
      ["one small buffer each time", "try { parts.join('-'); } catch (e) { caught++; small.pop(); RECOVER }"],
      ["a queue's last entry, with the last error kept", "try { parts.join('-'); } catch (e) { caught++; queue.pop(); shared[0] = e; RECOVER }"],
      ["a queue's last entry, with the first error kept as another's cause", "try { parts.join('-'); } catch (e) { caught++; queue.pop(); shared[0] ??= new Error('no room', { cause: e }); RECOVER }"],
      ["an entry of a generator's cache", "if (round === 0) made = { *run() { const cache = new Map(queue.map((_, i) => [i, { i }])); for (const _ of Array(1000).keys()) { try { parts.join('-'); } catch (e) { caught++; cache.delete(cache.keys().next().value); RECOVER } yield cache.size; } } }.run(); made.next();"],
      ["the errors it collected", "try { for (const n of Array(1000).keys()) errors.push(new Error(('job ' + n).padEnd(9000, '.'))); } catch (e) { caught++; errors.length = 0; RECOVER }"],
      // (The closure drops an array of 7 MB, and makes it again, before it asks for 11 MB.)
      ["a variable that a closure of async code shares", "try { ask(); } catch (e) { caught++; RECOVER } await 0;", ballast],
      ["a variable that a closure and suspended code share", "await (async () => { await 0; try { ask(); } catch (e) { caught++; RECOVER } })();", ballast],
      ["a few entries in a rejection's callback, for larger ones", "for (const _ of Array(20).keys()) await Promise.resolve().then(text2).then((s) => { keep.push(s); }, () => { caught++; for (const _ of Array(9).keys()) keep.shift(); RECOVER });"],
      ["a cache's oldest small shared buffer", "if (round === 0) keep.length -= 40; for (const _ of Array(10).keys()) { try { shared.push(new SharedArrayBuffer(200000)); } catch (e) { caught++; shared.shift(); RECOVER } }"],
      ["a cache's oldest shared buffers", "if (round === 0) keep.length -= 40; try { for (const _ of Array(100).keys()) shared.push(new SharedArrayBuffer(1500000)); } catch (e) { caught++; shared.shift(); shared.shift(); RECOVER }"],
      // (The callback takes a refusal of the push too: at some fill levels it is the list's own growth that is refused.)
      ["a cache's oldest entry in a rejection's callback", "for (const _ of Array(20).keys()) await Promise.resolve().then(entry).then((bytes) => { keep.push(bytes); }).catch(() => { caught++; keep.shift(); RECOVER });"],
    ];
    for (const [name, round, own = `${setup} const text2 = big.repeat.bind(big, 2);`] of goesOn) {
      for (const recover of ["", "Goccia.gc();"]) {
        console.log(`--max-memory (letting go starts the row again: ${name}${recover ? ", with " + recover : ""})...`);
        const src = `${small} const shared = []; const errors = []; const queue = Array.from({ length: 1000 }, (_, i) => ({ i })); let made; const entry = Uint8Array.of.bind(Uint8Array, ...Array(8000).fill(1)); ${own} let caught = 0; for (const round of Array(30).keys()) { ${round.replace("RECOVER", recover)} } console.log("ran on", caught >= 30, keep.length + small.length + shared.length > 0);\n`;
        const { exitCode, json } = runLoaderJson(src, ["--max-memory=16777216", "--source-type=module"], { timeout: 120_000 });
        const printed = JSON.stringify(json.output ?? json.stdout ?? json);
        if (exitCode !== 0 || !printed.includes("ran on true true"))
          throw new Error(`A script that lets go of ${name} at each refusal should run on, got exit ${exitCode}: ${printed}`);
      }
    }

    // The row does not depend on how the refusal reaches the script: through a promise, inside another built-in, or
    // out of a function that only a built-in called.
    const ways: Array<[string, string]> = [
      ["an async function's rejection", "const f = async () => parts.join('-'); for (const _ of Array(COUNT).keys()) { try { await f(); } catch (e) { caught++; RECOVER } }"],
      ["a built-in as a promise reaction", "const f = parts.join.bind(parts, '-'); for (const _ of Array(COUNT).keys()) { try { await Promise.resolve().then(f); } catch (e) { caught++; RECOVER } }"],
      ["a catch inside a callback", "Array(COUNT).fill(0).map(() => { try { parts.join('-'); } catch (e) { caught++; RECOVER } return 1; });"],
      ["a callback at the end of a map", "for (const _ of Array(COUNT).keys()) { try { nums.map((x) => x === 199999 ? parts.join('-') : 0); } catch (e) { caught++; RECOVER } }"],
    ];
    for (const [name, loop] of ways) {
      for (const recover of ["", "Goccia.gc();"]) {
        console.log(`--max-memory (the row of refusals: ${name}${recover ? ", with " + recover : ""})...`);
        for (const [count, ends] of [[7, false], [8, true]] as const) {
          const src = `${setup} let caught = 0; ${loop.replace("COUNT", String(count)).replace("RECOVER", recover)} console.log("ran on", caught, keep.length > 0);\n`;
          const { exitCode, json } = runLoaderJson(src, ["--max-memory=16777216", "--source-type=module"], { timeout: 120_000 });
          const printed = JSON.stringify(json.output ?? json.stdout ?? json);
          if (ends && (exitCode !== 1 || json.error?.type !== "MemoryLimitError" || printed.includes("ran on")))
            throw new Error(`Refusals that reach the script through ${name} should end the run, got exit ${exitCode}: ${printed}`);
          if (!ends && (exitCode !== 0 || !printed.includes("ran on 7 true")))
            throw new Error(`Seven refusals through ${name} should leave the run going, got exit ${exitCode}: ${printed}`);
        }
      }
    }

    // A full cache of small entries that evicts one at each refusal and tries again is met each time, however small
    // the entry: it runs on, whether what is refused is a built-in's reservation, a built-in at a safe point that holds
    // megabytes of its own (where how far the heap is over the limit says nothing of how little would do), or the entry
    // itself. The last is checked with the smallest entries only: between two collections a loop adds many, and with
    // larger ones the cache itself is then past the limit by more than one entry. The same with the JIT off and with
    // it compiling at the first call, as for a script that keeps. A refusal can come at a loop's own back edge, so the
    // loop is in a try as well. An eighth of the entries go at first, until a request is met; from then on it is one at
    // a refusal. The arrays that the first fill makes and drops have the heap collected often, so that it does not
    // pass the limit by far.
    const cache = (size: number, work: string, recover: string) => `const nums = Array.from({ length: 20000 }, (_, i) => i);
      const cache = new Map(); let id = 0, refused = 0, met = 0, evict = 0, settling = true;
      const work = () => { ${work} };
      const step = () => {
        for (const _ of Array(evict).keys()) cache.delete(cache.keys().next().value);
        if (evict > 0) { evict = 0; ${recover} }
        for (const _ of Array(1000).keys()) { if (refused > 0) work(); else nums.slice(); cache.set(id, new Uint8Array(${size})); id++; if (refused > 0) { met++; settling = false; } }
      };
      const refuse = () => { refused++; evict = 1; if (settling) { refused = 1; evict = cache.size >> 3; } };
      for (const a of Array(100).keys()) {
        try { for (const b of Array(1000).keys()) { if (refused > 40) break; try { step(); } catch (e) { refuse(); } } } catch (e) { refuse(); }
        if (refused > 40) break;
      }
      console.log("ran on", refused > 40, met > 40, cache.size > 100 && nums.length > 0);\n`;
    const kinds: Array<[string, string]> = [
      ["a reservation", "const w = nums.concat(nums, nums); if (w.length < 1) throw 1;"],
      ["a built-in at a safe point", "const w = nums.map((x) => ({ x })); if (w.length < 1) throw 1;"],
      ["the entry itself", ""],
    ];
    const jits: Array<[string, Record<string, string>]> = [
      ["as set", {}],
      ["off", { GOCCIA_JIT: "0" }],
      ["compiling at the first call", { GOCCIA_JIT_HOT: "1" }],
    ];
    for (const [mode, env] of jits) {
      for (const recover of ["", "Goccia.gc();"]) {
        for (const size of mode === "as set" ? [100, 1024, 3072] : [100]) {
          for (const [kind, work] of kinds) {
            if (work === "" && size > 100) continue;
            console.log(`--max-memory (a cache of ${size}-byte entries, refused ${kind}, JIT ${mode}${recover ? ", with " + recover : ""})...`);
            const { exitCode, json } = runLoaderJson(cache(size, work, recover), ["--max-memory=8388608"], { timeout: 120_000, env: { ...process.env, ...env } });
            const printed = JSON.stringify(json.output ?? json.stdout ?? json);
            if (exitCode !== 0 || !printed.includes("ran on true true true"))
              throw new Error(`A cache that evicts one entry at each refusal should run on, got exit ${exitCode}: ${printed}`);
          }
        }
        if (mode === "as set") continue;
        for (const [name, call] of [["join", "parts.join('-')"], ["map", "nums.map((x) => ({ x }))"], ["new Uint8Array", "new Uint8Array(3000000)"], ["console.log", "console.log(parts.slice(0, 12))"], ["an iterator's toArray", "nums.values().toArray()"]]) {
          console.log(`--max-memory (the row of refusals: ${name}, JIT ${mode}${recover ? ", with " + recover : ""})...`);
          const src = `${setup} let caught = 0; for (const round of Array(8).keys()) { try { (() => ${call})(); } catch (e) { caught++; ${recover} } } console.log("ran on", caught, keep.length > 0);\n`;
          const { exitCode, json } = runLoaderJson(src, ["--max-memory=16777216"], { timeout: 120_000, env: { ...process.env, ...env } });
          if (exitCode !== 1 || json.error?.type !== "MemoryLimitError")
            throw new Error(`The eighth refusal of ${name} should end the run with the JIT ${mode}, got exit ${exitCode}: ${JSON.stringify(json)}`);
        }
      }
    }
  }

  // A request larger than the whole limit, which no collection can make room for, stays a catchable RangeError and
  // never counts: a script that keeps asking for one, with the heap near the limit, runs to its end.
  {
    console.log("--max-memory (a request larger than the whole limit never ends the run)...");
    const src = `${fill} let refused = 0; for (const _ of Array(100).keys()) { try { new Uint8Array(33554432); } catch (e) { if (e instanceof RangeError) refused++; } } console.log("refused", refused);\n`;
    const { exitCode, json } = runLoaderJson(src, ["--max-memory=16777216"], { timeout: 120_000 });
    const printed = JSON.stringify(json.output ?? json.stdout ?? json);
    if (exitCode !== 0 || json.error)
      throw new Error(`Oversized requests should leave the run going, got exit ${exitCode}: ${JSON.stringify(json)}`);
    if (!printed.includes("refused 100"))
      throw new Error(`Oversized requests should each be a caught RangeError (refused 100), got ${printed}`);
  }
}

// The data-format parse builtins are the other half of that convention. Their
// handlers used to catch every Pascal exception out of the parser and re-throw it
// as a SyntaxError, which is the same swallow in a different disguise: the
// ceiling still reached the guest, but wearing a name that says "your input is
// malformed" and carrying no message at all (a thrown JS value's Pascal Message
// is empty by construction, so the conversion produced `SyntaxError: ` and
// nothing else). Each handler now names only its own parse-error class, so a
// refusal keeps its RangeError identity and its message.
//
// TOML is included even though its handler was already narrow — it is the
// reference shape the others were brought in line with, and it should stay that
// way.
{
  const ceilingTmp = mkdtemp("goccia-parse-ceiling-");
  try {
    const parkedParse: Array<[string, string[], string]> = [
      ["JSON.parse", [], "JSON.parse(doc)"],
      [
        "JSON5.parse",
        ['import * as JSON5NS from "goccia:json5"; const JSON5 = JSON5NS.JSON5 ?? JSON5NS;'],
        "JSON5.parse(doc)",
      ],
      [
        "YAML.parse",
        ['import * as YAMLNS from "goccia:yaml"; const YAML = YAMLNS.YAML ?? YAMLNS;'],
        'YAML.parse(Array.from({ length: 400 }, (_, i) => "k" + i + ": \'" + S + i + "\'").join("\\n") + "\\n")',
      ],
      [
        "JSONL.parse",
        ['import * as JSONLNS from "goccia:jsonl"; const JSONL = JSONLNS.JSONL ?? JSONLNS;'],
        'JSONL.parse(Array.from({ length: 400 }, (_, i) => \'{"a":"\' + S + i + \'"}\').join("\\n") + "\\n")',
      ],
      [
        "TOML.parse",
        ['import * as TOMLNS from "goccia:toml"; const TOML = TOMLNS.TOML ?? TOMLNS;'],
        'TOML.parse(Array.from({ length: 400 }, (_, i) => "k" + i + \' = "\' + S + i + \'"\').join("\\n") + "\\n")',
      ],
    ];

    for (const [label, imports, parse] of parkedParse) {
      console.log(`--max-memory (parse refusal keeps its RangeError: ${label})...`);
      const src = [
        ...imports,
        'const S = "s".repeat(200);',
        'const doc = "[" + Array.from({ length: 1200 }, (_, i) => \'"\' + S + i + \'"\').join(",") + "]";',
        "try {",
        `  const value = ${parse};`,
        '  console.log("completed", value === null || value === undefined ? "empty" : "value");',
        "} catch (e) {",
        "  console.log('caught', e.name, '::', e.message);",
        "}",
        "",
      ].join("\n");
      const srcPath = join(ceilingTmp, `parse-ceiling-${label.replace(".", "-")}.mjs`);
      writeFileSync(srcPath, src);
      // A sweep of ceilings: the refusal lands at the next back edge or
      // call (ADR 0185), so it may be caught around the parse, reach the host
      // after the parse finished, or not come at all; at no ceiling may it be a
      // SyntaxError or lose its message.
      for (const maxMemory of [2_097_152, 3_145_728, 4_194_304, 6_291_456]) {
      const proc = spawnSync([RUNNER, `--max-memory=${maxMemory}`, srcPath], {
        stdout: "pipe",
        stderr: "pipe",
        timeout: 180_000,
      });
      const out = proc.stdout.toString() + proc.stderr.toString();
      if (/^caught \S+ ::\s*$/m.test(out))
        throw new Error(
          `Parse-ceiling ${label}
 surfaced a refusal with an empty message: ${out}`,
        );
      if (out.includes("caught SyntaxError"))
        throw new Error(
          `Parse-ceiling ${label}
 relabelled a memory ceiling as a SyntaxError: ${out}`,
        );
      if (!out.includes("RangeError") && !out.includes("completed"))
        throw new Error(
          `Parse-ceiling ${label}
 produced neither a RangeError refusal nor a completed parse: ${out}`,
        );
      }
    }
  } finally {
    clean(ceilingTmp);
  }
}

// An ordinary failing test file is still an ordinary failing test file. The
// runner now aborts the whole run — exit 70, no summary — when an engine
// integrity fault reaches one of its per-file arms (ADR 0109, "Host tier: the
// test runner"), and the failure mode worth guarding against is that policy
// widening to catch things it was never meant to. A failed assertion is a
// verdict on one file delivered by a sound heap: it stays exit 1, the passing
// file beside it still runs and still counts, and the summary is unchanged.
//
// The abort path itself is not reachable from here. Raising a genuine
// EObjectCheck inside a test file would take an injection hook in the runner —
// a switch whose only purpose is to corrupt a production binary on request —
// and that is not worth shipping for a test; the abort was verified by hand
// against a temporary build instead. What this block locks is the contract the
// abort must not disturb, in both --jobs shapes, since the sequential and
// parallel paths reach the arms differently.
console.log("TestRunner (a failing file stays exit 1, not an integrity abort)...");
{
  const failTmp = mkdtemp("goccia-runner-fail-");
  try {
    writeFileSync(
      join(failTmp, "failing.test.js"),
      'describe("d", () => {\n  test("fails", () => {\n    expect(1).toBe(2);\n  });\n});\n',
    );
    // The console.log marker proves the passing FILE executed — the count
    // assertions below prove one test passed, but only the marker ties that
    // pass to this file rather than to some shape change in the failing one.
    writeFileSync(
      join(failTmp, "passing.test.js"),
      'console.log("RAN: passing.test.js");\ndescribe("d", () => {\n  test("passes", () => {\n    expect(1).toBe(1);\n  });\n});\n',
    );
    for (const jobsArg of ["--jobs=1", "--jobs=2"]) {
      const label = jobsArg;
      const proc = spawnSync(
        [TESTRUNNER, failTmp, "--no-progress", jobsArg],

        { stdout: "pipe", stderr: "pipe" },
      );
      const out = proc.stdout.toString() + proc.stderr.toString();
      if (out.includes("Integrity fault:"))
        throw new Error(`TestRunner (${label}) treated a failed assertion as an integrity fault: ${out}`);
      if (proc.exitCode !== 1)
        throw new Error(`TestRunner (${label}) should exit 1 on a failed test, got ${proc.exitCode}: ${out}`);
      // The report shape the abort must leave alone: the failing file counted
      // once, the file beside it still executed, and the failure named.
      for (const expected of [
        "Test Results Test Files: 2",
        "Test Results Run Tests: 2",
        "Test Results Passed: 1 (50.00%)",
        "Test Results Failed: 1 (50.00%)",
        'Test "fails" in suite "d": Expected 1 to be 2',
        // The guest marker directly proves the passing FILE executed. The
        // parallel workers capture guest console output, so the marker is
        // only observable sequentially; the jobs=2 shape keeps the count
        // assertions, which pin the same fact arithmetically.
        ...(jobsArg === "--jobs=1" ? ["RAN: passing.test.js"] : []),
      ]) {
        if (!out.includes(expected))
          throw new Error(`TestRunner (${label}) report lost "${expected}": ${out}`);
      }
    }
  } finally {
    clean(failTmp);
  }
}

console.log("--max-memory (a reservation collects before it refuses)...");
{
  // An explicit reservation (an ArrayBuffer's bytes) is checked against the
  // ceiling before the allocation: when it does not fit, a full collection
  // runs and the test is made again, and only a reservation that still does
  // not fit is refused, at once, with a catchable RangeError
  // (docs/garbage-collector.md, "Gated growth points"). So garbage on the heap
  // never refuses a reservation that fits once it is gone, and a live set does.
  const reserveTmp = mkdtemp("goccia-reserve-collect-");
  try {
    const RESERVE_CEILING = 67_108_864;
    const reservationSource = (keepAlive: boolean): string =>
      [
        "let held = [];",
        'for (const j of Array.from({ length: 40 }, (_, i) => i)) held.push(new Array(125000).fill(j));',
        keepAlive ? "" : "held = null;",
        "try {",
        "  const buffer = new ArrayBuffer(40_000_000);",
        '  console.log("reserved", buffer.byteLength);',
        "} catch (e) {",
        "  console.log('refused', e.name, '::', e.message);",
        "}",
        'console.log("held", held === null ? 0 : held.length);',
        "",
      ].join("\n");

    // ~40 MB of arrays dropped before a 40 MB reservation: the heap with them
    // would not fit, the heap after a collection does.
    const garbagePath = join(reserveTmp, "reserve-garbage.mjs");
    writeFileSync(garbagePath, reservationSource(false));
    const garbageProc = spawnSync([RUNNER, `--max-memory=${RESERVE_CEILING}`, garbagePath], {
      stdout: "pipe",
      stderr: "pipe",
      timeout: 180_000,
    });
    const garbageOut = garbageProc.stdout.toString() + garbageProc.stderr.toString();
    if (garbageProc.exitCode !== 0 || !garbageOut.includes("reserved 40000000"))
      throw new Error(`A reservation that fits once the garbage is collected must succeed: ${garbageOut}`);

    // The same arrays kept alive: no collection makes room, so the reservation
    // is refused at once and the script goes on.
    const livePath = join(reserveTmp, "reserve-live.mjs");
    writeFileSync(livePath, reservationSource(true));
    const liveProc = spawnSync([RUNNER, `--max-memory=${RESERVE_CEILING}`, livePath], {
      stdout: "pipe",
      stderr: "pipe",
      timeout: 180_000,
    });
    const liveOut = liveProc.stdout.toString() + liveProc.stderr.toString();
    if (liveProc.exitCode !== 0 || !liveOut.includes("refused RangeError") || !liveOut.includes("held 40"))
      throw new Error(`A reservation a collection cannot make room for must be refused at once: ${liveOut}`);
  } finally {
    clean(reserveTmp);
  }
}

console.log("goccia:yaml (deep flow nesting reports a named, non-empty error)...");
{
  // Depth refusals out of the data-format parsers do not agree on a class, and
  // that split is pre-existing and deliberate here: JSON, JSON5 and JSONL hit
  // their own parser-internal nesting cap and report SyntaxError, while YAML and
  // TOML hit the shared native depth guard (EnterNativeDataDepth) and report
  // RangeError "Maximum call stack size exceeded". Documented, not changed.
  //
  // For YAML this is a reclassification the except-narrowing brought about: the
  // blanket handler used to relabel the depth guard's RangeError as a SyntaxError
  // with an empty message, so the guest could not tell a resource ceiling from
  // malformed input. The message being non-empty is the half that regressed.
  const depthTmp = mkdtemp("goccia-parse-depth-");
  try {
    const src = [
      'import * as YAMLNS from "goccia:yaml"; const YAML = YAMLNS.YAML ?? YAMLNS;',
      'const deep = "[".repeat(5000) + "]".repeat(5000);',
      "const report = (label, parse) => {",
      "  try {",
      "    parse();",
      '    console.log(label, "no-throw", "::", "no-throw");',
      "  } catch (e) {",
      "    console.log(label, e.name, '::', e.message);",
      "  }",
      "};",
      'report("yaml", () => YAML.parse(deep));',
      'report("json", () => JSON.parse(deep));',
      "",
    ].join("\n");
    const srcPath = join(depthTmp, "parse-depth.mjs");
    writeFileSync(srcPath, src);
    const proc = spawnSync([RUNNER, srcPath], { stdout: "pipe", stderr: "pipe", timeout: 60_000 });
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode !== 0) throw new Error(`Parse depth run should exit 0, got ${proc.exitCode}: ${out}`);
    if (!/^yaml RangeError :: .+$/m.test(out))
      throw new Error(`YAML deep flow nesting should report a named RangeError with a message: ${out}`);
    if (!out.includes("yaml RangeError :: Maximum call stack size exceeded"))
      throw new Error(`YAML deep flow nesting should report the native depth guard's message: ${out}`);
    // JSON.parse has no nesting limit of its own (ES2026 §25.5.1): an engine
    // may parse this depth, as V8 does, or refuse it with a named error.
    if (!/^json (no-throw :: no-throw|\w+Error :: .+)$/m.test(out))
      throw new Error(`JSON deep nesting should parse or report a named error with a message: ${out}`);
  } finally {
    clean(depthTmp);
  }
}

console.log("--max-memory (ordinary script errors stay catchable under a budget)...");
{
  // The counterweight: the same budget must not turn an in-language error
  // into a host-level failure.
  const src = "let caught = false; try { null.property; } catch (e) { caught = true; } caught\n";
  const { exitCode, json } = runLoaderJson(src, ["--max-memory=67108864", "--compat-asi"], { timeout: 30_000 });
  if (exitCode !== 0) throw new Error(`Catchable script error should exit 0, got ${exitCode}: ${JSON.stringify(json)}`);
  if (json.files?.[0]?.result !== true) throw new Error(`Catchable script error should be caught by the script, got ${json.files?.[0]?.result}`);
}

console.log("--max-memory (manual gc reclaims inside active calls)...");
{
  const src = [
    "const churn = (remaining) => remaining <= 0 ? Goccia.gc.bytesAllocated : (() => {",
    "  let junk = Array.from({ length: 300 }, (_, i) => ({ remaining, i }));",
    "  junk = null;",
    "  Goccia.gc();",
    "  return churn(remaining - 1);",
    "})();",
    "churn(30);",
    "",
  ].join("\n");

  // Include the now-charged native startup storage: about 1.7 MB with the
  // engine's own property keys and shapes. The collection count below still
  // requires all 30 manual collections during the recursive calls.
  const { exitCode, json, stderr } = runLoaderJson(src, ["--max-memory=2000000", "--compat-asi"], { timeout: 30_000 });
  if (exitCode !== 0) throw new Error(`Manual GC active-call exit code should be 0, got ${exitCode}: ${JSON.stringify(json)}${stderr}`);
  if (typeof json.files?.[0]?.result !== "number" || json.files[0].result <= 0) throw new Error(`Manual GC active-call should return positive bytesAllocated`);
  if ((json.memory?.gc?.collections ?? 0) < 30) throw new Error(`Manual GC active-call should report at least 30 collections, got ${json.memory?.gc?.collections}`);
}

console.log("--max-memory (loop pressure reclaims)...");
{
  const src = [
    "let total = 0;",
    "for (let round = 0; round < 1000; round++) {",
    "  let junk = Array.from({ length: 500 }, (_, i) => ({ round, i }));",
    "  total += junk.length;",
    "  junk = null;",
    "}",
    "total;",
    "",
  ].join("\n");
  const { exitCode, json, stderr } = runLoaderJson(src, [
    // Keep the pressure threshold below both 32-bit and 64-bit allocation
    // totals while leaving enough room for the loop's live object graph.
    "--max-memory=20000000",
    "--compat-asi",
    "--compat-traditional-for-loop",
  ], { timeout: 30_000 });
  if (exitCode !== 0) throw new Error(`Loop pressure exit code should be 0, got ${exitCode}: ${JSON.stringify(json)}${stderr}`);
  if (json.files?.[0]?.result !== 500000) throw new Error(`Loop pressure should return 500000, got ${json.files?.[0]?.result}`);
  if ((json.memory?.gc?.collections ?? 0) <= 0) throw new Error(`Loop pressure should report collections, got ${json.memory?.gc?.collections}`);
}

console.log("--max-memory (a pressure collection marks deep live chains without native recursion)...");
{
  // The collector marked recursively, one native frame per object, so a
  // pressure collection taken while a deep chain was alive ran out of native
  // stack: a segmentation fault in a production build, here at the first
  // collection after the chains are built. It marks from an explicit mark
  // stack now (ADR 0147). The churn allocates far past the ceiling, so the
  // VM's checkpoints collect with both chains live; no Goccia.gc() call.
  const src = [
    "let head = { end: true };",
    "for (const _ of Array.from({ length: 300000 })) head = { child: head };",
    "class Base { base = 'base'; }",
    "let Leaf = Base;",
    "for (const _ of Array.from({ length: 30000 })) { const Parent = Leaf; Leaf = class extends Parent {}; }",
    "let n = 0;",
    "for (const _ of Array.from({ length: 1000 })) n += Array.from({ length: 500 }, (_, i) => ({ i })).length;",
    "let cur = head;",
    "let links = 0;",
    "for (const _ of Array.from({ length: 300000 })) { cur = cur.child; links++; }",
    "[links, cur.end, new Leaf().base, n];",
    "",
  ].join("\n");
  const { exitCode, json, stderr } = runLoaderJson(src, ["--max-memory=128MiB"], { timeout: 120_000 });
  if (exitCode !== 0)
    throw new Error(`Deep chains under pressure should exit 0, got ${exitCode}: ${JSON.stringify(json)}${stderr}`);
  if (JSON.stringify(json.files?.[0]?.result) !== '[300000,true,"base",500000]')
    throw new Error(`Deep chains under pressure should survive every collection, got ${JSON.stringify(json.files?.[0]?.result)}`);
  if ((json.memory?.gc?.collections ?? 0) <= 0)
    throw new Error(`Deep chains under pressure should collect, got ${json.memory?.gc?.collections}`);
}

console.log("--max-memory (a live set inside the pressure reserve does not collect at every checkpoint)...");
{
  // #1673: the tracked-bytes trigger fires once BytesAllocated reaches the
  // pressure reserve below the ceiling (maxBytes / 8 = 8 MiB here). It used
  // to stay armed after a collection that could not get below it, so a
  // script whose working set fits but sits in that reserve ran a full
  // collection every 1,024 instructions and after every ArrayBuffer it made.
  // The trigger now backs off halfway from what survived to the ceiling, so
  // collections follow allocated bytes instead (ADR 0141).
  //
  // Counted, not timed. The ballast parks the live set 3 MiB under the
  // ceiling; the loops then allocate 20,000 small objects, one array
  // iterator per 1,000, and 500 small buffers. Before the back-off
  // this run took 779 collections, about one per 1,024 instructions in the
  // object loop and one per buffer; with it, 2.
  const src = [
    "const ballast = new ArrayBuffer(Goccia.gc.maxBytes - Goccia.gc.bytesAllocated - 3 * 1048576);",
    "const slack = Goccia.gc.maxBytes - Goccia.gc.bytesAllocated;",
    "const outer = Array.from({ length: 20 }, (_, i) => i);",
    "const inner = Array.from({ length: 1000 }, (_, i) => i);",
    "let last;",
    "for (const i of outer) for (const j of inner) last = { a: i, b: j };",
    "const buffers = Array.from({ length: 500 }, (_, i) => i);",
    "for (const i of buffers) last = new ArrayBuffer(64);",
    "const slackAfter = Goccia.gc.maxBytes - Goccia.gc.bytesAllocated;",
    "[slack < Goccia.gc.maxBytes / 8, slackAfter > 0, ballast.byteLength > 0];",
    "",
  ].join("\n");
  const MAX_COLLECTIONS = 40;
  const { exitCode, json, stderr } = runLoaderJson(src, ["--max-memory=64MiB"], { timeout: 120_000 });
  if (exitCode !== 0)
    throw new Error(`In-band allocation run should exit 0, got ${exitCode}: ${JSON.stringify(json)}${stderr}`);
  if (JSON.stringify(json.files?.[0]?.result) !== "[true,true,true]")
    throw new Error(
      `In-band allocation run should park inside the pressure reserve and stay under the ceiling, got ${JSON.stringify(json.files?.[0]?.result)}`,
    );
  const collections = json.memory?.gc?.collections;
  if (typeof collections !== "number" || collections > MAX_COLLECTIONS)
    throw new Error(
      `A live set inside the pressure reserve should collect at most ${MAX_COLLECTIONS} times for this allocation, got ${collections}`,
    );
}

console.log("--max-memory (maxBytes readonly)...");
{
  const res = await $`echo 'Goccia.gc.maxBytes = 999' | ${RUNNER} --compat-asi 2>&1`.nothrow();
  if (res.exitCode !== 1) throw new Error(`Read-only exit code should be 1, got ${res.exitCode}`);
  if (!res.text().includes("TypeError")) throw new Error(`Read-only should mention TypeError`);
}

// -- --max-stack (Loader) -------------------------------------------------------

console.log("--max-stack (default overflow)...");
{
  // A block body: a concise `() => f()` is a proper tail call and never overflows.
  const { exitCode, json } = runLoaderJson("const f = () => { f(); }; f();\n");
  if (exitCode !== 1) throw new Error(`Default overflow should exit 1, got ${exitCode}`);
  if (json.error?.type !== "RangeError") throw new Error(`Expected RangeError, got ${json.error?.type}`);
}

console.log("--max-stack (custom limit)...");
// The limit is the number of nested calls: n counts the calls that started,
// and the 101st is refused. The top level is not a call.
for (const sourceType of ["script", "module"]) {
  const out = await $`echo 'let n=0; const f=()=>{n++;f()}; try{f()}catch(e){console.log(n)};' | ${RUNNER} --max-stack=100 --source-type=${sourceType}`.text();
  if (!containsLine(out, "100"))
    throw new Error(`--max-stack=100 (${sourceType}) should allow 100 nested calls, got: ${out}`);
}

console.log("--max-stack (TestRunner test function)...");
// The runner calls the test function itself, so its calls have the whole limit.
{
  const src = [
    "const count = (k) => (k <= 1 ? 1 : count(k - 1) + 1);",
    'test("ten nested calls", () => { expect(count(10)).toBe(10); });',
    'test("eleven nested calls", () => { expect(() => count(11)).toThrow(RangeError); });',
  ].join("\n");
  const out = await $`echo ${src} | ${TESTRUNNER} --max-stack=10 --no-progress`.nothrow().text();
  if (!out.includes("Passed: 2"))
    throw new Error(`TestRunner --max-stack=10 should allow 10 nested calls in a test, got: ${out}`);
}

console.log("--max-stack (imported module top level)...");
// A module's top level is not a call, wherever it is imported from: each
// module counts its nested calls before the RangeError and prints them.
{
  const tmp = mkdtemp("goccia-max-stack-import-");
  try {
    const count = (label: string) =>
      `let n = 0; const f = () => { n++; f(); }; try { f(); } catch (e) { console.log("${label}", n, e.name); }\n`;
    writeFileSync(join(tmp, "dep.js"), `${count("dep")}export const dep = 1;\n`);
    writeFileSync(join(tmp, "inner.js"), `${count("inner")}export const inner = 1;\n`);
    writeFileSync(join(tmp, "outer.js"), `import { inner } from "./inner.js";\n${count("outer")}export const outer = 1;\n`);
    writeFileSync(join(tmp, "dynamic.js"), `${count("dynamic")}export const dynamic = 1;\n`);
    writeFileSync(
      join(tmp, "main.js"),
      `import { dep } from "./dep.js";\nimport { outer } from "./outer.js";\n${count("main")}await import("./dynamic.js");\n`,
    );
    const out = await $`${RUNNER} ${join(tmp, "main.js")} --max-stack=10`.nothrow().text();
    for (const label of ["dep", "inner", "outer", "main", "dynamic"]) {
      if (!containsLine(out, `${label} 10 RangeError`))
        throw new Error(`--max-stack=10: ${label}.js's top level should allow 10 nested calls, got: ${out}`);
    }
  } finally {
    clean(tmp);
  }
}

console.log("--max-stack (bytecode trampoline)...");
{
  const src = "let n = 0; const f = () => { n++; if (n < 20000) f(); }; f(); console.log(n);";
  const out = await $`echo ${src} | ${RUNNER} --max-stack=0`.text();
  if (!out.includes("20000")) throw new Error(`Trampoline should reach 20000, got: ${out}`);
}

// Constructors, async functions, generators, accessors, Proxy traps,
// ToPrimitive methods and callbacks from built-ins are entered by a native
// re-entry of the bytecode VM. Each is a nested call, and --max-stack counts
// it. Every script counts the calls that started in n and prints
// "RangeError <n>" once the limit stops it.
const nativeReentryShapes: Record<string, string> = {
  constructor: "class A { constructor() { n++; new A(); } } try { new A(); } catch (e) { console.log(e.name, n); }",
  "async function": "const f = async () => { n++; await f(); }; f().catch((e) => console.log(e.name, n));",
  "generator next()": "const o = { *g() { n++; o.g().next(); yield; } }; try { o.g().next(); } catch (e) { console.log(e.name, n); }",
  getter: "const o = { get x() { n++; return o.x; } }; try { o.x; } catch (e) { console.log(e.name, n); }",
  setter: "const o = { set x(v) { n++; o.x = v; } }; try { o.x = 1; } catch (e) { console.log(e.name, n); }",
  "Proxy trap": "const p = new Proxy({}, { get() { n++; return p.x; } }); try { p.x; } catch (e) { console.log(e.name, n); }",
  toString: "const o = { toString() { n++; return `${o}`; } }; try { `${o}`; } catch (e) { console.log(e.name, n); }",
  valueOf: "const o = { valueOf() { n++; return +o; } }; try { +o; } catch (e) { console.log(e.name, n); }",
  "iterator next()": "const it = { [Symbol.iterator]() { return { next() { n++; for (const x of it) {} return { done: true }; } }; } }; try { for (const x of it) {} } catch (e) { console.log(e.name, n); }",
  toJSON: "const o = { toJSON() { n++; return JSON.stringify(o); } }; try { JSON.stringify(o); } catch (e) { console.log(e.name, n); }",
  "sort comparator": "const c = () => { n++; [2, 1].sort(c); return 0; }; try { [2, 1].sort(c); } catch (e) { console.log(e.name, n); }",
  "Reflect.construct": "class A { constructor() { n++; Reflect.construct(A, []); } } try { new A(); } catch (e) { console.log(e.name, n); }",
  "yield*": "const o = { *g() { n++; yield* o.g(); } }; try { o.g().next(); } catch (e) { console.log(e.name, n); }",
  "map callback": "const f = () => { n++; [0].map(() => { f(); }); }; try { f(); } catch (e) { console.log(e.name, n); }",
};
const runNativeReentry = (shape: string, args: string[]) => {
  const run = spawnSync([RUNNER, "--max-memory=256MiB", ...args], {
    stdin: new TextEncoder().encode(`let n = 0; ${nativeReentryShapes[shape]}\n`),
    stdout: "pipe",
    stderr: "pipe",
    timeout: 60_000,
  });
  return { exitCode: run.exitCode, out: run.stdout.toString() + run.stderr.toString() };
};

console.log("--max-stack (native re-entry counts as a call)...");
for (const shape of Object.keys(nativeReentryShapes)) {
  // Two calls per level, f and the callback map makes.
  const expected = shape === "map callback" ? "RangeError 5" : "RangeError 10";
  const { exitCode, out } = runNativeReentry(shape, ["--max-stack=10"]);
  if (exitCode !== 0 || !containsLine(out, expected))
    throw new Error(`--max-stack=10 should stop ${shape} recursion at "${expected}", got exit ${exitCode}: ${out}`);
}

console.log("--max-stack (native re-entry at the default limit)...");
{
  // 1,000 constructor calls fit in the default 2,200; a fixed cap of 512
  // native re-entries refused them.
  const src = 'let d = 0; class A { constructor(k) { d++; if (k) new A(k - 1); } } new A(999); console.log("ok", d);';
  const out = await $`echo ${src} | ${RUNNER}`.text();
  if (!containsLine(out, "ok 1000"))
    throw new Error(`1,000 nested constructor calls should fit the default limit, got: ${out}`);
}

console.log("--max-stack (a refused generator resume leaves the generator suspended)...");
{
  // At the limit the VM refuses to enter a generator's code, by the call
  // limit or by the native stack running low. The code has not run, so the
  // generator stays suspended and resumes later, instead of reporting that it
  // is already executing. return() and throw() on a generator that has not
  // started complete it without entering its code (ES2026 §27.5.3.4,
  // §27.6.1.3, §27.6.1.4), so the limit cannot refuse them. The work is
  // inline in the catch block: calling a helper there would itself be
  // refused.
  const resumeSync = 'try { fresh.next(); refused.push("ran"); } catch (x) { refused.push(x.name); } try { started.next(); refused.push("ran"); } catch (x) { refused.push(x.name); }' +
    ' abrupt.push(retGen.return(5)); try { thrGen.throw(boom); abrupt.push("ran"); } catch (x) { abrupt.push(x === boom ? "boom" : x.name); }';
  const resumeAsync = "asyncRefused = asyncFresh.next(); asyncAbrupt = [asyncRet.return(5), asyncThr.throw(boom)];";
  const atLimit = `if (!asyncRefused) { ${resumeSync} ${resumeAsync} }`;
  // How much native stack a call uses before the VM checks the headroom
  // depends on the native calls that lead to the check, and differs between
  // platforms. So the native-stack case descends through the same kind of
  // resume it then makes, from the same frame: a refused sync resume throws,
  // and a refused async generator request runs none of the callee's code.
  const nativeDescent = [
    "let entered = 0;",
    "const d = {",
    `  *sync() { try { d.sync().next(); } catch (e) { if (!refused.length) { ${resumeSync} } } },`,
    "  async *async() { entered++; const before = entered; const p = d.async().next();",
    `    if (entered === before && !asyncRefused) { p.catch(() => {}); ${resumeAsync} } },`,
    "};",
    "d.sync().next();",
    "d.async().next();",
  ].join("\n");
  const descents: Record<string, [string, string]> = {
    "call limit": [`const descend = () => { try { descend(); } catch (e) { ${atLimit} } }; descend();`, "--max-stack=50"],
    "native stack": [nativeDescent, "--max-stack=200000"],
  };
  for (const [label, [descend, limit]] of Object.entries(descents)) {
    const src = [
      "const o = { *g() { yield 1; yield 2; }, async *ag() { yield 1; yield 2; } };",
      "const fresh = o.g(), started = o.g(), asyncFresh = o.ag();",
      "const retGen = o.g(), thrGen = o.g(), asyncRet = o.ag(), asyncThr = o.ag();",
      'const boom = new Error("boom");',
      "started.next();",
      "const refused = [], abrupt = [];",
      "let asyncRefused, asyncAbrupt;",
      descend,
      'const rest = (it) => { try { return [...it].join(" "); } catch (e) { return e.name; } };',
      'asyncRefused.then(() => "ran", (e) => e.name).then(async (a) => {',
      '  let ar = []; try { for await (const v of asyncFresh) ar.push(v); ar = ar.join(" "); } catch (e) { ar = e.name; }',
      '  console.log(refused.join(","), "|", rest(fresh), "|", rest(started), "|", a, ar);',
      "  const fmt = (r) => `${r.value},${r.done}`;",
      "  const ra = fmt(await asyncAbrupt[0]), rn = fmt(await asyncRet.next());",
      '  const ta = await asyncAbrupt[1].then(() => "ran", (e) => (e === boom ? "boom" : e.name)), tn = fmt(await asyncThr.next());',
      '  console.log(fmt(abrupt[0]), fmt(retGen.next()), "|", abrupt[1], fmt(thrGen.next()), "|", ra, rn, "|", ta, tn);',
      "});",
      "",
    ].join("\n");
    const run = spawnSync([RUNNER, limit, "--max-memory=256MiB"], {
      stdin: new TextEncoder().encode(src),
      stdout: "pipe",
      stderr: "pipe",
      timeout: 60_000,
    });
    const out = run.stdout.toString() + run.stderr.toString();
    const expected = "RangeError,RangeError | 1 2 | 2 | RangeError 1 2";
    if (run.exitCode !== 0 || !containsLine(out, expected))
      throw new Error(`A generator resume refused at the ${label} should leave the generator suspended ("${expected}"), got exit ${run.exitCode}: ${out}`);
    const expectedAbrupt = "5,true undefined,true | boom undefined,true | 5,true undefined,true | boom undefined,true";
    if (!containsLine(out, expectedAbrupt))
      throw new Error(`return() and throw() at the ${label} should complete a generator that has not started ("${expectedAbrupt}"), got: ${out}`);
  }
}

console.log("--max-stack (native re-entry never overflows the native stack)...");
{
  // 200,000 is the most calls the engine holds. Most shapes run the native
  // stack low before that, and the ones with the smallest frames reach it.
  // Either way they end in a RangeError, not in a crash.
  for (const shape of Object.keys(nativeReentryShapes)) {
    const { exitCode, out } = runNativeReentry(shape, ["--max-stack=200000"]);
    const count = /^RangeError (\d+)$/m.exec(out);
    if (exitCode !== 0 || !count || Number(count[1]) < 1000)
      throw new Error(`--max-stack=200000 should end ${shape} recursion in a RangeError, got exit ${exitCode}: ${out}`);
  }

  // The test runner runs files on worker threads, whose stacks it sizes
  // itself.
  const tmp = mkdtemp("goccia-native-reentry-");
  try {
    const endless: Record<string, string> = {
      "constructors.test.js": "class A { constructor() { new A(); } }\ntest('constructor', () => { expect(() => new A()).toThrow(RangeError); });\n",
      "async.test.js": "const f = async () => { await f(); };\ntest('async function', async () => { let caught; try { await f(); } catch (e) { caught = e; } expect(caught instanceof RangeError).toBe(true); });\n",
      "accessors.test.js": [
        "const o = { get x() { return o.x; }, set y(v) { o.y = v; } };",
        "const s = { *g() { s.g().next(); yield; } };",
        "test('getter', () => { expect(() => o.x).toThrow(RangeError); });",
        "test('setter', () => { expect(() => { o.y = 1; }).toThrow(RangeError); });",
        "test('generator next()', () => { expect(() => s.g().next()).toThrow(RangeError); });",
        "test('sort comparator', () => { const c = () => { [2, 1].sort(c); return 0; }; expect(() => [2, 1].sort(c)).toThrow(RangeError); });",
      ].join("\n") + "\n",
    };
    for (const [name, src] of Object.entries(endless)) writeFileSync(join(tmp, name), src);
    const res = await $`${TESTRUNNER} ${tmp} --max-stack=200000 --max-memory=256MiB --jobs=2 --no-progress`.nothrow().quiet();
    const out = res.text();
    if (res.exitCode !== 0 || !out.includes("Passed: 6"))
      throw new Error(`TestRunner --max-stack=200000 should end native re-entry recursion in a RangeError on worker threads, got exit ${res.exitCode}: ${out}`);
  } finally {
    clean(tmp);
  }
}

console.log("--max-stack (deep RangeError trace keeps 100 frames)...");
// A stack trace renders its innermost 100 frames and counts the rest, so the
// RangeError of a 200,000-deep recursion is as short as one of 101 frames.
// The frames are the 200,000 calls of f and the top level.
{
  const src =
    'let d = 0; const f = () => { d++; f(); }; try { f(); } catch (e) { const lines = e.stack.split("\\n"); console.log(lines.length, d, lines[lines.length - 1].trim()); }';
  const out = await $`echo ${src} | ${RUNNER} --max-stack=200000`.text();
  if (!containsLine(out, "102 200000 ... 199901 more frames"))
    throw new Error(`A 200,000-deep RangeError should keep 100 frames and count 199,901 more, got: ${out}`);
}

// -- Console observable behavior (Loader) ----------------------------------------


console.log("Console observable behavior...");
{
  const source = [
    'console.assert(true, "hidden");',
    'console.assert(false, "failed", 7);',
    'console.log("log", 1);',
    'console.warn("warn");',
    'console.error("error");',
    'console.info("info");',
    'console.debug("debug");',
    "console.dir({ value: 1 });",
    "console.count();",
    "console.count();",
    "console.countReset();",
    "console.count();",
    "let coercions = 0;",
    'console.count({ toString() { coercions++; return "coerced"; } });',
    'console.log("coercions", coercions);',
    // a Symbol label is a TypeError (Web IDL DOMString), and nothing is counted or printed for it
    'for (const f of [console.count, console.countReset, console.time, console.timeLog, console.timeEnd]) { try { f(Symbol("s")); } catch (e) { console.log(f.name, e.name); } }',
    'console.count("Symbol(s)");',
    'console.group("outer");',
    'console.log("inside");',
    'console.group("inner");',
    'console.trace("trace");',
    "console.table([1, 2]);",
    "console.groupEnd();",
    'console.error("outer");',
    "console.groupEnd();",
    "console.groupEnd();",
    'console.log("after");',
    "",
  ].join("\n");
  const expectedOutput = [
    "Assertion failed: failed 7",
    "log 1",
    "Warning: warn",
    "Error: error",
    "Info: info",
    "Debug: debug",
    "{ value: 1 }",
    "default: 1",
    "default: 2",
    "default: 1",
    "coerced: 1",
    "coercions 1",
    "count TypeError",
    "countReset TypeError",
    "time TypeError",
    "timeLog TypeError",
    "timeEnd TypeError",
    "Symbol(s): 1",
    "outer",
    "  inside",
    "  inner",
    "    Trace: trace",
    "    [ 1, 2 ]",
    "  Error: outer",
    "after",
  ];
  const expectedStdout = [
    "log 1",
    "info",
    "debug",
    "{ value: 1 }",
    "default: 1",
    "default: 2",
    "default: 1",
    "coerced: 1",
    "coercions 1",
    "count TypeError",
    "countReset TypeError",
    "time TypeError",
    "timeLog TypeError",
    "timeEnd TypeError",
    "Symbol(s): 1",
    "outer",
    "  inside",
    "  inner",
    "    [ 1, 2 ]",
    "after",
    "",
  ].join("\n");
  const expectedStderr = [
    "Assertion failed: failed 7",
    "warn",
    "error",
    "    trace",
    "  outer",
    "",
  ].join("\n");

  const { exitCode, json, stderr } = runLoaderJson(source);
  if (exitCode !== 0)
    throw new Error(`Console behavior failed: ${JSON.stringify(json.error)}${stderr}`);
  if (stderr !== "")
    throw new Error(
      `Console behavior leaked process stderr: ${JSON.stringify(stderr)}`,
    );
  if (JSON.stringify(json.output) !== JSON.stringify(expectedOutput))
    throw new Error(
      `Console behavior output mismatch: expected ${JSON.stringify(expectedOutput)}, got ${JSON.stringify(json.output)}`,
    );
  if (normalizeLineEndings(json.stdout) !== expectedStdout)
    throw new Error(
      `Console behavior stdout mismatch: expected ${JSON.stringify(expectedStdout)}, got ${JSON.stringify(json.stdout)}`,
    );
  if (normalizeLineEndings(json.stderr) !== expectedStderr)
    throw new Error(
      `Console behavior stderr mismatch: expected ${JSON.stringify(expectedStderr)}, got ${JSON.stringify(json.stderr)}`,
    );
}

console.log("Console timer lifecycle...");
{
  const source = [
    'console.timeEnd("missing");',
    'console.timeLog("missing-log");',
    "let coercions = 0;",
    'const label = { toString() { coercions++; return "timer"; } };',
    "console.time(label);",
    "console.timeLog(label);",
    "console.timeEnd(label);",
    "console.timeEnd(label);",
    'console.log("timer-label-coercions", coercions);',
    "console.time();",
    "console.timeEnd();",
    "console.timeEnd();",
    "",
  ].join("\n");

  const { exitCode, json, stderr } = runLoaderJson(source);
  if (exitCode !== 0)
    throw new Error(`Console timers failed: ${JSON.stringify(json.error)}${stderr}`);
  if (stderr !== "")
    throw new Error(
      `Console timers leaked process stderr: ${JSON.stringify(stderr)}`,
    );
  if (!Array.isArray(json.output) || json.output.length !== 8)
    throw new Error(`Console timers should emit 8 lines, got ${JSON.stringify(json.output)}`);

  const [missingEnd, missingLog, timeLog, timeEnd, removedEnd, coercions, defaultEnd, removedDefault] =
    json.output as string[];
  if (missingEnd !== "Timer 'missing' does not exist")
    throw new Error(`Console timers missing timeEnd output mismatch: ${missingEnd}`);
  if (missingLog !== "Timer 'missing-log' does not exist")
    throw new Error(`Console timers missing timeLog output mismatch: ${missingLog}`);
  if (!/^timer: \d+(?:\.\d{1,3})?ms$/.test(timeLog))
    throw new Error(`Console timers timeLog output mismatch: ${timeLog}`);
  if (!/^timer: \d+(?:\.\d{1,3})?ms$/.test(timeEnd))
    throw new Error(`Console timers timeEnd output mismatch: ${timeEnd}`);
  if (removedEnd !== "Timer 'timer' does not exist")
    throw new Error(`Console timers should remove an ended timer, got: ${removedEnd}`);
  if (coercions !== "timer-label-coercions 4")
    throw new Error(`Console timers should coerce each timer label once, got: ${coercions}`);
  if (!/^default: \d+(?:\.\d{1,3})?ms$/.test(defaultEnd))
    throw new Error(`Console timers default timer output mismatch: ${defaultEnd}`);
  if (removedDefault !== "Timer 'default' does not exist")
    throw new Error(`Console timers should remove the default timer, got: ${removedDefault}`);
  if (normalizeLineEndings(json.stderr) !== "")
    throw new Error(`Console timers should route output to stdout, got stderr: ${json.stderr}`);

  const fixed = runLoaderJson(
    'console.time("t");\nnew Array(100000).fill(0).map((x) => x + 1);\nconsole.timeLog("t");\nconsole.timeEnd("t");\n',
    ["--deterministic"],
  );
  if (JSON.stringify(fixed.json.output) !== '["t: 0ms","t: 0ms"]')
    throw new Error(
      `Console timers should measure on a deterministic run's clock, got ${JSON.stringify(fixed.json.output)}${fixed.stderr}`,
    );
}

// A host reading a piped GocciaRunner acts on console output mid-run: each
// line reaches the pipe as it is logged, and error, warn, assert and trace go
// to stderr, as in Node. The script logs, then fetches a loopback server whose
// handler answers only once both lines were read from the pipes, so an output
// held back until exit would fail the check rather than race it.
console.log("Console lines reach a piped stdout and stderr while the script runs...");
{
  const tmp = mkdtemp("goccia-console-pipes-");
  let stdoutText = "";
  let stderrText = "";
  let seenMidRun = false;
  const server = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    async fetch() {
      const deadline = Date.now() + 15_000;
      while (Date.now() < deadline) {
        // Windows ends lines with CRLF; a line counts once it is complete.
        if (normalizeLineEndings(stdoutText).includes("running\n") &&
            normalizeLineEndings(stderrText).includes("Error: failing\n")) {
          seenMidRun = true;
          break;
        }
        await Bun.sleep(10);
      }
      return new Response("ok");
    },
  });
  try {
    const file = join(tmp, "pipes.js");
    writeFileSync(
      file,
      [
        // The stdout line comes last, so only its own flush can deliver it:
        // a stderr line flushes stdout first.
        'console.error("failing");',
        'console.log("running");',
        `await fetch("http://127.0.0.1:${server.port}/");`,
        'console.log("after");',
        "",
      ].join("\n"),
    );
    const command = [RUNNER, file, "--allow-net=127.0.0.1"];
    const proc = Bun.spawn(command, {
      stdout: "pipe",
      stderr: "pipe",
    });
    const drain = async (stream: ReadableStream<Uint8Array>, append: (text: string) => void) => {
      const decoder = new TextDecoder();
      for await (const chunk of stream) append(decoder.decode(chunk, { stream: true }));
    };
    await Promise.all([
      drain(proc.stdout, (text) => { stdoutText += text; }),
      drain(proc.stderr, (text) => { stderrText += text; }),
      proc.exited,
    ]);
    recordSpawned(command, proc, stdoutText, stderrText);
    stdoutText = normalizeLineEndings(stdoutText);
    stderrText = normalizeLineEndings(stderrText);
    if (proc.exitCode !== 0)
      throw new Error(`Piped console run should exit 0, got ${proc.exitCode}: ${stdoutText}${stderrText}`);
    if (!seenMidRun)
      throw new Error(`Console lines should reach the pipes before the script finishes, got stdout ${JSON.stringify(stdoutText)}, stderr ${JSON.stringify(stderrText)}`);
    if (!stdoutText.startsWith("running\nafter\n") || stdoutText.includes("failing"))
      throw new Error(`console.log lines belong on stdout and console.error lines do not, got ${JSON.stringify(stdoutText)}`);
    if (stderrText !== "Error: failing\n")
      throw new Error(`console.error should write to stderr, got ${JSON.stringify(stderrText)}`);
  } finally {
    server.stop(true);
    clean(tmp);
  }
}

// A console line written to a closed descriptor is dropped: it does not end
// the script, and a file opened later never takes the closed descriptor's
// place, so the --log file gets only its own records.
if (process.platform !== "win32") {
  console.log("Console output to a closed stderr is dropped without ending the script...");
  const tmp = mkdtemp("goccia-console-closed-");
  try {
    const file = join(tmp, "closed.js");
    const log = join(tmp, "run.log");
    writeFileSync(file, ['console.error("first");', 'console.error("second");', 'console.log("after");', ""].join("\n"));
    const proc = spawnSync(["sh", "-c", 'exec "$0" "$1" --log="$2" 2>&-', RUNNER, file, log], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const out = normalizeLineEndings(proc.stdout.toString());
    if (proc.exitCode !== 0 || !out.startsWith("after\n"))
      throw new Error(`console.error to a closed stderr should not end the script, got exit ${proc.exitCode}: ${out}`);
    const logged = normalizeLineEndings(readFileSync(log, "utf-8"));
    if (logged !== "[error] Error: first\n[error] Error: second\n[log] after\n")
      throw new Error(`The --log file should hold only its records with stderr closed, got ${JSON.stringify(logged)}`);
    // Descriptor 2 open for reading only: every write to it fails (EBADF)
    // and is dropped.
    const readOnly = spawnSync(["sh", "-c", 'exec "$0" "$1" 2</dev/null', RUNNER, file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const readOnlyOut = normalizeLineEndings(readOnly.stdout.toString());
    if (readOnly.exitCode !== 0 || !readOnlyOut.startsWith("after\n"))
      throw new Error(`console.error to a read-only stderr should not end the script, got exit ${readOnly.exitCode}: ${readOnlyOut}`);
    // stderr on a pipe whose reader has gone: the write raises SIGPIPE, which
    // the console holds off, so the script goes on and the runner exits 0,
    // with no tail of the failed line left to raise one at exit. The script
    // waits before it writes, so the reader (`:`) has exited by then; the
    // line is longer than one write so the RTL splits it.
    const late = join(tmp, "late.js");
    const lateOutPath = join(tmp, "late.out");
    const lateStatusPath = join(tmp, "late.status");
    writeFileSync(
      late,
      ["const start = Date.now();", "while (Date.now() - start < 500) {}", 'console.error("x".repeat(4000));', 'console.log("after");', ""].join("\n"),
    );
    const broken = spawnSync(
      ["sh", "-c", '{ "$0" "$1" --compat-while-loops 2>&1 >"$2"; echo "$?" >"$3"; } | :', RUNNER, late, lateOutPath, lateStatusPath],
      { stdout: "pipe", stderr: "pipe" },
    );
    const lateOut = normalizeLineEndings(readFileSync(lateOutPath, "utf-8"));
    const lateStatus = readFileSync(lateStatusPath, "utf-8").trim();
    if (lateStatus !== "0" || !lateOut.startsWith("after\n"))
      throw new Error(`console.error to a pipe with no reader should not end the script, got status ${lateStatus}, stdout ${JSON.stringify(lateOut)}: ${broken.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
}

// With both streams on one file, the lines keep the order they were logged in.
console.log("Console lines keep their order with stdout and stderr on one file...");
{
  const tmp = mkdtemp("goccia-console-merged-");
  try {
    const file = join(tmp, "merged.js");
    writeFileSync(
      file,
      ['console.log("one");', 'console.error("two");', 'console.log("three");', 'console.warn("four");', ""].join("\n"),
    );
    const merged = await $`${RUNNER} ${file} 2>&1`.nothrow().text();
    const lines = normalizeLineEndings(merged).split("\n").slice(0, 4);
    if (JSON.stringify(lines) !== JSON.stringify(["one", "Error: two", "three", "Warning: four"]))
      throw new Error(`Merged console streams should keep their order, got ${JSON.stringify(merged)}`);
  } finally {
    clean(tmp);
  }
}

// -- --log option (Loader) ------------------------------------------------------

console.log("--log option...");
{
  const tmp = mkdtemp("goccia-log-");
  try {
    const source = [
      'console.log("log");',
      'console.warn("warn");',
      'console.error("error");',
      'console.info("info");',
      'console.debug("debug");',
      "console.dir({ value: 1 });",
      'console.assert(false, "assert");',
      'console.count("count");',
      'console.group("group");',
      'console.trace("trace");',
      "console.table([1, 2]);",
      "console.groupEnd();",
      'console.timeEnd("missing");',
      "",
    ].join("\n");
    const methods = [
      "log",
      "warn",
      "error",
      "info",
      "debug",
      "dir",
      "assert",
      "count",
      "group",
      "trace",
      "table",
      "timeEnd",
    ];

    const logPath = join(tmp, "run.log");
    const { exitCode, json, stderr } = runLoaderJson(source, [`--log=${logPath}`]);
    if (exitCode !== 0)
      throw new Error(`Log file run failed: ${JSON.stringify(json.error)}${stderr}`);
    if (!existsSync(logPath)) throw new Error(`Log file should exist at ${logPath}`);
    const content = readFileSync(logPath, "utf-8");
    for (const method of methods) {
      if (!content.includes(`[${method}]`))
        throw new Error(`Log file should contain [${method}], got: ${content}`);
    }
  } finally {
    clean(tmp);
  }
}

// -- Assertion failure text (TestRunner) ---------------------------------------

// A failed assertion is recorded rather than thrown, so its message cannot be
// observed from inside a test. These properties are load-bearing enough to pin
// from the outside: toBeInstanceOf naming what it compared, every message
// printing an Error as its name and message, a rejected returned Promise naming
// the error it rejected with, and the vitest shim keeping a named, actionable
// error for every member it does not provide.
console.log("Assertion failure text...");
{
  const tmp = mkdtemp("goccia-assertion-text-");
  try {
    const instanceOfSrc = join(tmp, "instance-of.test.js");
    writeFileSync(
      instanceOfSrc,
      [
        "class BatchError extends Error {}",
        "class NamedError extends Error {}",
        "class Plain {}",
        "class Sibling {}",
        'describe("rendering", () => {',
        '  test("error subject", () => {',
        '    expect(new BatchError("boom")).toBeInstanceOf(NamedError);',
        "  });",
        '  test("plain subject", () => {',
        "    expect(new Plain()).toBeInstanceOf(Sibling);",
        "  });",
        '  test("typed array subject", () => {',
        "    expect(new Uint8Array([1, 2])).toBeInstanceOf(Int8Array);",
        "  });",
        '  test("array buffer subject", () => {',
        "    expect(new ArrayBuffer(2)).toBeInstanceOf(Uint8Array);",
        "  });",
        "});",
        "",
      ].join("\n"),
    );
    const instanceOf = await $`${TESTRUNNER} ${instanceOfSrc} --no-progress 2>&1`.nothrow();
    const instanceOfOut = instanceOf.text();
    // The class object serializes as "{}", so a message built from the values
    // alone said "Expected {} to be an instance of {}" and named neither side.
    for (const expected of [
      "Expected Error: boom to be an instance of NamedError",
      "Expected Plain{} to be an instance of Sibling",
      "Expected Uint8Array(2) [ 1, 2 ] to be an instance of Int8Array",
      "Expected ArrayBuffer { [Uint8Contents]: <00 00>, [byteLength]: 2 } to be an instance of Uint8Array",
    ]) {
      if (!instanceOfOut.includes(expected))
        throw new Error(`toBeInstanceOf should report ${expected}, got: ${instanceOfOut}`);
    }

    // An Error keeps its name and message off its enumerable keys, so a message
    // built from the keys said "Expected {} to strictly equal {}" for two
    // different errors. Every message prints an error as its name and message,
    // at any depth and without its stack, then in braces what else the equality
    // compares of it. A string name or message that is an own enumerable
    // property stays in the heading alone, so the commonest custom error is not
    // named twice; only a failed toEqual or toStrictEqual whose two sides would
    // print alike lists it, and texts still alike end with "(the difference is
    // not printed)". The text runs none of the value's code: a getter prints
    // as [Getter] and a revoked proxy as <Revoked Proxy>. The reads are
    // Vitest 4.1.10's: what its matcher and its runner read is read here, so a
    // getter or proxy that throws on one of those reads ends the test with its
    // own error, as it ends Vitest's. Each case is one failing test and the
    // whole message it reports, without the stack of such an error.
    const errorPrelude = [
      "class MyError extends Error {}",
      "class Named extends Error { name = 'ValidationFailure'; }",
      "class Field extends Error { message = 'from a field'; }",
      "class Inherits extends Error {}",
      "Inherits.prototype.cause = 'inherited';",
      "class Thing { get name() { throw new RangeError('name getter'); } }",
      "const boom = () => new Error('boom');",
      "const withCode = (code, e = boom()) => Object.assign(e, { code });",
      // an error with a string name as an own enumerable property, equal to the name it would inherit
      "const ownName = () => Object.assign(boom(), { name: 'Error' });",
      // an error whose enumerable getter for key counts its reads and makes the property non-enumerable
      "const hiding = (key) => { let reads = 0; const e = boom(); return Object.defineProperty(e, key, { enumerable: true, configurable: true, get() { Object.defineProperty(e, key, { enumerable: false }); return ++reads; } }); };",
      "const throwing = (key, enumerable = false) =>",
      "  Object.defineProperty(boom(), key, { enumerable, get() { throw new RangeError(key + ' getter'); } });",
      "const revoked = () => { const r = Proxy.revocable({}, {}); r.revoke(); return r.proxy; };",
    ];
    const errorSuites: Array<[string, Array<[string, string, string]>]> = [
      ["matchers", [
        ["toBe", "expect(boom()).toBe(1);", "Expected Error: boom to be 1"],
        ["toBe, expected", "expect(1).toBe(boom());", "Expected 1 to be Error: boom"],
        ["not.toBe", "const e = boom(); expect(e).not.toBe(e);", "Expected Error: boom not to be Error: boom"],
        ["toEqual", "expect({ e: new TypeError('bad') }).toEqual({ e: 1 });", "Expected { e: TypeError: bad } to equal { e: 1 }"],
        ["toStrictEqual", "expect(boom()).toStrictEqual(new Error('other'));", "Expected Error: boom to strictly equal Error: other"],
        ["toContainEqual", "expect([new Error('a')]).toContainEqual(new Error('b'));", "Expected [ Error: a ] to contain equal Error: b"],
        ["toContainEqual, not a collection", "expect(boom()).toContainEqual(1);", "Expected an array or a Set but received Error: boom"],
        ["toMatchObject", "expect({ e: new Error('a') }).toMatchObject({ e: new Error('b') });", "Expected { e: Error: a } to match object { e: Error: b }"],
        ["toMatch", "expect(boom()).toMatch('boom');", "Expected a string but received Error: boom"],
        ["toMatch, pattern", "expect('boom').toMatch(boom());", "Expected a string pattern or RegExp but received Error: boom"],
        ["toBeNull", "expect(boom()).toBeNull();", "Expected Error: boom to be null"],
        ["toBeUndefined", "expect(boom()).toBeUndefined();", "Expected Error: boom to be undefined"],
        ["not.toBeDefined", "expect(boom()).not.toBeDefined();", "Expected Error: boom not to be defined"],
        ["not.toBeTruthy", "expect(boom()).not.toBeTruthy();", "Expected Error: boom not to be truthy"],
        ["toBeFalsy", "expect(boom()).toBeFalsy();", "Expected Error: boom to be falsy"],
        ["not.toBeNaN", "expect(boom()).not.toBeNaN();", "Expected Error: boom not to be NaN"],
        ["toBeGreaterThan", "expect(boom()).toBeGreaterThan(1);", "Expected Error: boom to be greater than 1"],
        ["toBeGreaterThanOrEqual", "expect(1).toBeGreaterThanOrEqual(boom());", "Expected 1 to be greater than or equal to Error: boom"],
        ["toBeLessThan", "expect(boom()).toBeLessThan(1);", "Expected Error: boom to be less than 1"],
        ["toBeLessThanOrEqual", "expect(1).toBeLessThanOrEqual(boom());", "Expected 1 to be less than or equal to Error: boom"],
        ["toContain", "expect([1]).toContain(boom());", "Expected [ 1 ] to contain Error: boom"],
        ["toContain, received", "expect(boom()).toContain(1);", "Expected Error: boom to contain 1"],
        ["toHaveLength", "expect(boom()).toHaveLength(99);", "Expected Error: boom to have length 99"],
        ["toHaveLength, expected", "expect([1]).toHaveLength(boom());", "Expected [ 1 ] to have length Error: boom"],
        ["toHaveProperty", "expect(boom()).toHaveProperty('missing');", "Expected Error: boom to have property missing"],
        [
          "toHaveProperty, value",
          "expect({ e: new Error('a') }).toHaveProperty('e', new Error('b'));",
          "Expected { e: Error: a } to have property e with value Error: b but received Error: a",
        ],
        [
          "not.toHaveProperty, value",
          "const e = boom(); expect({ e }).not.toHaveProperty('e', e);",
          "Expected { e: Error: boom } not to have property e with value Error: boom",
        ],
        ["toBeCloseTo", "expect(boom()).toBeCloseTo(1);", "Expected Error: boom to be close to 1 (precision: 2)"],
        ["toHaveReturnedWith", "const m = mock(() => 1); m(); expect(m).toHaveReturnedWith(boom());", "Expected mock to have returned with Error: boom"],
        [
          "toHaveLastReturnedWith",
          "const m = mock(() => 1); m(); expect(m).toHaveLastReturnedWith(boom());",
          "Expected mock to have last returned with Error: boom",
        ],
        ["toHaveNthReturnedWith", "const m = mock(() => 1); m(); expect(m).toHaveNthReturnedWith(1, boom());", "Expected return 1 to be Error: boom"],
        ["toBeOneOf", "expect(boom()).toBeOneOf([1, new Error('other')]);", "Expected Error: boom to be one of [ 1, Error: other ]"],
        ["toSatisfy", "expect(boom()).toSatisfy(() => false);", "Expected Error: boom to satisfy the predicate"],
        ["resolves, not a Promise", "await expect(boom()).resolves.toBe(1);", "Promise rejected: TypeError: You must provide a Promise to expect() when using .resolves, not 'object'."],
        ["rejects, resolved", "await expect(Promise.resolve(boom())).rejects.toBe(1);", "promise resolved \"Error: boom\" instead of rejecting"],
        ["resolves, rejected", "await expect(Promise.reject(boom())).resolves.toBe(1);", "promise rejected \"Error: boom\" instead of resolving"],
        ["rejects.toBe", "await expect(Promise.reject(boom())).rejects.toBe(1);", "Expected Error: boom to be 1"],
      ]],
      ["shapes", [
        ["subclass", "expect(new MyError('boom')).toBe(1);", "Expected Error: boom to be 1"],
        ["own name", "expect(new Named('boom')).toBe(1);", "Expected ValidationFailure: boom to be 1"],
        ["own message", "expect(new Field()).toBe(1);", "Expected Error: from a field to be 1"],
        [
          "own name, differ in a property",
          "expect(withCode(1, new Named('boom'))).toEqual(withCode(2, new Named('boom')));",
          "Expected ValidationFailure: boom { code: 1 } to equal ValidationFailure: boom { code: 2 }",
        ],
        [
          "own name, equal",
          "expect(new Named('boom')).not.toEqual(new Named('boom'));",
          "Expected ValidationFailure: boom not to equal ValidationFailure: boom",
        ],
        [
          "differ in an own name",
          "const e = boom(); e.name = 'Error'; expect(e).toEqual(boom());",
          "Expected Error: boom { name: 'Error' } to equal Error: boom",
        ],
        [
          "differ in an enumerable message",
          "expect(Object.defineProperty(boom(), 'message', { enumerable: true })).toStrictEqual(boom());",
          "Expected Error: boom { message: 'boom' } to strictly equal Error: boom",
        ],
        [
          "differ in an own name, nested",
          "const e = withCode(1); e.name = 'Error'; expect({ list: [e] }).toEqual({ list: [withCode(1)] });",
          "Expected { list: [ Error: boom { code: 1, name: 'Error' } ] } to equal { list: [ Error: boom { code: 1 } ] }",
        ],
        [
          "an accessor the runner reads a second time ends the test with its error",
          "class A {} class B {} let reads = 0; const a = Object.defineProperty(new A(), 'x', { enumerable: true, get() { if (++reads === 2) throw new Error('second read'); return 1; } }); expect(a).toStrictEqual(Object.assign(new B(), { x: 1 }));",
          "Error: second read",
        ],
        [
          "an accessor beside an error that the runner reads a second time ends the test with its error",
          "class A {} class B {} let reads = 0; const a = Object.defineProperty(Object.assign(new A(), { e: ownName() }), 'x', { enumerable: true, get() { if (++reads === 2) throw new Error('second read'); return 1; } }); expect(a).toStrictEqual(Object.assign(new B(), { e: ownName(), x: 1 }));",
          "Error: second read",
        ],
        [
          "a throwing accessor inside a property of an error ends the test with its error",
          "class A {} class B {} let reads = 0; const a = Object.defineProperty(new A(), 'x', { enumerable: true, get() { return ++reads; } }); a.e = Object.assign(boom(), { omitted: { nested: ownName(), get bad() { throw new Error('bad'); } } }); expect(a).toStrictEqual(Object.assign(new B(), { x: 1, e: boom() }));",
          "Error: bad",
        ],
        [
          // the runner's diff prints the error with pretty-format's ErrorPlugin, which reads its cause's getters
          "an accessor inside a cause is read by the diff the runner prints",
          "class A {} class B {} let reads = 0; const a = Object.defineProperty(new A(), 'x', { enumerable: true, get() { return ++reads; } }); a.e = new Error('boom', { cause: { nested: ownName(), get bad() { throw new Error('bad'); } } }); expect(a).toStrictEqual(Object.assign(new B(), { x: 1, e: boom() }));",
          "Error: bad",
        ],
        [
          "a getter that would print a pair of its own is not called",
          "const a = { get trigger() { try { expect(ownName()).toEqual(boom()); } catch {} return 1; }, e: ownName() }; expect(a).toEqual({ trigger: 1, e: boom() });",
          "Expected { trigger: [Getter], e: Error: boom } to equal { trigger: 1, e: Error: boom }",
        ],
        [
          "a getter that would fail an assertion is not called",
          "const a = { get trigger() { try { expect(Symbol('s')).toEqual(Symbol('s')); } catch {} return 1; }, e: ownName() }; expect(a).toEqual({ trigger: 1, e: boom() });",
          "Expected { trigger: [Getter], e: Error: boom } to equal { trigger: 1, e: Error: boom }",
        ],
        [
          "a getter that would print a message of its own is not called",
          "const said = () => { try { expect(ownName()).toBe(1); } catch (err) { return err.message; } return 'passed'; }; expect({ get said() { return said(); }, e: ownName() }).toEqual({ said: said(), e: boom() });",
          "Expected { said: [Getter], e: Error: boom } to equal { said: 'Expected Error: boom to be 1', e: Error: boom }",
        ],
        ["no message", "expect(new Error()).toBe(1);", "Expected Error to be 1"],
        ["empty name", "const e = boom(); e.name = ''; expect(e).toBe(1);", "Expected : boom to be 1"],
        ["in an array", "expect([new TypeError('bad'), 2]).toBe(1);", "Expected [ TypeError: bad, 2 ] to be 1"],
        ["in a Map and a Set", "expect(new Map([['k', new Set([boom()])]])).toBe(1);", "Expected Map(1) { 'k' => Set(1) { Error: boom } } to be 1"],
        ["own property", "expect({ e: withCode(42) }).toBe(1);", "Expected { e: Error: boom { code: 42 } } to be 1"],
        ["differ in a property", "expect(withCode(1)).toEqual(withCode(2));", "Expected Error: boom { code: 1 } to equal Error: boom { code: 2 }"],
        [
          "differ in cause",
          "expect(new Error('boom', { cause: 'a' })).toEqual(new Error('boom', { cause: 'b' }));",
          "Expected Error: boom { [cause]: 'a' } to equal Error: boom { [cause]: 'b' }",
        ],
        [
          "cause is an error",
          "expect(new Error('boom', { cause: new TypeError('inner') })).toBe(1);",
          "Expected Error: boom { [cause]: TypeError: inner } to be 1",
        ],
        ["enumerable cause", "const e = boom(); e.cause = 'c'; expect(e).toBe(1);", "Expected Error: boom { cause: 'c' } to be 1"],
        ["enumerable cause getter", "expect(hiding('cause')).toBe(1);", "Expected Error: boom { cause: [Getter] } to be 1"],
        ["enumerable errors getter", "expect(hiding('errors')).toBe(1);", "Expected Error: boom { errors: [Getter] } to be 1"],
        ["inherited cause", "expect(new Inherits('boom')).toBe(1);", "Expected Error: boom to be 1"],
        [
          "AggregateError",
          "expect(new AggregateError([new Error('a'), new TypeError('b')], 'many')).toBe(1);",
          "Expected AggregateError: many { [errors]: [ Error: a, TypeError: b ] } to be 1",
        ],
        ["DOMException", "expect(new DOMException('m', 'AbortError')).toBe(1);", "Expected AbortError: m to be 1"],
        ["name not a string", "const e = boom(); e.name = 42; expect(e).toBe(1);", "Expected Error: boom { name: 42 } to be 1"],
        ["message not a string, named error", "const e = new TypeError('boom'); e.message = 7; expect(e).toBe(1);", "Expected TypeError { message: 7 } to be 1"],
        ["message not a string", "const e = boom(); e.message = 7; expect(e).toBe(1);", "Expected Error { message: 7 } to be 1"],
        [
          "no name and no message",
          "expect(Object.setPrototypeOf(new Error(), null)).toBe(1);",
          "TypeError: Cannot read properties of undefined (reading 'length')",
        ],
        ["name getter throws", "expect(throwing('name')).toBe(1);", "RangeError: name getter"],
        ["message getter throws", "expect(throwing('message')).toBe(1);", "RangeError: message getter"],
        [
          "getters throw, nested",
          "expect({ e: throwing('name'), list: [throwing('message')] }).toBe(1);",
          "RangeError: name getter",
        ],
        ["cause getter throws", "expect(throwing('cause')).toBe(1);", "RangeError: cause getter"],
        ["errors getter throws", "expect(throwing('errors')).toBe(1);", "RangeError: errors getter"],
        [
          "enumerable getter throws",
          "expect(Object.defineProperty(withCode(1), 'broken', { enumerable: true, get() { throw new RangeError('broken getter'); } })).toBe(1);",
          "RangeError: broken getter",
        ],
        ["enumerable name getter throws", "expect(throwing('name', true)).toBe(1);", "RangeError: name getter"],
        [
          "revoked proxy as a cause",
          "expect(new Error('boom', { cause: revoked() })).toBe(1);",
          // Vitest's first read of the cause is a pretty-format plugin's test of $$typeof, whose trap is get; this
          // library makes no plugin test, and its first read is the prototype ErrorPlugin's instanceof walks
          "TypeError: Cannot perform 'getPrototypeOf' on a proxy that has been revoked",
        ],
        [
          "revoked proxy and getter as properties",
          "expect(Object.assign(withCode(1), { held: revoked(), inner: { get a() { throw new RangeError('a getter'); } } })).toBe(1);",
          // V8 names the step Object.prototype.toString, this engine the IsArray inside it
          "TypeError: Cannot perform 'IsArray' on a proxy that has been revoked",
        ],
        ["enumerable stack", "expect(Object.defineProperty(boom(), 'stack', { value: 'S', enumerable: true })).toBe(1);", "Expected Error: boom to be 1"],
        ["message of two lines", "expect({ e: new Error('a\\nb') }).toBe(1);", "Expected { e: Error: a\nb } to be 1"],
        ["not an error", "expect(Object.create(Error.prototype)).toBe(1);", "Expected {} to be 1"],
      ]],
      ["thrown", [
        [
          "toThrow, instance",
          "expect(() => { throw withCode(1); }).toThrow(withCode(2));",
          "Expected the function to throw Error: boom { code: 2 } but it threw: Error: boom { code: 1 }",
        ],
        ["toThrow, no message", "expect(() => { throw new Error(); }).toThrow(TypeError);", "Expected the function to throw TypeError but it threw: Error"],
        [
          "toThrow, name getter throws",
          "expect(() => { throw throwing('name'); }).toThrow(TypeError);",
          "RangeError: name getter",
        ],
        [
          "not.toThrow, message getter throws",
          "expect(() => { throw throwing('message'); }).not.toThrow();",
          "RangeError: message getter",
        ],
        [
          "not.toThrow, own name",
          "expect(() => { throw new Named('boom'); }).not.toThrow();",
          "Expected the function not to throw an exception but it threw: ValidationFailure: boom",
        ],
        [
          "not.toThrow, enumerable getter throws",
          "expect(() => { throw throwing('code', true); }).not.toThrow();",
          "Expected the function not to throw an exception but it threw: Error: boom { code: [Getter] }",
        ],
        [
          "not.toThrow, enumerable cause getter throws",
          "expect(() => { throw throwing('cause', true); }).not.toThrow();",
          "Expected the function not to throw an exception but it threw: Error: boom { cause: [Getter] }",
        ],
        [
          "toThrow, object holding an error",
          "expect(() => { throw { e: boom() }; }).toThrow(TypeError);",
          "Expected the function to throw TypeError but it threw: { e: Error: boom }",
        ],
        [
          "toThrow, object with a name and message",
          "expect(() => { throw { name: 'X', message: 'y' }; }).toThrow(TypeError);",
          "Expected the function to throw TypeError but it threw: X: y",
        ],
        [
          "toThrow, object whose name getter throws",
          "expect(() => { throw new Thing(); }).toThrow(TypeError);",
          "Expected the function to throw TypeError but it threw: {}",
        ],
        [
          "rejects.toThrow",
          "await expect(Promise.reject(withCode(1))).rejects.toThrow(withCode(2));",
          "Expected the rejected promise to throw Error: boom { code: 2 } but it threw: Error: boom { code: 1 }",
        ],
        ["toBeInstanceOf", "expect(withCode(42)).toBeInstanceOf(TypeError);", "Expected Error: boom { code: 42 } to be an instance of TypeError"],
        ["toBeInstanceOf, name getter throws", "expect(throwing('name')).toBeInstanceOf(TypeError);", "RangeError: name getter"],
        [
          "toBeInstanceOf, object whose name getter throws",
          "expect(new Thing()).toBeInstanceOf(TypeError);",
          "Expected Thing{} to be an instance of TypeError",
        ],
        ["returned rejection", "return Promise.reject(withCode(1));", "Promise rejected: Error: boom { code: 1 }"],
        ["returned rejection, subclass", "return Promise.reject(withCode(1, new MyError('boom')));", "Promise rejected: MyError: boom { code: 1 }"],
        ["returned rejection, subclass with no message", "return Promise.reject(new MyError());", "Promise rejected: MyError"],
        ["returned rejection, own name", "return Promise.reject(new Named('boom'));", "Promise rejected: ValidationFailure: boom"],
        ["returned rejection, name getter throws", "return Promise.reject(throwing('name'));", "Promise rejected: Error: boom"],
        ["returned rejection, enumerable getter throws", "return Promise.reject(throwing('code', true));", "Promise rejected: Error: boom { code: [Getter] }"],
        [
          "returned rejection, subclass with a message that is not a string",
          "const e = new MyError('boom'); e.message = 7; return Promise.reject(e);",
          "Promise rejected: Error { message: 7 }",
        ],
        ["thrown object holding an error", "throw { e: boom() };", "{ e: Error: boom }"],
        // an asymmetric matcher inside a value prints as it does on its own, a sample included
        ["thrown object holding a matcher", "throw { n: expect.any(Number) };", "{ n: Any<Number> }"],
        ["returned rejection holding a matcher", "return Promise.reject([expect.stringContaining('x')]);", 'Promise rejected: [ StringContaining "x" ]'],
        // a failed assertion is told by its prototype chain: a Symbol.hasInstance a script puts on its class (once,
        // for the runner's check) leaves it reported by its message
        [
          "failure whose class answers instanceof",
          "let e; try { expect(1).toBe(2); } catch (x) { e = x; } Object.defineProperty(e.constructor, Symbol.hasInstance, { configurable: true, value() { delete e.constructor[Symbol.hasInstance]; return false; } }); throw e;",
          "Expected 1 to be 2",
        ],
      ]],
    ];
    const errorSrc = join(tmp, "error-values.test.js");
    writeFileSync(
      errorSrc,
      [
        ...errorPrelude,
        ...errorSuites.flatMap(([suite, cases]) => [
          `describe('${suite}', () => {`,
          ...cases.map(
            ([name, body]) => `  test('${name}', ${body.includes("await ") ? "async " : ""}() => { ${body} });`,
          ),
          "});",
        ]),
        // A hook's failure is reported on the test it stopped, and a test.each
        // title prints a row's value, both through the same code.
        "describe('hook', () => {",
        "  beforeEach(() => { throw withCode(1); });",
        "  test('before each', () => {});",
        "});",
        "describe('each', () => {",
        "  test.each([[boom()]])('row %s', () => { expect(1).toBe(2); });",
        "  test.each([{ e: new TypeError('bad') }])('named $e', () => { expect(1).toBe(2); });",
        "  test.each([[{ n: expect.any(Number) }]])('matcher %s', () => { expect(1).toBe(2); });",
        "  test.each([[new Set([expect.closeTo(1)])]])('matcher %o', () => { expect(1).toBe(2); });",
        "  test.each([{ m: { n: expect.anything() } }])('named matcher $m', () => { expect(1).toBe(2); });",
        // a title prints a matcher's sample, as Vitest's title does
        "  test.each([[{ s: expect.stringContaining('x') }]])('sample %s', () => { expect(1).toBe(2); });",
        "  test.each([[[expect.arrayContaining([1])]]])('sample %o', () => { expect(1).toBe(2); });",
        "  test.each([{ m: expect.toBeOneOf([1]) }])('named sample $m', () => { expect(1).toBe(2); });",
        // a function, as Vitest's title prints it: its source text under %s, by its name under the others (#3414)
        "  const save = { save() {} }.save;",
        "  test.each([[save]])('fn %s', () => { expect(1).toBe(2); });",
        "  test.each([[class Foo {}]])('fn %o', () => { expect(1).toBe(2); });",
        "  test.each([[{ a: save }]])('fn %O', () => { expect(1).toBe(2); });",
        "  test.each([[Object.assign({ wp() {} }.wp, { x: 1 })]])('fn %o', () => { expect(1).toBe(2); });",
        "  test.each([[save]])('fn %j', () => { expect(1).toBe(2); });",
        "  test.each([{ v: [() => 1][0] }])('named fn $v', () => { expect(1).toBe(2); });",
        "  test.each([[mock()]])('mock %s', () => { expect(1).toBe(2); });",
        "  test.each([{ m: mock() }])('named mock $m', () => { expect(1).toBe(2); });",
        // as Vitest's title: %s joins an array and prints -0 and 12n, a placeholder past the last value prints
        // undefined, a value past the last placeholder is dropped, and %% takes a value, printed after the % (#3450)
        "  test.each([[[1, [2, 3]]]])('array %s', () => { expect(1).toBe(2); });",
        "  test.each([[new Map([[1, { a: 2 }]])]])('map %s', () => { expect(1).toBe(2); });",
        "  test.each([[{ get g() { return 7; } }]])('getter %o', () => { expect(1).toBe(2); });",
        "  test.each([[-0, 12n]])('zero %s %s', () => { expect(1).toBe(2); });",
        "  test.each([[1]])('fewer %s %s', () => { expect(1).toBe(2); });",
        "  test.each([[1, 2]])('more %s', () => { expect(1).toBe(2); });",
        "  test.each([[1]])('pct %% %c%s', () => { expect(1).toBe(2); });",
        // %d of a symbol, $0, and values loupe names by their kind; a string under %o, $name and a tagged template is
        // quoted, and $name cuts an object as chai's message does
        "  test.each([[Symbol('s')]])('sym %d', () => { expect(1).toBe(2); });",
        "  test.each([[1, 2]])('dollar0 $0 $1', () => { expect(1).toBe(2); });",
        "  test.each([[new Date(0)]])('dateo %o', () => { expect(1).toBe(2); });",
        "  test.each([[/a+/g]])('re %s', () => { expect(1).toBe(2); });",
        "  test.each([[Object(1), Object('x')]])('boxed %s %o', () => { expect(1).toBe(2); });",
        "  test.each([[new Uint8Array([1, 2]), new Uint8Array([1, 2])]])('ta %s %o', () => { expect(1).toBe(2); });",
        "  test.each([[Promise.resolve(1)]])('pr %o', () => { expect(1).toBe(2); });",
        "  test.each([[new (class K { a = 1; })()]])('clss %o', () => { expect(1).toBe(2); });",
        "  test.each([{ v: { a: 1, b: 2, c: 3, d: 4, e: 5, f: 6, g: 7, h: 8 } }])('manyname $v', () => { expect(1).toBe(2); });",
        "  test.each([['a b']])('str %o', () => { expect(1).toBe(2); });",
        "  test.each`v\n    ${'a b'}`('tagged $v', () => { expect(1).toBe(2); });",
        "  test.each([[1], [2]])('idx %# %$', () => { expect(1).toBe(2); });",
        "  test.each([[-0, -0]])('negzero %f %i', () => { expect(1).toBe(2); });",
        "});",
        "describe.each([[{ save() {} }.save]])('suite %o', () => { test('in it', () => { expect(1).toBe(2); }); });",
        "",
      ].join("\n"),
    );
    const failedTestsOf = (file: string, ...flags: string[]): string[] => {
      const proc = spawnSync(
        [resolve(TESTRUNNER), "-P", file, "--no-progress", "--output=compact-json", ...flags],
        { stdout: "pipe", stderr: "pipe" },
      );
      return JSON.parse(proc.stdout.toString()).files[0].failedTests;
    };
    // an error other than an assertion's is reported with its stack, which names a temporary path
    const withoutStack = (text: string | undefined) => text?.replace(/\n {4}at [^\n]*/g, "");
    const expectFailures = (got: string[], want: string[]) => {
      for (let i = 0; i < want.length; i++) {
        if (withoutStack(got[i]) !== want[i])
          throw new Error(`TestRunner should report ${JSON.stringify(want[i])}, got: ${JSON.stringify(got[i])}`);
      }
      if (got.length !== want.length)
        throw new Error(`TestRunner should report ${want.length} failures, got ${got.length}: ${JSON.stringify(got)}`);
    };
    expectFailures(failedTestsOf(errorSrc), [
      ...errorSuites.flatMap(([suite, cases]) =>
        cases.map(([name, , message]) => `Test "${name}" in suite "${suite}": ${message}`),
      ),
      'Test "before each" in suite "hook": Callback threw an exception: Error: boom { code: 1 }',
      'Test "row Error: boom" in suite "each": Expected 1 to be 2',
      'Test "named TypeError: bad" in suite "each": Expected 1 to be 2',
      'Test "matcher { n: Any<Number> }" in suite "each": Expected 1 to be 2',
      'Test "matcher Set{ NumberCloseTo 1 (2 digits) }" in suite "each": Expected 1 to be 2',
      'Test "named matcher { n: Anything }" in suite "each": Expected 1 to be 2',
      'Test "sample { s: StringContaining \"x\" }" in suite "each": Expected 1 to be 2',
      'Test "sample [ ArrayContaining [1] ]" in suite "each": Expected 1 to be 2',
      'Test "named sample toBeOneOf<Array [\n  1,\n]>" in suite "each": Expected 1 to be 2',
      'Test "fn save() {}" in suite "each": Expected 1 to be 2',
      'Test "fn [Function Foo]" in suite "each": Expected 1 to be 2',
      'Test "fn { a: [Function save] }" in suite "each": Expected 1 to be 2',
      'Test "fn [Function wp]" in suite "each": Expected 1 to be 2',
      'Test "fn undefined" in suite "each": Expected 1 to be 2',
      'Test "named fn [Function]" in suite "each": Expected 1 to be 2',
      'Test "mock function Mock() { [native code] }" in suite "each": Expected 1 to be 2',
      'Test "named mock [Function Mock]" in suite "each": Expected 1 to be 2',
      'Test "array 1,2,3" in suite "each": Expected 1 to be 2',
      'Test "map Map{ 1 => { a: 2 } }" in suite "each": Expected 1 to be 2',
      'Test "getter { g: 7 }" in suite "each": Expected 1 to be 2',
      'Test "zero -0 12n" in suite "each": Expected 1 to be 2',
      'Test "fewer 1 undefined" in suite "each": Expected 1 to be 2',
      'Test "more 1" in suite "each": Expected 1 to be 2',
      'Test "pct % 1 undefined" in suite "each": Expected 1 to be 2',
      'Test "sym NaN" in suite "each": Expected 1 to be 2',
      'Test "dollar0 1 2" in suite "each": Expected 1 to be 2',
      'Test "dateo 1970-01-01T00:00:00.000Z" in suite "each": Expected 1 to be 2',
      'Test "re /a+/g" in suite "each": Expected 1 to be 2',
      'Test "boxed 1 \'x\'" in suite "each": Expected 1 to be 2',
      'Test "ta 1,2 Uint8Array[ 1, 2 ]" in suite "each": Expected 1 to be 2',
      'Test "pr Promise{…}" in suite "each": Expected 1 to be 2',
      'Test "clss K{ a: 1 }" in suite "each": Expected 1 to be 2',
      'Test "manyname { a: 1, b: 2, c: 3, d: 4, e: 5, …(3) }" in suite "each": Expected 1 to be 2',
      'Test "str \'a b\'" in suite "each": Expected 1 to be 2',
      'Test "tagged \'a b\'" in suite "each": Expected 1 to be 2',
      'Test "idx 0 1" in suite "each": Expected 1 to be 2',
      'Test "idx 1 2" in suite "each": Expected 1 to be 2',
      'Test "negzero -0 0" in suite "each": Expected 1 to be 2',
      'Test "in it" in suite "suite [Function save]": Expected 1 to be 2',
    ]);
    // console.log prints in util.inspect's shapes: an object by its class's
    // name (#3493) and its own enumerable properties, of which an asymmetric
    // matcher has none. Only the
    // test library's display, which messages and titles use, names a matcher,
    // also while a getter of a matcher's sample, which the matcher reads as
    // Vitest's message reads it, calls console.log. The message prints the
    // sample without calling the getter.
    const consoleMatcherSrc = join(tmp, "console-matcher.test.js");
    writeFileSync(
      consoleMatcherSrc,
      [
        "test('log', () => {",
        "  console.log({ n: expect.any(Number) });",
        "  console.log({ s: expect.stringContaining('x'), r: expect.stringMatching(/x/), a: expect.arrayContaining([1]), o: expect.objectContaining({ k: 1 }), b: expect.toBeOneOf([1]) });",
        "  const logging = expect.objectContaining({ get g() { console.log([expect.any(Number)]); return 1; } });",
        "  let message;",
        "  try { expect(2).toEqual(logging); } catch (e) { message = e.message; }",
        "  expect(message).toBe('Expected 2 to equal ObjectContaining {\"g\": [Getter]}');",
        "});",
        "",
      ].join("\n"),
    );
    const consoleMatcher = spawnSync([resolve(TESTRUNNER), "-P", consoleMatcherSrc, "--no-progress"], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const consoleMatcherOut = consoleMatcher.stdout.toString();
    if (consoleMatcher.exitCode !== 0 || !containsLine(consoleMatcherOut, "{ n: AsymmetricMatcher {} }") ||
        !containsLine(consoleMatcherOut, "[ AsymmetricMatcher {} ]") ||
        !containsLine(consoleMatcherOut, "{ s: AsymmetricMatcher {}, r: AsymmetricMatcher {}, a: AsymmetricMatcher {}, o: AsymmetricMatcher {}, b: AsymmetricMatcher {} }"))
      throw new Error(`console.log should print a matcher as its class without properties, got exit ${consoleMatcher.exitCode}: ${consoleMatcherOut}`);
    // At the inspection depth an error keeps its name and message and drops the
    // braces, as an object there prints "[Object]".
    const errorDepthSrc = join(tmp, "error-depth.test.js");
    writeFileSync(
      errorDepthSrc,
      "test('depth', () => { expect({ e: Object.assign(new Error('boom'), { code: 42 }) }).toBe(1); });\n",
    );
    expectFailures(failedTestsOf(errorDepthSrc, "--inspect-depth=1"), [
      'Test "depth": Expected { e: Error: boom } to be 1',
    ]);
    // A matcher's sample stops at the inspection depth where a plain value in
    // its place would, and a matcher at that depth prints as an object there.
    const matcherDepthSrc = join(tmp, "matcher-depth.test.js");
    writeFileSync(
      matcherDepthSrc,
      [
        "test('top', () => { expect([1]).toEqual(expect.arrayContaining([[2]])); });",
        "test('nested', () => { expect({ s: 1 }).toEqual({ s: expect.objectContaining({ k: [2] }) }); });",
        "",
      ].join("\n"),
    );
    expectFailures(failedTestsOf(matcherDepthSrc, "--inspect-depth=1"), [
      'Test "top": Expected [ 1 ] to equal ArrayContaining [[Array]]',
      'Test "nested": Expected { s: 1 } to equal { s: [Object] }',
    ]);
    // A test's report prints a getter in a matcher's sample as [Getter]
    // without calling it, as every message prints a sample (ADR 0334), in
    // each place the matcher is printed and in every test's report.
    const matcherReportSrc = join(tmp, "matcher-report.test.js");
    writeFileSync(
      matcherReportSrc,
      [
        "const sample = [1];",
        "let reads = 0;",
        "Object.defineProperty(sample, 1, { enumerable: true, get: () => ++reads });",
        "const m = expect.arrayContaining(sample);",
        "test('first', () => { throw [m, m]; });",
        "test('second', () => { throw [m, m]; });",
        "",
      ].join("\n"),
    );
    expectFailures(failedTestsOf(matcherReportSrc), [
      'Test "first": [ ArrayContaining [1, [Getter]], ArrayContaining [1, [Getter]] ]',
      'Test "second": [ ArrayContaining [1, [Getter]], ArrayContaining [1, [Getter]] ]',
    ]);
    // Each failure the runner reports is a message of its own: a hook's failure
    // after the test's prints the sample as it is then.
    const matcherHookSrc = join(tmp, "matcher-hook.test.js");
    writeFileSync(
      matcherHookSrc,
      [
        "const sample = [1];",
        "const m = expect.arrayContaining(sample);",
        "afterEach(() => { sample.push(2); throw m; });",
        "test('throws', () => { throw m; });",
        "",
      ].join("\n"),
    );
    const matcherHook = spawnSync([resolve(TESTRUNNER), "-P", matcherHookSrc, "--no-progress"], { stdout: "pipe", stderr: "pipe" });
    const matcherHookOut = matcherHook.stdout.toString();
    if (
      !containsLine(matcherHookOut, "    \u274C throws: ArrayContaining [1]") ||
      !containsLine(matcherHookOut, "    \u274C throws: Callback threw an exception: ArrayContaining [1, 2]")
    )
      throw new Error(`a hook's failure should print the sample as it is then, got: ${matcherHookOut}`);
    // A thrown or rejected matcher is reported by its text: a stack, name,
    // message or constructor a script puts on the matchers' prototype is not read.
    const matcherForgedSrc = join(tmp, "matcher-forged.test.js");
    writeFileSync(
      matcherForgedSrc,
      [
        "const m = expect.arrayContaining([1]);",
        "const forge = (values) => { for (const [k, v] of Object.entries(values)) Object.defineProperty(Object.getPrototypeOf(m), k, { configurable: true, value: v }); };",
        "test('thrown', () => { forge({ stack: 'forged stack' }); throw m; });",
        "test('rejected', () => { forge({ name: 'Error', message: 'forged', constructor: class Forged {} }); return Promise.reject(m); });",
        // a name inherited from Error.prototype would make a rejected error's class name its report
        "test('inherited', () => { const p = Object.getPrototypeOf(m); delete p.name; delete p.message; Object.setPrototypeOf(p, Error.prototype); return Promise.reject(m); });",
        "",
      ].join("\n"),
    );
    expectFailures(failedTestsOf(matcherForgedSrc), [
      'Test "thrown": ArrayContaining [1]',
      'Test "rejected": Promise rejected: ArrayContaining [1]',
      'Test "inherited": Promise rejected: ArrayContaining [1]',
    ]);
    // A failed afterAll reports outside any test, so the next test's message
    // prints the matcher's sample as it is then, not as the hook printed it.
    const matcherAfterAllSrc = join(tmp, "matcher-after-all.test.js");
    writeFileSync(
      matcherAfterAllSrc,
      [
        "const sample = [1];",
        "const m = expect.arrayContaining(sample);",
        "describe('a', () => { test('x', () => {}); afterAll(() => { throw m; }); });",
        "test('t', () => { sample.push(2); expect(0).toEqual(m); });",
        "",
      ].join("\n"),
    );
    expectFailures(failedTestsOf(matcherAfterAllSrc), [
      'Hook "afterAll" in suite "a" failed: Callback threw an exception: ArrayContaining [1]',
      'Test "t": Expected 0 to equal ArrayContaining [1, 2]',
    ]);
    // A hook's thrown value with a getter that throws, under a string or a
    // symbol key, prints the getter as [Getter] without calling it: each
    // failure is recorded and the file goes on, as in Vitest.
    for (const key of ["b", "[s]"]) {
      const unprintableSrc = join(tmp, `unprintable-${key === "b" ? "string" : "symbol"}.test.js`);
      writeFileSync(
        unprintableSrc,
        [
          "const s = Symbol('s');",
          `describe('d', () => { afterEach(() => { throw { a: 1, get ${key}() { throw new Error('getter'); } }; }); test('one', () => {}); test('two', () => {}); });`,
          "test('after', () => { expect(1).toBe(2); });",
          "",
        ].join("\n"),
      );
      const printed = key === "b" ? "{ a: 1, b: [Getter] }" : "{ a: 1, [Symbol(s)]: [Getter] }";
      expectFailures(failedTestsOf(unprintableSrc), [
        `Test "one" in suite "d": Callback threw an exception: ${printed}`,
        `Test "two" in suite "d": Callback threw an exception: ${printed}`,
        'Test "after": Expected 1 to be 2',
      ]);
    }
    // A test.each title is part of the key an external snapshot is stored
    // under, so a title that printed an error as "{}" stored its snapshot under
    // that text. The title now names the error: under CI, which writes no
    // snapshot, the stored entry is obsolete and the new key is missing, and
    // --update-snapshots moves the file to the new key. A title that printed -0
    // as 0 moves the same way (#3450).
    const titleSnapSrc = join(tmp, "error-title-snapshot.test.js");
    const titleSnap = join(tmp, "__snapshots__", "error-title-snapshot.test.js.snap");
    const snapHeader = "// Vitest Snapshot v1, https://vitest.dev/guide/snapshot.html\n\n";
    writeFileSync(
      titleSnapSrc,
      "test.each([[new Error('boom')]])('row %s', (e) => { expect(e.message).toMatchSnapshot(); });\n" +
        "test.each([[-0]])('zero %s', (z) => { expect(Object.is(z, -0)).toMatchSnapshot(); });\n",
    );
    mkdirSync(join(tmp, "__snapshots__"), { recursive: true });
    writeFileSync(titleSnap, `${snapHeader}exports[\`row {} 1\`] = \`"boom"\`;\n\nexports[\`zero 0 1\`] = \`true\`;\n`);
    const titleSnapRun = (...flags: string[]) =>
      spawnSync([resolve(TESTRUNNER), "-P", titleSnapSrc, "--no-progress", "--output=compact-json", ...flags], {
        stdout: "pipe",
        stderr: "pipe",
        env: { ...process.env, CI: "1" },
      });
    const titleSnapCi = titleSnapRun();
    if (titleSnapCi.exitCode !== 1)
      throw new Error(`a snapshot stored under the old title should fail under CI, got exit ${titleSnapCi.exitCode}: ${titleSnapCi.stdout}${titleSnapCi.stderr}`);
    // the obsolete entries come in the order of the runner's key map, which
    // differs between platforms, so they are compared sorted
    const titleSnapFailed: string[] = JSON.parse(titleSnapCi.stdout.toString()).files[0].failedTests;
    expectFailures([...titleSnapFailed.slice(0, 2), ...titleSnapFailed.slice(2).sort()], [
      'Test "row Error: boom": Snapshot `row Error: boom 1` is missing',
      'Test "zero -0": Snapshot `zero -0 1` is missing',
      "Obsolete snapshot: row {} 1",
      "Obsolete snapshot: zero 0 1",
    ]);
    if (titleSnapFailed.length !== 4)
      throw new Error(`TestRunner should report 4 failures, got: ${JSON.stringify(titleSnapFailed)}`);
    const titleSnapUpdate = titleSnapRun("--update-snapshots");
    const titleSnapUpdated = normalizeLineEndings(readFileSync(titleSnap, "utf-8"));
    if (titleSnapUpdate.exitCode !== 0 || titleSnapUpdated !== `${snapHeader}exports[\`row Error: boom 1\`] = \`"boom"\`;\n\nexports[\`zero -0 1\`] = \`true\`;\n`)
      throw new Error(`--update-snapshots should move the snapshot to the new title, got exit ${titleSnapUpdate.exitCode} and: ${titleSnapUpdated}`);
    // A title's %s prints a function with String(), which throws on a revoked
    // proxy, so registering the test fails the file, as in Vitest (#3450).
    const revokedTitleSrc = join(tmp, "revoked-title.test.js");
    writeFileSync(
      revokedTitleSrc,
      [
        "const revocable = Proxy.revocable({ save() {} }.save, {}); revocable.revoke();",
        "test.each([[revocable.proxy]])('revoked %s', () => {});",
        "test('after', () => {});",
        "",
      ].join("\n"),
    );
    const revokedTitle = failedTestsOf(revokedTitleSrc);
    if (revokedTitle.length !== 1 || !revokedTitle[0].endsWith(": TypeError: Cannot perform 'get' on a proxy that has been revoked"))
      throw new Error(`a title that cannot print a revoked proxy should fail the file, got: ${JSON.stringify(revokedTitle)}`);
    // A toString that throws under %s, or a getter that throws under %o, fails the file the same way, from
    // describe.each too.
    for (const [each, row, title, thrown] of [
      ["test.each", "{ toString() { throw new RangeError('ts boom'); } }", "ts %s", "RangeError: ts boom"],
      ["test.each", "{ get g() { throw new RangeError('g boom'); } }", "g %o", "RangeError: g boom"],
      ["describe.each", "{ get g() { throw new RangeError('dg boom'); } }", "dg %o", "RangeError: dg boom"],
    ]) {
      const throwingTitleSrc = join(tmp, "throwing-title.test.js");
      const body = each === "describe.each" ? "() => { test('t', () => {}); }" : "() => {}";
      writeFileSync(throwingTitleSrc, `${each}([[${row}]])('${title}', ${body});\ntest('after', () => {});\n`);
      const throwingTitle = failedTestsOf(throwingTitleSrc).map(withoutStack);
      if (throwingTitle.length !== 1 || !throwingTitle[0]?.endsWith(`: ${thrown}`))
        throw new Error(`a title whose value throws ${thrown} should fail the file, got: ${JSON.stringify(throwingTitle)}`);
    }
    // The runner reads a failed assertion's values to report it, as Vitest's
    // runner does to print its diff, so a getter that throws on one of those
    // reads makes the test report that error, as in Vitest. A getter that
    // throws inside the diff toHaveBeenCalledWith prints for each call is
    // caught there, as Vitest's diff catches it, so that test reports the
    // assertion (#3263); each report is compared by its first line. afterEach runs after
    // each test; under Vitest the error a runner's read throws escapes its
    // handler and skips afterEach for that test.
    const replacedSrc = join(tmp, "replaced-failure.test.js");
    writeFileSync(
      replacedSrc,
      [
        "const counted = (at, label) => {",
        "  let n = 0;",
        "  return { get v() { n += 1; if (n === at) throw new Error(label); return 1; } };",
        "};",
        "let afterEachRan = 0;",
        "afterEach(() => { afterEachRan += 1; });",
        "test('fourth read', () => { expect(counted(4, 'fourth read')).toEqual({ v: 2 }); });",
        "test('thrown getter', () => {",
        "  expect(() => { throw { get message() { throw new Error('getter boom'); } }; }).toThrow(TypeError);",
        "});",
        "test('rejects', async () => { await expect(Promise.reject(counted(4, 'async boom'))).rejects.toEqual({ v: 2 }); });",
        "test('second read', () => { expect(counted(2, 'second read')).toEqual({ v: 2 }); });",
        "test('called with', () => { const fn = mock(); fn(counted(3, 'call boom')); expect(fn).toHaveBeenCalledWith({ v: 2 }); });",
        "test('after each ran', () => { expect(afterEachRan).toBe(5); });",
        "",
      ].join("\n"),
    );
    expectFailures(
      failedTestsOf(replacedSrc).map((failure) => failure.split("\n")[0]),
      [
        'Test "fourth read": Error: fourth read',
        'Test "thrown getter": Error: getter boom',
        'Test "rejects": Promise rejected: Error: async boom',
        'Test "second read": Error: second read',
        'Test "called with": Expected mock to have been called with the specified arguments (1 call(s) recorded)',
      ],
    );

    // The reason a returned Promise rejected with is the whole failure report,
    // and an Error keeps "name" on its prototype and "message" non-enumerable,
    // so serializing the value reported `new Error("boom")` as "{}" — the one
    // shape a debugging session most needs named. A class extending Error
    // inherits Error.prototype.name, so its identity is read off the
    // constructor, while an explicitly assigned name still wins.
    const rejectionSrc = join(tmp, "rejection.test.js");
    writeFileSync(
      rejectionSrc,
      [
        "class MyErr extends Error {}",
        "class NamedErr extends Error {",
        "  constructor(message) { super(message); this.name = 'ValidationFailure'; }",
        "}",
        "class ProtoNamed extends Error {}",
        "ProtoNamed.prototype.name = 'ProtoAssigned';",
        // An explicit prototype name that happens to spell "Error" is still
        // the author's answer, so the constructor name must not displace it.
        "class ProtoErrorNamed extends Error {}",
        "ProtoErrorNamed.prototype.name = 'Error';",
        'test("plain error", () => Promise.reject(new Error("boom")));',
        'test("subclass error", () => Promise.reject(new MyErr("boom")));',
        'test("named subclass error", () => Promise.reject(new NamedErr("boom")));',
        'test("prototype-named subclass error", () => Promise.reject(new ProtoNamed("boom")));',
        'test("prototype-named Error subclass", () => Promise.reject(new ProtoErrorNamed("boom")));',
        'test("native error", () => Promise.reject(new TypeError("bad")));',
        'test("plain object", () => Promise.reject({ code: 42 }));',
        'test("message only", () => Promise.reject({ message: "hi" }));',
        "",
      ].join("\n"),
    );
    const rejection = await $`${TESTRUNNER} ${rejectionSrc} --no-progress 2>&1`.nothrow();
    const rejectionOut = rejection.text();
    for (const expected of [
      "Returned Promise rejected: Error: boom",
      "Returned Promise rejected: MyErr: boom",
      "Returned Promise rejected: ValidationFailure: boom",
      "Returned Promise rejected: ProtoAssigned: boom",
      "Returned Promise rejected: TypeError: bad",
      "Returned Promise rejected: { code: 42 }",
      "Returned Promise rejected: { message: 'hi' }",
    ]) {
      if (!rejectionOut.includes(expected))
        throw new Error(
          `TestRunner should report "${expected}", got: ${rejectionOut}`,
        );
    }
    // ProtoErrorNamed spells its prototype name "Error" on purpose, which
    // reads identically to the inherited default; only the absence of the
    // constructor name tells the two apart.
    if (rejectionOut.includes("ProtoErrorNamed: boom"))
      throw new Error(
        `TestRunner must keep an explicitly assigned "Error" prototype name, got: ${rejectionOut}`,
      );

    // Every member the shim does not implement must keep throwing by name. The
    // contract is what tells a suite author which member to work around, so
    // silently degrading one to a no-op is worse than not having it.
    const unsupported: Array<[string, string]> = [
      ["vi.hoisted(() => ({}))", "vi.hoisted is not supported"],
      ["vi.importMock('./x.js')", "vi.importMock is not supported"],
      ["vi.setConfig({})", "vi.setConfig is not supported"],
      // The fake-timer family is implemented, but three of its members are not
      // and must keep saying so by name rather than becoming absent properties:
      // no requestAnimationFrame, no process.nextTick, and no real elapsed time
      // for an auto-advancing clock to track. `setTimerTickMode("manual")` is
      // accepted — it names the only behaviour there is — so the unsupported
      // case has to ask for one of the others.
      [
        "vi.advanceTimersToNextFrame()",
        "vi.advanceTimersToNextFrame is not supported",
      ],
      ["vi.runAllTicks()", "vi.runAllTicks is not supported"],
      [
        "vi.setTimerTickMode('interval')",
        "vi.setTimerTickMode is not supported",
      ],
      ["vi.importActual('./x.js')", "vi.importActual is not supported"],
      ["vi.resetModules()", "vi.resetModules is not supported"],
      ["vi.doMock('./x.js')", "vi.doMock is not supported"],
    ];
    const shimSrc = join(tmp, "shim.test.js");
    writeFileSync(
      shimSrc,
      [
        'import { vi } from "vitest";',
        'describe("unsupported", () => {',
        ...unsupported.map(
          ([call], index) =>
            `  test("case ${index}", () => { try { ${call}; console.log("NO-THROW ${index}"); } catch (e) { console.log("THREW ${index}: " + e.message); } });`,
        ),
        "});",
        "",
      ].join("\n"),
    );
    const shim = await $`${TESTRUNNER} ${shimSrc} --source-type=module --no-progress 2>&1`.nothrow();
    const shimOut = shim.text();
    unsupported.forEach(([call, message], index) => {
      if (shimOut.includes(`NO-THROW ${index}`))
        throw new Error(`${call} must keep throwing its named error, got: ${shimOut}`);
      // The whole capture would pass the docs-link check as soon as any one
      // member carried the link, so each case is matched on its own line.
      const line = shimOut
        .split("\n")
        .find((entry) => entry.includes(`THREW ${index}: `));
      if (line === undefined || !line.includes(`THREW ${index}: ${message}`))
        throw new Error(`${call} should report "${message}", got: ${shimOut}`);
      if (!line.includes("docs/testing-api.md"))
        throw new Error(`${call} should point at the docs, got: ${line}`);
    });
  } finally {
    clean(tmp);
  }
}

// -- Runtime diagnostics (TestRunner) ------------------------------------------

// An uncaught runtime fault is reported by the runner, not by the suite, so the
// rendered diagnostic is only observable from outside: the named callee, a
// suggestion, a `--> file:line:column` header and a code frame, not a bare
// "Fatal error: TypeError: undefined is not a function".
console.log("Runtime diagnostics...");
{
  const tmp = mkdtemp("goccia-diagnostic-");
  try {
    const calleeSrc = join(tmp, "callee.test.js");
    writeFileSync(calleeSrc, ["const obj = {};", "obj.missingMethod();", ""].join("\n"));

    {
      const run = await $`${TESTRUNNER} ${calleeSrc} --no-progress 2>&1`.nothrow();
      const out = run.text();
      // A file whose top level throws is a failed file: the runner exits 1.
      if (run.exitCode !== 1)
        throw new Error(
          `TestRunner should exit 1 on an uncaught throw, got ${run.exitCode}: ${out}`,
        );
      for (const expected of [
        "TypeError: obj.missingMethod is not a function",
        "Suggestion: 'obj' is of type 'object' which does not have method 'missingMethod'",
        // The call is located at the method's name, where Node puts it.
        "callee.test.js:2:5",
        "2 | obj.missingMethod();",
      ]) {
        if (!out.includes(expected))
          throw new Error(
            `TestRunner should report "${expected}", got: ${out}`,
          );
      }
      if (out.includes("Fatal error"))
        throw new Error(
          `TestRunner must render a thrown value as a diagnostic, not a fatal error, got: ${out}`,
        );
    }

    // The code frame is read from a file, and the file it was read from used to
    // be the entry every time: a module that threw while evaluating produced a
    // header naming the module and an excerpt quoting whatever the entry file
    // happened to have at that line number.
    const dep = join(tmp, "dep.js");
    writeFileSync(
      dep,
      [
        "// dep filler 1",
        "// dep filler 2",
        "// dep filler 3",
        "// dep filler 4",
        "export const boom = (() => { throw new Error('dep exploded'); })();",
        "",
      ].join("\n"),
    );
    const entry = join(tmp, "entry.test.js");
    writeFileSync(
      entry,
      [
        "// entry filler 1",
        "// entry filler 2",
        "// entry filler 3",
        "// entry filler 4",
        "import { boom } from './dep.js';",
        "console.log(boom);",
        "",
      ].join("\n"),
    );

    {
      const run = await $`${TESTRUNNER} ${entry} --no-progress 2>&1`.nothrow();
      const out = run.text();
      if (run.exitCode !== 1)
        throw new Error(
          `TestRunner should exit 1 on a module that throws, got ${run.exitCode}: ${out}`,
        );
      if (!out.includes("Error: dep exploded"))
        throw new Error(`TestRunner should report the module's error, got: ${out}`);
      if (!out.includes("dep.js:5:"))
        throw new Error(`TestRunner should locate the fault in dep.js, got: ${out}`);
      if (!out.includes("throw new Error('dep exploded')"))
        throw new Error(
          `TestRunner should quote dep.js in the code frame, got: ${out}`,
        );
      if (out.includes("entry filler") || out.includes("import { boom }"))
        throw new Error(
          `TestRunner must not quote the entry file for a fault in dep.js, got: ${out}`,
        );
    }

    // A `new` before an unrelated throw must not drag its location onto the
    // throw: the constructor-site stamp is scoped to the construction, so
    // `m.missing.x` reports its own line.
    const precedingNewSrc = join(tmp, "preceding-new.test.js");
    writeFileSync(
      precedingNewSrc,
      [
        "const make = () => {",
        "  const m = new Map();",
        "  return m.missing.x;",
        "};",
        "make();",
        "",
      ].join("\n"),
    );
    {
      const run = await $`${TESTRUNNER} ${precedingNewSrc} --no-progress 2>&1`.nothrow();
      const out = run.text();
      if (!out.includes("preceding-new.test.js:3:"))
        throw new Error(
          `TestRunner should locate the fault at the m.missing.x line (3), not the new Map() line, got: ${out}`,
        );
      if (out.includes("preceding-new.test.js:2:"))
        throw new Error(
          `TestRunner leaked the new Map() location (line 2) onto a later throw, got: ${out}`,
        );
    }

    // A successful construct must not leave its constructor's position stamped
    // on the caller frame: a later native error reports its own line, not the
    // `new`'s. `new Map()` on line 1, `JSON.parse("{")` on line 2 — the syntax
    // error must locate to line 2.
    const constructSrc = join(tmp, "construct-stamp.test.js");
    writeFileSync(
      constructSrc,
      ['new Map();', 'JSON.parse("{");', ""].join("\n"),
    );
    {
      const run = await $`${TESTRUNNER} ${constructSrc} --no-progress 2>&1`.nothrow();
      const out = run.text();
      if (!out.includes("construct-stamp.test.js:2:"))
        throw new Error(
          `TestRunner should locate the JSON error at line 2 (JSON.parse), got: ${out}`,
        );
      if (out.includes("construct-stamp.test.js:1:"))
        throw new Error(
          `TestRunner leaked the new Map() position (line 1) onto the JSON error: ${out}`,
        );
    }

    // The automatic SuppressedError from a block+disposer double-throw carries
    // genuine provenance (built as an error object, not a bare object): it
    // renders as a "SuppressedError" diagnostic with a location.
    const suppSrc = join(tmp, "suppressed.test.js");
    writeFileSync(
      suppSrc,
      [
        "const run = () => {",
        '  { using d = { [Symbol.dispose]() { throw new Error("disposer boom"); } }; throw new Error("body boom"); }',
        "};",
        "run();",
        "",
      ].join("\n"),
    );
    {
      const run = await $`${TESTRUNNER} ${suppSrc} --no-progress 2>&1`.nothrow();
      const out = run.text();
      if (!out.includes("SuppressedError"))
        throw new Error(`TestRunner should report a SuppressedError, got: ${out}`);
      if (!out.includes("suppressed.test.js:"))
        throw new Error(
          `TestRunner should locate the SuppressedError, not print it bare, got: ${out}`,
        );
    }

    // A non-constructable super() reaches the class-construction machinery, not
    // the ordinary call guard, so its message/location parity is governed there
    // (a separate concern from these diagnostics). Pin only what this change
    // owns: it renders as a TypeError diagnostic rather than a bare
    // "Fatal error". Byte-level super() parity is tracked with the construction
    // path, not here.
    const superSrc = join(tmp, "super-call.test.js");
    writeFileSync(
      superSrc,
      [
        "class B extends null {",
        "  constructor() {",
        "    super();",
        "  }",
        "}",
        "new B();",
        "",
      ].join("\n"),
    );
    {
      const run = await $`${TESTRUNNER} ${superSrc} --no-progress 2>&1`.nothrow();
      const out = run.text();
      if (out.includes("Fatal error"))
        throw new Error(
          `TestRunner must render the super() fault as a diagnostic, not a fatal error, got: ${out}`,
        );
      if (!out.includes("TypeError"))
        throw new Error(
          `TestRunner should report a TypeError for a non-constructable super(), got: ${out}`,
        );
    }

    // Security: a code frame is rendered only from provenance the engine
    // recorded on a genuine error at creation, never from the thrown value's
    // guest-writable `stack` string. A forged `{ stack: "...at f (FILE:1:1)" }`
    // object carries no provenance, so no host opens FILE and no frame is shown.
    const secretPath = join(tmp, "SECRET_MUST_NOT_APPEAR.txt");
    const secretMarker = "TOP_SECRET_FILE_CONTENTS_LEAKED";
    writeFileSync(secretPath, `${secretMarker}\nline two of the secret file\n`);
    const attackSrc = join(tmp, "attack.test.js");
    // Point the forged frame at the secret file. If a host reads it, the marker
    // (its line 1) shows up in the rendered code frame.
    writeFileSync(
      attackSrc,
      [
        `const forged = { name: "Error", message: "forged", stack: "Error: forged\\n    at f (${secretPath.replace(/\\/g, "\\\\")}:1:1)" };`,
        "throw forged;",
        "",
      ].join("\n"),
    );
    {
      const run = await $`${TESTRUNNER} ${attackSrc} --no-progress 2>&1`.nothrow();
      const out = run.text();
      if (out.includes(secretMarker))
        throw new Error(
          `SECURITY: TestRunner read a file named by a thrown stack: ${out}`,
        );
      // Same attack through GocciaRunner and the bare loader. Sandbox mode, the
      // path that would otherwise bypass the sandbox.fs.path gate, is covered in
      // test-cli-apps.ts.
      for (const bin of [RUNNER, BARE]) {
        const run = await $`${bin} ${attackSrc} 2>&1`.nothrow();
        const out = run.text();
        if (out.includes(secretMarker))
          throw new Error(
            `SECURITY: ${bin} read a file named by a thrown stack: ${out}`,
          );
      }
    }

    // A frame naming a FIFO must not make any host block on open(); the registry
    // lookup misses and no filesystem call is made. Guard with a hard timeout so
    // a regression hangs the suite visibly rather than silently.
    if (process.platform !== "win32") {
      const fifoPath = join(tmp, "frame.fifo");
      const mk = await $`mkfifo ${fifoPath}`.nothrow();
      if (mk.exitCode === 0) {
        const fifoSrc = join(tmp, "fifo.test.js");
        writeFileSync(
          fifoSrc,
          [
            `const forged = { name: "Error", message: "f", stack: "Error: f\\n    at g (${fifoPath.replace(/\\/g, "\\\\")}:1:1)" };`,
            "throw forged;",
            "",
          ].join("\n"),
        );
        const proc = spawnSync(
          [TESTRUNNER, fifoSrc, "--no-progress"],

          { stdout: "pipe", stderr: "pipe", timeout: 20_000 },
        );
        // spawnSync kills a run that exceeds the timeout with a signal; a clean
        // exit means the diagnostic rendered without ever opening the FIFO.
        if (proc.signalCode)
          throw new Error(
            `SECURITY: TestRunner hung rendering a frame that names a FIFO (${proc.signalCode})`,
          );
      }
    }

    // Host-preload disclosure: a module the HOST preloaded (which the guest
    // never imported) must not be readable through a forged frame. The guest
    // never throws from it, so it is never a genuine error's provenance; the
    // forged object has none. The preloaded module's private source must not
    // appear.
    const preloadMarker = "HOST_PRELOAD_PRIVATE_SOURCE_MARKER";
    const preloadSrc = join(tmp, "preload.js");
    writeFileSync(
      preloadSrc,
      [
        `// ${preloadMarker}`,
        "export const hostValue = 42;",
        "",
      ].join("\n"),
    );
    const preloadAttack = join(tmp, "preload-attack.js");
    writeFileSync(
      preloadAttack,
      [
        `const forged = { name: "Error", message: "p", stack: "Error: p\\n    at f (${preloadSrc.replace(/\\/g, "\\\\")}:1:1)" };`,
        "throw forged;",
        "",
      ].join("\n"),
    );
    {
      const run = await $`${RUNNER} ${preloadAttack} --globals ${preloadSrc} 2>&1`.nothrow();
      const out = run.text();
      if (out.includes(preloadMarker))
        throw new Error(
          `SECURITY: Loader disclosed a host-preloaded module via a forged frame: ${out}`,
        );
    }

    // Cross-run stale disclosure: in one TestRunner invocation over two files,
    // file A loads a module carrying a secret; file B forges a frame naming that
    // module. Each file runs in its own engine scope, and B's forged object has
    // no provenance, so B must not surface A's module source.
    const staleMarker = "PRIOR_RUN_MODULE_SOURCE_MARKER";
    const staleDir = join(tmp, "stale");
    mkdirSync(staleDir, { recursive: true });
    writeFileSync(
      join(staleDir, "secret-mod.js"),
      [`// ${staleMarker}`, "export const v = 1;", ""].join("\n"),
    );
    writeFileSync(
      join(staleDir, "a.test.js"),
      ['import { v } from "./secret-mod.js";', "void v;", ""].join("\n"),
    );
    const secretModPath = join(staleDir, "secret-mod.js");
    writeFileSync(
      join(staleDir, "b.test.js"),
      [
        `const forged = { name: "Error", message: "b", stack: "Error: b\\n    at f (${secretModPath.replace(/\\/g, "\\\\")}:1:1)" };`,
        "throw forged;",
        "",
      ].join("\n"),
    );
    {
      const run = await $`${TESTRUNNER} ${join(staleDir, "a.test.js")} ${join(staleDir, "b.test.js")} --no-progress 2>&1`.nothrow();
      const out = run.text();
      if (out.includes(staleMarker))
        throw new Error(
          `SECURITY: TestRunner disclosed a prior run's module source via a forged frame: ${out}`,
        );
    }

    // Host-preload GENUINE-error exclusion: a real error thrown INSIDE a
    // host-preloaded module (not forged) must still withhold that module's
    // source from the guest — location line yes, source lines no. The guest
    // calls a host global whose body throws; the host module's own source lines
    // must not appear.
    const hostBodyMarker = "HOST_MODULE_BODY_SOURCE_LINE";
    const hostThrower = join(tmp, "host-thrower.js");
    writeFileSync(
      hostThrower,
      [
        `// ${hostBodyMarker}`,
        "export const boom = () => {",
        `  const secret = "${hostBodyMarker}";`,
        "  return secret.length.toFixed.call(null).nope();",
        "};",
        "",
      ].join("\n"),
    );
    const hostThrowerMain = join(tmp, "host-thrower-main.js");
    writeFileSync(hostThrowerMain, ["boom();", ""].join("\n"));
    {
      const run = await $`${RUNNER} ${hostThrowerMain} --globals ${hostThrower} --compat-asi 2>&1`.nothrow();
      const out = run.text();
      if (out.includes(hostBodyMarker))
        throw new Error(
          `SECURITY: Loader disclosed a host module's source for an error thrown inside it: ${out}`,
        );
    }

    // Held-error exclusion: a host-preloaded factory creates an Error; the guest
    // throws it later. The excerpt (host module source) must not be shown.
    const heldMarker = "HOST_HELD_FACTORY_SOURCE";
    const heldHost = join(tmp, "held-host.js");
    writeFileSync(
      heldHost,
      [`// ${heldMarker}`, 'export const makeHeld = () => new Error("held");', ""].join("\n"),
    );
    const heldMain = join(tmp, "held-main.js");
    writeFileSync(heldMain, ["const e = makeHeld();", "throw e;", ""].join("\n"));
    {
      const run = await $`${RUNNER} ${heldMain} --globals ${heldHost} --compat-asi 2>&1`.nothrow();
      const out = run.text();
      if (out.includes(heldMarker))
        throw new Error(
          `SECURITY: Loader disclosed a host factory's source via a held error: ${out}`,
        );
    }

    // Deferred import-chain ownership: the host-injected module has finished
    // loading before guest execution starts. Calling its exported function
    // later must still carry host ownership into import(), transitively; a
    // synchronous host-preload depth counter cannot protect this shape.
    const deferredMarker = "DEFERRED_HOST_IMPORT_PRIVATE_SOURCE_XZ";
    const deferredSecret = join(tmp, "deferred-host-secret.js");
    writeFileSync(
      deferredSecret,
      [
        `// ${deferredMarker}`,
        `throw new Error("deferred host import failed"); // ${deferredMarker}`,
        "export const never = 1;",
        "",
      ].join("\n"),
    );
    const deferredGlobals = join(tmp, "deferred-globals.js");
    writeFileSync(
      deferredGlobals,
      [
        'export const loadDeferredHostModule = () => import("./deferred-host-secret.js");',
        "",
      ].join("\n"),
    );
    const deferredMain = join(tmp, "deferred-main.js");
    writeFileSync(deferredMain, ["await loadDeferredHostModule();", ""].join("\n"));
    {
      const run = await $`${RUNNER} ${deferredMain} --globals ${deferredGlobals} --compat-asi --source-type=module 2>&1`.nothrow();
      const out = run.text();
      if (run.exitCode === 0 || !out.includes("deferred-host-secret.js:2:"))
        throw new Error(
          `Loader should locate the deferred host import failure, got: ${out}`,
        );
      if (out.includes(deferredMarker))
        throw new Error(
          `SECURITY: Loader disclosed a deferred host import's source: ${out}`,
        );
    }

    // Memory bound: a guest module of long lines whose factory throws a genuine
    // TypeError, held many times, must not retain diagnostic excerpts past the
    // --max-memory ceiling. At a tight budget the run must hit the ceiling
    // (RangeError or the uncatchable "exceed the memory budget"), never
    // HELD:500 (unbounded retention) and never a nil-deref crash.
    const memDir = join(tmp, "mem");
    mkdirSync(memDir, { recursive: true });
    const longLine = "// " + "é😀".repeat(700);
    const memLines: string[] = [];
    for (let i = 0; i < 9; i++) memLines.push(longLine);
    memLines.push("export const boom = () => { const z = null; return z.x; };");
    for (let i = 0; i < 9; i++) memLines.push("// " + "B".repeat(2000));
    writeFileSync(join(memDir, "mod.js"), memLines.join("\n") + "\n");
    writeFileSync(
      join(memDir, "main.js"),
      [
        'import { boom } from "./mod.js";',
        "const held = [];",
        "Array.from({ length: 500 }).forEach(() => { try { boom(); } catch (e) { held.push(e); } });",
        'console.log("HELD:" + held.length);',
        "",
      ].join("\n"),
    );
    {
      const run = await $`${RUNNER} ${join(memDir, "main.js")} --max-memory=262144 --compat-asi --source-type=module 2>&1`.nothrow();
      const out = run.text();
      if (out.includes("Object reference is Nil") || out.includes("Range check"))
        throw new Error(
          `Loader crashed under a diagnostic memory bound: ${out}`,
        );
      if (out.includes("HELD:500"))
        throw new Error(
          `Loader retained 500 diagnostic excerpts past --max-memory (unbounded): ${out}`,
        );
      if (!out.includes("RangeError") && !out.includes("exceed the memory budget"))
        throw new Error(
          `Loader should hit the memory ceiling, got: ${out}`,
        );
    }

    // Virtual-module ownership: a module the HOST injected (`--module`) is
    // host-owned even though the GUEST imports it and a genuine error is thrown
    // from inside it. The guest must see the fault's location but never the
    // module's source text. (The guest has no API to inject a virtual module, so
    // every virtual module is host-provided; ownership is decided at load, not
    // inferred from who is running when the frame is captured.)
    const vmMarker = "VIRTUAL_MODULE_BODY_SOURCE_XZ";
    const vmMain = join(tmp, "vmodule-main.js");
    writeFileSync(vmMain, ['import { boom } from "virtual:secret";', "boom();", ""].join("\n"));
    const vmDef =
      `virtual:secret=// ${vmMarker}\n` +
      "export const boom = () => { const z = null; return z.x; };";
    {
      const run = await $`${RUNNER} ${vmMain} --module ${vmDef} --compat-asi --source-type=module 2>&1`.nothrow();
      const out = run.text();
      if (out.includes(vmMarker))
        throw new Error(
          `SECURITY: Loader disclosed a host --module's source to a guest: ${out}`,
        );
      if (!out.includes("virtual:secret:"))
        throw new Error(
          `Loader should still locate the fault in the virtual module, got: ${out}`,
        );
    }

    // Canonical-identity ownership: a second spelling of a host-preloaded file
    // must resolve to its first, host-owned entry. POSIX uses device+inode;
    // Windows uses volume serial + file index from the already-open handle.
    const aliasMarker = "HOST_FILE_VIA_ALIAS_SOURCE_XZ";
    const aliasChildMarker = "HOST_ALIAS_TRANSITIVE_IMPORT_SOURCE_XZ";
    const hostDirectory = join(tmp, "canonical-host");
    mkdirSync(hostDirectory, { recursive: true });
    const aliasChildSource = [
      `// ${aliasChildMarker}`,
      `throw new Error("alias child failed"); // ${aliasChildMarker}`,
      "export const never = 1;",
      "",
    ].join("\n");
    writeFileSync(join(hostDirectory, "alias-child.js"), aliasChildSource);
    // A symlink/hardlink module resolves a relative child beside the alias;
    // a directory junction resolves it inside hostDirectory. Populate both
    // locations with the same source so each platform exercises its real rule.
    writeFileSync(join(tmp, "alias-child.js"), aliasChildSource);
    const realHost = join(hostDirectory, "real-host.js");
    writeFileSync(
      realHost,
      [
        `// ${aliasMarker}`,
        "export const boom = () => { const z = null; return z.x; };",
        'export const loadAliasChild = () => import("./alias-child.js");',
        "",
      ].join("\n"),
    );
    const aliases: Array<{ path: string; label: string }> = [];
    if (process.platform === "win32") {
      const hardlink = join(tmp, "hardlink-host.js");
      try {
        linkSync(realHost, hardlink);
        aliases.push({ path: hardlink, label: "hardlink" });
      } catch {
        // The filesystem may not support hardlinks in the CI workspace.
      }
      const junctionDirectory = join(tmp, "junction-host");
      try {
        symlinkSync(hostDirectory, junctionDirectory, "junction");
        aliases.push({
          path: join(junctionDirectory, "real-host.js"),
          label: "junction",
        });
      } catch {
        // Junction creation can be disabled by the runner's filesystem policy.
      }
    } else {
      const symlink = join(tmp, "symlink-host.js");
      try {
        symlinkSync(realHost, symlink);
        aliases.push({ path: symlink, label: "symlink" });
      } catch {
        // Some filesystems disallow symlinks; skip rather than false-fail.
      }
      // A hard link is the host file under a second name that no canonical
      // path resolves, on POSIX as on Windows.
      const hardlink = join(tmp, "hardlink-host.js");
      try {
        linkSync(realHost, hardlink);
        aliases.push({ path: hardlink, label: "hardlink" });
      } catch {
        // The filesystem may not support hardlinks.
      }
    }
    for (const alias of aliases) {
      if (!existsSync(alias.path)) continue;
      const aliasMain = join(tmp, `${alias.label}-main.js`);
      const relativeAlias = `./${alias.path
        .slice(tmp.length + 1)
        .replace(/\\/g, "/")}`;
      writeFileSync(
        aliasMain,
        [`import { boom } from "${relativeAlias}";`, "boom();", ""].join("\n"),
      );
      {
        const run = await $`${RUNNER} ${aliasMain} --globals ${realHost} --compat-asi --source-type=module 2>&1`.nothrow();
        const out = run.text();
        if (out.includes(aliasMarker))
          throw new Error(
            `SECURITY: Loader disclosed a host file's source via a Windows/POSIX ${alias.label}: ${out}`,
          );
      }

      const transitiveMain = join(tmp, `${alias.label}-transitive-main.js`);
      writeFileSync(
        transitiveMain,
        [
          `import { loadAliasChild } from "${relativeAlias}";`,
          "await loadAliasChild();",
          "",
        ].join("\n"),
      );
      {
        const run = await $`${RUNNER} ${transitiveMain} --globals ${realHost} --compat-asi --source-type=module 2>&1`.nothrow();
        const out = run.text();
        if (run.exitCode === 0 || !out.includes("alias-child.js:2:"))
          throw new Error(
            `Loader should locate the ${alias.label} host child failure, got: ${out}`,
          );
        if (out.includes(aliasChildMarker))
          throw new Error(
            `SECURITY: Loader disclosed source imported through a host ${alias.label}: ${out}`,
          );
      }
    }
  } finally {
    clean(tmp);
  }
}

// -- Entry module linking ------------------------------------------------------

// ES2026 §16.2.1.6.1.2 Link(): a name the entry imports or re-exports that does
// not resolve is a SyntaxError before any module of the graph evaluates. The
// entry is the file the runner was given, so a suite cannot observe its own
// link failure; these run the CLI instead (#1274).
// Everything a script printed before the runner's timing lines.
// Line endings are normalized, because Windows writes CRLF.
const scriptStdout = (out: string): string => {
  const text = out.replace(/\r\n/g, "\n");
  const at = text.indexOf("Running script (");
  return at < 0 ? text : text.slice(0, at);
};

console.log("Undeclared name: Suggestion line...");
{
  // A read of an undeclared name throws the intrinsic ReferenceError with
  // the declare-before-use suggestion (#1494 item 10).
  const tmp = mkdtemp("goccia-undeclared-suggestion-");
  try {
    const sources: Record<string, string> = {
      "read.js": "missingName;\n",
      "assign.js": "let total = 0;\nmissingTarget = total;\n",
      "compound.js": "let total = 0;\ntotal += 1;\nmissingCompound += 1;\n",
    };
    for (const [name, source] of Object.entries(sources)) {
      const path = join(tmp, name);
      writeFileSync(path, source);
      const run = await $`${RUNNER} ${path} 2>&1`.nothrow().quiet();
      const out = run.text();
      if (run.exitCode !== 1)
        throw new Error(`${name} should exit 1, got ${run.exitCode}: ${out}`);
      if (!/ReferenceError: missing\w+ is not defined/.test(out))
        throw new Error(`${name} should report a ReferenceError, got: ${out}`);
      if (!out.includes("Suggestion: check the spelling or declare the variable with const, let, or var before use"))
        throw new Error(`${name} should print the declare-before-use suggestion, got: ${out}`);
    }
  } finally {
    clean(tmp);
  }
}

console.log("Runtime suggestions come from the most specific matching template, for VM and prelude throws...");
{
  const tmp = mkdtemp("goccia-runtime-suggestion-");
  try {
    const cases: [string, string, string][] = [
      // 'Symbol is not a constructor' wins over the general '%s is not a constructor'
      ["symbol.js", "new Symbol();\n", "Suggestion: call Symbol(description) without 'new'"],
      // thrown by the prelude, with the catalogue's text built from two literals
      [
        "groupby.js",
        "Map.groupBy(5, (v) => v);\n",
        "Suggestion: only arrays, strings, sets, maps, and objects with Symbol.iterator can be iterated",
      ],
      ["null.js", "const o = null;\no.x;\n", "Suggestion: check that the value is not null or undefined before accessing properties"],
      // a class without a name leaves no name between the words of its message
      ["anonymous-class.js", "(class {})();\n", "Suggestion: class constructors must be called with 'new'"],
    ];
    for (const [name, source, suggestion] of cases) {
      const path = join(tmp, name);
      writeFileSync(path, source);
      const run = await $`${RUNNER} ${path} 2>&1`.nothrow().quiet();
      const out = run.text();
      if (run.exitCode !== 1) throw new Error(`${name} should exit 1, got ${run.exitCode}: ${out}`);
      if (!out.includes(suggestion)) throw new Error(`${name} should print "${suggestion}", got: ${out}`);
    }
    // errors whose catalogue text has no suggestion that fits them print none
    for (const [name, source, error] of [
      ["index.js", "[1, 2].with(5, 0);\n", "RangeError: Invalid index"],
      ["circular.js", "const o = {};\no.o = o;\nJSON.stringify(o);\n", "TypeError: Converting circular structure to JSON"],
      ["bigint.js", 'BigInt("abc");\n', "SyntaxError: Cannot convert abc to a BigInt"],
      ["primitive-write.js", 'const s = "x";\ns.foo = 1;\n', "TypeError: Cannot set property on non-object"],
    ]) {
      const path = join(tmp, name);
      writeFileSync(path, source);
      const run = await $`${RUNNER} ${path} 2>&1`.nothrow().quiet();
      if (run.exitCode !== 1 || !run.text().includes(error) || run.text().includes("Suggestion:"))
        throw new Error(`${name} should print ${error} without a suggestion, got: ${run.text()}`);
    }
  } finally {
    clean(tmp);
  }
}

console.log("console.log renders functions, classes and errors as util.inspect does...");
{
  // Functions, classes and errors printed as `{}` (#1494 item 9). The
  // expected lines are Node's util.inspect output for the same script.
  const tmp = mkdtemp("goccia-console-inspect-");
  try {
    const fns = join(tmp, "fns.js");
    writeFileSync(
      fns,
      [
        "const named = () => 1;",
        "const obj = { method() {} };",
        "class Base {}",
        "class Derived extends Base {}",
        "class WithStatic { static count = 2; }",
        "const tagged = () => 1;",
        'tagged.label = "t";',
        "console.log(() => 1);",
        "console.log(named);",
        "console.log(obj.method);",
        "console.log(Base);",
        "console.log(Derived);",
        "console.log(class {});",
        "console.log(WithStatic);",
        "console.log(tagged);",
        "console.log(async () => {});",
        "console.log(Math.max);",
        "console.log([named, Base]);",
        "console.log({ f: named });",
        "",
      ].join("\n"),
    );
    const expectedFns = [
      "[Function (anonymous)]",
      "[Function: named]",
      "[Function: method]",
      "[class Base]",
      "[class Derived extends Base]",
      "[class (anonymous)]",
      "[class WithStatic] { count: 2 }",
      "[Function: tagged] { label: 't' }",
      "[AsyncFunction (anonymous)]",
      "[Function: max]",
      "[ [Function: named], [class Base] ]",
      "{ f: [Function: named] }",
      "",
    ].join("\n");
    const run = await $`${RUNNER} ${fns}`.nothrow().quiet();
    const out = scriptStdout(run.stdout.toString());
    if (run.exitCode !== 0 || out !== expectedFns)
      throw new Error(`Function and class rendering should be:\n${expectedFns}\ngot (exit ${run.exitCode}):\n${out}${run.stderr.toString()}`);

    // --inspect-depth sets how many levels deep console output renders (5
    // by default); 0 renders one level, as any value below 1 does.
    const deep = join(tmp, "inspect-depth.js");
    writeFileSync(deep, "console.log({ a: { b: { c: { d: { e: { f: { g: 1 } } } } } } });\n");
    for (const [flags, expected] of [
      [[], "{ a: { b: { c: { d: { e: [Object] } } } } }"],
      [["--inspect-depth=2"], "{ a: { b: [Object] } }"],
      [["--inspect-depth=0"], "{ a: [Object] }"],
      [["--inspect-depth=10"], "{ a: { b: { c: { d: { e: { f: { g: 1 } } } } } } }"],
    ] as const) {
      const depthRun = await $`${RUNNER} ${flags} ${deep}`.nothrow().quiet();
      const depthOut = scriptStdout(depthRun.stdout.toString()).trim();
      if (depthRun.exitCode !== 0 || depthOut !== expected)
        throw new Error(`${flags.join(" ") || "no flag"} should render ${expected}, got (exit ${depthRun.exitCode}): ${depthOut}${depthRun.stderr.toString()}`);
    }

    const errors = join(tmp, "errors.js");
    writeFileSync(
      errors,
      [
        'const error = new TypeError("boom");',
        "error.code = 5;",
        "console.log(error);",
        "console.log({ error });",
        'console.log(new Error("outer", { cause: new RangeError("inner") }));',
        "",
      ].join("\n"),
    );
    // An error prints its stack, then its own properties; nested, its stack
    // lines are indented under the entry, and `cause` reads `[cause]`.
    const expectedErrors = [
      "TypeError: boom",
      "    at <module> (errors.js:1:15) {",
      "  code: 5",
      "}",
      "{",
      "  error: TypeError: boom",
      "      at <module> (errors.js:1:15) {",
      "    code: 5",
      "  }",
      "}",
      "Error: outer",
      "    at <module> (errors.js:5:13) {",
      "  [cause]: RangeError: inner",
      "      at <module> (errors.js:5:41)",
      "}",
      "",
    ].join("\n");
    const errorsRun = await $`${resolve(RUNNER)} errors.js`.cwd(tmp).nothrow().quiet();
    const errorsOut = scriptStdout(errorsRun.stdout.toString());
    if (errorsRun.exitCode !== 0 || errorsOut !== expectedErrors)
      throw new Error(`Error rendering should be:\n${expectedErrors}\ngot (exit ${errorsRun.exitCode}):\n${errorsOut}${errorsRun.stderr.toString()}`);

    // Inside console.group every line of a multi-line value is indented.
    const grouped = join(tmp, "grouped.js");
    writeFileSync(
      grouped,
      'console.group("G");\nconsole.log(new Error("in group"));\nconsole.groupEnd();\n',
    );
    const groupRun = await $`${resolve(RUNNER)} grouped.js`.cwd(tmp).nothrow().quiet();
    const expectedGroup = "G\n  Error: in group\n      at <module> (grouped.js:2:13)\n";
    if (scriptStdout(groupRun.stdout.toString()) !== expectedGroup)
      throw new Error(`Grouped error should be:\n${expectedGroup}\ngot:\n${groupRun.stdout.toString()}`);

    // TypedArrays, ArrayBuffer, SharedArrayBuffer, and DataView render in Node util.inspect's shapes.
    const binary = join(tmp, "binary.js");
    writeFileSync(
      binary,
      [
        "console.log(new Uint8Array([1, 2]));",
        "console.log(new Uint8Array(0));",
        "console.log(new Int8Array([-1, 0, 127]));",
        "console.log(new Uint8ClampedArray([0, 255]));",
        "console.log(new Int16Array([-32768, 32767]));",
        "console.log(new Uint16Array([0, 65535]));",
        "console.log(new Int32Array([-1, 42]));",
        "console.log(new Uint32Array([0xdeadbeef]));",
        "console.log(new Float16Array([1.5, -0, NaN]));",
        "console.log(new Float32Array([1.5, -0, NaN, Infinity]));",
        "console.log(new Float64Array([1.5, -0, NaN, -Infinity]));",
        "console.log(new BigInt64Array([-1n, 0n, 42n]));",
        "console.log(new BigUint64Array([0n, 18446744073709551615n]));",
        'const tagged = new Uint8Array([1, 2]); tagged.label = "hdr";',
        "console.log(tagged);",
        'const emptyTagged = new Uint8Array(0); emptyTagged.label = "hdr";',
        "console.log(emptyTagged);",
        'const largeTagged = new Uint8Array(101); largeTagged.label = "hdr";',
        "console.log(largeTagged);",
        "console.log(new Uint8Array(105));",
        "const ab = new ArrayBuffer(4);",
        "new Uint8Array(ab).set([0xde, 0xad, 0xbe, 0xef]);",
        "console.log(new ArrayBuffer(0));",
        "console.log(ab);",
        "const abTagged = new ArrayBuffer(2); abTagged.label = 'buf';",
        "console.log(abTagged);",
        "console.log(new ArrayBuffer(101));",
        "console.log(new ArrayBuffer(105));",
        "const detached = new ArrayBuffer(4);",
        "const detachedTA = new Uint8Array(detached);",
        "const detachedDV = new DataView(detached);",
        "detached.transfer();",
        "console.log(detached);",
        "console.log(detachedTA);",
        "console.log(detachedDV);",
        "const rab = new ArrayBuffer(8, { maxByteLength: 16 });",
        "const oobTA = new Uint8Array(rab, 4, 4);",
        "const oobDV = new DataView(rab, 4, 4);",
        "rab.resize(2);",
        "console.log(oobTA);",
        "console.log(oobDV);",
        "const imm = new ArrayBuffer(2);",
        "new Uint8Array(imm).set([0x0a, 0xff]);",
        "console.log(imm.transferToImmutable());",
        "const sab = new SharedArrayBuffer(4);",
        "new Uint8Array(sab).set([1, 2, 10, 255]);",
        "console.log(new SharedArrayBuffer(0));",
        "console.log(sab);",
        "const gsab = new SharedArrayBuffer(2, { maxByteLength: 8 });",
        "gsab.grow(4);",
        "console.log(gsab);",
        "const dvTagged = new DataView(ab, 1, 2); dvTagged.label = 'view';",
        "console.log(dvTagged);",
        "console.log(new DataView(sab, 0, 2));",
        "console.log({ a: new Uint8Array([1, 2]), b: ab, c: new DataView(ab), d: sab });",
        "",
      ].join("\n"),
    );
    const hundredZeros = Array(100).fill("0").join(", ");
    const hundredZeroBytes = Array(100).fill("00").join(" ");
    const expectedBinary = [
      "Uint8Array(2) [ 1, 2 ]",
      "Uint8Array(0) []",
      "Int8Array(3) [ -1, 0, 127 ]",
      "Uint8ClampedArray(2) [ 0, 255 ]",
      "Int16Array(2) [ -32768, 32767 ]",
      "Uint16Array(2) [ 0, 65535 ]",
      "Int32Array(2) [ -1, 42 ]",
      "Uint32Array(1) [ 3735928559 ]",
      "Float16Array(3) [ 1.5, -0, NaN ]",
      "Float32Array(4) [ 1.5, -0, NaN, Infinity ]",
      "Float64Array(4) [ 1.5, -0, NaN, -Infinity ]",
      "BigInt64Array(3) [ -1n, 0n, 42n ]",
      "BigUint64Array(2) [ 0n, 18446744073709551615n ]",
      "Uint8Array(2) [ 1, 2, label: 'hdr' ]",
      "Uint8Array(0) [ label: 'hdr' ]",
      `Uint8Array(101) [ ${hundredZeros}, ... 1 more item, label: 'hdr' ]`,
      `Uint8Array(105) [ ${hundredZeros}, ... 5 more items ]`,
      "ArrayBuffer { [Uint8Contents]: <>, [byteLength]: 0 }",
      "ArrayBuffer { [Uint8Contents]: <de ad be ef>, [byteLength]: 4 }",
      "ArrayBuffer { [Uint8Contents]: <00 00>, [byteLength]: 2, label: 'buf' }",
      `ArrayBuffer { [Uint8Contents]: <${hundredZeroBytes} ... 1 more byte>, [byteLength]: 101 }`,
      `ArrayBuffer { [Uint8Contents]: <${hundredZeroBytes} ... 5 more bytes>, [byteLength]: 105 }`,
      "ArrayBuffer { (detached), [byteLength]: 0 }",
      "Uint8Array(0) []",
      "DataView { [byteLength]: 0, [byteOffset]: 0, [buffer]: ArrayBuffer { (detached), [byteLength]: 0 } }",
      "Uint8Array(0) []",
      "DataView { [byteLength]: 0, [byteOffset]: 0, [buffer]: ArrayBuffer { [Uint8Contents]: <00 00>, [byteLength]: 2 } }",
      "ArrayBuffer { [Uint8Contents]: <0a ff>, [byteLength]: 2 }",
      "SharedArrayBuffer { [Uint8Contents]: <>, [byteLength]: 0 }",
      "SharedArrayBuffer { [Uint8Contents]: <01 02 0a ff>, [byteLength]: 4 }",
      "SharedArrayBuffer { [Uint8Contents]: <00 00 00 00>, [byteLength]: 4 }",
      "DataView { [byteLength]: 2, [byteOffset]: 1, [buffer]: ArrayBuffer { [Uint8Contents]: <de ad be ef>, [byteLength]: 4 }, label: 'view' }",
      "DataView { [byteLength]: 2, [byteOffset]: 0, [buffer]: SharedArrayBuffer { [Uint8Contents]: <01 02 0a ff>, [byteLength]: 4 } }",
      "{ a: Uint8Array(2) [ 1, 2 ], b: ArrayBuffer { [Uint8Contents]: <de ad be ef>, [byteLength]: 4 }, c: DataView { [byteLength]: 4, [byteOffset]: 0, [buffer]: ArrayBuffer { [Uint8Contents]: <de ad be ef>, [byteLength]: 4 } }, d: SharedArrayBuffer { [Uint8Contents]: <01 02 0a ff>, [byteLength]: 4 } }",
      "",
    ].join("\n");
    const binaryRun = await $`${RUNNER} ${binary}`.nothrow().quiet();
    const binaryOut = scriptStdout(binaryRun.stdout.toString());
    if (binaryRun.exitCode !== 0 || binaryOut !== expectedBinary)
      throw new Error(`Binary console rendering should be:\n${expectedBinary}\ngot (exit ${binaryRun.exitCode}):\n${binaryOut}${binaryRun.stderr.toString()}`);

    const binaryDepth = join(tmp, "binary-depth.js");
    writeFileSync(
      binaryDepth,
      [
        "console.log({ a: new Uint8Array([1, 2]), b: new ArrayBuffer(4), c: new DataView(new ArrayBuffer(4)), d: new SharedArrayBuffer(4) });",
        "console.log(new DataView(new ArrayBuffer(4), 1, 2));",
        "",
      ].join("\n"),
    );
    const binaryDepthRun = await $`${RUNNER} --inspect-depth=1 ${binaryDepth}`.nothrow().quiet();
    const binaryDepthOut = scriptStdout(binaryDepthRun.stdout.toString()).trim();
    const expectedBinaryDepth = [
      "{ a: [Uint8Array], b: [ArrayBuffer], c: [DataView], d: [SharedArrayBuffer] }",
      "DataView { [byteLength]: 2, [byteOffset]: 1, [buffer]: [ArrayBuffer] }",
    ].join("\n");
    if (binaryDepthRun.exitCode !== 0 || binaryDepthOut !== expectedBinaryDepth)
      throw new Error(`Binary --inspect-depth=1 should render ${expectedBinaryDepth}, got (exit ${binaryDepthRun.exitCode}): ${binaryDepthOut}${binaryDepthRun.stderr.toString()}`);

    // An object's own enumerable symbol keys follow its string keys, as Node
    // 24 prints them (#3432), wherever its own properties are printed; an
    // array's other own keys follow its elements. The expected lines follow
    // Node's, on one line where Node breaks the long line of escaped
    // descriptions over several. A proxy prints as its target,
    // read without calling a trap, as Node prints it (#2834).
    const symbols = join(tmp, "symbol-keys.js");
    writeFileSync(
      symbols,
      [
        'const s = Symbol("s");',
        "console.log({ [s]: 1, a: 2 });",
        'console.log({ [Symbol.for("reg")]: { [Symbol()]: 1 } });',
        "const arr = [1]; arr[s] = 2; console.log(arr);",
        "const named = [1, 2]; named.x = 3; named[s] = 4; console.log(named);",
        "const empty = []; empty[s] = 1; console.log(empty);",
        "class P { constructor() { this[s] = 1; this.a = 2; } }",
        "console.log(new P());",
        "const f = () => 1; f[s] = 1; console.log(f);",
        "console.log(new Map([[{ [s]: 1 }, 2]]), new Map([[1, { [s]: 1 }]]), new Set([{ [s]: 1 }]));",
        'const e = new Error("m"); e.stack = "Error: m"; e[s] = 1; console.log(e);',
        "const ta = new Uint8Array(2); ta[s] = 1; console.log(ta);",
        "const bare = Object.create(null); bare[s] = 1; bare.a = 2; console.log(bare);",
        "const hidden = {}; Object.defineProperty(hidden, s, { value: 1, enumerable: false }); console.log(hidden);",
        'console.log({ [Symbol("")]: 1, [Symbol("a\\nb")]: 2, [Symbol("it\'s")]: 3, [Symbol("\\\\")]: 4, [Symbol("\\x01\\x7f")]: 5, [Symbol.iterator]: 6 });',
        'console.log({ [Symbol("a\\ud83db")]: 1, [Symbol("\\ude00")]: 2, [Symbol("\\ud83d\\ude00")]: 3 });',
        // an index a frozen, sealed or redefined array keeps in its shape is printed once, as an element
        "console.log(Object.freeze([1, 2]), Object.seal([1, 2]), Object.defineProperty([1, 2], 0, { writable: false }));",
        // a proxy prints as its target, so printing it calls no trap
        "let ownKeysCalls = 0;",
        "const counted = new Proxy({ a: 1, [s]: 2 }, { ownKeys(t) { ownKeysCalls++; return Reflect.ownKeys(t); } });",
        "console.log(counted);",
        "console.log(ownKeysCalls);",
        'console.log(new Proxy(named, { ownKeys() { throw new Error("trap"); } }));',
        "",
      ].join("\n"),
    );
    const expectedSymbols = [
      "{ a: 2, Symbol(s): 1 }",
      "{ Symbol(reg): { Symbol(): 1 } }",
      "[ 1, Symbol(s): 2 ]",
      "[ 1, 2, x: 3, Symbol(s): 4 ]",
      "[ Symbol(s): 1 ]",
      "P { a: 2, Symbol(s): 1 }",
      "[Function: f] { Symbol(s): 1 }",
      "Map(1) { { Symbol(s): 1 } => 2 } Map(1) { 1 => { Symbol(s): 1 } } Set(1) { { Symbol(s): 1 } }",
      "[Error: m] { Symbol(s): 1 }",
      "Uint8Array(2) [ 0, 0, Symbol(s): 1 ]",
      "[Object: null prototype] { a: 2, Symbol(s): 1 }",
      "{}",
      "{ Symbol(): 1, Symbol(a\\nb): 2, Symbol(it\\'s): 3, Symbol(\\\\): 4, Symbol(\\x01\\x7F): 5, Symbol(Symbol.iterator): 6 }",
      "{ Symbol(a\\ud83db): 1, Symbol(\\ude00): 2, Symbol(\ud83d\ude00): 3 }",
      "[ 1, 2 ] [ 1, 2 ] [ 1, 2 ]",
      "{ a: 1, Symbol(s): 2 }",
      "0",
      "[ 1, 2, x: 3, Symbol(s): 4 ]",
      "",
    ].join("\n");
    const symbolsRun = await $`${RUNNER} ${symbols}`.nothrow().quiet();
    const symbolsOut = scriptStdout(symbolsRun.stdout.toString());
    if (symbolsRun.exitCode !== 0 || symbolsOut !== expectedSymbols)
      throw new Error(`Symbol keys should render as:\n${expectedSymbols}\ngot (exit ${symbolsRun.exitCode}):\n${symbolsOut}${symbolsRun.stderr.toString()}`);
    // a symbol key's value is printed one level down, as a string key's is
    const symbolDepth = join(tmp, "symbol-depth.js");
    writeFileSync(symbolDepth, 'const s = Symbol("s");\nconsole.log({ [s]: { [s]: 1 }, a: { b: 1 } });\n');
    const symbolDepthRun = await $`${RUNNER} --inspect-depth=1 ${symbolDepth}`.nothrow().quiet();
    const symbolDepthOut = scriptStdout(symbolDepthRun.stdout.toString()).trim();
    const expectedSymbolDepth = "{ a: [Object], Symbol(s): [Object] }";
    if (symbolDepthRun.exitCode !== 0 || symbolDepthOut !== expectedSymbolDepth)
      throw new Error(`Symbol keys under --inspect-depth=1 should render ${expectedSymbolDepth}, got (exit ${symbolDepthRun.exitCode}): ${symbolDepthOut}${symbolDepthRun.stderr.toString()}`);

    // A Date, a RegExp and a boxed primitive print as Node 24 prints them, by
    // their internal slot (#3448); a hole and a run of holes as <N empty
    // items>, a key that is not an identifier in quotes, and an object met
    // again inside itself as [Circular *N] with the outer one marked <ref *N>
    // (#3449); an accessor as [Getter], [Setter] or [Getter/Setter], and a
    // proxy as its target, without calling a getter or a trap (#2834); an
    // object by its class's name, as Date {} or DOMException [AbortError]
    // (#3493). The expected lines are Node's util.inspect output for the same
    // script, each on one line where Node breaks a long one over several. The default depth
    // here, 5, prints what Node prints at its depth 4.
    const forms = join(tmp, "node-forms.js");
    writeFileSync(
      forms,
      [
        'console.log(new Date(0), new Date(NaN), /x/g, Object(1), Object(-0), Object("ab"), Object(true), Object(1n), Object(Symbol("s")));',
        "console.log({ d: new Date(0), r: /a/m, n: Object(1) });",
        'const d = new Date(0); d.x = 1; const r = /x/g; r.lastIndex = 3; r.y = 1; const s = Object("ab"); s.k = 1; console.log(d, r, s);',
        "console.log(Object.create(Date.prototype), Object.create(RegExp.prototype), Number.prototype, String.prototype, Boolean.prototype);",
        "console.log([1, , 3]); const a = [1]; a[10] = 2; console.log(a);",
        "const h = [, 1, , ]; h.k = 1; console.log(h, [, ], { a: [, 1] });",
        'console.log({ "a b": 1, c: 2, "": 3, "q\'": 4, "l\\nb": 5, "1": 6, "ñ": 7, "$x": 8, class: 9 });',
        'console.log(Object.defineProperty({}, "__proto__", { value: 1, enumerable: true }));',
        'const ix = {}; ix[5] = "e"; ix.b = 1; console.log(ix);',
        'console.log(["a\\nb", "it\'s", "b\'\\"`"]);',
        "const o = { a: 1 }; o.self = o; console.log(o);",
        'const l = [1]; l.push(l); const m = new Map(); m.set("k", m); const st = new Set(); st.add(st); console.log(l, m, st);',
        "const two = {}; two.a = two; two.b = {}; two.b.c = two.b; two.b.d = two; console.log(two);",
        'const e = new Error("e"); e.stack = "Error: e"; e.cause = e; const sy = {}; sy[Symbol("s")] = sy; console.log(e, sy);',
        "const shared = { z: 1 }; console.log({ p: shared, q: shared });",
        "console.log({ get g() { return 1; }, set s(v) {}, get gs() { return 1; }, set gs(v) {} });",
        'console.log(new Proxy({ a: 1 }, { ownKeys() { throw new Error("trap"); } }));',
        "const { proxy, revoke } = Proxy.revocable({}, {}); revoke(); console.log(proxy, { p: proxy });",
        // a cycle is found before the depth stops printing, as in Node
        "const deep = { a: { b: { c: { d: {} } } } }; deep.a.b.c.d.back = deep; console.log(deep);",
        // a DOMException by its own name and message, which are getters on its prototype (none is called)
        'const dx = new DOMException("m", "AbortError"); dx.stack = "AbortError: m"; const dy = new DOMException("n", "NotFoundError"); delete dy.stack; console.log(dx, { dx }, dy);',
        // an AggregateError's own errors that is an accessor prints as one, as its cause would
        'const ag = new AggregateError([1], "a"); ag.stack = "AggregateError: a"; Object.defineProperty(ag, "errors", { get() { return [2]; } }); console.log(ag);',
        "",
      ].join("\n"),
    );
    const expectedForms = [
      "1970-01-01T00:00:00.000Z Invalid Date /x/g [Number: 1] [Number: -0] [String: 'ab'] [Boolean: true] [BigInt: 1n] [Symbol: Symbol(s)]",
      "{ d: 1970-01-01T00:00:00.000Z, r: /a/m, n: [Number: 1] }",
      "1970-01-01T00:00:00.000Z { x: 1 } /x/g { y: 1 } [String: 'ab'] { k: 1 }",
      "Date {} RegExp {} {} {} {}",
      "[ 1, <1 empty item>, 3 ]",
      "[ 1, <9 empty items>, 2 ]",
      "[ <1 empty item>, 1, <1 empty item>, k: 1 ] [ <1 empty item> ] { a: [ <1 empty item>, 1 ] }",
      `{ '1': 6, 'a b': 1, c: 2, '': 3, "q'": 4, 'l\\nb': 5, 'ñ': 7, '$x': 8, class: 9 }`,
      "{ ['__proto__']: 1 }",
      "{ '5': 'e', b: 1 }",
      `[ 'a\\nb', "it's", 'b\\'"\`' ]`,
      "<ref *1> { a: 1, self: [Circular *1] }",
      "<ref *1> [ 1, [Circular *1] ] <ref *1> Map(1) { 'k' => [Circular *1] } <ref *1> Set(1) { [Circular *1] }",
      "<ref *1> { a: [Circular *1], b: <ref *2> { c: [Circular *2], d: [Circular *1] } }",
      "<ref *1> [Error: e] { cause: [Circular *1] } <ref *1> { Symbol(s): [Circular *1] }",
      "{ p: { z: 1 }, q: { z: 1 } }",
      "{ g: [Getter], s: [Setter], gs: [Getter/Setter] }",
      "{ a: 1 }",
      "<Revoked Proxy> { p: <Revoked Proxy> }",
      "<ref *1> { a: { b: { c: { d: { back: [Circular *1] } } } } }",
      "[DOMException [AbortError]: m] { dx: [DOMException [AbortError]: m] } [DOMException [NotFoundError]: n]",
      "[AggregateError: a] { [errors]: [Getter] }",
      "",
    ].join("\n");
    const formsRun = await $`${RUNNER} ${forms}`.nothrow().quiet();
    const formsOut = scriptStdout(formsRun.stdout.toString());
    if (formsRun.exitCode !== 0 || formsOut !== expectedForms)
      throw new Error(`Node's printed forms should be:\n${expectedForms}\ngot (exit ${formsRun.exitCode}):\n${formsOut}${formsRun.stderr.toString()}`);
    // past the depth, a Date or a boxed primitive with own keys prints as [Date] or [Number], a RegExp as its pattern,
    // as Node prints them at its depth 1 (one less than --inspect-depth)
    const slotDepth = join(tmp, "slot-depth.js");
    writeFileSync(
      slotDepth,
      "const d = new Date(0); d.x = 1; const r = /x/; r.y = 1; const n = Object(1); n.k = 1;\nconsole.log({ a: { b: new Date(0), c: d, e: /x/, f: r, g: Object(1), h: n } });\n",
    );
    const slotDepthRun = await $`${RUNNER} --inspect-depth=2 ${slotDepth}`.nothrow().quiet();
    const slotDepthOut = scriptStdout(slotDepthRun.stdout.toString()).trim();
    const expectedSlotDepth = "{ a: { b: 1970-01-01T00:00:00.000Z, c: [Date], e: /x/, f: /x/, g: [Number: 1], h: [Number] } }";
    if (slotDepthRun.exitCode !== 0 || slotDepthOut !== expectedSlotDepth)
      throw new Error(`Slots under --inspect-depth=2 should render ${expectedSlotDepth}, got (exit ${slotDepthRun.exitCode}): ${slotDepthOut}${slotDepthRun.stderr.toString()}`);
    // Format specifiers (#3494) print what Node 24's util.format prints for the same script, run at
    // --inspect-depth=3 (Node's depth 2), each on one line where Node breaks a long one over several. These differ
    // from Node on purpose (ADR 0342): the arrays of 2, 65,536 and 65,537 elements whose second is a symbol, an
    // object with its own toString or a null-prototype object print NaN, as no specifier runs the value's code or
    // raises, where Node throws or calls that toString; so do the array whose hole reads a symbol from its prototype,
    // the arrays that lead back to themselves beside a symbol, and the arrays holding an object that borrows
    // RegExp.prototype.toString with a source getter, which Node calls, and the array whose hole is still open at a
    // proxy on its chain, whose trap Node calls; the array of 70,000 references to one array
    // and the array nested 40 deep in itself twice over (each converted once) print 1|1.5 where Node runs out of
    // string length; and the last line, %d of an object with a valueOf of its own, prints NaN where Node prints 4.
    const specifiers = join(tmp, "specifiers.js");
    writeFileSync(
      specifiers,
      [
        "console.log(\"%s is %d years\", \"Ada\", 36);",
        "console.log(\"%s|%s|%s|%s|%s|%s\", -0, 5n, Symbol(\"s\"), null, undefined, \"x\");",
        "console.log(\"%s\", { a: { b: { c: 1 } } }, [1, [2, [3]]]);",
        "console.log(\"%s|%s\", [[]], new Uint8Array([1, 2]));",
        "console.log(\"%s\", new Float64Array([1.5, -0]), new BigInt64Array([1n, -2n]));",
        "console.log(\"%s|%s\", new URL(\"https://a.example/p?q=1\"), new URLSearchParams(\"a=1&b=2\"));",
        "console.log(\"%s|%s\", { f() { return 1; } }.f, (x) => x + 1);",
        "console.log(\"%s\", new Date(0), /x/g, new Map([[1, 2]]));",
        "console.log(\"%s\", { toString: Object.prototype.toString });",
        "console.log(\"%d|%d|%d|%d|%d|%d|%d\", 42.9, \"42.5px\", -0, 5n, Symbol(), null, undefined);",
        "console.log(\"%d|%d|%d|%d|%d\", [7], [\"3\"], [1, [2]], new Number(3.5), Object(2n));",
        "console.log(\"%d|%d|%d\", new Date(5), true, {});",
        "console.log(\"%i|%i|%i|%i|%i|%i\", 42.9, \"0x1f\", \" 12px\", -0, 5n, [\" 42abc\"]);",
        "console.log(\"%i|%i\", new Uint8Array([7, 8]), new Proxy([9, 1], {}));",
        "console.log(\"%f|%f|%f|%f|%f|%f\", \"1.5e3x\", \".5\", 5n, Symbol(), \"-0\", [\"1.5\", 2]);",
        "console.log(\"%f|%f\", new Float64Array([2.5]), new String(\"4.5px\"));",
        "const long = [\"1.5\"]; long.length = 65537; console.log(\"%i|%f|%d\", long, long, long);",
        "const holed = Object.setPrototypeOf([, 1], Object.create(Array.prototype, { 0: { value: \"7\" } })); console.log(\"%d|%i|%f\", holed, holed, holed);",
        "const hole = Object.setPrototypeOf([,], Object.create(Array.prototype, { 0: { value: \"7\" } })); console.log(\"%d|%i|%f\", hole, hole, hole);",
        "const later = (second, length) => { const a = [\"1.5\", second]; a.length = length; return a; };",
        "for (const length of [2, 65536, 65537]) for (const second of [Symbol(), { toString() { return \"2\"; } }, Object.create(null)]) { const a = later(second, length); console.log(\"%i|%f|%d\", a, a, a); }",
        "const tail = Object.setPrototypeOf([\"1.5\"], Object.create(Array.prototype, { 70000: { value: Symbol() } })); tail.length = 80000; console.log(\"%i|%f\", tail, tail);",
        "const dense = Array.from({ length: 70000 }, (_, i) => i + 0.5); console.log(\"%i|%f|%d\", dense, dense, dense);",
        "const refs = Array(70000).fill(dense); refs[0] = \"1.5\"; console.log(\"%i|%f\", refs, refs);",
        "for (const length of [7, 70000]) { const loop = Array(length).fill(0); loop[0] = \"3.5\"; loop[5] = loop; loop[6] = [loop, Symbol()]; console.log(\"%i|%f\", loop, loop); }",
        "for (const length of [7, 70000]) { const loopOk = Array(length).fill(0); loopOk[0] = \"3.5\"; const back = [loopOk]; loopOk[5] = back; loopOk[6] = back; console.log(\"%i|%f\", loopOk, loopOk); }",
        "let nested = \"1.5\"; for (const _ of Array(40).fill(0)) nested = [nested, nested]; console.log(\"%i|%f|%d\", nested, nested, nested);",
        "const borrowed = { toString: RegExp.prototype.toString, get source() { return \"x\"; }, flags: \"\" }; for (const length of [2, 65537]) { const a = [\"1.5\", borrowed]; a.length = length; console.log(\"%i|%f\", a, a); }",
        "console.log(\"%i|%f\", [\"1.5\", /x/g, { toString: RegExp.prototype.toString, source: \"x\", flags: \"g\" }], [\"1.5\", /x/g]);",
        "const blocker = new Proxy({}, {}); const holedOver = (parent) => { const a = Object.assign([\"1.5\"], { [Symbol.toPrimitive]: undefined, toString: Array.prototype.toString, join: Array.prototype.join }); a.length = 2; return Object.setPrototypeOf(a, Object.setPrototypeOf(parent, blocker)); }; for (const parent of [{ 1: 2 }, {}]) { const a = holedOver(parent); console.log(\"%i|%f\", a, a); }",
        "console.log(\"%o\", { a: [1, 2] });",
        "console.log(\"%o\", [1, [2, [3, [4, [5, [6]]]]]]);",
        "console.log(\"%o\", Object.defineProperty({ a: 1 }, \"hidden\", { value: 2 }));",
        "console.log(\"%o\", new Uint8Array(2));",
        "console.log(\"%o\", new Proxy({ a: 1 }, {}));",
        "console.log(\"%o|%o\", \"str\", 5);",
        "console.log(\"%O\", { a: { b: { c: { d: 1 } } } });",
        "console.log(\"%O\", [1, 2], \"after\");",
        "console.log(\"%c styled %c\", \"color: red\", \"font-weight: bold\", \"rest\");",
        "console.log(\"%% %s %%\", \"x\");",
        "console.log(\"100%\", 1);",
        "console.log(\"%%\");",
        "console.log(\"%s %s\", \"only one\");",
        "console.log(\"%s\", \"a\", \"b\", { c: 1 }, 2);",
        "console.log(\"%x %y %5d %\", 1);",
        "console.log(\"a%s\", 1, \"%s\");",
        "console.log(5, \"%s\", 1);",
        "console.log({ a: 1 }, \"%d\", 2);",
        "console.log(\"%s\");",
        "console.log(\"%%s\", 1);",
        "console.log(\"%s%%\", 1);",
        "console.log(\"%s %%\");",
        "console.log(\"%s:%s\", \"a\");",
        "console.log(\"%c\", \"x\", \"y\");",
        "console.log(\"%d\", { valueOf() { return 4; } });",
        "",
      ].join("\n"),
    );
    const expectedSpecifiers = [
      "Ada is 36 years",
      "-0|5n|Symbol(s)|null|undefined|x",
      "{ a: [Object] } [ 1, [ 2, [ 3 ] ] ]",
      "[ [] ]|1,2",
      "1.5,0 BigInt64Array(2) [ 1n, -2n ]",
      "https://a.example/p?q=1|a=1&b=2",
      "f() { return 1; }|(x) => x + 1",
      "1970-01-01T00:00:00.000Z /x/g Map(1) { 1 => 2 }",
      "[object Object]",
      "42.9|NaN|-0|5n|NaN|0|NaN",
      "7|3|NaN|3.5|2",
      "5|1|NaN",
      "42|31|12|0|5n|42",
      "7|9",
      "1500|0.5|5|NaN|-0|1.5",
      "2.5|4.5",
      "1|1.5|NaN",
      "NaN|7|7",
      "7|7|7",
      "NaN|NaN|NaN",
      "NaN|NaN|NaN",
      "NaN|NaN|NaN",
      "NaN|NaN|NaN",
      "NaN|NaN|NaN",
      "NaN|NaN|NaN",
      "NaN|NaN|NaN",
      "NaN|NaN|NaN",
      "NaN|NaN|NaN",
      "NaN|NaN",
      "0|0.5|NaN",
      "1|1.5",
      "NaN|NaN",
      "NaN|NaN",
      "3|3.5",
      "3|3.5",
      "1|1.5|NaN",
      "NaN|NaN",
      "NaN|NaN",
      "1|1.5",
      "1|1.5",
      "NaN|NaN",
      "{ a: [ 1, 2, [length]: 2 ] }",
      "[ 1, [ 2, [ 3, [ 4, [ 5, [Array], [length]: 2 ], [length]: 2 ], [length]: 2 ], [length]: 2 ], [length]: 2 ]",
      "{ a: 1, [hidden]: 2 }",
      "Uint8Array(2) [ 0, 0, [BYTES_PER_ELEMENT]: 1, [length]: 2, [byteLength]: 2, [byteOffset]: 0, [buffer]: ArrayBuffer { [byteLength]: 2 } ]",
      "Proxy [ { a: 1 }, {} ]",
      "'str'|5",
      "{ a: { b: { c: [Object] } } }",
      "[ 1, 2 ] after",
      " styled  rest",
      "% x %",
      "100% 1",
      "%%",
      "only one %s",
      "a b { c: 1 } 2",
      "%x %y %5d % 1",
      "a1 %s",
      "5 %s 1",
      "{ a: 1 } %d 2",
      "%s",
      "%s 1",
      "1%",
      "%s %%",
      "a:%s",
      " y",
      "NaN",
      "",
    ].join("\n");
    const specifiersRun = await $`${RUNNER} --inspect-depth=3 ${specifiers}`.nothrow().quiet();
    const specifiersOut = scriptStdout(specifiersRun.stdout.toString());
    if (specifiersRun.exitCode !== 0 || specifiersOut !== expectedSpecifiers)
      throw new Error(`Format specifiers should print:\n${expectedSpecifiers}\ngot (exit ${specifiersRun.exitCode}):\n${specifiersOut}${specifiersRun.stderr.toString()}`);
    // a script that replaces the globals and the prototype methods the formatting would use changes nothing about
    // how it formats, and a replaced method is the script's code, so it is not called: %d of an array whose join was
    // replaced prints NaN and %s of a function whose toString was replaced prints it as the console does, where
    // Node calls the replaced toString and prints replaced
    const replaced = join(tmp, "specifiers-replaced.js");
    writeFileSync(
      replaced,
      [
        "for (const p of [Array.prototype, Object.prototype, Number.prototype, String.prototype, Function.prototype, Error.prototype])",
        "  for (const k of ['join', 'toString', 'valueOf', 'slice', 'indexOf', 'charCodeAt']) if (Object.hasOwn(p, k)) p[k] = () => 'replaced';",
        "Number.parseInt = Number.parseFloat = () => 'replaced';",
        "String = Number = parseInt = parseFloat = () => 'replaced';",
        "console.log('%s|%d|%i|%f|%s|%d|%s|%s', 'a', '42.9', ' 12px', '1.5', new Uint8Array([1, 2]), [7], { f() {} }.f, -0);",
        "",
      ].join("\n"),
    );
    const replacedRun = await $`${RUNNER} ${replaced}`.nothrow().quiet();
    const replacedOut = scriptStdout(replacedRun.stdout.toString()).trim();
    const expectedReplaced = "a|42.9|12|1.5|1,2|NaN|[Function: f]|-0";
    if (replacedRun.exitCode !== 0 || replacedOut !== expectedReplaced)
      throw new Error(`Replaced globals should not change what a specifier prints (${expectedReplaced}), got (exit ${replacedRun.exitCode}): ${replacedOut}${replacedRun.stderr.toString()}`);
    // An object prints after its class's name, as Node 24 names it (#3493): a class and a subclass, a null
    // prototype, a Symbol.toStringTag, a promise and its state, weak collections, iterators with what is left in
    // them, a proxy as its target, boxed values, binary data, subclasses of built-ins, namespaces such as Math,
    // built-in prototypes, URL, URLSearchParams, Headers and Intl, an array whose prototype has no Symbol.iterator,
    // a class that extends a proxy, a class whose chain leads back to itself through a proxy, built-in kinds whose
    // prototype was replaced, a URL subclass past the depth, and an unnamed prototype printed inside itself. The
    // expected lines are Node's for the same script
    // at --inspect-depth=3 (Node's depth 2), each on one line where Node breaks a long one over several. One part
    // differs from Node: an instance whose prototype was set to null prints as [Object: null prototype], where V8
    // still names it by the class that made it ([A: null prototype]), which nothing left on the object records.
    // A constructor that is an accessor is not called.
    const names = join(tmp, "class-names.js");
    writeFileSync(
      names,
      [
        "class A { constructor() { this.x = 1; } }",
        "class B extends A {}",
        "const Anon = (() => class {})();",
        "console.log(new A(), new B(), new Anon(), [new A()], { b: new B() });",
        "console.log(Object.create(null), Object.assign(Object.create(null), { a: 1 }), Object.create(Object.create(null)));",
        "console.log(Object.defineProperty(Object.create(null), Symbol.toStringTag, { value: \"NP\" }));",
        "class T {} Object.defineProperty(T.prototype, Symbol.toStringTag, { value: \"Tag\" });",
        "console.log(new T(), { t: new T() }, Object.defineProperty({}, Symbol.toStringTag, { value: \"Own\", enumerable: false }));",
        "console.log(Promise.resolve(1), Promise.reject(new Error(\"r\")).catch(() => {}) && Promise.resolve([1]), new Promise(() => {}));",
        "const rej = Promise.reject(3); rej.catch(() => {}); console.log(rej);",
        "console.log(new WeakMap(), new WeakSet(), new WeakRef({}));",
        "const m = new Map([[1, \"a\"], [2, \"b\"]]); const st = new Set([1, 2]);",
        "console.log(m.entries(), m.keys(), m.values(), st.values(), st.entries());",
        "const it = m.keys(); it.next(); console.log(it);",
        "console.log([1, 2][Symbol.iterator](), \"ab\"[Symbol.iterator](), ({ *g() { yield 1; } }).g());",
        "console.log(new Proxy(new A(), {}), new Proxy([1, 2], {}), new Proxy(class K {}, {}));",
        "console.log(Object(1), Object(\"ab\"), Object(true), Object(1n), Object(Symbol(\"s\")));",
        "class MyNum extends Number {} console.log(new MyNum(3));",
        "console.log(new ArrayBuffer(2), new DataView(new ArrayBuffer(2)), new Uint8Array(2), new Float64Array(1));",
        "class MyArr extends Uint8Array {} class MyMap extends Map {} class MySet extends Set {}",
        "console.log(new MyArr(1), new MyMap([[1, 2]]), new MySet([1]));",
        "console.log(Math, JSON, Reflect, Atomics, globalThis.Intl === undefined ? \"\" : Intl);",
        "console.log(Map.prototype, Object.getPrototypeOf([].values()), Object.getPrototypeOf(({ *g() {} }).g()));",
        "console.log({ a: { b: { c: new A() } } }, { a: { b: { c: Object.create(null) } } }, { a: { b: { c: new T() } } });",
        "const ctorGetter = Object.create(Object.defineProperty({}, \"constructor\", { get() { throw new Error(\"ran\"); } }));",
        "console.log(ctorGetter);",
        "console.log(Object.setPrototypeOf(new Map(), null), Object.setPrototypeOf([1], null), Object.setPrototypeOf(new A(), null));",
        "console.log(new URL(\"https://a.example/p?q=1#h\"), new URLSearchParams(\"a=1&b=2\"), { u: { v: { w: new URL(\"https://b.example/\") } } });",
        "console.log(new Headers([[\"a\", \"1\"], [\"b\", \"2\"]]));",
        "console.log(new Intl.Locale(\"en-GB\"), { l: new Intl.Locale(\"en\") });",
        "class K {} const ka = Object.setPrototypeOf([3, , 5], K.prototype); console.log(ka, Object.setPrototypeOf(new Float32Array([1]), K.prototype), { a: { b: { ka } } });",
        "console.log(Object.defineProperty(new WeakMap(), \"x\", { get() { return 1; }, enumerable: true }));",
        "const s5 = new String(\"ab\"); s5[5] = 1; console.log({ a: { b: { s5 } } }, s5);",
        "class PB extends new Proxy(class Base {}, {}) {} class MyH extends Headers {} console.log(new PB(), new MyH([[\"a\", \"1\"]]));",
        "class Looped { constructor() { this.x = 1; } } Object.setPrototypeOf(Looped, new Proxy(Looped, {})); console.log(new Looped());",
        "console.log(Object.setPrototypeOf(new WeakSet(), Object.create(null)), Object.setPrototypeOf(new Map([[1, 2]]).keys(), Object.create(null)));",
        "console.log({ a: { b: { c: Object.setPrototypeOf(new WeakMap(), null), d: Object.setPrototypeOf(new Set([1]).values(), null) } } });",
        "class SubU extends URL {} console.log({ a: { b: { c: new SubU(\"https://c.example/\") } } }); console.log(\"%s\", [new SubU(\"https://d.example/\")]);",
        "const cp = Object.create(null); cp.child = Object.create(cp); console.log(cp);",
        "",
      ].join("\n"),
    );
    const expectedNames = [
      "A { x: 1 } B { x: 1 } {} [ A { x: 1 } ] { b: B { x: 1 } }",
      "[Object: null prototype] {} [Object: null prototype] { a: 1 } Object <[Object: null prototype] {}> {}",
      "[Object: null prototype] [NP] {}",
      "T [Tag] {} { t: T [Tag] {} } Object [Own] {}",
      "Promise { 1 } Promise { [ 1 ] } Promise { <pending> }",
      "Promise { <rejected> 3 }",
      "WeakMap { <items unknown> } WeakSet { <items unknown> } WeakRef {}",
      "[Map Entries] { [ 1, 'a' ], [ 2, 'b' ] } [Map Iterator] { 1, 2 } [Map Iterator] { 'a', 'b' } [Set Iterator] { 1, 2 } [Set Entries] { [ 1, 1 ], [ 2, 2 ] }",
      "[Map Iterator] { 2 }",
      "Object [Array Iterator] {} Object [String Iterator] {} Object [Generator] {}",
      "A { x: 1 } [ 1, 2 ] [class K]",
      "[Number: 1] [String: 'ab'] [Boolean: true] [BigInt: 1n] [Symbol: Symbol(s)]",
      "[Number (MyNum): 3]",
      "ArrayBuffer { [Uint8Contents]: <00 00>, [byteLength]: 2 } DataView { [byteLength]: 2, [byteOffset]: 0, [buffer]: ArrayBuffer { [Uint8Contents]: <00 00>, [byteLength]: 2 } } Uint8Array(2) [ 0, 0 ] Float64Array(1) [ 0 ]",
      "MyArr(1) [Uint8Array] [ 0 ] MyMap(1) { 1 => 2 } MySet(1) { 1 }",
      "Object [Math] {} Object [JSON] {} Object [Reflect] {} Object [Atomics] {} Object [Intl] {}",
      "Object [Map] {} Object [Array Iterator] {} Object [Generator] {}",
      "{ a: { b: { c: [A] } } } { a: { b: { c: [Object: null prototype] {} } } } { a: { b: { c: T [Tag] {} } } }",
      "{}",
      "[Map(0): null prototype] {} [Array(1): null prototype] [ 1 ] [Object: null prototype] { x: 1 }",
      "URL { href: 'https://a.example/p?q=1#h', origin: 'https://a.example', protocol: 'https:', username: '', password: '', host: 'a.example', hostname: 'a.example', port: '', pathname: '/p', search: '?q=1', searchParams: URLSearchParams { 'q' => '1' }, hash: '#h' } URLSearchParams { 'a' => '1', 'b' => '2' } { u: { v: { w: URL {} } } }",
      "Headers { a: '1', b: '2' }",
      "Locale [Intl.Locale] {} { l: Locale [Intl.Locale] {} }",
      "K { '0': 3, '2': 5 } K { '0': 1 } { a: { b: { ka: [K] } } }",
      "WeakMap { <items unknown>, x: [Getter] }",
      "{ a: { b: { s5: [String] } } } [String: 'ab'] { '5': 1 }",
      "PB {} Headers { a: '1' }",
      "{ x: 1 }",
      "WeakSet <[Object: null prototype] {}> { <items unknown> } MapIterator <[Object: null prototype] {}> {}",
      "{ a: { b: { c: [WeakMap: null prototype], d: [SetIterator: null prototype] } } }",
      "{ a: { b: { c: SubU [URL] {} } } }",
      "[ SubU [URL] {} ]",
      "[Object: null prototype] { child: Object <[Object: null prototype]> {} }",
      "",
    ].join("\n");
    const namesRun = await $`${RUNNER} --inspect-depth=3 ${names}`.nothrow().quiet();
    const namesOut = scriptStdout(namesRun.stdout.toString());
    if (namesRun.exitCode !== 0 || namesOut !== expectedNames)
      throw new Error(`Class names should print:\n${expectedNames}\ngot (exit ${namesRun.exitCode}):\n${namesOut}${namesRun.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
}

console.log("--max-memory stack refusal is located at the call...");
{
  // A refused stack growth is settled at the first instruction boundary in
  // the callee, since a call skips the boundary; the RangeError is located at
  // the call that needed the stack, as an ordinary stack overflow is (#1494
  // item 11), at the callee's name (ADR 0135), whether or not the callee's
  // first instruction has a source position of its own.
  const tmp = mkdtemp("goccia-stack-memory-location-");
  try {
    const cases: { name: string; body: string[]; expected: string[] }[] = [
      {
        // The callee's first instruction has no source position.
        name: "block.js",
        body: [
          "const r = (n) => {",
          "  const o = { n };",
          "  return n === 0 ? 0 : r(n - 1) + 1;",
          "};",
        ],
        expected: ["--> block.js:5:24", "5 |   return n === 0 ? 0 : r(n - 1) + 1;"],
      },
      {
        // The callee's first instruction is the located `n === 0`.
        name: "expression.js",
        body: [
          "const r = (n) =>",
          "  n === 0 ? 0 : r(n - 1) + 1;",
        ],
        expected: ["--> expression.js:4:17", "4 |   n === 0 ? 0 : r(n - 1) + 1;"],
      },
    ];
    for (const { name, body, expected: located } of cases) {
      writeFileSync(
        join(tmp, name),
        [
          "const keep = [];",
          // Leave headroom for per-object size changes: the preload must fit
          // inside 8 MiB so stack growth, not array construction, is refused.
          "for (let i = 0; i < 20000; i = i + 1) { keep.push({ i, a: [i, i, i, i] }); }",
          ...body,
          "console.log(r(1000000));",
          "",
        ].join("\n"),
      );
      // The depth limit is raised past the recursion, so the memory limit is
      // what stops it on every platform: a 32-bit build's smaller objects
      // leave room for the default 2,200 frames inside 8 MiB.
      const run = await $`${resolve(RUNNER)} ${name} --compat-traditional-for-loop --max-memory=8MiB --max-stack=2000000 2>&1`.cwd(tmp).nothrow().quiet();
      const out = run.text();
      if (run.exitCode !== 1)
        throw new Error(`Stack memory refusal (${name}) should exit 1, got ${run.exitCode}: ${out}`);
      for (const expected of [
        "RangeError: Maximum call stack size exceeded",
        "Suggestion: the call stack reached the memory limit",
        ...located,
      ]) {
        if (!out.includes(expected))
          throw new Error(`Stack memory refusal (${name}) should report "${expected}", got: ${out}`);
      }
      if (out.includes(":0:0"))
        throw new Error(`Stack memory refusal (${name}) must not be located at 0:0, got: ${out}`);
    }
  } finally {
    clean(tmp);
  }
}

console.log("Entry module linking...");
{
  const tmp = mkdtemp("goccia-entry-link-");
  try {
    const files: Record<string, string> = {
      "marker.js": 'console.log("marker evaluated");\nexport const ready = "ready";\n',
      "dep.js": 'console.log("dep evaluated");\nexport const present = 1;\n',
      "ns-barrel.js": 'console.log("barrel evaluated");\nexport * as ns from "./dep.js";\n',
      "star-a.js": 'console.log("star-a evaluated");\nexport const dup = "a";\n',
      "star-b.js": 'console.log("star-b evaluated");\nexport const dup = "b";\n',
      "star-both.js": 'export * from "./star-a.js";\nexport * from "./star-b.js";\n',
      "cycle-a.js": 'import { nothere } from "./cycle-b.js";\nconsole.log("cycle-a evaluated");\nexport const fromA = 1;\n',
      "cycle-b.js": 'import { fromA } from "./cycle-a.js";\nconsole.log("cycle-b evaluated");\nexport const fromB = 1;\n',
    };
    for (const [name, source] of Object.entries(files)) writeFileSync(join(tmp, name), source);

    const cases: Array<[string, string, string]> = [
      ["named", 'import { missing } from "./dep.js";', 'Module "./dep.js" has no export named "missing"'],
      ["aliased", 'import { missing as renamed } from "./dep.js";', 'Module "./dep.js" has no export named "missing"'],
      ["default", 'import fallback from "./dep.js";', 'Module "./dep.js" has no export named "default"'],
      ["re-export", 'export { missing } from "./dep.js";', 'Module "./dep.js" has no export named "missing"'],
      ["namespace re-export", 'import { ns, nope } from "./ns-barrel.js";', 'Module "./ns-barrel.js" has no export named "nope"'],
      ["star-export ambiguity", 'import { dup } from "./star-both.js";', 'Module "./star-both.js" has no export named "dup"'],
      ["cycle", 'import "./cycle-a.js";', 'Module "./cycle-b.js" has no export named "nothere"'],
    ];
    for (const [label, badImport, message] of cases) {
      const entry = join(tmp, "entry.js");
      // A valid import ahead of the bad one: linking the whole graph first means
      // even it must not evaluate.
      writeFileSync(
        entry,
        ['import { ready } from "./marker.js";', badImport, 'console.log("entry evaluated");', ""].join("\n"),
      );
      for (const sourceType of ["script", "module"]) {
        const run = await $`${RUNNER} ${entry} --source-type=${sourceType} 2>&1`.nothrow().quiet();
        const out = run.text();
        if (run.exitCode !== 1)
          throw new Error(`Entry link (${label}, ${sourceType}) should exit 1, got ${run.exitCode}: ${out}`);
        if (!out.includes(`SyntaxError: ${message}`))
          throw new Error(`Entry link (${label}, ${sourceType}) should throw SyntaxError: ${message}, got: ${out}`);
        const location = label === "cycle" ? "cycle-a.js:1:1" : "entry.js:2:1";
        if (!out.includes(location))
          throw new Error(`Entry link (${label}, ${sourceType}) should report ${location}, got: ${out}`);
        // Diagnostic code frames can contain the source of the console calls.
        if (out.split(/\r?\n/).some((line) => /^[a-z-]+ evaluated$/.test(line.trim())))
          throw new Error(`Entry link (${label}, ${sourceType}) must fail before any module evaluates, got: ${out}`);
      }
    }

    // Each REPL input links its own requests: a failed input evaluates nothing,
    // and the module it linked evaluates once a later input imports it.
    const repl = spawnSync([join(process.cwd(), REPL)], {
      cwd: tmp,
      stdin: new TextEncoder().encode(
        [
          'import { ready } from "./marker.js"; import { missing } from "./dep.js";',
          'import { ready } from "./marker.js"; [ready, "linked"].join(":");',
          "",
        ].join("\n"),
      ),
      stdout: "pipe",
      stderr: "pipe",
    });
    const output = normalizeLineEndings(repl.stdout.toString() + repl.stderr.toString());
    if (!output.includes('SyntaxError: Module "./dep.js" has no export named "missing"'))
      throw new Error(`REPL should reject a missing import at link time, got: ${output}`);
    if (output.includes("dep evaluated") || output.split("marker evaluated").length !== 2)
      throw new Error(`REPL should evaluate only the later input's module, once, got: ${output}`);
    if (!output.includes("ready:linked"))
      throw new Error(`REPL should run the input after a failed link, got: ${output}`);
  } finally {
    clean(tmp);
  }
}

// -- Entry module evaluated once (#1447) --------------------------------------

// ES2026 §16.2.1.6.1.3.1 InnerModuleEvaluation: a module record evaluates once,
// and an import that resolves to the entry's own file must get the entry's own
// record (§16.2.1.10 HostLoadImportedModule). The entry is the file the runner
// was given, so the path it was named by (relative, ./, absolute) and the .gbc
// form can only be exercised from the CLI. tests/language/modules covers the
// test runner, live bindings and the temporal dead zone.
console.log("Entry module evaluated once...");
{
  const tmp = mkdtemp("goccia-entry-once-");
  // The runner names a relative entry by the working directory getcwd()
  // reports, and on macOS that has the /var -> /private/var symlink resolved
  // while tmpdir() keeps /var. abs.mjs must import itself by the spelling
  // the runner gives it; one file reached through two spellings is #1498.
  // Plain realpathSync keeps a Windows 8.3 name, as getcwd() does there.
  const runnerTmp = realpathSync(tmp);
  try {
    const files: Record<string, string> = {
      "self.mjs": 'import "./self.mjs";\nconsole.log("self ran");\n',
      "abs.mjs": `import ${JSON.stringify(join(runnerTmp, "abs.mjs"))};\nconsole.log("abs ran");\n`,
      "id.mjs": 'export const o = {};\nimport { o as p } from "./id.mjs";\nconsole.log("same record:", o === p);\n',
      "cycle-a.mjs": 'import "./cycle-b.mjs";\nconsole.log("a ran");\n',
      "cycle-b.mjs": 'import "./cycle-a.mjs";\nconsole.log("b ran");\n',
      "self.js": 'import "./self.js";\nconsole.log("self ran");\n',
      "id.js": 'export const o = {};\nimport { o as p } from "./id.js";\nconsole.log("same record:", o === p);\n',
      "cycle-a.js": 'import "./cycle-b.js";\nconsole.log("a ran");\n',
      "cycle-b.js": 'import "./cycle-a.js";\nconsole.log("b ran");\n',
      "bundled.mjs": 'import "./bundled.gbc";\nconsole.log("bundled ran");\n',
    };
    for (const [name, source] of Object.entries(files)) writeFileSync(join(tmp, name), source);

    const programOutput = (out: string): string[] =>
      normalizeLineEndings(out)
        .split("\n")
        .filter((line) => line.endsWith(" ran") || line.startsWith("same record:"));
    const expectRun = async (label: string, args: string[], expected: string[]): Promise<void> => {
      const run = await $`${join(process.cwd(), RUNNER)} ${args}`.cwd(tmp).nothrow().quiet();
      const out = run.text() + run.stderr.toString();
      const lines = programOutput(out);
      if (run.exitCode !== 0 || JSON.stringify(lines) !== JSON.stringify(expected))
        throw new Error(`${label}: expected ${JSON.stringify(expected)}, got exit ${run.exitCode}: ${out}`);
    };

    // Module source: the entry record is the one its own path resolves to.
    for (const entry of ["self.mjs", "./self.mjs", join(tmp, "self.mjs")])
      await expectRun(`module entry ${entry}`, [entry], ["self ran"]);
    await expectRun("module entry importing itself by absolute path",
      ["abs.mjs"], ["abs ran"]);
    await expectRun("module entry record identity",
      ["id.mjs"], ["same record: true"]);
    await expectRun("module entry in a cycle",
      ["cycle-a.mjs"], ["b ran", "a ran"]);
    await expectRun("--source-type=module entry",
      ["self.js", "--source-type=module"], ["self ran"]);

    // No explicit source type: a .js entry with an import declaration is a
    // Module (ADR 0140), so it gets the same single record as above.
    await expectRun("detected module entry importing itself",
      ["self.js"], ["self ran"]);
    await expectRun("detected module entry record identity",
      ["id.js"], ["same record: true"]);
    await expectRun("detected module entry in a cycle",
      ["cycle-a.js"], ["b ran", "a ran"]);

    // Script source: the entry is a Script Record (§16.1.4), not a Module
    // Record, so its own path names a separate module record. That module
    // evaluates once, before the script body, and its bindings are its own.
    await expectRun("script entry importing itself",
      ["self.js", "--source-type=script"], ["self ran", "self ran"]);
    await expectRun("script entry record identity",
      ["id.js", "--source-type=script"], ["same record: true", "same record: false"]);
    await expectRun("script entry in a cycle",
      ["cycle-a.js", "--source-type=script"], ["a ran", "b ran", "a ran"]);


    // A bundled module-source entry is the .gbc file: an import of that file
    // gets the running entry instead of reading the bytecode as source.
    const bundle = await $`${join(process.cwd(), BUNDLER)} bundled.mjs`.cwd(tmp).nothrow().quiet();
    if (bundle.exitCode !== 0) throw new Error(`Bundling bundled.mjs failed: ${bundle.text()}`);
    await expectRun("module .gbc entry importing itself", ["bundled.gbc", "--source-type=module"], ["bundled ran"]);
  } finally {
    clean(tmp);
  }
}

// -- Entry waits for a dependency's top-level await (#1652) --------------------

// ES2026 §16.2.1.6.1.3.1 InnerModuleEvaluation: a module the entry imports that
// evaluates asynchronously is one of the entry's pending dependencies, so the
// entry's body runs once it has evaluated (§16.2.1.6.1.3.4
// AsyncModuleExecutionFulfilled) and not at all if it fails (§16.2.1.6.1.3.5
// AsyncModuleExecutionRejected). tests/language/modules covers the order and a
// cycle; this covers the run's exit status, its --print result, and a
// dependency waiting on a timer.
console.log("Entry waits for a dependency's top-level await...");
{
  const tmp = mkdtemp("goccia-entry-tla-");
  try {
    const files: Record<string, string> = {
      "dep.mjs": 'console.log("dep start");\nexport let later = "before";\nawait 0;\nlater = "after";\nconsole.log("dep end");\n',
      "order.mjs": 'import { later } from "./dep.mjs";\nconsole.log("entry " + later);\n',
      "print.mjs": 'import { later } from "./dep.mjs";\n"completion " + later;\n',
      "failing-dep.mjs": 'export let later = "before";\nawait 0;\nthrow new Error("dependency failed");\n',
      "failing.mjs": 'import { later } from "./failing-dep.mjs";\nconsole.log("entry ran");\n',
      "timer-dep.mjs": 'export let later = "before";\nawait new Promise((resolve) => setTimeout(resolve, 5));\nlater = "after";\n',
      "timer.test.mjs": 'import { later } from "./timer-dep.mjs";\nconst atEntry = later;\ntest("the entry ran after the timer", () => { expect(atEntry).toBe("after"); });\n',
    };
    for (const [name, source] of Object.entries(files)) writeFileSync(join(tmp, name), source);

    const lines = (out: string, prefixes: string[]): string[] =>
      normalizeLineEndings(out)
        .split("\n")
        .filter((line) => prefixes.some((prefix) => line.startsWith(prefix)));

    const order = await $`${join(process.cwd(), RUNNER)} order.mjs`.cwd(tmp).nothrow().quiet();
    const orderLines = lines(order.text(), ["dep ", "entry "]);
    if (order.exitCode !== 0 || JSON.stringify(orderLines) !== JSON.stringify(["dep start", "dep end", "entry after"]))
      throw new Error(`entry order: got exit ${order.exitCode}: ${order.text()}${order.stderr}`);

    const failing = await $`${join(process.cwd(), RUNNER)} failing.mjs`.cwd(tmp).nothrow().quiet();
    const failingOut = failing.text() + failing.stderr.toString();
    if (failing.exitCode === 0 || failingOut.includes("entry ran") || !failingOut.includes("dependency failed"))
      throw new Error(`failing dependency: got exit ${failing.exitCode}: ${failingOut}`);

    const print = await $`${join(process.cwd(), RUNNER)} print.mjs --print`.cwd(tmp).nothrow().quiet();
    if (print.exitCode !== 0 || !lines(print.text(), ["completion "]).includes("completion after"))
      throw new Error(`--print result: got exit ${print.exitCode}: ${print.text()}${print.stderr}`);

    const timer = await $`${join(process.cwd(), TESTRUNNER)} -P timer.test.mjs`.cwd(tmp).nothrow().quiet();
    if (timer.exitCode !== 0)
      throw new Error(`timer dependency: got exit ${timer.exitCode}: ${timer.text()}${timer.stderr}`);
  } finally {
    clean(tmp);
  }
}

// -- Timers: containment and uncaught attribution ------------------------------

// Two properties that only show up in the runner's output, so neither can be
// asserted from inside a suite.
console.log("Timers (containment and uncaught attribution)...");
{
  const tmp = mkdtemp("goccia-timers-");
  try {
    // A timer callback that throws is an uncaught error in Node, not something
    // the frame that happened to be awaiting can catch. It must therefore leave
    // the await alone AND still fail the test that scheduled it — reporting it
    // at the await made an unrelated try/catch swallow it and left the awaited
    // promise pending on top of that.
    const uncaught = join(tmp, "uncaught.test.js");
    writeFileSync(
      uncaught,
      [
        'test("a throwing timer does not surface at an unrelated await", async () => {',
        "  let caughtHere = null;",
        "  setTimeout(() => { throw new Error('from-the-timer'); }, 0);",
        "  try {",
        "    const value = await new Promise((resolve) => setTimeout(() => resolve('resolved'), 5));",
        "    console.log('AWAIT-RESULT: ' + value);",
        "  } catch (error) {",
        "    caughtHere = error.message;",
        "  }",
        "  console.log('CAUGHT-AT-AWAIT: ' + caughtHere);",
        "});",
        "",
      ].join("\n"),
    );
    const out = (
      await $`${TESTRUNNER} ${uncaught} --no-progress 2>&1`.nothrow()
    ).text();

    if (!out.includes("AWAIT-RESULT: resolved"))
      throw new Error(
        `a throwing timer must not disturb the awaiting frame, got: ${out}`,
      );
    if (!out.includes("CAUGHT-AT-AWAIT: null"))
      throw new Error(
        `a throwing timer must not be catchable at the await, got: ${out}`,
      );
    if (!out.includes("uncaught exception in a timer callback"))
      throw new Error(
        `a throwing timer must fail the test that scheduled it, got: ${out}`,
      );
    if (!out.includes("from-the-timer"))
      throw new Error(`the timer's own error must be named, got: ${out}`);

    // The timer surface is the runner's alone. The loader gets neither the
    // globals nor the module, so a sandboxed script cannot schedule anything.
    const probe = join(tmp, "probe.js");
    writeFileSync(
      probe,
      [
        'console.log("setTimeout=" + typeof setTimeout);',
        'console.log("setInterval=" + typeof setInterval);',
        'console.log("clearTimeout=" + typeof clearTimeout);',
        "",
      ].join("\n"),
    );
    const loaderOut = (await $`${RUNNER} ${probe} 2>&1`.nothrow()).text();
    for (const absent of [
      "setTimeout=undefined",
      "setInterval=undefined",
      "clearTimeout=undefined",
    ]) {
      if (!loaderOut.includes(absent))
        throw new Error(
          `GocciaRunner must not expose the timer globals (${absent}), got: ${loaderOut}`,
        );
    }

    const moduleProbe = join(tmp, "module-probe.js");
    writeFileSync(
      moduleProbe,
      [
        'import * as timers from "goccia:timers";',
        "console.log(typeof timers);",
        "",
      ].join("\n"),
    );
    const moduleOut = (
      await $`${RUNNER} ${moduleProbe} --source-type=module 2>&1`.nothrow()
    ).text();
    if (moduleOut.includes("object"))
      throw new Error(
        `GocciaRunner must not resolve goccia:timers, got: ${moduleOut}`,
      );
  } finally {
    clean(tmp);
  }
}

// -- Global injection (TestRunner) ---------------------------------------------

// The runner grew --global/--globals so a suite can be handed a host global it
// needs. `process` is the case that forced it: GocciaScript has none, and
// vi.stubEnv has nowhere to write without one.
console.log("Global injection (TestRunner)...");
{
  const tmp = mkdtemp("goccia-testrunner-globals-");
  try {
    const suite = join(tmp, "globals.test.js");
    writeFileSync(
      suite,
      [
        'describe("injected", () => {',
        '  test("reads the injected global", () => {',
        '    expect(process.env.PRESET).toBe("from-host");',
        "  });",
        "});",
        "",
      ].join("\n"),
    );

    const inline = await $`${TESTRUNNER} ${suite} --no-progress --global ${'process={"env":{"PRESET":"from-host"}}'} 2>&1`.nothrow();
    if (inline.exitCode !== 0)
      throw new Error(`--global should inject process, got: ${inline.text()}`);

    const globalsFile = join(tmp, "env.json");
    writeFileSync(globalsFile, JSON.stringify({ process: { env: { PRESET: "from-host" } } }));
    const fromFile = await $`${TESTRUNNER} ${suite} --no-progress --globals=${globalsFile} 2>&1`.nothrow();
    if (fromFile.exitCode !== 0)
      throw new Error(`--globals should inject process, got: ${fromFile.text()}`);

    // Without the injection the suite must fail on the missing global rather
    // than quietly reading undefined.
    const without = await $`${TESTRUNNER} ${suite} --no-progress 2>&1`.nothrow();
    if (without.exitCode === 0)
      throw new Error("Suite should fail when process is not injected");
    if (!without.text().includes("process"))
      throw new Error(`Missing-global failure should name process, got: ${without.text()}`);
  } finally {
    clean(tmp);
  }
}

// -- Example scripts (Loader) ---------------------------------------------------

console.log("Example scripts...");
// The examples in folders of their own run in test-examples.ts.
const stableExamples = [...new Bun.Glob("*.js").scanSync({ cwd: "examples" })]
  .sort()
  .map((path) => join("examples", path));
await $`${RUNNER} ${stableExamples}`.quiet();

console.log("\nAll test-cli.ts tests passed.");
