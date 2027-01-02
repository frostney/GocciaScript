#!/usr/bin/env bun
/** Allocation profiling through the real loader and host-run benchmarks.
 * Also called by test-cli-apps.ts, so the CLI CI gate runs these regressions.
 */
import { mkdirSync, readFileSync, writeFileSync } from "fs";
import { join, resolve } from "path";
import { BENCHRUNNER, BUNDLER, RUNNER } from "./test-cli/binaries";
import { expectGrowsLinearly, GROWTH_FACTOR, GROWTH_ROUNDS } from "./test-cli/growth";
import { clean, mkdtemp } from "./test-cli/tmpdir";
import { spawnSync } from "./test-cli/spawn";

type FunctionProfile = { name: string; calls: number; allocations: number };

export function verifyAllocationProfiles(): void {
  const tmp = mkdtemp("goccia-profiling-");
  try {
    for (const host of ["loader", "benchmark"] as const) {
      let previousAllocations = 0;
      for (const count of [1, 100]) {
        const source = join(tmp, `${host}-${count}.mjs`);
        const output = join(tmp, `${host}-${count}.json`);
        writeFileSync(source, [
          ...(host === "benchmark" ? ['import { bench } from "goccia:microbench";'] : []),
          "const allocateObjects = () => {",
          "  const objects = [];",
          ...Array.from({ length: count }, (_, index) => `  objects.push({ value: ${index} });`),
          "  return objects;",
          "};",
          "const nestedAllocation = () => ({ nested: true });",
          "const nestedThrow = () => { throw { failed: true }; };",
          "const workload = () => {",
          "  [0].map(nestedAllocation);",
          "  try { [0].map(nestedThrow); } catch {}",
          "  return allocateObjects();",
          "};",
          ...(host === "benchmark" ? [
            'bench("allocations", workload);',
            "const afterAwait = () => ({ resumed: true });",
            "const setupAllocation = () => ({ setup: true });",
            "const teardownAllocation = () => ({ teardown: true });",
            'bench("generator and async", {',
            "  *run() {",
            "    setupAllocation();",
            "    try {",
            "      yield async () => { await Promise.resolve(); return afterAwait(); };",
            "    } finally { teardownAllocation(); }",
            "  },",
            "}.run);",
          ] : ["workload();"]),
        ].join("\n"));
        const proc = spawnSync([
          resolve(host === "benchmark" ? BENCHRUNNER : RUNNER), source,
          "--profile=all", `--profile-output=${output}`,
          ...(host === "benchmark"
            ? ["--profile-deterministic", "--no-progress", "--format=compact-json"]
            : ["--output=json"]),
        ], { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
        if (proc.exitCode !== 0)
          throw new Error(`${host} profiling exited ${proc.exitCode}: ${proc.stderr.toString()}\n${proc.stdout.toString()}`);
        if (host === "benchmark") {
          const report = JSON.parse(proc.stdout.toString());
          const benchmarks = report.files?.[0]?.benchmarks;
          if (benchmarks?.length !== 2 || benchmarks.some((bench: { iterations: number }) => bench.iterations !== 1))
            throw new Error("Deterministic benchmark must run exactly once");
        }
        const profile = JSON.parse(readFileSync(output, "utf-8"));
        const names = ["allocateObjects", "nestedAllocation", "nestedThrow"];
        if (host === "benchmark") names.push("afterAwait", "setupAllocation", "teardownAllocation");
        for (const name of names) {
          const fn = profile.functions?.find((entry: FunctionProfile) => entry.name === name);
          if (fn?.calls !== 1 || !Number.isSafeInteger(fn.allocations) || fn.allocations <= 0)
            throw new Error(`${host}: ${name} must record one call and positive allocations: ${JSON.stringify(fn)}`);
          if (name === "allocateObjects") {
            if (fn.allocations < count || fn.allocations <= previousAllocations)
              throw new Error(`${host}: allocations must grow with objects created: ${fn.allocations} after ${previousAllocations}`);
            previousAllocations = fn.allocations;
          }
        }
        if (host === "benchmark") {
          // The JSON report omits functions with no calls after ResetCounts.
          if (profile.functions.some((entry: FunctionProfile) => entry.name === "<module>"))
            throw new Error("Deterministic profiling must exclude module registration allocations");
        }
      }
    }
  } finally {
    clean(tmp);
  }
}

type CompileFunction = {
  name: string; sourceFile: string; line: number; column: number;
  lexTimeNs: number; parseTimeNs: number; compileTimeNs: number;
  tokens: number; instructions: number; counters: Record<string, number>;
};

const COMPILE_COUNTERS = [
  "nodesCompiled", "constantEmitAttempts", "constantEvaluationVisits",
  "expressionTypeVisits", "numberProofVisits", "localLookups",
  "localLookupProbes", "upvalueResolutions", "upvalueListProbes",
  "localListScans", "parameterNameProbes", "bindingNameLookups",
  "bindingNameProbes", "directEvalRecordProbes", "typeArgumentProbeTokens",
  "arrowProbeTokens", "parameterInitializerVisits", "parameterInitializerSourceChecks",
  "moduleNameLookups", "moduleNameProbes", "moduleRecordLookups", "moduleRecordProbes",
  "moduleRequestLookups", "moduleRequestProbes",
];

/** --profile=compile: one record per source function and file, parse and
 * compile meeting in it, imported modules included, engine shims left out,
 * and `all` keeping its meaning. */
export function verifyCompileProfiles(): void {
  const tmp = mkdtemp("goccia-compile-profile-");
  try {
    const nodes: number[] = [];
    for (const count of [50, 100]) {
      const dir = join(tmp, `n${count}`);
      mkdirSync(dir);
      writeFileSync(join(dir, "dep.mjs"), "export const twice = (x = 0) => x * 2;\n");
      writeFileSync(join(dir, "main.mjs"), [
        'import { twice } from "./dep.mjs";',
        "const big = (p) => {",
        ...Array.from({ length: count }, (_, i) => `  const v${i} = p + ${i};`),
        `  const { ${Array.from({ length: 8 }, (_, i) => `k${i}`).join(", ")} } = { k0: v0 };`,
        "  return twice(v0) + (k0 ?? 0);",
        "};",
        "console.log(big(1));",
      ].join("\n"));
      const output = join(dir, "profile.json");
      const proc = spawnSync([resolve(RUNNER), join(dir, "main.mjs"),
        "--profile=compile", `--profile-output=${output}`],
        { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
      if (proc.exitCode !== 0)
        throw new Error(`compile profiling exited ${proc.exitCode}: ${proc.stderr.toString()}`);
      const stdout = proc.stdout.toString();
      for (const heading of ["Compile Profile:", "Compile Profile Functions", "Compile Profile Work", "Compile Profile Nodes by Kind"])
        if (!stdout.includes(heading)) throw new Error(`compile profile text lacks ${heading}:\n${stdout}`);
      const profile = JSON.parse(readFileSync(output, "utf-8"));
      for (const key of ["opcodes", "opcodePairs", "scalarFastPath", "shapeSaturation", "functions", "compile"])
        if (!(key in profile)) throw new Error(`profile JSON lacks ${key}`);
      const compile = profile.compile;
      const files: string[] = compile.files.map((file: { sourceFile: string }) => file.sourceFile);
      if (files.length !== 2 || !files.some((f) => f.endsWith("main.mjs")) || !files.some((f) => f.endsWith("dep.mjs")))
        throw new Error(`compile profile must report main.mjs and dep.mjs only, not engine shims: ${JSON.stringify(files)}`);
      for (const counter of COMPILE_COUNTERS)
        if (!Number.isSafeInteger(compile.counters[counter]))
          throw new Error(`compile counters lack ${counter}`);
      const big = compile.functions.find((fn: CompileFunction) => fn.name === "big");
      if (!big || big.line !== 2 || big.column !== 13 || !big.sourceFile.endsWith("main.mjs"))
        throw new Error(`big must be one record at main.mjs:2:13: ${JSON.stringify(big)}`);
      for (const field of ["lexTimeNs", "parseTimeNs", "compileTimeNs", "tokens", "instructions"] as const)
        if (!(big[field] > 0)) throw new Error(`big must record ${field}: ${JSON.stringify(big)}`);
      if (big.counters.bindingNameLookups < 8)
        throw new Error(`big's pattern must count its binding-name lookups: ${JSON.stringify(big.counters)}`);
      const twice = compile.functions.find((fn: CompileFunction) => fn.name === "twice");
      if (!twice?.sourceFile.endsWith("dep.mjs") || !(twice.compileTimeNs > 0))
        throw new Error(`the imported module's function must be profiled: ${JSON.stringify(twice)}`);
      if (twice.counters.parameterInitializerVisits !== 1)
        throw new Error(`one default must visit one parameter: ${JSON.stringify(twice.counters)}`);
      nodes.push(big.counters.nodesCompiled);
    }
    if (nodes[1] < nodes[0] * 1.8)
      throw new Error(`nodes compiled must grow with the source: ${nodes.join(" -> ")}`);

    // Function-constructor code is a unit of its own per source: two
    // sources stay apart even at the same positions, and a repeated source
    // adds to its own records.
    const dynamic = join(tmp, "dynamic.js");
    const dynamicOutput = join(tmp, "dynamic.json");
    writeFileSync(dynamic, [
      'const a = new Function("return 1;");',
      'const b = new Function("return 2 + 3;");',
      'const c = new Function("return 1;");',
      'const d = new Function("x", "0;");',
      'const e = new Function("x,0;");',
      'const f = new Function("x//", "//\\0return 1;");',
      'const g = new Function("x//\\0//", "return 1;");',
      "console.log(a() + b() + c(), d(1), e, f, g);",
    ].join("\n"));
    const dyn = spawnSync([resolve(RUNNER), dynamic, "--unsafe-function-constructor",
      "--profile=compile", `--profile-output=${dynamicOutput}`],
      { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (dyn.exitCode !== 0) throw new Error(`dynamic profiling exited ${dyn.exitCode}: ${dyn.stderr.toString()}`);
    const units: string[] = JSON.parse(readFileSync(dynamicOutput, "utf-8")).compile.files
      .map((file: { sourceFile: string }) => file.sourceFile).filter((name: string) => name.startsWith("<Function>#"));
    if (units.length !== 6)
      throw new Error(`each Function-constructor source must be its own unit: ${JSON.stringify(units)}`);

    // The validation parses of the parameters and the body are units of their
    // own: a nested function keeps one record in the wrapper's unit, at the
    // wrapper's position, even after multi-line parameters.
    const nested = join(tmp, "nested.js");
    const nestedOutput = join(tmp, "nested.json");
    writeFileSync(nested, 'const h = new Function("x\\n", "return () => x;");\nconsole.log(h(4)());\n');
    const nest = spawnSync([resolve(RUNNER), nested, "--unsafe-function-constructor",
      "--profile=compile", `--profile-output=${nestedOutput}`],
      { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (nest.exitCode !== 0) throw new Error(`nested dynamic profiling exited ${nest.exitCode}: ${nest.stderr.toString()}`);
    const nestedProfile = JSON.parse(readFileSync(nestedOutput, "utf-8")).compile;
    const wrapperUnit = nestedProfile.files.find((file: { sourceFile: string }) => file.sourceFile.startsWith("<Function>#"));
    const arrows = nestedProfile.functions.filter((fn: CompileFunction) =>
      fn.sourceFile === wrapperUnit?.sourceFile && fn.name !== "<module>" && fn.name !== "anonymous");
    if (arrows.length !== 1 || !(arrows[0].parseTimeNs > 0) || !(arrows[0].compileTimeNs > 0))
      throw new Error(`the nested arrow must be one record with its parse and compile: ${JSON.stringify(arrows)}`);
    for (const kind of ["<Function:params>#", "<Function:body>#"])
      if (!nestedProfile.files.some((file: { sourceFile: string }) => file.sourceFile.startsWith(kind)))
        throw new Error(`the validation parse ${kind} must be its own unit: ${JSON.stringify(nestedProfile.files)}`);

    // `all` stays opcodes and functions: the compile section is present and empty.
    const source = join(tmp, "n50", "main.mjs");
    const output = join(tmp, "all.json");
    const all = spawnSync([resolve(RUNNER), source, "--profile=all", `--profile-output=${output}`],
      { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (all.exitCode !== 0) throw new Error(`--profile=all exited ${all.exitCode}: ${all.stderr.toString()}`);
    if (all.stdout.toString().includes("Compile Profile"))
      throw new Error("--profile=all must not print the compile profile");
    const allProfile = JSON.parse(readFileSync(output, "utf-8"));
    if (allProfile.compile?.functions?.length !== 0 || allProfile.compile?.files?.length !== 0)
      throw new Error(`--profile=all must leave the compile section empty: ${JSON.stringify(allProfile.compile)}`);
  } finally {
    clean(tmp);
  }
}

/** Each counter grows with the source shape that exercises it, so a
 * refactor that stops counting an operation fails here. The shapes are
 * compiled at three sizes, each twice the last: a counter linear in the
 * size (or faster) grows by at least about twice as much over the second
 * step as over the first, whatever constant work it also counts. */
export function verifyCompileCounterGrowth(): void {
  const tmp = mkdtemp("goccia-compile-counters-");
  try {
    const shapes = (n: number): string => {
      const range = Array.from({ length: n }, (_, i) => i);
      return [
        `const chain = (p) => ${range.map(() => "p").join(" + ")};`,
        `const params = (${range.map((i) => `a${i}`).join(", ")}) => a0;`,
        `const defaults = (${range.map((i) => `d${i} = 1`).join(", ")}) => d0;`,
        ...range.map((i) => `const closureDefault${i} = (f = () => 1, plain) => plain;`),
        `const pattern = () => { const { ${range.map((i) => `b${i}`).join(", ")} } = {}; return b0; };`,
        `const evalScope = () => { let ${range.map((i) => `e${i}`).join(",")}; eval(""); };`,
        `const constructors = (X) => ${range.map(() => "new X < ").join("")}0;`,
        "const outer = (p) => {",
        ...range.map((i) => `  let x${i} = p + ${i};`),
        "  const inner = () => {",
        ...range.map((i) => `    const y${i} = x${i};`),
        "    return y0;",
        "  };",
        "  return inner;",
        "};",
        "const sw = (d) => {",
        "  switch (d) {",
        ...range.map((i) => `    case ${i}: const s${i} = ${i}; break;`),
        "  }",
        "};",
        "console.log(chain(1), params(1), pattern(), outer(1)(), sw(1));",
      ].join("\n");
    };
    // A module's names are searched as it is collected and linked, which a
    // Script never does: a module of n exports that imports n names from one
    // of n exports counts the module-name lookups.
    const moduleShapes = (n: number): Record<string, string> => {
      const range = Array.from({ length: n }, (_, i) => i);
      return {
        [`module-dep-${n}.mjs`]: range.map((i) => `export const d${i} = ${i};`).join("\n"),
        [`module-shapes-${n}.mjs`]: [
          `import { ${range.map((i) => `d${i}`).join(", ")} } from "./module-dep-${n}.mjs";`,
          ...range.map((i) => `export const m${i} = d${i};`),
          "console.log(m0);",
        ].join("\n"),
      };
    };
    // A program of n modules, one importing each of the others, counts the
    // searches for a module record and among one module's requests. Only
    // those counters are taken from its run, so its other work leaves the
    // shapes above as the other counters' measure.
    const recordShapes = (n: number): Record<string, string> => {
      const range = Array.from({ length: n }, (_, i) => i);
      return {
        ...Object.fromEntries(range.map((i) => [`module-leaf-${n}-${i}.mjs`, `export const l = ${i};`])),
        [`module-records-${n}.mjs`]: [
          ...range.map((i) => `import { l as l${i} } from "./module-leaf-${n}-${i}.mjs";`),
          `console.log(l${n - 1});`,
        ].join("\n"),
      };
    };
    const recordCounters = ["moduleRecordLookups", "moduleRecordProbes", "moduleRequestLookups", "moduleRequestProbes"];
    const totals: Record<string, number>[] = [];
    // Every size keeps more than 64 locals in a scope, past the point where
    // lookups switch from a scan to a hashed index.
    for (const n of [80, 160, 320]) {
      writeFileSync(join(tmp, `shapes-${n}.js`), shapes(n));
      for (const [name, text] of Object.entries({ ...moduleShapes(n), ...recordShapes(n) }))
        writeFileSync(join(tmp, name), text);
      const total: Record<string, number> = {};
      for (const base of [`shapes-${n}.js`, `module-shapes-${n}.mjs`, `module-records-${n}.mjs`]) {
        const output = join(tmp, `${base}.json`);
        const proc = spawnSync([resolve(RUNNER), join(tmp, base), "--profile=compile", `--profile-output=${output}`],
          { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
        if (proc.exitCode !== 0)
          throw new Error(`counter shapes (${base}) exited ${proc.exitCode}: ${proc.stderr.toString()}`);
        const counters: Record<string, number> = JSON.parse(readFileSync(output, "utf-8")).compile.counters;
        const taken = base.startsWith("module-records-") ? recordCounters : COMPILE_COUNTERS;
        for (const counter of taken) total[counter] = (total[counter] ?? 0) + counters[counter];
      }
      totals.push(total);
    }
    for (const counter of COMPILE_COUNTERS) {
      const [small, medium, large] = totals.map((total) => total[counter]);
      const [first, second] = [medium - small, large - medium];
      if (!(first > 0) || second < first * 1.8)
        throw new Error(`${counter} must count its operation and grow with the source: ${small} -> ${medium} -> ${large}`);
    }

    // The benchmark runner profiles the compile of a benchmark file too.
    const bench = join(tmp, "bench.mjs");
    const output = join(tmp, "bench.json");
    writeFileSync(bench, [
      'import { bench } from "goccia:microbench";',
      "const work = (n) => n * 2;",
      'bench("work", () => work(2));',
    ].join("\n"));
    const proc = spawnSync([resolve(BENCHRUNNER), bench, "--profile=compile",
      `--profile-output=${output}`, "--no-progress", "--format=compact-json"],
      { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (proc.exitCode !== 0)
      throw new Error(`benchmark compile profiling exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    const work = JSON.parse(readFileSync(output, "utf-8")).compile.functions
      .find((fn: CompileFunction) => fn.name === "work");
    if (!work || !(work.compileTimeNs > 0) || !(work.parseTimeNs > 0))
      throw new Error(`the benchmark runner must profile the benchmark's functions: ${JSON.stringify(work)}`);
  } finally {
    clean(tmp);
  }
}

/** Compiles `text` as `<base>.<extension>` in `tmp` with `--profile=compile`
 * and returns the counters of its compile profile. `what` names the source in
 * the error for a run that fails. */
function compileCounters(tmp: string, base: string, extension: string, text: string,
  what: string, flags: string[] = []): Record<string, number> {
  const source = join(tmp, `${base}.${extension}`);
  const output = join(tmp, `${base}.json`);
  writeFileSync(source, text);
  const proc = spawnSync([resolve(RUNNER), source, ...flags, "--profile=compile", `--profile-output=${output}`],
    { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
  if (proc.exitCode !== 0)
    throw new Error(`${what} exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  return JSON.parse(readFileSync(output, "utf-8")).compile.counters;
}

/** A chain of `<` that opens no type argument list costs probe tokens in
 * proportion to its length, whatever ends it (#2673). Every `<` in the chain
 * is probed. A probe remembers what each `<` it passes opens, so a later
 * probe from one of them that opens no list reads nothing again. Each chain
 * is compiled at two lengths, the second twice the first: linear work doubles
 * the count and quadratic work quadruples it.
 *
 * A chain with a closing part nests: every `<` has a `>` and an argument
 * list, and only the innermost is a type argument list. Each outer one holds
 * the construction or call around the next, which is no type. Without a `>`
 * the brackets hold the next `<`. */
export function verifyTypeArgumentProbeBound(): void {
  const tmp = mkdtemp("goccia-type-argument-probes-");
  try {
    // The file extension, one link of the chain, what ends the chain, what
    // closes each link, and the shorter length, which is less for links that
    // nest in the parser and so count towards its nesting limit.
    const chains: [string, string, string, string?, number?][] = [
      ["js", "new A < ", "0"],
      ["js", "new A < ", "b + 1"],
      ["js", "new A < ", "b ? 1 : 2"],
      ["js", "new A < ", "void 0"],
      ["js", "new A < ", "f(0)"],
      ["js", "new A < ", "`t${b}`"],
      ["ts", "a < ", "b"],
      ["ts", "a < ", "b + 1"],
      ["ts", "a < ", "b ? 1 : 2"],
      ["ts", "a < ", "b as T"],
      ["ts", "a < ", "b satisfies T"],
      ["ts", "a < ", "void 0"],
      ["ts", "a < ", "f(0)"],
      ["ts", "new A < ", "b as T"],
      ["ts", "new A < ", "void 0"],
      ["js", "new A < ", "1", " > (0), y ? 1 : 2"],
      ["js", "new A < ", "1", " > (0), - y"],
      ["js", "new A < ", "1", " > (0), y - 1"],
      ["ts", "new A < ", "1", " > (0), y ? 1 : 2"],
      ["ts", "a < ", "1", " > (0), y ? 1 : 2"],
      ["js", "new A < (", "b", ")", 250],
      ["ts", "a < (", "b - 1", ")", 250],
      ["ts", "a < { x: [", "b - 1", "] }", 250],
    ];
    for (const [extension, link, tail, closing = "", shorter = 1000] of chains) {
      const [short, long] = [shorter, shorter * 2].map((length) =>
        compileCounters(tmp, `chain-${length}`, extension,
          `const chain = () => (${link.repeat(length)}${tail}${closing.repeat(length)});\n`,
          `a chain of "${link}" ending in "${tail}${closing}" (.${extension})`).typeArgumentProbeTokens);
      if (!(short > 0) || long > short * 2.5)
        throw new Error(`a chain of "${link}" ending in "${tail}${closing}" (.${extension}) must cost probe tokens in proportion to its length: ${short} at ${shorter} links, ${long} at ${shorter * 2}`);
    }

    // A computed key of a destructured parameter is an expression, which can
    // hold another list with such a key, and the '(' before the pattern may
    // open a type instead (ADR 0368). Neither may read each level twice, which
    // would double the cost with every level. A list that holds no types drops
    // the tokens it read, so comparisons nested in keys may cost the square of
    // their depth: four times as much at twice the depth. A key counts as arrow
    // probe tokens, so the two counters are taken together.
    const nests: [string, (n: number) => string, number?][] = [
      ["keys in the lists of keys", (n) => `${"f<({ [".repeat(n)}a + b${"]: c }: T) => void>(1)".repeat(n)}`],
      ["keys in the lists of keys in a conditional", (n) => `${"f<({ [a ? (b) : ".repeat(n)}a + b${"]: c }: T) => void>(1)".repeat(n)}`],
      ["comparisons with objects whose keys compare", (n) => `${"a < ({ [".repeat(n)}a + b${"]: c }, 1) > (1)".repeat(n)}`, 4.5],
      ["mapped types in parentheses", (n) => `f<${"({ [K in T]: ".repeat(n)}U${" })".repeat(n)}>(1)`],
      ["patterns in patterns", (n) => `f<(${"{ [a + b]: ".repeat(n)}c${" }".repeat(n)}: T) => void>(1)`],
    ];
    for (const [what, text, growth = 2.5] of nests) {
      const [short, long] = [40, 80].map((n) => {
        const counters = compileCounters(tmp, `nest-${n}`, "ts",
          `const nest = () => ${text(n)};\n`, `${what}, ${n} deep (.ts)`);
        return counters.typeArgumentProbeTokens + counters.arrowProbeTokens;
      });
      if (!(short > 0) || long > short * growth)
        throw new Error(`${what} (.ts) must cost at most ${growth} times the probe tokens at twice the depth: ${short} at 40 levels, ${long} at 80`);
    }
  } finally {
    clean(tmp);
  }
}

/** The bound verifyCollidingModuleNamesStayLinear holds an import of eight times the names to, against eight
 * imports of the smaller size. On Linux x86-64 this engine gave 1.34 and 1.42 for the DJB2-built names from source
 * and from .gbc and 1.72 for the FNV-built ones from .gbc; the unseeded hashes before #3661 gave 6.81, 7.54 and
 * 5.47. */
const COLLIDING_NAMES_BOUND = 3;

/** Names built to collide under a fixed hash load in time that grows with their count (#3661): each table that
 * holds a program's or a file's names hashes them with a seed the process chooses when it starts. Two families of
 * names, each of 2^k strings of k two-character blocks: "Ab" and "BA" share a DJB2 hash, and "AB" and
 * "\u8041\u8042" share the low 16 bits of an unseeded FNV-1a hash, which a table of up to 65,536 slots indexes by.
 * The work growth.ts times is an import of a module that exports one binding under each of n names, and a count of
 * its namespace's keys; each run imports a copy of its own, all written before the clock starts. The bytecode pass
 * imports the .gbc files by name, so it reads bytecode, not source. A table that keeps every name in one probe run
 * takes about eight times as long, against the eight smaller imports, for eight times the names. The FNV-built
 * names are imported from .gbc only: a 16-bit collision keeps them to 32,768, and at that size reading their source
 * text costs most of an import, so the unseeded hash gave only 2.78 from source against 1.37 here, too close for a
 * bound. The .gbc import reaches the same atom table. */
export function verifyCollidingModuleNamesStayLinear(bins: { runner?: string; bundler?: string } = {}): void {
  const tmp = mkdtemp("goccia-colliding-names-");
  try {
    // [blocks of the smaller size, the files imported]: an FNV-built name collides in tables of up to 65,536 slots,
    // so its larger size, eight times the smaller, stays under that
    const families: Record<string, [[string, string], number, string[]]> = {
      djb2: [["Ab", "BA"], 10, [".mjs", ".gbc"]],
      fnv: [["AB", "\u8041\u8042"], 12, [".gbc"]],
    };
    const mods = join(tmp, "mods");
    mkdirSync(mods);
    const specs: Record<string, Record<number, string[]>> = {};
    for (const [family, [[zero, one], k]] of Object.entries(families)) {
      specs[family] = {};
      // the warm-up and GROWTH_FACTOR imports a round of the smaller size, one a round of the larger
      for (const [blocks, copies] of [[k, 1 + GROWTH_ROUNDS * GROWTH_FACTOR], [k + 3, GROWTH_ROUNDS]]) {
        const names = Array.from({ length: 1 << blocks }, (_, i) =>
          "x" + Array.from({ length: blocks }, (_, b) => ((i >> b) & 1 ? one : zero)).join(""));
        const text = `const v = 1;\nexport { ${names.map((n) => `v as ${n}`).join(", ")} };\n`;
        specs[family][1 << blocks] = Array.from({ length: copies }, (_, copy) => {
          const file = `${family}-${blocks}-${copy}`;
          writeFileSync(join(mods, `${file}.mjs`), text);
          return file;
        });
      }
    }
    const bundled = spawnSync([resolve(bins.bundler ?? BUNDLER), mods], { stdout: "pipe", stderr: "pipe", timeout: 300_000 });
    if (bundled.exitCode !== 0)
      throw new Error(`the colliding-name modules must compile, got exit ${bundled.exitCode}: ` +
        `${bundled.stderr.toString()}${bundled.stdout.toString()}`);
    for (const [family, [, k, exts]] of Object.entries(families)) {
      for (const ext of exts) {
        const files = Object.fromEntries(Object.entries(specs[family]).map(([size, names]) =>
          [size, names.map((name) => `./mods/${name}${ext}`)]));
        expectGrowsLinearly(`importing names built to collide under ${family} from ${ext}`, tmp, {
          source: `const files = ${JSON.stringify(files)};
const prepare = (size) => ({ size, files: files[size], next: 0 });
const work = async (input) => {
  const ns = await import(input.files[input.next]);
  input.next = input.next + 1;
  if (Object.keys(ns).length !== input.size) throw new Error("expected " + input.size + " names");
};`,
          unit: "names",
          run: "import",
          runs: "imports",
          args: [`--allow-read=${tmp}`],
          async: true,
        }, 1 << k, { bound: COLLIDING_NAMES_BOUND, timeout: 300_000, bin: bins.runner === undefined ? undefined : resolve(bins.runner) });
      }
    }
  } finally {
    clean(tmp);
  }
}

/** A module's names cost lookups in proportion to their count (#3001). Each
 * import, each export, each name of an export list, each exported local and
 * each name a namespace gathers was once found by walking the names before
 * it, so a module of n names compared n * n / 2 of them and its load grew
 * with the square of n. From 16 names on they are found through a table.
 * `moduleNameLookups` counts the searches and `moduleNameProbes` the names
 * each compared. Each shape is loaded at two sizes, the second twice the
 * first: linear work doubles the probes and a walk quadruples them. Each
 * also prints what it read, so the table answers the binding the walk did. */
export function verifyModuleNameLookupBound(): void {
  const tmp = mkdtemp("goccia-module-names-");
  try {
    type Shape = { what: string; files: (n: number) => Record<string, string>; expected: (n: number) => string };
    const range = (n: number): number[] => Array.from({ length: n }, (_, i) => i);
    const exportsOf = (n: number): string => range(n).map((i) => `export const k${i} = ${i};`).join("\n");
    const shapes: Shape[] = [
      {
        what: "a module of n exported constants",
        files: (n) => ({ "main.mjs": `${exportsOf(n)}\nconsole.log(k${n - 1});\n` }),
        expected: (n) => `${n - 1}`,
      },
      {
        what: "an export list of n names, one of them imported",
        files: (n) => ({
          "list.mjs": `${range(n).map((i) => `const k${i} = ${i};`).join("\n")}\nexport { ${range(n).map((i) => `k${i}`).join(", ")} };\n`,
          "main.mjs": `import { k${n - 1} } from "./list.mjs";\nconsole.log(k${n - 1});\n`,
        }),
        expected: (n) => `${n - 1}`,
      },
      {
        what: "an import list of n names",
        files: (n) => ({
          "dep.mjs": `${exportsOf(n)}\n`,
          "main.mjs": `import { ${range(n).map((i) => `k${i}`).join(", ")} } from "./dep.mjs";\nconsole.log(k0 + k${n - 1});\n`,
        }),
        expected: (n) => `${n - 1}`,
      },
      {
        what: "n names re-exported by name",
        files: (n) => ({
          "dep.mjs": `${exportsOf(n)}\n`,
          "middle.mjs": `export { ${range(n).map((i) => `k${i}`).join(", ")} } from "./dep.mjs";\n`,
          "main.mjs": `import { k${n - 1} } from "./middle.mjs";\nimport * as all from "./middle.mjs";\nconsole.log(k${n - 1}, Object.keys(all).length);\n`,
        }),
        expected: (n) => `${n - 1} ${n}`,
      },
      {
        what: "export * of a module of n exports, read as a namespace",
        files: (n) => ({
          "dep.mjs": `${exportsOf(n)}\n`,
          "star.mjs": 'export * from "./dep.mjs";\nexport const own = "own";\n',
          "main.mjs": `import * as all from "./star.mjs";\nconsole.log(all.k${n - 1}, all.own, Object.keys(all).length);\n`,
        }),
        expected: (n) => `${n - 1} own ${n + 1}`,
      },
      {
        what: "a namespace of a JSON module of n keys",
        files: (n) => ({
          "keys.json": `{${range(n).map((i) => `"k${i}": ${i}`).join(", ")}}\n`,
          "main.mjs": `import * as data from "./keys.json";\nimport { k${n - 1} } from "./keys.json";\nconsole.log(data.k${n - 1}, k${n - 1}, Object.keys(data).length);\n`,
        }),
        expected: (n) => `${n - 1} ${n - 1} ${n + 1}`,
      },
    ];
    for (const [index, shape] of shapes.entries()) {
      const [short, long] = [1000, 2000].map((n) => {
        const dir = join(tmp, `shape-${index}-${n}`);
        mkdirSync(dir);
        for (const [name, text] of Object.entries(shape.files(n))) writeFileSync(join(dir, name), text);
        const output = join(dir, "profile.json");
        const proc = spawnSync([resolve(RUNNER), join(dir, "main.mjs"), "--profile=compile", `--profile-output=${output}`],
          { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
        const first = proc.stdout.toString().split(/\r?\n/)[0];
        if (proc.exitCode !== 0 || first !== shape.expected(n))
          throw new Error(`${shape.what} (n = ${n}) must print ${shape.expected(n)}, got exit ${proc.exitCode} and ${JSON.stringify(first)}: ${proc.stderr.toString()}`);
        const counters: Record<string, number> = JSON.parse(readFileSync(output, "utf-8")).compile.counters;
        return { lookups: counters.moduleNameLookups, probes: counters.moduleNameProbes };
      });
      if (!(short.lookups >= 1000) || long.lookups < short.lookups * 1.8)
        throw new Error(`${shape.what} must count a lookup for each of its names: ${short.lookups} at 1000 names, ${long.lookups} at 2000`);
      if (!(short.probes > 0) || long.probes > short.probes * 2.5)
        throw new Error(`${shape.what} must compare names in proportion to their count: ${short.probes} probes at 1000 names, ${long.probes} at 2000`);
    }
    // The empty name an export * brings costs what any other name costs
    // (ADR 0299): the namespace's table of names leaves "" out, so a search
    // for it walked every name gathered so far. Each of 40 JSON files gives a
    // module of 200 names one key, "" in one program and "e" in the other; the
    // two must cost the same lookups and probes.
    const emptyCost = (key: string): { lookups: number; probes: number } => {
      const dir = join(tmp, `empty-name-${key === "" ? "empty" : key}`);
      mkdirSync(dir);
      const sources = range(40);
      for (const i of sources) writeFileSync(join(dir, `d${i}.json`), `{${JSON.stringify(key)}: ${i}}\n`);
      writeFileSync(join(dir, "names.mjs"), `${exportsOf(200)}\n${sources.map((i) => `export * from "./d${i}.json";`).join("\n")}\n`);
      writeFileSync(join(dir, "main.mjs"), 'import * as all from "./names.mjs";\nconsole.log(Object.keys(all).length);\n');
      const output = join(dir, "profile.json");
      const proc = spawnSync([resolve(RUNNER), join(dir, "main.mjs"), "--profile=compile", `--profile-output=${output}`],
        { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
      // the 40 sources' key is ambiguous, so only the 200 names are listed
      const first = proc.stdout.toString().split(/\r?\n/)[0];
      if (proc.exitCode !== 0 || first !== "200")
        throw new Error(`a module of 200 names and 40 export * sources of the key ${JSON.stringify(key)} must print 200, got exit ${proc.exitCode} and ${JSON.stringify(first)}: ${proc.stderr.toString()}`);
      const counters: Record<string, number> = JSON.parse(readFileSync(output, "utf-8")).compile.counters;
      return { lookups: counters.moduleNameLookups, probes: counters.moduleNameProbes };
    };
    const [named, empty] = [emptyCost("e"), emptyCost("")];
    if (empty.lookups !== named.lookups || empty.probes !== named.probes)
      throw new Error(`the empty name an export * brings must cost what any other name costs: "e" ${JSON.stringify(named)}, "" ${JSON.stringify(empty)}`);
    // A module with more bindings than a function can hold is refused as it
    // was, and after comparing names in proportion to their count: a walk
    // compares 4,355,934,000 names of this module (n * (n - 1)) before the
    // refusal.
    const over = 66_000;
    const dir = join(tmp, "over-the-limit");
    mkdirSync(dir);
    writeFileSync(join(dir, "main.mjs"), `${exportsOf(over)}\nconsole.log(k0);\n`);
    const output = join(dir, "profile.json");
    const proc = spawnSync([resolve(RUNNER), join(dir, "main.mjs"), "--profile=compile", `--profile-output=${output}`],
      { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    const text = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode !== 1 || !text.includes("SyntaxError: Too many local bindings in one function: more than 65535"))
      throw new Error(`a module of ${over} exported constants must be refused for its binding count, got exit ${proc.exitCode}: ${text.slice(0, 300)}`);
    const refused: Record<string, number> = JSON.parse(readFileSync(output, "utf-8")).compile.counters;
    if (!(refused.moduleNameProbes > 0) || refused.moduleNameProbes > over * 4)
      throw new Error(`a module of ${over} exported constants must be refused after comparing names in proportion to their count, got ${refused.moduleNameProbes} probes`);
    // Where the lookups are recorded, in one fixed program: the searches of a
    // module's collection are in its `<module>` record, the two searches at
    // each read of an imported name in the record of the function that holds
    // the read, and the loader's searches in the totals only.
    const placed = join(tmp, "placement");
    mkdirSync(placed);
    writeFileSync(join(placed, "dep.mjs"), "export const a = 1;\nexport const b = 2;\n");
    writeFileSync(join(placed, "main.mjs"), 'import { a, b } from "./dep.mjs";\nconst f = () => a + a;\nconst g = () => b;\nconsole.log(f() + g());\n');
    const placedOutput = join(placed, "profile.json");
    const placedProc = spawnSync([resolve(RUNNER), join(placed, "main.mjs"), "--profile=compile", `--profile-output=${placedOutput}`],
      { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (placedProc.exitCode !== 0 || placedProc.stdout.toString().split(/\r?\n/)[0] !== "4")
      throw new Error(`the placement program must print 4, got exit ${placedProc.exitCode}: ${placedProc.stdout.toString().slice(0, 200)}${placedProc.stderr.toString().slice(0, 200)}`);
    const profile = JSON.parse(readFileSync(placedOutput, "utf-8")).compile;
    type FunctionRecord = { name: string; sourceFile: string; counters: Record<string, number> };
    const records: FunctionRecord[] = profile.functions;
    const lookupsOf = (name: string, file: string): number => {
      const found = records.filter((record) => record.name === name && record.sourceFile.endsWith(file) && record.counters.moduleNameLookups > 0);
      if (found.length !== 1)
        throw new Error(`the placement profile must hold one record of ${name} in ${file} with module-name lookups, got ${found.length}`);
      return found[0].counters.moduleNameLookups;
    };
    const got = {
      f: lookupsOf("f", "main.mjs"),
      g: lookupsOf("g", "main.mjs"),
      main: lookupsOf("<module>", "main.mjs"),
      dep: lookupsOf("<module>", "dep.mjs"),
    };
    // f reads a twice and g reads b once, two searches each; main.mjs adds two
    // imports and names console, which no scope declares; dep.mjs adds two
    // exports, three searches each
    const want = { f: 4, g: 2, main: 3, dep: 6 };
    if (JSON.stringify(got) !== JSON.stringify(want))
      throw new Error(`module-name lookups must be recorded where the code that made them is: expected ${JSON.stringify(want)}, got ${JSON.stringify(got)}`);
    const recorded = records.reduce((sum, record) => sum + (record.counters.moduleNameLookups ?? 0), 0);
    const total: number = profile.counters.moduleNameLookups;
    if (recorded !== want.f + want.g + want.main + want.dep || !(total > recorded))
      throw new Error(`the loader's module-name lookups must be in the totals only: the records hold ${recorded}, the totals ${total}`);
    // The searches among a module's requests the compiler makes as it adds
    // one are in that module's `<module>` record, and the loader's, for the
    // module a request names, in the totals only; the searches for a module
    // record are all the loader's (#3016).
    const sumOf = (counter: string, keep: (record: FunctionRecord) => boolean): number =>
      records.filter(keep).reduce((sum, record) => sum + (record.counters[counter] ?? 0), 0);
    const requestsIn = {
      main: sumOf("moduleRequestLookups", (record) => record.name === "<module>" && record.sourceFile.endsWith("main.mjs")),
      dep: sumOf("moduleRequestLookups", (record) => record.name === "<module>" && record.sourceFile.endsWith("dep.mjs")),
      functions: sumOf("moduleRequestLookups", (record) => record.name !== "<module>"),
      all: sumOf("moduleRequestLookups", () => true),
    };
    if (!(requestsIn.main > 0) || requestsIn.dep !== 0 || requestsIn.functions !== 0 ||
      !(profile.counters.moduleRequestLookups > requestsIn.all))
      throw new Error(`module-request lookups must be in the <module> record of the module that makes the request and the loader's in the totals only: records ${JSON.stringify(requestsIn)}, totals ${profile.counters.moduleRequestLookups}`);
    const recordLookupsInRecords = sumOf("moduleRecordLookups", () => true);
    if (recordLookupsInRecords !== 0 || !(profile.counters.moduleRecordLookups > 0))
      throw new Error(`module-record lookups must be in the totals only: the records hold ${recordLookupsInRecords}, the totals ${profile.counters.moduleRecordLookups}`);
  } finally {
    clean(tmp);
  }
}

/** A program's modules cost lookups in proportion to their count, and to
 * the names they import and export (#3016). A loaded module, the module a
 * request names and the modules a walk of the graph has met were each found
 * by walking every one before it, so a program of n modules compared n * n
 * of them, and a namespace read through n `export *` asked each of them for
 * each of its n names. `moduleRecordProbes` counts the module records
 * compared, `moduleRequestProbes` the requests and `moduleNameProbes` the
 * names. Each program is loaded at two sizes, the second twice the first:
 * linear work doubles each count and a walk quadruples it. Each also prints
 * what it read, so the tables answer what the walks answered. */
export function verifyModuleRecordLookupBound(): void {
  const tmp = mkdtemp("goccia-module-records-");
  try {
    type Shape = { what: string; files: (n: number) => Record<string, string>; expected: (n: number) => string };
    const range = (n: number): number[] => Array.from({ length: n }, (_, i) => i);
    const leaves = (n: number): Record<string, string> =>
      Object.fromEntries(range(n).map((i) => [`m/m${i}.mjs`, `export const a${i} = ${i};\n`]));
    const shapes: Shape[] = [
      {
        what: "a tree of n modules, each importing two others",
        files: (n) => Object.fromEntries(range(n).map((i) => {
          const kids = [2 * i + 1, 2 * i + 2].filter((k) => k < n);
          return [i === 0 ? "main.mjs" : `t${i}.mjs`,
            kids.map((k) => `import "./t${k}.mjs";\n`).join("") + `export const v = ${i};\n` +
            (i === 0 ? 'console.log("tree ran");\n' : "")];
        })),
        expected: () => "tree ran",
      },
      {
        what: "n imports of one name each, in one module",
        files: (n) => ({
          ...leaves(n),
          "main.mjs": range(n).map((i) => `import { a${i} } from "./m/m${i}.mjs";\n`).join("") + `console.log(a${n - 1});\n`,
        }),
        expected: (n) => `${n - 1}`,
      },
      {
        what: "one name imported through n export *",
        files: (n) => ({
          ...leaves(n),
          "stars.mjs": range(n).map((i) => `export * from "./m/m${i}.mjs";\n`).join(""),
          "main.mjs": `import { a${n - 1} } from "./stars.mjs";\nconsole.log(a${n - 1});\n`,
        }),
        expected: (n) => `${n - 1}`,
      },
      {
        // a barrel: each of n names linked through the n export * of one module, and re-exported by name through it
        what: "n names imported and re-exported through n export *",
        files: (n) => ({
          ...leaves(n),
          "stars.mjs": range(n).map((i) => `export * from "./m/m${i}.mjs";\n`).join(""),
          "again.mjs": `export { ${range(n).map((i) => `a${i} as b${i}`).join(", ")} } from "./stars.mjs";\n`,
          "main.mjs": `import { ${range(n).map((i) => `a${i}`).join(", ")} } from "./stars.mjs";\n` +
            `import { b${n - 1} } from "./again.mjs";\nconsole.log(a0 + a${n - 1}, b${n - 1});\n`,
        }),
        expected: (n) => `${n - 1} ${n - 1}`,
      },
      {
        // n barrels over one library: a link asks each barrel for one name, which costs a step or two, so it makes no
        // barrel's table of the library's n names
        what: "one name imported from each of n modules that export * one module of n names",
        files: (n) => ({
          "lib.mjs": range(n).map((i) => `export const a${i} = ${i};\n`).join(""),
          ...Object.fromEntries(range(n).map((i) => [`m/b${i}.mjs`, `export * from "../lib.mjs";\n`])),
          "main.mjs": range(n).map((i) => `import { a${i} as x${i} } from "./m/b${i}.mjs";\n`).join("") +
            `console.log(x0 + x${n - 1});\n`,
        }),
        expected: (n) => `${n - 1}`,
      },
      {
        // a barrel of n barrels that each re-export one library: each name costs a step for each barrel, while the
        // barrel's table would copy the library's n names once for each, so a link of a few names makes no table
        what: "twenty names imported through n export * that each export * one module of n names",
        files: (n) => ({
          "lib.mjs": range(n).map((i) => `export const a${i} = ${i};\n`).join(""),
          ...Object.fromEntries(range(n).map((i) => [`m/p${i}.mjs`, `export * from "../lib.mjs";\n`])),
          "index.mjs": range(n).map((i) => `export * from "./m/p${i}.mjs";\n`).join(""),
          "main.mjs": `import { ${range(20).map((i) => `a${i}`).join(", ")} } from "./index.mjs";\nconsole.log(a0 + a19);\n`,
        }),
        expected: () => "19",
      },
      {
        what: "a namespace read through n export *",
        files: (n) => ({
          ...leaves(n),
          "stars.mjs": range(n).map((i) => `export * from "./m/m${i}.mjs";\n`).join(""),
          "main.mjs": `import * as ns from "./stars.mjs";\nconsole.log(ns.a${n - 1}, Object.keys(ns).length);\n`,
        }),
        expected: (n) => `${n - 1} ${n}`,
      },
      {
        what: "a namespace read through a chain of n export *",
        files: (n) => ({
          ...Object.fromEntries(range(n).map((i) => [`c${i}.mjs`,
            `export const c${i} = ${i};\n` + (i + 1 < n ? `export * from "./c${i + 1}.mjs";\n` : "")])),
          "main.mjs": `import * as ns from "./c0.mjs";\nconsole.log(ns.c${n - 1}, Object.keys(ns).length);\n`,
        }),
        expected: (n) => `${n - 1} ${n}`,
      },
      {
        what: "n modules that import one module with top-level await",
        files: (n) => ({
          "tla.mjs": "await 0;\nexport const t = 1;\n",
          ...Object.fromEntries(range(n).map((i) => [`p${i}.mjs`, `import { t } from "./tla.mjs";\nexport const p${i} = t + ${i};\n`])),
          "main.mjs": range(n).map((i) => `import { p${i} } from "./p${i}.mjs";\n`).join("") + `console.log(p${n - 1});\n`,
        }),
        expected: (n) => `${n}`,
      },
      {
        what: "n deferred namespace imports",
        files: (n) => ({
          ...leaves(n),
          "main.mjs": range(n).map((i) => `import defer * as d${i} from "./m/m${i}.mjs";\n`).join("") + `console.log(d${n - 1}.a${n - 1});\n`,
        }),
        expected: (n) => `${n - 1}`,
      },
    ];
    const counted = ["moduleRecord", "moduleRequest", "moduleName"];
    for (const [index, shape] of shapes.entries()) {
      const [short, long] = [1000, 2000].map((n) => {
        const dir = join(tmp, `shape-${index}-${n}`);
        mkdirSync(join(dir, "m"), { recursive: true });
        for (const [name, text] of Object.entries(shape.files(n))) writeFileSync(join(dir, name), text);
        const output = join(dir, "profile.json");
        const proc = spawnSync([resolve(RUNNER), join(dir, "main.mjs"), "--profile=compile", `--profile-output=${output}`],
          { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
        const first = proc.stdout.toString().split(/\r?\n/)[0];
        if (proc.exitCode !== 0 || first !== shape.expected(n))
          throw new Error(`${shape.what} (n = ${n}) must print ${shape.expected(n)}, got exit ${proc.exitCode} and ${JSON.stringify(first)}: ${proc.stderr.toString()}`);
        return JSON.parse(readFileSync(output, "utf-8")).compile.counters as Record<string, number>;
      });
      for (const name of counted) {
        const [lookups, probes] = [`${name}Lookups`, `${name}Probes`];
        if (!(short[probes] >= 0) || long[probes] > Math.max(short[probes] * 2.5, 16))
          throw new Error(`${shape.what} must compare ${name} entries in proportion to its size: ${short[probes]} probes at 1000, ${long[probes]} at 2000`);
        if (!(short[lookups] >= 0) || long[lookups] > Math.max(short[lookups] * 2.5, 16))
          throw new Error(`${shape.what} must search ${name} entries in proportion to its size: ${short[lookups]} lookups at 1000, ${long[lookups]} at 2000`);
      }
      if (!(short.moduleRecordLookups >= 1000))
        throw new Error(`${shape.what} must count a record lookup for each of its modules: ${short.moduleRecordLookups} at 1000`);
    }
  } finally {
    clean(tmp);
  }
}

/** Groups that nest arrow parameters cost the arrow probe tokens in
 * proportion to their size, however deep they nest (#2872). At each `(` the
 * parser looks ahead to decide whether it opens an arrow's parameters, and the
 * look-ahead at an outer `(` passes every group nested in it: it records where
 * each of them closes, and the look-ahead at an inner `(` steps over a group
 * recorded there instead of reading it again. Each shape is compiled at two
 * depths, the second twice the first: linear work doubles the count, and
 * reading every nested group again at each level quadruples it. The type
 * syntax in a return-typed arrow's body inside a conditional is read by the
 * same look-ahead (#3475), and its shapes are checked for both counters;
 * only the arrow probe counter bounds those that hold no type argument list.
 * A nest with a `/` or a template in it costs the square of its depth, since a
 * look-ahead drops the tokens it read when one depends on the lexical goal. */
export function verifyArrowProbeBound(): void {
  const tmp = mkdtemp("goccia-arrow-probes-");
  try {
    // The file extension, what opens each level, what holds the innermost
    // value, and what closes each level.
    const shapes: [string, string, string, string][] = [
      ["js", "(a = ", "1", ") => 1"],
      ["js", "((a, b = ", "1", ") => 1)"],
      ["js", "({a = ", "1", "}) => 1"],
      ["js", "([a = ", "1", "]) => 1"],
      ["js", "({a: (", "1", ")})"],
      ["js", "([", "1", "])"],
      ["js", "async (a = ", "1", ") => 1"],
      ["js", "(a = ({b = ", "1", "}) => 1) => 1"],
      ["ts", "(a: number = ", "1", "): number => 1"],
      ["ts", "<T>(a: T = ", "1", ") => 1"],
      ["ts", "c ? (a): T => (", "1", ") : 1"],
      ["ts", "(a = new Map<string, number>(", "undefined", ")) => a"],
      ["ts", "(a = c ? (b): T => ", "1", " : 1) => a"],
    ];
    for (const [extension, open, inner, close] of shapes) {
      const [short, long] = [150, 300].map((depth) =>
        compileCounters(tmp, `nest-${depth}`, extension,
          `const c = 1;\nconst nest = ${open.repeat(depth)}${inner}${close.repeat(depth)};\n`,
          `"${open}${inner}${close}" nested ${depth} deep (.${extension})`).arrowProbeTokens);
      if (!(short > 0) || long > short * 2.5)
        throw new Error(`"${open}${inner}${close}" (.${extension}) must cost arrow probe tokens in proportion to its size: ${short} at 150 levels, ${long} at 300`);
    }

    // The same with a division after type syntax in brackets, a pattern or a
    // template (#3643). The first is what a division of a name costs, and the
    // rest cost no more than the square either: twice the depth, four times
    // the tokens.
    const divided: [string, string, string][] = [
      ["(p = (", "x / 2", ")) => p"],
      ["(p = (", "new Box<number> / 2", ")) => p"],
      ["(p = [", "x as Array<number> / 2", "]) => p"],
      ["(p = `${", "new Box<number> / 2", "}`) => p"],
      ["({ k = ", "new Box<number> / 2", " }) => k"],
      ["([k = (", "x as Array<number> / 2", ")]) => k"],
      ["(p = c ? (", "new Box<number> / 2", ") : 1) => p"],
      ["(p = (function (q = ", "new Box<number> / 2", ") { return q; })) => p"],
    ];
    for (const [open, inner, close] of divided) {
      const [short, long] = [75, 150].map((depth) =>
        compileCounters(tmp, `divided-${depth}`, "ts",
          `const c = 1, x = 3;\nclass Box {}\nconst nest = () => ${open.repeat(depth)}${inner}${close.repeat(depth)};\n`,
          `"${open}${inner}${close}" nested ${depth} deep (.ts)`, ["--compat-function"]).arrowProbeTokens);
      if (!(short > 0) || long > short * 4.5)
        throw new Error(`"${open}${inner}${close}" must cost arrow probe tokens within the square of its depth: ${short} at 75 levels, ${long} at 150`);
    }

    // The probe reads the type syntax in a return-typed arrow's body as the
    // parse does (#3475, ADR 0351): its type argument lists count as
    // type-argument probe tokens, an asserted type and a generic arrow's type
    // parameters are not counted, as a type annotation is not, and the rest
    // counts as arrow probe tokens. Each counter stays in proportion to the
    // size of a chain of such conditionals and of a nest of them, in
    // arguments and in parameter defaults. A line of comparisons in one body
    // and a nest in each other's consequents, alone and mixed with what else
    // a body holds, stay in proportion too: each scan's end is kept, and the
    // parse reads a body's `<` from the record it leaves (#3553).
    const prelude = "const c = 0, a = 1, b = 2, x = 3;\nconst f = (v) => v;\nclass Box { constructor(v) {} }\n";
    const tick = "`";
    // The file extension, the source at size n, the smaller size, and the
    // runner's flags.
    const bodies: [string, string, (n: number) => string, number, string[]?][] = [
      ["a chain of bodies calling with two type arguments", "ts", (n) => `${"c ? (p): T => f<string, number>(1) : ".repeat(n)}1`, 150],
      ["a chain of bodies asserting a type with two arguments", "ts", (n) => `${"c ? (p): T => x as Map<string, number> : ".repeat(n)}1`, 150],
      ["a chain of bodies constructing with two type arguments", "ts", (n) => `${"c ? (p): T => new Box<string, number>(1) : ".repeat(n)}1`, 150],
      ["a chain of bodies that are generic arrows", "ts", (n) => `${"c ? (p): T => <U,>(y: U): U => y : ".repeat(n)}1`, 150],
      ["a nest of bodies calling with two type arguments", "ts", (n) => `${"c ? (p): T => f<string, number>(".repeat(n)}1${") : 1".repeat(n)}`, 150],
      ["a nest of parameter defaults whose bodies assert a type with two arguments", "ts", (n) => `${"(a = c ? (b): T => x as Map<string, number> : ".repeat(n)}1${") => a".repeat(n)}`, 150],
      // #3553's two shapes.
      ["a line of comparisons in one body", "ts", (n) => `c ? (p): T => ${"a < ".repeat(n)}b : 1`, 500],
      ["a nest in each other's consequents", "ts", (n) => `${"c ? (p): T => ".repeat(n)}x${" : 1".repeat(n)}`, 75],
      // Mixtures: each level of the nest holds something else as well.
      ["a nest whose levels test comparisons", "ts", (n) => `${"c ? (p): T => a < b < ".repeat(n)}x${" : 1".repeat(n)}`, 75],
      ["a nest whose levels compare inside nested conditionals", "ts", (n) => `${"c ? (p): T => (a < b ? a < x : b) ? ".repeat(n)}x${" : 1 : 1".repeat(n)}`, 75],
      ["a nest through class expressions with type parameters", "ts", (n) => `${"c ? (p): T => class<A, B> extends Box { m() { return ".repeat(n)}x${"; } } : 1".repeat(n)}`, 75],
      ["a nest through templates", "ts", (n) => `${`c ? (p): T => ${tick}\${`.repeat(n)}x${`}${tick} : 1`.repeat(n)}`, 75],
      ["a nest through regular expressions", "ts", (n) => `${"c ? (p): T => /a:b/.test(".repeat(n)}x${") : 1".repeat(n)}`, 75],
      ["a nest through generic calls", "ts", (n) => `${"c ? (p): T => f<number>(a < b, ".repeat(n)}x${") : 1".repeat(n)}`, 75],
      ["a nest through JSX elements", "tsx", (n) => `${"c ? (p): T => <i>{".repeat(n)}x${"}</i> : 1".repeat(n)}`, 75],
      ["a nest through superclasses in parentheses", "ts", (n) => `${"c ? (p): T => class extends (".repeat(n)}x${") {} : 1".repeat(n)}`, 75],
      ["a nest through generic classes whose superclasses divide an asserted value", "ts", (n) => `${"c ? (p): T => class<A, B> extends (x as Array<number> / ".repeat(n)}2${") {} : 1".repeat(n)}`, 75],
      ["a nest through superclasses that are class expressions", "ts", (n) => `${"c ? (p): T => class extends class { m() { return ".repeat(n)}x${"; } } {} : 1".repeat(n)}`, 75],
      ["a nest through function expressions' parameter defaults", "ts", (n) => `${"c ? (p): T => function (a = ".repeat(n)}x${") {} : 1".repeat(n)}`, 75, ["--compat-function"]],
      ["a nest through superclasses that are function expressions", "ts", (n) => `${"c ? (p): T => class extends function (a = ".repeat(n)}x${") {} {} : 1".repeat(n)}`, 75, ["--compat-function"]],
      ["a line of comparisons in a nest of consequents", "ts", (n) => `${"c ? (p): T => ".repeat(n)}${"a < ".repeat(n)}b${" : 1".repeat(n)}`, 75],
      // A function head with no body, an overload signature in a block, fails
      // in the probe, which reads its tokens once, whatever nests in them.
      ["a nest of overload signatures in parameter defaults", "ts", (n) => `c ? (p): T => ${"() => { function g(q = ".repeat(n)}x${"): void; return 1; }".repeat(n)} : 1`, 75, ["--compat-function"]],
      ["a nest of generic overload signatures with type arguments in their return types", "ts", (n) => `c ? (p): T => ${"() => { function* g<Q>(q = ".repeat(n)}x${"): Map<string, number>; return 1; }".repeat(n)} : 1`, 75, ["--compat-function"]],
      ["a nest of overload signatures ended by a line break", "ts", (n) => `c ? (p): T => ${"() => {\nfunction g(q = ".repeat(n)}x${"): void\nreturn 1; }".repeat(n)} : 1`, 75, ["--compat-function", "--compat-asi"]],
      ["a nest of overload signatures in superclass calls", "ts", (n) => `c ? (p): T => ${"class extends (() => { function g(q = ".repeat(n)}x${"): void; return Box; })() {}".repeat(n)} : 1`, 75, ["--compat-function"]],
      ["a nest of overload signatures in templates", "ts", (n) => `c ? (p): T => ${`${tick}\${(() => { function g(q = `.repeat(n)}x${`): void; return 1; })()}${tick}`.repeat(n)} : 1`, 75, ["--compat-function"]],
      ["a nest of overload signatures in function expressions' parameter defaults", "ts", (n) => `c ? (p): T => ${"function (a = () => { function g(q = ".repeat(n)}x${"): void; return 1; }) {}".repeat(n)} : 1`, 75, ["--compat-function"]],
    ];
    for (const [what, extension, text, size, flags] of bodies) {
      const [short, long] = [size, size * 2].map((n) =>
        compileCounters(tmp, `body-${n}`, extension, `${prelude}const nest = ${text(n)};\n`, `${what} at ${n} (.${extension})`, flags));
      for (const counter of ["arrowProbeTokens", "typeArgumentProbeTokens"]) {
        if (long[counter] > Math.max(short[counter], 1) * 2.5)
          throw new Error(`${what} (.${extension}) must cost ${counter} in proportion to its size: ${short[counter]} at ${size}, ${long[counter]} at ${size * 2}`);
      }
      if (!(short.arrowProbeTokens > 0))
        throw new Error(`${what} (.${extension}) must pass the arrow probe: ${short.arrowProbeTokens} arrow probe tokens at ${size}`);
    }

    // What the parse refuses costs its tokens once too: a function or class
    // head that cannot be read up to a body, type parameters it cannot read
    // or that no '(' follows, nested in each other and mixed. Each body is
    // compiled by the Function constructor, which hands the SyntaxError to
    // the program, so the run ends and writes its compile profile.
    const refused: [string, (n: number) => string][] = [
      ["function heads with no body in parameter defaults", (n) => `${"function (a = ".repeat(n)}x${") 1".repeat(n)}`],
      ["function heads in parameter defaults whose return types open an object type", (n) => `${"function (a = ".repeat(n)}x${"): T | {".repeat(n)}`],
      ["function heads with no body in generic functions' type parameters", (n) => `${"function <P = (q = ".repeat(n)}x${") => 1>(z) 1".repeat(n)}`],
      ["function heads with no body in return types", (n) => `${"function (): T<".repeat(n)}x${"> 1".repeat(n)}`],
      ["function heads in return types that close the wrong bracket", (n) => `${"function (): T<(".repeat(n)}x${"] 1".repeat(n)}`],
      ["generic function heads whose type parameters do not close", (n) => `${"function <P = (q = ".repeat(n)}x${") 1".repeat(n)}`],
      ["class heads with no body in type parameters", (n) => `${"class C<P = ".repeat(n)}x${"> 1".repeat(n)}`],
      ["class heads with no body whose superclasses take two type arguments and a call", (n) => `${"class extends B<C, D>(".repeat(n)}x${") 1".repeat(n)}`],
      ["type parameters that no '(' follows", (n) => `${"<P = ".repeat(n)}x${"> 1".repeat(n)}`],
      ["type parameters whose brackets do not pair", (n) => `${"<P = (q = ".repeat(n)}x${"]".repeat(n)}`],
      // Mixtures.
      ["class heads in generic functions' type parameters", (n) => `${"function <P = class C<Q = ".repeat(n)}x${"> 1>(z) 1".repeat(n)}`],
      ["generic function heads in classes' type parameters", (n) => `${"class C<P = function <Q = ".repeat(n)}x${">(z) 1> 1".repeat(n)}`],
      ["function heads with no body in superclasses in parentheses", (n) => `${"class extends (function (a = ".repeat(n)}x${") 1) 1".repeat(n)}`],
      ["function heads with no body in templates", (n) => `${`${tick}\${function (a = `.repeat(n)}x${`) 1}${tick}`.repeat(n)}`],
    ];
    for (const [what, text] of refused) {
      const [short, long] = [100, 200].map((n) => {
        const body = `const c = 0, x = 3;\nconst v = c ? (p): T => ${text(n)} : 1;\n`;
        const program = `let name = "none";\ntry { new Function(${JSON.stringify(body)}); } catch (e) { name = e.name; }\n` +
          `if (name !== "SyntaxError") throw new Error("expected a SyntaxError, got " + name);\n`;
        return compileCounters(tmp, `refused-${n}`, "js", program, `${what} at ${n}`,
          ["--compat-function", "--unsafe-function-constructor"]).arrowProbeTokens;
      });
      if (!(short > 0) || long > short * 2.5)
        throw new Error(`${what} must cost arrow probe tokens in proportion to their size: ${short} at 100, ${long} at 200`);
    }
  } finally {
    clean(tmp);
  }
}

/** A restricted-profile module entry is lexed and parsed once, as a script
 * entry is (#3010). Every CLI way an entry becomes a module
 * (--source-type=module, .mjs, a non-BOM .js file settled by detection, and
 * stdin), whether named by a relative or absolute path, produces one file
 * record in `--profile=compile` with the single-parse token count and both
 * parse and compile times, and one record per function. Syntax errors,
 * compiler early errors (including JSX source-map translation), imports,
 * circular imports back to the entry, runtime stack frames, limits, and
 * `GocciaBundler` keep their expected behaviour. */
export function verifyModuleEntryParsedOnce(): void {
  const tmp = mkdtemp("goccia-module-entry-once-");
  try {
    writeFileSync(join(tmp, "tiny.js"), "const a = 1;\nconsole.log(a);\n");
    writeFileSync(join(tmp, "tiny.mjs"), "export const a = 1;\nconsole.log(a);\n");
    writeFileSync(join(tmp, "detect.js"), "export const a = 1;\nconsole.log(a);\n");
    writeFileSync(join(tmp, "dep.mjs"), 'import { tag } from "./entry-rel.mjs";\nexport const depVal = () => tag + 1;\n');
    writeFileSync(join(tmp, "entry-rel.mjs"), [
      'import { depVal } from "./dep.mjs";',
      "export const tag = 41;",
      "const run = (n) => n + depVal();",
      "console.log(run(0));",
    ].join("\n"));

    type FileSummary = {
      sourceFile: string; tokens: number; instructions: number;
      lexTimeNs: number; parseTimeNs: number; compileTimeNs: number;
    };
    const profileOf = (args: string[], outputName: string, stdinText?: string): {
      stdout: string; files: FileSummary[]; functions: CompileFunction[];
      counters: Record<string, number>;
    } => {
      const output = join(tmp, outputName);
      const proc = spawnSync([resolve(RUNNER), ...args, "--profile=compile", `--profile-output=${output}`],
        { cwd: tmp, stdin: stdinText !== undefined ? Buffer.from(stdinText) : undefined,
          stdout: "pipe", stderr: "pipe", timeout: 120_000 });
      if (proc.exitCode !== 0)
        throw new Error(`profile run (${args.join(" ")}) exited ${proc.exitCode}: ${proc.stderr.toString()}`);
      const compile = JSON.parse(readFileSync(output, "utf-8")).compile;
      return {
        stdout: proc.stdout.toString().split(/\r?\n/)[0],
        files: compile.files,
        functions: compile.functions,
        counters: compile.counters,
      };
    };

    const scriptTiny = profileOf(["tiny.js"], "tiny-script.json");
    const moduleFlagTiny = profileOf(["tiny.js", "--source-type=module"], "tiny-module.json");
    const mjsTiny = profileOf(["tiny.mjs"], "tiny-mjs.json");
    const absMjsTiny = profileOf([join(tmp, "tiny.mjs")], "tiny-mjs-abs.json");
    const detectModule = profileOf(["detect.js"], "detect-module.json");
    const detectScript = profileOf(["detect.js", "--source-type=script"], "detect-script.json");
    const stdinModule = profileOf([], "stdin-module.json", "export const a = 1;\nconsole.log(a);\n");

    const singleFileCases: [string, ReturnType<typeof profileOf>, string, number, number][] = [
      ["tiny.js", scriptTiny, "tiny.js", scriptTiny.files[0].tokens, scriptTiny.counters.bindingNameLookups],
      ["tiny.js --source-type=module", moduleFlagTiny, "tiny.js", scriptTiny.files[0].tokens, scriptTiny.counters.bindingNameLookups],
      ["tiny.mjs", mjsTiny, "tiny.mjs", detectScript.files[0].tokens, detectScript.counters.bindingNameLookups],
      ["abs tiny.mjs", absMjsTiny, join(tmp, "tiny.mjs"), detectScript.files[0].tokens, detectScript.counters.bindingNameLookups],
      ["detect.js", detectModule, "detect.js", detectScript.files[0].tokens, detectScript.counters.bindingNameLookups],
      ["detect.js --source-type=script", detectScript, "detect.js", detectScript.files[0].tokens, detectScript.counters.bindingNameLookups],
      ["stdin module", stdinModule, "<stdin>", detectScript.files[0].tokens, detectScript.counters.bindingNameLookups],
    ];
    for (const [label, result, expectedFile, expectedTokens, expectedBindingLookups] of singleFileCases) {
      if (result.stdout !== "1")
        throw new Error(`${label} must print 1, got ${JSON.stringify(result.stdout)}`);
      if (result.files.length !== 1)
        throw new Error(`${label} must produce 1 compile profile file record, got ${result.files.length}: ${JSON.stringify(result.files)}`);
      const [file] = result.files;
      if (file.sourceFile !== expectedFile)
        throw new Error(`${label} must report sourceFile ${expectedFile}, got ${file.sourceFile}`);
      if (file.tokens !== expectedTokens)
        throw new Error(`${label} must scan ${expectedTokens} tokens once, got ${file.tokens}`);
      if (!(file.parseTimeNs > 0) || !(file.instructions > 0) || !(file.compileTimeNs > 0))
        throw new Error(`${label} must merge parse and compile into one record: ${JSON.stringify(file)}`);
      if (result.counters.bindingNameLookups !== expectedBindingLookups)
        throw new Error(`${label} must count bindingNameLookups once (${expectedBindingLookups}), got ${result.counters.bindingNameLookups}`);
    }

    // Relative module entry with an imported module and a circular import back
    // to the entry: two file records total, and `run` meets parse + compile in
    // one function record under the entry's name.
    const graph = profileOf(["entry-rel.mjs"], "entry-rel.json");
    if (graph.stdout !== "42")
      throw new Error(`entry-rel.mjs must print 42, got ${JSON.stringify(graph.stdout)}`);
    if (graph.files.length !== 2)
      throw new Error(`entry-rel.mjs with dep.mjs must produce 2 file records, got ${graph.files.length}: ${JSON.stringify(graph.files)}`);
    const runRecords = graph.functions.filter((fn) => fn.name === "run");
    if (runRecords.length !== 1 || runRecords[0].sourceFile !== "entry-rel.mjs" ||
        !(runRecords[0].parseTimeNs > 0) || !(runRecords[0].compileTimeNs > 0) || !(runRecords[0].tokens > 0))
      throw new Error(`run in relative entry-rel.mjs must have one merged parse+compile record: ${JSON.stringify(runRecords)}`);

    // Syntax error in a module entry is reported once at its exact line/column.
    writeFileSync(join(tmp, "bad.mjs"), "export const x = 1;\nexport const = ;\n");
    const bad = spawnSync([resolve(RUNNER), "bad.mjs"], { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    const badText = bad.stdout.toString() + bad.stderr.toString();
    const badSyntaxCount = (badText.match(/SyntaxError:/g) ?? []).length;
    if (bad.exitCode !== 1 || badSyntaxCount !== 1 || !badText.includes("bad.mjs:2:14"))
      throw new Error(`bad.mjs syntax error must report one SyntaxError at bad.mjs:2:14, got exit ${bad.exitCode} (count=${badSyntaxCount}): ${badText}`);

    // Compiler early error in a module entry is reported once at its exact line/column.
    writeFileSync(join(tmp, "dup.mjs"), "export const a = 1;\nexport { a };\n");
    const dup = spawnSync([resolve(RUNNER), "dup.mjs"], { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    const dupText = dup.stdout.toString() + dup.stderr.toString();
    const dupSyntaxCount = (dupText.match(/SyntaxError:/g) ?? []).length;
    if (dup.exitCode !== 1 || dupSyntaxCount !== 1 || !dupText.includes("dup.mjs:2:10"))
      throw new Error(`dup.mjs early error must report one SyntaxError at dup.mjs:2:10, got exit ${dup.exitCode} (count=${dupSyntaxCount}): ${dupText}`);

    // Multi-line JSX collapses lines in the transformed output; a compiler early error after it
    // must map back to original line 6 through the handed-over SourceMap.
    writeFileSync(join(tmp, "jsx-early.jsx"), [
      "const el = (",
      "  <div>",
      "    <span>hi</span>",
      "  </div>",
      ");",
      "export { missing };",
      "",
    ].join("\n"));
    const jsxErr = spawnSync([resolve(RUNNER), "jsx-early.jsx"], { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    const jsxErrText = jsxErr.stdout.toString() + jsxErr.stderr.toString();
    if (jsxErr.exitCode !== 1 || !jsxErrText.includes("SyntaxError") || !jsxErrText.includes("jsx-early.jsx:6:10"))
      throw new Error(`jsx-early.jsx early error must map to jsx-early.jsx:6:10, got exit ${jsxErr.exitCode}: ${jsxErrText}`);

    // Runtime stack frames in a relative module entry keep the entry path.
    writeFileSync(join(tmp, "throw.mjs"), "export const boom = () => { throw new Error('boom'); };\nboom();\n");
    const thrown = spawnSync([resolve(RUNNER), "throw.mjs"], { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    const thrownText = thrown.stdout.toString() + thrown.stderr.toString();
    if (thrown.exitCode !== 1 || !thrownText.includes("Error: boom") || !thrownText.includes("throw.mjs:1:"))
      throw new Error(`throw.mjs must keep throw.mjs:1:* stack frame, got exit ${thrown.exitCode}: ${thrownText}`);

    // Smoke checks: limits (--max-instructions, --timeout) remain enforced on module entries.
    const instrOk = spawnSync([resolve(RUNNER), "tiny.mjs", "--max-instructions=50000"], { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (instrOk.exitCode !== 0 || instrOk.stdout.toString().split(/\r?\n/)[0] !== "1")
      throw new Error(`tiny.mjs under --max-instructions=50000 must print 1, got exit ${instrOk.exitCode}: ${instrOk.stderr.toString()}`);
    writeFileSync(join(tmp, "spin.mjs"), "export const x = 1;\nfor (;;) {}\n");
    const timed = spawnSync([resolve(RUNNER), "spin.mjs", "--compat-traditional-for-loop", "--timeout=50ms"], { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    const timedText = timed.stdout.toString() + timed.stderr.toString();
    if (timed.exitCode !== 1 || !timedText.includes("timed out"))
      throw new Error(`spin.mjs under --timeout=50ms must time out, got exit ${timed.exitCode}: ${timedText}`);

    // Smoke check: GocciaBundler CLI compiles a module entry and the resulting .gbc runs cleanly.
    const gbcOut = join(tmp, "tiny.gbc");
    const bundled = spawnSync([resolve(BUNDLER), "tiny.mjs", `--output=${gbcOut}`], { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (bundled.exitCode !== 0)
      throw new Error(`GocciaBundler tiny.mjs failed with exit ${bundled.exitCode}: ${bundled.stderr.toString()}`);
    const ranGbc = spawnSync([resolve(RUNNER), gbcOut], { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (ranGbc.exitCode !== 0 || ranGbc.stdout.toString().split(/\r?\n/)[0] !== "1")
      throw new Error(`GocciaRunner tiny.gbc must print 1, got exit ${ranGbc.exitCode}: ${ranGbc.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
}

type TimedProfile = { name: string; calls: number; selfTimeNs: number; totalTimeNs: number };

/** Recursive workloads whose recursion runs in nested frames: direct and
 * mutual recursion, recursion through a native callback, `yield*` and
 * `await`. None is a proper tail call, which would end the caller's frame
 * first. Each recursive function dominates its script, so a total counted
 * once per recursive frame exceeds `<module>`'s total several times over. */
/** `calls` names each recursive function with its expected call count, or
 * `undefined` where the count is not pinned. */
const RECURSIVE_SCRIPTS: Record<string, { source: string[]; calls: Record<string, number | undefined>; suspendsModule?: boolean }> = {
  direct: {
    source: [
      "const fib = (n) => n < 2 ? n : fib(n - 1) + fib(n - 2);",
      "fib(18);",
    ],
    calls: { fib: 8361 },
  },
  mutual: {
    source: [
      "const down = (n) => n === 0 ? 0 : 1 + up(n - 1);",
      "const up = (n) => n === 0 ? 0 : 1 + down(n - 1);",
      "let total = 0;",
      "for (const i of Array.from({ length: 40 })) total += down(100);",
    ],
    calls: { down: 2040, up: 2000 },
  },
  callback: {
    source: [
      "const build = (depth) => ({ value: depth, children: depth === 0 ? [] : [build(depth - 1), build(depth - 1)] });",
      "const tree = build(9);",
      "const sumTree = (node) => node.value + node.children.map(sumTree).reduce((a, b) => a + b, 0);",
      "sumTree(tree);",
    ],
    calls: { sumTree: 1023 },
  },
  generator: {
    source: [
      "const build = (depth) => ({ value: depth, children: depth === 0 ? [] : [build(depth - 1), build(depth - 1)] });",
      "const tree = { *walk(node) { yield node.value; for (const child of node.children) yield* tree.walk(child); } };",
      "let total = 0;",
      "for (const value of tree.walk(build(9))) total += value;",
    ],
    calls: { walk: undefined },
  },
  async: {
    source: [
      "const spin = () => { let s = 0; for (const i of Array.from({ length: 50 })) s += 1; return s; };",
      "const work = async (n) => { spin(); return n === 0 ? 0 : 1 + await work(n - 1); };",
      "let total = 0;",
      "for (const i of Array.from({ length: 10 })) total += await work(40);",
    ],
    // 410 calls, plus 400 resumptions after an await, which count as calls.
    calls: { work: 810 },
    suspendsModule: true,
  },
};

/** Total time counts each function once per outermost activation (#1941):
 * no function's total exceeds the profiled time. When the module does not
 * suspend, its total also equals the sum of the self times. */
export function verifyRecursiveTotals(): void {
  const tmp = mkdtemp("goccia-profiling-totals-");
  try {
    for (const [label, { source, calls, suspendsModule }] of Object.entries(RECURSIVE_SCRIPTS)) {
      const script = join(tmp, `${label}.js`);
      const output = join(tmp, `${label}.json`);
      writeFileSync(script, source.join("\n") + "\n");
      const proc = spawnSync([
        resolve(RUNNER), script, "--profile=functions", `--profile-output=${output}`, "--output=json",
      ], { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
      if (proc.exitCode !== 0)
        throw new Error(`${label}: profiling exited ${proc.exitCode}: ${proc.stderr.toString()}\n${proc.stdout.toString()}`);
      const functions: TimedProfile[] = JSON.parse(readFileSync(output, "utf-8")).functions ?? [];
      const modules = functions.filter((entry) => entry.name === "<module>");
      if (modules.length !== 1 || modules[0].calls !== 1)
        throw new Error(`${label}: expected one <module> call: ${JSON.stringify(modules)}`);
      const moduleTotal = modules[0].totalTimeNs;
      const selfSum = functions.reduce((sum, entry) => sum + entry.selfTimeNs, 0);
      // Synchronous frames partition <module>'s total. In the async Module,
      // Await suspends that context: jobs can run without its frame below
      // them (ECMA-262 Await), so their self time is outside its total.
      const slack = 1_000;
      if (!suspendsModule && Math.abs(selfSum - moduleTotal) > slack)
        throw new Error(`${label}: self times sum to ${selfSum} ns, <module> totals ${moduleTotal} ns`);
      for (const entry of functions) {
        const profiledTotal = suspendsModule ? selfSum : moduleTotal;
        if (entry.totalTimeNs > profiledTotal + slack)
          throw new Error(`${label}: ${entry.name} totals ${entry.totalTimeNs} ns, more than profiled time ${profiledTotal} ns`);
        if (entry.totalTimeNs < entry.selfTimeNs)
          throw new Error(`${label}: ${entry.name} totals ${entry.totalTimeNs} ns, less than its self time ${entry.selfTimeNs} ns`);
      }
      for (const [name, expectedCalls] of Object.entries(calls)) {
        const entry = functions.find((candidate) => candidate.name === name);
        if (!entry || (expectedCalls !== undefined && entry.calls !== expectedCalls))
          throw new Error(`${label}: ${name} must record ${expectedCalls ?? "some"} calls: ${JSON.stringify(entry)}`);
        if (entry.calls < 2 || entry.totalTimeNs <= 0)
          throw new Error(`${label}: ${name} must recurse and record time: ${JSON.stringify(entry)}`);
      }
    }
  } finally {
    clean(tmp);
  }
}

/** Module evaluation counts once across awaits; parser retries never execute. */
export function verifyModuleProfiles(): void {
  const tmp = mkdtemp("goccia-module-profile-");
  try {
    const run = (source: string, name: string, flags: string[] = []) => {
      const script = join(tmp, `${name}.js`);
      const output = join(tmp, `${name}.json`);
      writeFileSync(script, source + "\n");
      const proc = spawnSync([resolve(RUNNER), script, "--profile=all",
        "--profile-deterministic", `--profile-output=${output}`, ...flags],
        { stdout: "pipe", stderr: "pipe", timeout: 30_000 });
      if (proc.exitCode !== 0)
        throw new Error(`${name}: profiling exited ${proc.exitCode}: ${proc.stdout}\n${proc.stderr}`);
      return JSON.parse(readFileSync(output, "utf8"));
    };
    const failures: string[] = [];
    const cases = [
      ["once", "await 0;"],
      ["many", "await 0; await 0; await 0;"],
      ["caught", "try { await Promise.reject(1); } catch {} await 0;"],
      ["nested", "await 0; const work = async () => { await 0; }; await work(); await work();"],
      ["generator", "await 0; const obj = { *values() { yield 1; yield 2; } }; for (const x of obj.values()) {} await 0;"],
    ];
    for (const [name, source] of cases) {
      for (const flags of [[], ["--source-type=module"]]) {
        const profile = run(source, name, flags);
        const modules = profile.functions.filter((entry: TimedProfile) => entry.name === "<module>");
        if (modules.length !== 1 || modules[0].calls !== 1)
          failures.push(`${name} ${flags.join(" ") || "detect"}: expected one module evaluation: ${JSON.stringify(modules)}`);
        const functionCalls = name === "nested" ? ["work", 4] : name === "generator" ? ["values", 3] : undefined;
        if (functionCalls && profile.functions.find((entry: TimedProfile) => entry.name === functionCalls[0])?.calls !== functionCalls[1])
          failures.push(`${name}: nested function resumptions lost their call counts`);
      }
    }
    // Importing the same async dependency twice must still evaluate it once.
    writeFileSync(join(tmp, "dependency.js"), "await 0; await 0; export const value = 1;\n");
    const imported = run('await import("./dependency.js"); await import("./dependency.js");', "imports");
    const modules = imported.functions.filter((entry: TimedProfile) => entry.name === "<module>");
    if (modules.length !== 2 || modules.some((entry: TimedProfile) => entry.calls !== 1))
      failures.push(`imports: expected one evaluation per module: ${JSON.stringify(modules)}`);

    // The two- and three-pass detection paths produce exactly the explicit
    // Script's runtime counters. Compile counters intentionally measure the
    // actual parser work, including retries, and are not execution traces.
    for (const [name, source, flags] of [
      ["fallback", "const await = {0: 1}; await[0];", []],
      ["nonstrict", "globalThis.await = {0: 1}; await[0]; delete missing;", ["--compat-non-strict-mode"]],
    ] as const) {
      const detected = run(source, name, [...flags]);
      const explicit = run(source, name, [...flags, "--source-type=script"]);
      for (const section of ["functions", "opcodes", "opcodePairs", "scalarFastPath"])
        if (JSON.stringify(detected[section]) !== JSON.stringify(explicit[section]))
          failures.push(`${name}: parser retry changed runtime ${section}`);
    }
    if (failures.length) throw new Error(failures.join("\n"));
  } finally {
    clean(tmp);
  }
}

/** Directory profiles accumulate every entry on the reporting thread. */
export function verifyDirectoryProfiles(): void {
  const tmp = mkdtemp("goccia-directory-profile-");
  try {
    const dir = join(tmp, "inputs");
    mkdirSync(dir);
    for (const name of ["alpha", "beta"]) {
      writeFileSync(join(dir, `${name}.js`),
        `const ${name} = (x) => ({ value: x + 1 });\n${name}(Math.random() < 0.5 ? 1 : 2);\n`);
    }
    const run = (input: string, mode: string, output: string, extra: string[] = []) => {
      const proc = spawnSync([resolve(RUNNER), input, `--profile=${mode}`,
        `--profile-output=${output}`, ...extra],
        { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
      if (proc.exitCode !== 0)
        throw new Error(`directory profile exited ${proc.exitCode}: ${proc.stdout}\n${proc.stderr}`);
      return JSON.parse(readFileSync(output, "utf8"));
    };
    const counts = (rows: { count: number }[], key: (row: any) => string) =>
      Object.fromEntries(rows.map((row) => [key(row), row.count]).sort(([a], [b]) => String(a).localeCompare(String(b))));
    for (const mode of ["opcodes", "functions", "compile", "all"]) {
      const output = join(tmp, `${mode}.json`);
      const profile = run(dir, mode, output, ["--jobs=4", "--profile-deterministic"]);
      const first = readFileSync(output, "utf8");
      run(dir, mode, output, ["--jobs=1", "--output=json", "--profile-deterministic"]);
      if (readFileSync(output, "utf8") !== first)
        throw new Error(`${mode}: directory captures must repeat across worker counts and output modes`);
      const individual = ["alpha", "beta"].map((name) =>
        run(join(dir, `${name}.js`), mode, join(tmp, `${mode}-${name}.json`), ["--profile-deterministic"]));
      for (const [section, key] of [
        ["opcodes", (row: any) => row.opcode],
        ["opcodePairs", (row: any) => `${row.prev}/${row.cur}`],
      ] as const) {
        const summed = new Map<string, number>();
        for (const one of individual) for (const row of one[section])
          summed.set(key(row), (summed.get(key(row)) ?? 0) + row.count);
        const expected = Object.fromEntries([...summed].sort(([a], [b]) => a.localeCompare(b)));
        if (JSON.stringify(counts(profile[section], key)) !== JSON.stringify(expected))
          throw new Error(`${mode}: ${section} must equal independent files, without cross-file transitions`);
      }
      const opcodes = mode === "opcodes" || mode === "all";
      if ((profile.opcodes.length > 0) !== opcodes)
        throw new Error(`${mode}: wrong opcode population`);
      for (const field of ["hits", "misses", "total"])
        if (profile.scalarFastPath[field] !== individual.reduce((sum, one) => sum + one.scalarFastPath[field], 0))
          throw new Error(`${mode}: scalar ${field} must sum across files`);
      const functions = mode === "functions" || mode === "all";
      if ((profile.functions.length > 0) !== functions)
        throw new Error(`${mode}: wrong function population`);
      if (functions) for (const name of ["alpha", "beta"]) {
        const fn = profile.functions.find((row: FunctionProfile) => row.name === name);
        if (fn?.calls !== 1 || fn.allocations <= 0 || fn.selfTimeNs !== 0 || fn.totalTimeNs !== 0)
          throw new Error(`${mode}: ${name} needs calls/allocations and zero deterministic times`);
      }
      if ((profile.compile.files.length > 0) !== (mode === "compile"))
        throw new Error(`${mode}: wrong compile population`);
      if (mode === "compile") {
        if (profile.compile.files.length !== 2)
          throw new Error("Directory compile profile must contain both inputs and no bootstrap files");
        for (const counter of COMPILE_COUNTERS)
          if (profile.compile.counters[counter] !== individual.reduce((sum, one) => sum + one.compile.counters[counter], 0))
            throw new Error(`Directory compile counter ${counter} must sum across files`);
        for (const fn of profile.compile.functions)
          if (fn.lexTimeNs !== 0 || fn.parseTimeNs !== 0 || fn.compileTimeNs !== 0)
            throw new Error("Deterministic compile profiles must zero wall-clock fields");
      }
      // Normal captures retain real timing and work through both CLI report paths.
      const timed = run(dir, mode, output, ["--jobs=4", "--output=json"]);
      if (functions && !timed.functions.every((fn: any) => fn.totalTimeNs > 0))
        throw new Error(`${mode}: normal directory function captures need real times`);
      if (mode === "compile" && !timed.compile.files.every((file: any) => file.compileTimeNs > 0))
        throw new Error("Normal directory compile captures need real times");
    }
    const flame = join(tmp, "flame.txt");
    const flameRun = spawnSync([resolve(RUNNER), dir, "--jobs=4", "--profile=functions",
      "--profile-format=flamegraph", `--profile-output=${flame}`],
      { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (flameRun.exitCode !== 0 || !readFileSync(flame, "utf8").includes("<module>"))
      throw new Error("Directory flame export must include executed stacks");
    const deterministicFlame = spawnSync([resolve(RUNNER), dir,
      "--profile-deterministic", "--profile-format=flamegraph", `--profile-output=${flame}`],
      { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (deterministicFlame.exitCode !== 0 || readFileSync(flame, "utf8").trim() !== "")
      throw new Error("Zero-time deterministic captures must emit no flame weights");
    const implied = join(tmp, "implied.json");
    const defaultMode = spawnSync([resolve(RUNNER), dir,
      "--profile-deterministic", `--profile-output=${implied}`],
      { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (defaultMode.exitCode !== 0) throw new Error("Deterministic capture must imply all");
    const impliedProfile = JSON.parse(readFileSync(implied, "utf8"));
    if (impliedProfile.opcodes.length === 0 || impliedProfile.functions.length === 0 || impliedProfile.compile.files.length !== 0)
      throw new Error("Implicit all must populate opcodes and functions only");
    writeFileSync(join(dir, "z-failure.js"), 'throw new Error("expected failure");\n');
    const failedOutput = join(tmp, "failed.json");
    const failed = spawnSync([resolve(RUNNER), dir, "--jobs=4", "--profile=all",
      `--profile-output=${failedOutput}`], { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (failed.exitCode !== 1 || !JSON.parse(readFileSync(failedOutput, "utf8")).functions.some((fn: FunctionProfile) => fn.name === "alpha"))
      throw new Error("A failed directory entry must retain earlier profiles and exit 1");
  } finally {
    clean(tmp);
  }
}

/** A function's code grows with its source however its `finally` blocks nest
 * and however many jumps leave through them (#4171): twice the source gives
 * at most 2.2 times the instructions. A compile whose code is over the
 * memory limit ends in the out-of-memory error. */
export function verifyFinallyCodeBound(): void {
  const tmp = mkdtemp("goccia-finally-code-");
  try {
    const nest = (n: number, before: string, after: string, middle: string): string =>
      before.repeat(n) + middle + after.repeat(n);
    const returns = (n: number): string => Array.from({ length: n }, (_, i) => `if (a === ${i}) return ${i};`).join(" ");
    const shapes: [string, (n: number) => string][] = [
      ["a nest in the finally block", (n) => nest(n, "try {} finally { ", " }", "a = 1;")],
      ["a nest in the finally block, a return in each try block",
        (n) => nest(n, "try { if (a) return a; } finally { ", " }", "a = 1;")],
      ["a nest in the finally block of a nested function",
        (n) => nest(n, "try { if (a) return a; } finally { (() => { ", " })(); }", "a = 1;")],
      ["a nest in the try block, a return in each", (n) => nest(n, "try { if (a) return a; ", " } finally { a = 1; }", "")],
      ["a nest in both blocks", (n) => nest(n, "try { if (a) return a; try { if (a) return 2; } finally { a = 2; } } finally { ",
        " }", "a = 1;")],
      ["a nest of loops and finally blocks with jumps to each loop",
        (n) => nest(n, "for (const x of [1]) { try { if (a) break; if (a > 1) continue; } finally { ", " } }", "a = 1;")],
      ["one finally block and many returns", (n) => `try { ${returns(n)} } finally { ${"a = 1; ".repeat(n)} }`],
    ];
    for (const [what, source] of shapes) {
      const [small, large] = [30, 60].map((n) => {
        const file = join(tmp, "nest.js");
        const output = join(tmp, "nest.json");
        // GOCCIA_LAZY=0: the functions inside are compiled too, called or not.
        // The limit ends a compile whose code doubles with each level early.
        writeFileSync(file, `const f = (a) => { ${source(n)} };\nf(0);\n`);
        const proc = spawnSync([resolve(RUNNER), file, "--profile=compile", `--profile-output=${output}`, "--max-memory=256MiB"],
          { stdout: "pipe", stderr: "pipe", timeout: 120_000, env: { ...process.env, GOCCIA_LAZY: "0" } });
        if (proc.exitCode !== 0) throw new Error(`${what} (${n}) exited ${proc.exitCode}: ${proc.stderr.toString()}`);
        const functions: CompileFunction[] = JSON.parse(readFileSync(output, "utf-8")).compile.functions;
        return functions.reduce((sum, fn) => sum + fn.instructions, 0);
      });
      if (!(small > 30) || large > small * 2.2)
        throw new Error(`${what}: twice the source must give at most 2.2 times the code, got ${small} -> ${large} instructions`);
    }
    // A statement here is 1 instruction of 16 bytes: 1,048,576 of them are 16 MiB.
    const statements = (n: number): string => "a=a+1;".repeat(n);
    const fitting: [string, string, string[]][] = [
      ["a function of 1,000,000 instructions", `const f = (a) => { ${statements(1_000_000)} };`, []],
      // The arrays of the function around them have room for more than is left.
      ["2,000 functions inside one of 600,000 instructions",
        `const f = (a) => { ${statements(600_000)} return [${"(x) => x, ".repeat(2_000)}]; };`, []],
      // Most declarations have a placeholder in the code until their function is finished.
      ["a function of 700,000 declarations", `const f = (a) => { ${"{const b=a;}".repeat(700_000)} };`, []],
      // Code that is only checked, and never runs, takes nothing from the limit.
      ["a skipped statement of 1,200,000 instructions", `var f = (a) => { ${statements(1_200_000)} };`,
        ["--warning-unsupported-features"]],
    ];
    for (const [what, source, options] of fitting) {
      const fits = join(tmp, "fits.js");
      writeFileSync(fits, `${source}\nconsole.log("ran");\n`);
      const proc = spawnSync([resolve(RUNNER), fits, "--max-memory=16MiB", ...options], { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
      if (proc.exitCode !== 0 || !proc.stdout.toString().includes("ran"))
        throw new Error(`${what} under --max-memory=16MiB: exit ${proc.exitCode}: ${proc.stderr.toString().slice(0, 2000)}`);
    }
    // Each return closes the iterators of 150 loops.
    const file = join(tmp, "over.js");
    writeFileSync(file, `const f = (a) => { ${nest(150, "for (const x of a) { ", "}", returns(8_000))} };\nf([]);\n`);
    for (const [limit, error] of [["16MiB", true], ["1GiB", false]] as const) {
      const proc = spawnSync([resolve(RUNNER), file, `--max-memory=${limit}`], { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
      const text = proc.stderr.toString() + proc.stdout.toString();
      if ((proc.exitCode === 0) === error || (error && !text.includes("RangeError: Allocation failed: GC heap size exceeds")))
        throw new Error(`40 MB of code under --max-memory=${limit}: exit ${proc.exitCode}: ${text.slice(0, 2000)}`);
    }
  } finally {
    clean(tmp);
  }
}

if (import.meta.main) {
  verifyFinallyCodeBound();
  console.log("Finally block checks passed (code grows with the source, a compile over the memory limit is refused).");
  verifyAllocationProfiles();
  console.log("Allocation profiling checks passed (loader, benchmark, nested calls, exceptions, async, generators).");
  verifyCompileProfiles();
  console.log("Compile profiling checks passed (per-function records, imported modules, shims excluded, all unchanged).");
  verifyCompileCounterGrowth();
  console.log("Compile counter checks passed (every counter grows with its shape, benchmark runner).");
  verifyTypeArgumentProbeBound();
  console.log("Type argument probe checks passed (a chain of '<' costs probe tokens in proportion to its length).");
  verifyArrowProbeBound();
  console.log("Arrow probe checks passed (nested arrow parameter groups cost probe tokens in proportion to their size).");
  verifyModuleNameLookupBound();
  console.log("Module name lookup checks passed (a module's names cost lookups in proportion to their count).");
  verifyCollidingModuleNamesStayLinear();
  console.log("Colliding module name checks passed (names built to collide under a fixed hash load in linear time).");
  verifyModuleRecordLookupBound();
  console.log("Module record lookup checks passed (a program's modules cost lookups in proportion to their count).");
  verifyModuleEntryParsedOnce();
  console.log("Module entry parse-once checks passed (default restricted flags).");
  verifyDirectoryProfiles();
  console.log("Directory profiling checks passed (all modes, aggregation, determinism, failures, flame export).");
  verifyRecursiveTotals();
  console.log("Recursive total-time checks passed (direct, mutual, callback, generator, async).");
}
