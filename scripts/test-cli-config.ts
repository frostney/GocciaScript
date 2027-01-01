#!/usr/bin/env bun
/**
 * test-cli-config.ts
 *
 * Config file loading and per-file config: goccia.json, goccia.toml,
 * goccia.json5, priority, discovery, timeout, max-stack, imports, extends,
 * TestRunner integration, per-file engine flags, multi-directory, CLI override.
 */

import {
  writeFileSync,
  readFileSync,
  readdirSync,
  existsSync,
  linkSync,
  mkdirSync,
  realpathSync,
  rmSync,
  symlinkSync,
} from "fs";
import { join, resolve } from "path";
import { pathToFileURL } from "url";
import {
  RUNNER,
  REPL,
  TESTRUNNER,
  BUNDLER,
  BENCHRUNNER,
} from "./test-cli/binaries";
import { containsLine } from "./test-cli/assertions";
import {
  ASCII_LOCALE,
  LATIN1_LOCALE,
  UTF8_LOCALE,
  MALFORMED_PATH,
} from "./test-cli/host-paths";
import { makeTmpFactory, clean } from "./test-cli/tmpdir";
import { $, spawnSync } from "./test-cli/spawn";

const makeTmp = makeTmpFactory("goccia-cfg-");

/** Runs a binary with cwd set to a specific directory. */
function runCwd(
  bin: string,
  args: string[],
  cwd: string,
  opts?: { stdin?: string; expectFail?: boolean; env?: Record<string, string> },
): { stdout: string; stderr: string; exitCode: number; combined: string } {
  const { stdin, expectFail = false, env: extraEnv } = opts ?? {};
  const absoluteBin = resolve(bin);
  const proc = spawnSync([absoluteBin, ...args], {
    stdin: stdin != null ? new TextEncoder().encode(stdin) : undefined,
    stdout: "pipe",
    stderr: "pipe",
    cwd,
    env: {
      ...process.env,
      GOCCIA_BENCH_CALIBRATION_MS: "50",
      GOCCIA_BENCH_ROUNDS: "3",
      ...extraEnv,
    } as Record<string, string>,
    timeout: 30_000,
  });
  const stdout = proc.stdout.toString();
  const stderr = proc.stderr.toString();
  const exitCode = proc.exitCode;
  const combined = stdout + stderr;
  if (expectFail && exitCode === 0)
    throw new Error(`Expected non-zero exit from ${bin} ${args.join(" ")}, got 0.\nstdout: ${stdout}\nstderr: ${stderr}`);
  if (!expectFail && exitCode !== 0)
    throw new Error(`${bin} ${args.join(" ")} exited with code ${exitCode}.\nstdout: ${stdout}\nstderr: ${stderr}`);
  return { stdout, stderr, exitCode, combined };
}

type CompatAcrossAppsCase = {
  name: string;
  config: string;
  loaderSource: string;
  loaderExpectedLine: string;
  testRunnerSource: string;
  benchSource: string;
  benchNeedle: string;
};

function microbenchScript(lines: string[]): string {
  return [
    'import("goccia:microbench").then(({ bench, group }) => {',
    ...lines.map((line) => `  ${line}`),
    "});",
    "",
  ].join("\n");
}

async function runCompatAcrossAppsCase(testCase: CompatAcrossAppsCase): Promise<void> {
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), testCase.config);
    writeFileSync(join(tmp, "test.js"), testCase.loaderSource);
    writeFileSync(join(tmp, "test-runner.js"), testCase.testRunnerSource);
    writeFileSync(join(tmp, "bench.js"), testCase.benchSource);

    const loaderOut = await $`${RUNNER} --print ${join(tmp, "test.js")} 2>&1`.text();
    if (!containsLine(loaderOut, testCase.loaderExpectedLine))
      throw new Error(`Loader ${testCase.name} should produce ${testCase.loaderExpectedLine} on its own line, got: ${loaderOut}`);

    const trOut = await $`${TESTRUNNER} ${join(tmp, "test-runner.js")} --no-progress 2>&1`.text();
    if (!trOut.includes("Passed: 1"))
      throw new Error(`TestRunner ${testCase.name} should pass, got: ${trOut}`);

    await $`${BUNDLER} ${join(tmp, "test.js")}`.quiet();
    if (!existsSync(join(tmp, "test.gbc")))
      throw new Error(`Bundler ${testCase.name} should compile`);

    const bench = spawnSync(
      [resolve(BENCHRUNNER), join(tmp, "bench.js"), "--no-progress"],
      {
        stdout: "pipe",
        stderr: "pipe",
        env: { ...process.env, GOCCIA_BENCH_CALIBRATION_MS: "50", GOCCIA_BENCH_ROUNDS: "3" } as Record<string, string>,
        timeout: 60_000,
      },
    );
    if (bench.exitCode !== 0)
      throw new Error(`BenchmarkRunner ${testCase.name} exited ${bench.exitCode}: ${bench.stderr.toString()}`);
    if (!bench.stdout.toString().includes(testCase.benchNeedle))
      throw new Error(`BenchmarkRunner ${testCase.name} should mention '${testCase.benchNeedle}'`);
  } finally {
    clean(tmp);
  }
}

// -- goccia.json loading --------------------------------------------------------

console.log("goccia.json loading...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), '{"compat-asi": true}\n');
    writeFileSync(join(tmp, "test.js"), "const x = 2 + 2\nx\n");

    const out = await $`${RUNNER} --print ${join(tmp, "test.js")} 2>&1`.text();
    if (!containsLine(out, "4")) throw new Error(`goccia.json should produce 4 on its own line, got: ${out}`);
  } finally {
    clean(tmp);
  }
}

// -- deterministic config ------------------------------------------------------

console.log("deterministic config applies before runtime globals attach...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), '{"deterministic": true}\n');
    writeFileSync(
      join(tmp, "test.js"),
      '[Math.random(), Date.now(), Temporal.Now.instant().epochNanoseconds.toString(), performance.timeOrigin, performance.now()].join("|");\n',
    );
    writeFileSync(
      join(tmp, "test-runner.js"),
      [
        'test("deterministic config", () => {',
        "  expect(Date.now()).toBe(0);",
        "  expect(Temporal.Now.instant().epochNanoseconds).toBe(0n);",
        "  expect(performance.timeOrigin).toBe(0);",
        "  expect(performance.now()).toBe(0);",
        "});",
        "",
      ].join("\n"),
    );

    const expected = "0.8833108082136426|0|0|0|0";
    const loader = runCwd(
      RUNNER,
      ["--print", join(tmp, "test.js")],
      tmp,
    );
    if (!containsLine(loader.combined, expected))
      throw new Error(
        `Loader deterministic config expected ${expected}, got: ${loader.combined}`,
      );

    const testRunner = runCwd(
      TESTRUNNER,
      [join(tmp, "test-runner.js"), "--no-progress"],
      tmp,
    );
    if (!testRunner.combined.includes("Passed: 1"))
      throw new Error(
        `TestRunner deterministic config should pass, got: ${testRunner.combined}`,
      );
  } finally {
    clean(tmp);
  }
}

console.log("deterministic config takes a seed, a file's own over the root's and the command line's over both...");
{
  const tmp = makeTmp();
  try {
    const inner = join(tmp, "inner");
    mkdirSync(inner);
    writeFileSync(join(tmp, "goccia.toml"), "deterministic = 42\n");
    writeFileSync(join(inner, "goccia.json"), '{"deterministic": 9007199254740991}\n');
    for (const directory of [tmp, inner]) writeFileSync(join(directory, "test.js"), "Math.random();\n");
    const outer = "0.7415648787718233";
    const cases: [string[], string, string][] = [
      [[], join(tmp, "test.js"), outer],
      [[], join(inner, "test.js"), "0.1434526250083874"],
      [["--deterministic"], join(inner, "test.js"), "0.8833108082136426"],
      [["--deterministic=1"], join(inner, "test.js"), "0.5665615751722809"],
      // the profiler's flag selects the profile without a seed of its own
      [["--profile-deterministic", `--profile-output=${join(tmp, "profile.json")}`], join(tmp, "test.js"), outer],
      [["--deterministic=1", "--profile-deterministic", `--profile-output=${join(tmp, "profile.json")}`], join(tmp, "test.js"), "0.5665615751722809"],
    ];
    for (const [args, file, expected] of cases) {
      const run = runCwd(RUNNER, [...args, "--print", file], tmp);
      if (run.exitCode !== 0 || !containsLine(run.combined, expected))
        throw new Error(`${args.join(" ")} ${file} expected ${expected}, got exit ${run.exitCode}: ${run.combined}`);
    }

    // Of two configs of which one extends the other, the nearer one's value holds, in host and sandbox mode.
    const chain = join(tmp, "chain");
    mkdirSync(chain);
    writeFileSync(join(chain, "test.js"), "console.log(Date.now() === 0 ? Math.random() : 'off');\n");
    for (const [base, child, expected] of [
      ["42", "", outer],
      ["42", ', "deterministic": false', "off"],
      ["42", ', "deterministic": true', "0.8833108082136426"],
      ["42", ', "deterministic": 1', "0.5665615751722809"],
      ["true", ', "deterministic": 42', outer],
      ["false", ', "deterministic": 42', outer],
    ]) {
      writeFileSync(join(chain, "base.json"), `{"deterministic": ${base}}\n`);
      writeFileSync(join(chain, "goccia.json"), `{"extends": "./base.json"${child}}\n`);
      for (const mode of [["test.js"], ["--copy", `${chain}=/`, "--entry=/test.js"]]) {
        const run = runCwd(RUNNER, mode, chain);
        if (!containsLine(run.combined, expected))
          throw new Error(`${child} over ${base}, ${mode.join(" ")}: expected ${expected}, got: ${run.combined}`);
      }
    }

    for (const [value, message] of [
      ['"42"', '"deterministic" must be true, false or a seed, got "42"'],
      ["null", '"deterministic" must be true, false or a seed, got null'],
      ["[42]", '"deterministic" must be true, false or a seed, got an array'],
      ["-1", 'Invalid value for "deterministic" in '],
      ["1.5", "1.5 (use a non-negative whole number)"],
      ["9007199254740992", "9007199254740992 (value is too large)"],
    ]) {
      writeFileSync(join(inner, "goccia.json"), `{"deterministic": ${value}}\n`);
      const run = runCwd(RUNNER, [join(inner, "test.js")], tmp, { expectFail: true });
      if (run.exitCode !== 1 || !run.combined.includes(message))
        throw new Error(`"deterministic": ${value} should fail with ${message}, got exit ${run.exitCode}: ${run.combined}`);
    }
  } finally {
    clean(tmp);
  }
}

// -- host environment config ---------------------------------------------------

console.log("host environment config loads a provider module before runtime globals attach...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(
      join(tmp, "goccia.json"),
      '{"host-environment": "./host-environment.js"}\n',
    );
    writeFileSync(
      join(tmp, "host-environment.js"),
      [
        "export const epochNanoseconds = () => 123000000n;",
        "export const monotonicNanoseconds = () => 456000000n;",
        'export const timeZoneIdentifier = () => "UTC";',
        "export const random = (streamId) => streamId === 0n ? 0.125 : 0.625;",
        "",
      ].join("\n"),
    );
    writeFileSync(
      join(tmp, "test.js"),
      '[Date.now(), Math.random(), Temporal.Now.timeZoneId(), performance.timeOrigin, performance.now()].join("|");\n',
    );

    const expected = "123|0.125|UTC|123|0";
    const loader = runCwd(
      RUNNER,
      ["--print", join(tmp, "test.js")],
      tmp,
    );
    if (!containsLine(loader.combined, expected))
      throw new Error(
        `Loader host environment config expected ${expected}, got: ${loader.combined}`,
      );
  } finally {
    clean(tmp);
  }
}

// -- goccia.toml loading --------------------------------------------------------

console.log("goccia.toml loading...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.toml"), 'compat-asi = true\n');
    writeFileSync(join(tmp, "test.js"), "const x = 10\nx\n");

    const out = await $`${RUNNER} --print ${join(tmp, "test.js")} 2>&1`.text();
    if (!containsLine(out, "10")) throw new Error(`goccia.toml should produce 10 on its own line, got: ${out}`);
  } finally {
    clean(tmp);
  }
}

// -- goccia.json5 loading -------------------------------------------------------

console.log("goccia.json5 loading...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json5"), "{'compat-asi': true}\n");
    writeFileSync(join(tmp, "test.js"), "const x = 10\nx\n");

    const out = await $`${RUNNER} --print ${join(tmp, "test.js")} 2>&1`.text();
    if (!containsLine(out, "10")) throw new Error(`goccia.json5 should enable ASI (10 on its own line), got: ${out}`);
  } finally {
    clean(tmp);
  }
}

// -- Priority: TOML > JSON5 > JSON ---------------------------------------------

console.log("Priority: TOML > JSON5 > JSON...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), '{"compat-asi": false}\n');
    writeFileSync(join(tmp, "goccia.json5"), "{'compat-asi': false}\n");
    writeFileSync(join(tmp, "goccia.toml"), 'compat-asi = true\n');
    // Parses only with ASI. The printed result is built at run time, so no
    // source line a parse diagnostic quotes can match it.
    writeFileSync(join(tmp, "test.js"), 'const x = "toml" + "-wins"\nx\n');

    const res = await $`${RUNNER} --print ${join(tmp, "test.js")} 2>&1`.nothrow();
    const out = res.text();
    if (res.exitCode !== 0 || !containsLine(out, "toml-wins")) {
      throw new Error(`TOML should win over JSON5 and JSON, got exit ${res.exitCode}: ${out}`);
    }
  } finally {
    clean(tmp);
  }
}

// -- Discovery from entry file directory ----------------------------------------

console.log("Discovery from entry file directory...");
{
  const tmp = makeTmp();
  try {
    mkdirSync(join(tmp, "src"), { recursive: true });
    writeFileSync(join(tmp, "goccia.json"), '{"compat-asi": true}\n');
    writeFileSync(join(tmp, "src", "test.js"), "const x = 7\nx\n");

    const out = await $`${RUNNER} --print ${join(tmp, "src", "test.js")} 2>&1`.text();
    if (!containsLine(out, "7")) throw new Error(`Config in parent should be discovered (7 on its own line), got: ${out}`);
  } finally {
    clean(tmp);
  }
}

// -- Config timeout -------------------------------------------------------------

console.log("Config timeout...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), '{"timeout": "50ms"}\n');
    writeFileSync(
      join(tmp, "test.js"),
      "const iterable = { [Symbol.iterator]: () => ({ next: () => ({ done: false, value: 1 }) }) }; for (const x of iterable) { }\n",
    );

    const res = await $`${RUNNER} ${join(tmp, "test.js")} 2>&1`.nothrow();
    if (res.exitCode === 0) throw new Error("Timeout config should cause non-zero exit");
    if (!res.text().includes("timed out")) throw new Error(`Should mention "timed out", got: ${res.text()}`);
  } finally {
    clean(tmp);
  }
}

// -- Config max-stack -----------------------------------------------------------

console.log("Config max-stack...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), '{"max-stack": 50, "compat-asi": true}\n');
    writeFileSync(
      join(tmp, "test.js"),
      "let n=0; const f=()=>{n++;f()}; try{f()}catch(e){console.log(n)};\n",
    );

    const out = await $`${RUNNER} ${join(tmp, "test.js")} 2>&1`.text();
    if (!containsLine(out, "50"))
      throw new Error(`max-stack config should allow 50 nested calls, got: ${out}`);
  } finally {
    clean(tmp);
  }
}

// -- Per-file limits across runtime apps -----------------------------------------

console.log("Per-file timeout, max-instructions and max-stack across runtime apps...");
{
  // Each app runs the parent directory, which has no config, so only the
  // subdirectory's goccia.json can set the limit.
  const forever =
    "const iterable = { [Symbol.iterator]: () => ({ next: () => ({ done: false, value: 1 }) }) }; for (const x of iterable) { }";
  const deep = "const f = (n) => n === 0 ? 0 : 1 + f(n - 1); f(500);";
  const cases: { name: string; config: string; body: string; message: string }[] = [
    { name: "timeout", config: '{"timeout": "50ms"}', body: forever, message: "file timed out after 50ms" },
    {
      name: "max-instructions",
      config: '{"max-instructions": 1000}',
      body: forever,
      message: "Execution exceeded instruction limit of 1000",
    },
    { name: "max-stack", config: '{"max-stack": 50}', body: deep, message: "Maximum call stack size exceeded" },
  ];
  const apps: { name: string; bin: string; file: string; source: (body: string) => string }[] = [
    { name: "Runner", bin: RUNNER, file: "main.js", source: (body) => `${body}\nconsole.log("ran");\n` },
    {
      name: "TestRunner",
      bin: TESTRUNNER,
      file: "main.test.js",
      source: (body) => `test("t", () => { ${body} expect(1).toBe(1); });\n`,
    },
    {
      name: "BenchmarkRunner",
      bin: BENCHRUNNER,
      file: "main.js",
      source: (body) => microbenchScript(['group("g", () => {', `  bench("b", () => { ${body} })`, "})"]),
    },
  ];
  for (const limit of cases) {
    for (const app of apps) {
      const tmp = makeTmp();
      try {
        const sub = join(tmp, "sub");
        mkdirSync(sub);
        writeFileSync(join(sub, "goccia.json"), limit.config + "\n");
        writeFileSync(join(sub, app.file), app.source(limit.body));
        const args = app.bin === RUNNER ? ["."] : [".", "--no-progress"];
        const limited = runCwd(app.bin, args, tmp, { expectFail: true });
        if (!limited.combined.includes(limit.message))
          throw new Error(`${app.name} should apply sub/goccia.json's ${limit.name} (${limit.message}), got: ${limited.combined}`);
      } finally {
        clean(tmp);
      }
    }
  }

  // the per-file config wins over the root config, and the command line over both
  const tmp = makeTmp();
  try {
    const sub = join(tmp, "sub");
    mkdirSync(sub);
    writeFileSync(join(tmp, "goccia.json"), '{"max-instructions": 1000}\n');
    writeFileSync(join(sub, "goccia.json"), '{"max-instructions": 0}\n');
    writeFileSync(
      join(sub, "main.test.js"),
      'test("t", () => { let x = 0; Array.from({ length: 2000 }).forEach((_, i) => { x += i; }); expect(x).toBe(1999000); });\n',
    );
    const fileWins = runCwd(TESTRUNNER, [".", "--no-progress"], tmp);
    if (!fileWins.stdout.includes("Passed: 1"))
      throw new Error(`sub/goccia.json's max-instructions should win over the root config's, got: ${fileWins.combined}`);
    writeFileSync(join(sub, "goccia.json"), '{"max-instructions": 1000}\n');
    writeFileSync(join(tmp, "goccia.json"), "{}\n");
    const cliWins = runCwd(TESTRUNNER, [".", "--no-progress", "--max-instructions=0"], tmp);
    if (!cliWins.stdout.includes("Passed: 1"))
      throw new Error(`--max-instructions=0 should win over sub/goccia.json, got: ${cliWins.combined}`);
  } finally {
    clean(tmp);
  }
}

// -- Config without imports field -----------------------------------------------

console.log("Config without imports field...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), '{"compat-asi": true}\n');
    writeFileSync(join(tmp, "test.js"), "const x = 42\nx\n");

    const out = await $`${RUNNER} --print ${join(tmp, "test.js")} 2>&1`.text();
    if (!containsLine(out, "42")) throw new Error(`Config without imports should work, got: ${out}`);
  } finally {
    clean(tmp);
  }
}

// -- Config with imports (module resolution) ------------------------------------

console.log("Config with imports...");
{
  const tmp = makeTmp();
  try {
    mkdirSync(join(tmp, "lib"), { recursive: true });
    writeFileSync(join(tmp, "lib", "utils.js"), "export const value = 99;\n");
    writeFileSync(
      join(tmp, "goccia.json"),
      '{"compat-asi": true, "imports": {"utils": "./lib/utils.js"}}\n',
    );
    writeFileSync(join(tmp, "test.js"), 'import { value } from "utils"\nvalue\n');

    const out = runCwd(RUNNER, ["--print", "test.js"], tmp);
    if (!containsLine(out.combined, "99")) throw new Error(`Imports should resolve, got: ${out.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Config import-map: a relative path resolves from the directory of the config that declares it...");
{
  const tmp = makeTmp();
  try {
    // In a sandbox a map's address is a sandbox path, whichever directory holds the map: each map names another file.
    const project = join(tmp, "project");
    mkdirSync(join(project, "shared"), { recursive: true });
    const sandboxCopies: string[] = [];
    for (const [i, dir] of [".", "project", "project/shared"].entries()) {
      const source = `export const from = ${JSON.stringify(dir)};\n`;
      writeFileSync(join(tmp, dir, "x.js"), source);
      writeFileSync(join(project, `s${i}.js`), source);
      sandboxCopies.push(`--copy=project/s${i}.js=/s${i}.js`);
      writeFileSync(join(tmp, dir, "map.json"), JSON.stringify({ imports: { x: "./x.js", s: `./s${i}.js` } }));
    }
    const importLine = 'import { from } from "x";\n';
    writeFileSync(join(project, "a.mjs"), `${importLine}console.log("from:", from);\n`);
    writeFileSync(
      join(project, "a.test.js"),
      `${importLine}test("t", () => { console.log("from:", from); expect(1).toBe(1); });\n`,
    );
    writeFileSync(
      join(project, "a.bench.js"),
      `import { bench } from "goccia:microbench";\n${importLine}console.log("from:", from);\nbench("b", () => 1);\n`,
    );
    writeFileSync(join(project, "s.mjs"), 'import { from } from "s";\nconsole.log("from:", from);\n');
    const replLine = 'import("x").then((m) => console.log("from:", m.from));\n';
    const config = join("project", "goccia.json");
    const programs: [bin: string, args: string[], stdin?: string][] = [
      [RUNNER, [join("project", "a.mjs")]],
      [TESTRUNNER, ["--no-progress", join("project", "a.test.js")]],
      [BENCHRUNNER, ["--no-progress", join("project", "a.bench.js")]],
      [REPL, [`--config=${config}`, "--allow-read=."], replLine],
      [RUNNER, [`--config=${config}`, ...sandboxCopies, join("project", "s.mjs")]],
    ];
    const expectFrom = (label: string, expected: string) => {
      for (const [bin, args, stdin] of programs) {
        const { stdout, combined } = runCwd(bin, args, tmp, { stdin });
        // The REPL prints its prompt before the line on Windows.
        if (!stdout.split(/\r?\n/).some((line) => line.endsWith(`from: ${expected}`)))
          throw new Error(`${label}, ${bin} ${args.join(" ")}: expected "${expected}", got: ${combined}`);
      }
    };
    writeFileSync(join(tmp, config), '{"import-map": "./map.json"}\n');
    expectFrom("A root config's import-map", "project");
    writeFileSync(join(tmp, config), '{"extends": "./shared/base.json"}\n');
    writeFileSync(join(project, "shared", "base.json"), '{"import-map": "map.json"}\n');
    expectFrom("A base config's import-map", "project/shared");

    // An absolute path stays as it is: on Windows also one with a leading separator and no drive. A name with a colon
    // is a relative path elsewhere.
    const map = join(project, "map.json");
    const spellings = [map];
    if (process.platform === "win32") {
      spellings.push(map.slice(2), map.slice(2).replaceAll("\\", "/"));
    } else {
      writeFileSync(join(project, "m:map.json"), readFileSync(map));
      spellings.push("m:map.json");
    }
    for (const spelling of spellings) {
      writeFileSync(join(tmp, config), JSON.stringify({ "import-map": spelling }));
      const spelled = runCwd(RUNNER, [join("project", "a.mjs")], tmp);
      if (!containsLine(spelled.stdout, "from: project"))
        throw new Error(`"import-map": ${JSON.stringify(spelling)} should name project/map.json, got: ${spelled.combined}`);
    }
    writeFileSync(join(tmp, config), '{"extends": "./shared/base.json"}\n');
    const commandLine = runCwd(RUNNER, ["--import-map=map.json", "--allow-read=.", join("project", "a.mjs")], tmp);
    if (!containsLine(commandLine.stdout, "from: ."))
      throw new Error(`--import-map should resolve from the working directory, got: ${commandLine.combined}`);

    // Install mode reads the same option: it names the map it looks for.
    rmSync(join(project, "shared", "map.json"));
    const install = runCwd(RUNNER, [`--config=${config}`, "--install"], tmp, { expectFail: true });
    if (!install.combined.includes(join("shared", "map.json")))
      throw new Error(`--install should look for the base config's import-map beside it, got: ${install.combined}`);

    // The project's permissions govern --install also when the map lies outside the project, beside the base config.
    mkdirSync(join(tmp, "outside"));
    writeFileSync(join(tmp, "outside", "base.json"), '{"import-map": "map.json"}\n');
    writeFileSync(join(tmp, "outside", "map.json"), '{"imports": {"lib": "github:frostney/other@v2/index.js"}}\n');
    writeFileSync(
      join(tmp, config),
      '{"extends": "../outside/base.json", "permissions": {"deny-import": ["github:frostney"]}}\n',
    );
    const denied = runCwd(RUNNER, ["--install", "--allow-import=github"], project, { expectFail: true });
    if (!denied.combined.includes("refused by the import deny github:frostney"))
      throw new Error(`--install should keep the project's deny-import, got: ${denied.combined}`);

    // The config that --config names decides, not a goccia.json beside it.
    writeFileSync(join(project, "ci.json"), readFileSync(join(tmp, config)));
    writeFileSync(join(tmp, config), "{}\n");
    const named = runCwd(
      RUNNER,
      ["--config=project/ci.json", "--install", "--allow-import=github"],
      tmp,
      { expectFail: true },
    );
    if (!named.combined.includes("refused by the import deny github:frostney"))
      throw new Error(`--install should keep the deny-import of --config's file, got: ${named.combined}`);
  } finally {
    clean(tmp);
  }
}

// -- Config extends (base + child) ----------------------------------------------

console.log("Config extends...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "base.json"), '{"compat-asi": true}\n');
    writeFileSync(join(tmp, "goccia.json"), '{"extends": "base.json"}\n');
    writeFileSync(join(tmp, "test.js"), "const x = 5\nx\n");

    const out = await $`${RUNNER} --print ${join(tmp, "test.js")} 2>&1`.text();
    if (!containsLine(out, "5")) throw new Error(`Extends should inherit ASI, got: ${out}`);
  } finally {
    clean(tmp);
  }
}

// -- Config extends from subdirectory -------------------------------------------

console.log("Config extends from subdirectory...");
{
  const tmp = makeTmp();
  try {
    mkdirSync(join(tmp, "tests", "asi"), { recursive: true });
    writeFileSync(join(tmp, "goccia.json"), '{"compat-asi": true}\n');
    writeFileSync(
      join(tmp, "tests", "asi", "goccia.json"),
      '{"extends": "../../goccia.json"}\n',
    );
    writeFileSync(join(tmp, "tests", "asi", "test.js"), "const x = 99\nx\n");

    const out = await $`${RUNNER} --print ${join(tmp, "tests", "asi", "test.js")} 2>&1`.text();
    if (!containsLine(out, "99")) throw new Error(`Subdirectory extends should inherit ASI, got: ${out}`);
  } finally {
    clean(tmp);
  }
}

// -- Config extends: a child's value holds against its base's --------------------

console.log("Config extends: a child's false holds against its base's true...");
{
  // Each option is one that only the root config decides, so nothing looks the child's entry up again later.
  const cases: {
    label: string;
    bin: string;
    args: string[];
    options: string[];
    source: string;
    stdin?: string;
    /** Whether the output is that of a run with the options off. */
    isOff: (combined: string) => boolean;
    /** Whether the run with the options on ends in an error. */
    failsWhenOn?: boolean;
  }[] = [
    {
      label: "GocciaRunner --sandbox",
      bin: RUNNER,
      args: ["--sandbox", "a.js"],
      options: ["deterministic", "silent", "print", "strict-types"],
      source:
        'let count = 1; try { count = "one"; } catch { console.log("strict"); }\n' +
        'console.log("deterministic:", Date.now() === 0); "result";\n',
      isOff: (out) =>
        containsLine(out, "deterministic: false") && !out.includes("strict") && !out.includes("result"),
    },
    {
      label: "GocciaRunner",
      bin: RUNNER,
      args: ["a.js"],
      options: ["silent", "print", "coverage"],
      source: 'console.log("shown"); "result";\n',
      isOff: (out) => containsLine(out, "shown") && !out.includes("result") && !out.includes("Coverage Summary"),
    },
    {
      label: "GocciaRunner --multifile",
      bin: RUNNER,
      args: ["a.js"],
      options: ["multifile"],
      // The "---" line is text, unless --multifile splits the file there, which leaves the literal unclosed.
      source: "const text = `\n---\n`; console.log(text.trim());\n",
      isOff: (out) => containsLine(out, "---"),
      failsWhenOn: true,
    },
    {
      label: "GocciaTestRunner",
      bin: TESTRUNNER,
      args: ["a.js"],
      options: ["silent", "no-results", "no-progress"],
      source: 'test("t", () => { console.log("shown"); expect(1).toBe(1); });\n',
      isOff: (out) => containsLine(out, "shown") && out.includes("Passed") && out.includes("[1/1]"),
    },
    {
      label: "GocciaREPL",
      bin: REPL,
      args: [],
      options: ["timing"],
      source: "",
      stdin: "1000 + 1\n",
      isOff: (out) => out.includes("1001") && !out.includes("Execute:"),
    },
  ];
  for (const { label, bin, args, options, source, stdin, isOff, failsWhenOn } of cases) {
    const tmp = makeTmp();
    try {
      const all = (value: boolean) => Object.fromEntries(options.map((option) => [option, value]));
      const run = (expectFail = false) => runCwd(bin, args, tmp, { stdin, expectFail }).combined;
      writeFileSync(join(tmp, "a.js"), source);

      writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ extends: "./base.json", ...all(false) }));
      writeFileSync(join(tmp, "base.json"), JSON.stringify(all(true)));
      const off = run();
      if (!isOff(off)) throw new Error(`${label}: the child's false should hold for ${options}, got: ${off}`);

      // The middle config's false holds as well, below a config that says nothing.
      writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ extends: "./middle.json" }));
      writeFileSync(join(tmp, "middle.json"), JSON.stringify({ extends: "./base.json", ...all(false) }));
      const middle = run();
      if (!isOff(middle)) throw new Error(`${label}: a middle false should hold for ${options}, got: ${middle}`);

      // Guard: the base's true is inherited where no nearer config names the option.
      writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ extends: "./base.json" }));
      const on = run(failsWhenOn);
      if (isOff(on)) throw new Error(`${label}: the base's true should be inherited for ${options}, got: ${on}`);
    } finally {
      clean(tmp);
    }
  }
}

console.log("Config extends: a flag on the command line wins over a config's false in sandbox mode...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "base.json"), '{"deterministic": true}\n');
    writeFileSync(join(tmp, "goccia.json"), '{"extends": "./base.json", "deterministic": false}\n');
    writeFileSync(join(tmp, "a.js"), 'console.log("deterministic:", Date.now() === 0);\n');
    const out = runCwd(RUNNER, ["--sandbox", "--deterministic", "a.js"], tmp);
    if (!containsLine(out.stdout, "deterministic: true"))
      throw new Error(`--deterministic should win over the config's false, got: ${out.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Config extends: a child's list entries win over its base's, and an empty list clears them...");
{
  const tmp = makeTmp();
  try {
    for (const dir of ["shared/lib", "lib"]) mkdirSync(join(tmp, dir), { recursive: true });
    writeFileSync(join(tmp, "shared", "lib", "m.js"), 'export const from = "base";\n');
    writeFileSync(join(tmp, "lib", "m.js"), 'export const from = "child";\n');
    // Both configs name ./g.json, each its own.
    writeFileSync(join(tmp, "shared", "g.json"), '{"fileValue": "base", "onlyBase": true}\n');
    writeFileSync(join(tmp, "g.json"), '{"fileValue": "child"}\n');
    writeFileSync(
      join(tmp, "shared", "base.json"),
      '{"global": ["value=base", "kept=base"], "globals": ["./g.json"]}\n',
    );
    writeFileSync(join(tmp, "near.json"), '{"extends": "./shared/base.json", "alias": ["@/=./shared/lib/"]}\n');
    writeFileSync(
      join(tmp, "goccia.json"),
      '{"extends": "./near.json", "global": ["value=child"], "globals": ["./g.json"], "alias": ["@/=./lib/"]}\n',
    );
    writeFileSync(
      join(tmp, "a.mjs"),
      'import { from } from "@/m.js";\nconsole.log([value, kept, fileValue, onlyBase, from].join());\n',
    );
    const merged = runCwd(RUNNER, ["a.mjs"], tmp);
    if (!containsLine(merged.stdout, "child,base,child,true,child"))
      throw new Error(`The child's list entries should win over its base's, got: ${merged.combined}`);
    writeFileSync(join(tmp, "s.mjs"), 'import { from } from "@/m.js";\nconsole.log("from", from);\n');
    const sandboxed = runCwd(RUNNER, ["--copy=lib=/lib", "--copy=shared=/shared", "s.mjs"], tmp);
    if (!containsLine(sandboxed.stdout, "from child"))
      throw new Error(`The child's alias should win over its base's in sandbox mode, got: ${sandboxed.combined}`);

    writeFileSync(join(tmp, "middle.json"), '{"extends": "./shared/base.json", "global": [], "globals": []}\n');
    writeFileSync(join(tmp, "goccia.json"), '{"extends": "./middle.json", "global": ["value=child"]}\n');
    writeFileSync(join(tmp, "a.mjs"), "console.log([value, typeof kept, typeof fileValue].join());\n");
    const cleared = runCwd(RUNNER, ["a.mjs"], tmp);
    if (!containsLine(cleared.stdout, "child,undefined,undefined"))
      throw new Error(`An empty list should clear the lists it extends, got: ${cleared.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Config extends: a relative alias resolves from the directory of the config that declares it...");
{
  const tmp = realpathSync.native(makeTmp());
  try {
    for (const dir of [".", "shared", "conf", "work", "src"]) {
      mkdirSync(join(tmp, dir, "lib"), { recursive: true });
      writeFileSync(join(tmp, dir, "lib", "m.js"), `export const from = ${JSON.stringify(dir)};\n`);
    }
    const writeConfigs = (root: string[], middle: string[], base: string[]) => {
      writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ extends: "./conf/middle.json", alias: root }));
      writeFileSync(join(tmp, "conf", "middle.json"), JSON.stringify({ extends: "../shared/base.json", alias: middle }));
      writeFileSync(join(tmp, "shared", "base.json"), JSON.stringify({ alias: base }));
    };

    // Each key is declared by one config, or by two that write the same target in different directories.
    writeConfigs(
      ["root/=./lib/", "root-over-base/=./lib/"],
      ["middle/=./lib/", "middle-over-base/=./lib/"],
      ["base/=./lib/", "root-over-base/=./lib/", "middle-over-base/=./lib/"],
    );
    const keys = ["root", "middle", "base", "root-over-base", "middle-over-base"];
    const imports = keys.map((key, i) => `import { from as v${i} } from "${key}/m.js";\n`).join("");
    const values = `[${keys.map((_, i) => `v${i}`).join(", ")}].join(" ")`;
    const expected = "from: . conf shared . conf";
    writeFileSync(join(tmp, "a.mjs"), `${imports}console.log("from:", ${values});\n`);
    writeFileSync(
      join(tmp, "a.test.js"),
      `${imports}test("t", () => { console.log("from:", ${values}); expect(1).toBe(1); });\n`,
    );
    writeFileSync(
      join(tmp, "a.bench.js"),
      `import { bench } from "goccia:microbench";\n${imports}console.log("from:", ${values});\nbench("b", () => 1);\n`,
    );
    const replLine =
      `Promise.all([${keys.map((key) => `import("${key}/m.js")`).join(", ")}])` +
      '.then((all) => console.log("from:", all.map((m) => m.from).join(" ")));\n';
    const programs: [bin: string, args: string[], stdin?: string][] = [
      [RUNNER, ["a.mjs"]],
      [TESTRUNNER, ["--no-progress", "a.test.js"]],
      [BENCHRUNNER, ["--no-progress", "a.bench.js"]],
      [REPL, [], replLine],
    ];
    for (const [bin, args, stdin] of programs) {
      const { stdout, combined } = runCwd(bin, args, tmp, { stdin });
      // The REPL prints its prompt before the line on Windows.
      if (!stdout.split(/\r?\n/).some((line) => line.endsWith(expected)))
        throw new Error(`${bin}: expected "${expected}", got: ${combined}`);
    }

    // The command line's alias replaces the configs' and names a path in the working directory.
    writeFileSync(join(tmp, "b.mjs"), 'import { from } from "base/m.js";\nconsole.log("from:", from);\n');
    const commandLine = runCwd(
      RUNNER,
      ["--config=../goccia.json", "--alias=base/=./lib/", "../b.mjs"],
      join(tmp, "work"),
    );
    if (!containsLine(commandLine.stdout, "from: work"))
      throw new Error(`--alias should resolve from the working directory, got: ${commandLine.combined}`);

    // A sandbox's alias names a sandbox path, whichever config declares it.
    const sandboxed = runCwd(RUNNER, ["--copy=lib=/lib", "--copy=shared=/shared", "b.mjs"], tmp);
    if (!containsLine(sandboxed.stdout, "from: ."))
      throw new Error(`A sandbox's alias should name a sandbox path, got: ${sandboxed.combined}`);

    // Only a relative target gets the directory: an absolute path and a package's address stay as they are.
    const targets: [target: string, mapped: string][] = [
      ["./lib/m.js", pathToFileURL(join(tmp, "shared", "lib", "m.js")).href],
      ["../lib/m.js", pathToFileURL(join(tmp, "lib", "m.js")).href],
      ["lodash", pathToFileURL(join(tmp, "shared", "lodash")).href],
      [join(tmp, "work", "lib", "m.js"), pathToFileURL(join(tmp, "work", "lib", "m.js")).href],
      ["github:owner/repo@v1.0.0/index.js", "github:owner/repo@v1.0.0/index.js"],
    ];
    // Windows has no path of this name.
    if (process.platform !== "win32")
      targets.push(["https://example.com/m.js", pathToFileURL(join(tmp, "shared", "https:/example.com/m.js")).href]);
    writeConfigs([], [], targets.map(([target], i) => `key${i}=${target}`));
    writeFileSync(join(tmp, "goccia.json"), '{"extends": "./shared/base.json"}\n');
    writeFileSync(
      join(tmp, "c.mjs"),
      targets.map((_, i) => `console.log(import.meta.resolve("key${i}"));\n`).join(""),
    );
    const resolved = runCwd(RUNNER, ["c.mjs"], tmp);
    const lines = resolved.stdout.split(/\r?\n/);
    for (const [i, [target, mapped]] of targets.entries())
      if (lines[i] !== mapped)
        throw new Error(`A base's alias to ${target} should map to ${mapped}, got: ${resolved.combined}`);

    // An alias of another name does not move where a module without a file looks for a package.
    for (const dir of [".", "src"]) {
      const pkg = join(tmp, dir, "node_modules", "pkg");
      mkdirSync(pkg, { recursive: true });
      writeFileSync(join(pkg, "package.json"), '{"name": "pkg", "type": "module", "main": "index.js"}\n');
      writeFileSync(join(pkg, "index.js"), `export const from = ${JSON.stringify(dir)};\n`);
    }
    writeFileSync(join(tmp, "src", "d.mjs"), 'import { from } from "mem:/v.js";\nconsole.log("from:", from);\n');
    for (const alias of [[], ["other=./lib/m.js"]]) {
      writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ alias }));
      const { stdout, combined } = runCwd(
        RUNNER,
        ["--allow-import=node_modules", '--module=mem:/v.js=export { from } from "pkg";', "src/d.mjs"],
        tmp,
      );
      if (!containsLine(stdout, "from: src"))
        throw new Error(`With the aliases ${JSON.stringify(alias)}, expected the entry's package, got: ${combined}`);
    }
  } finally {
    clean(tmp);
  }
}

console.log("Config extends: BenchmarkRunner's output keeps the format of the config that names it...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "a.js"), 'import { bench } from "goccia:microbench";\nbench("b", () => 1 + 1);\n');
    const formatOfReport = (child: object): string => {
      writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ extends: "./base.json", ...child }));
      const { combined } = runCwd(BENCHRUNNER, ["--no-progress", "a.js"], tmp);
      if (!existsSync(join(tmp, "report"))) throw new Error(`No report file was written, got: ${combined}`);
      const report = readFileSync(join(tmp, "report"), "utf8");
      rmSync(join(tmp, "report"));
      if (report.startsWith("{")) return "json";
      return report.split("\n", 1)[0].includes(",") ? "csv" : "other";
    };
    const expectFormat = (label: string, child: object, expected: string) => {
      const actual = formatOfReport(child);
      if (actual !== expected) throw new Error(`${label}: the report should be ${expected}, got ${actual}`);
    };

    writeFileSync(join(tmp, "base.json"), '{"format": ["json"], "output": "report"}\n');
    expectFormat("The base names format and file, the child adds a format", { format: ["csv"] }, "json");
    writeFileSync(join(tmp, "base.json"), '{"format": ["csv", "json"], "output": "report"}\n');
    expectFormat("The base names two formats and the file, the child adds one", { format: ["csv"] }, "json");
    writeFileSync(join(tmp, "base.json"), '{"extends": "./far.json", "output": "report"}\n');
    writeFileSync(join(tmp, "far.json"), '{"format": ["json"]}\n');
    expectFormat("The base names the file for its own base's format, the child adds one", { format: ["csv"] }, "json");
    writeFileSync(join(tmp, "base.json"), '{"format": ["json"]}\n');
    expectFormat("The child names format and file", { format: ["csv"], output: "report" }, "csv");
    expectFormat("The child names the file for its base's format", { output: "report" }, "json");
  } finally {
    clean(tmp);
  }
}

console.log("Config extends: a child's coverage: false holds against its base's coverage-format and coverage-output...");
for (const [label, bin, source] of [
  ["GocciaRunner", RUNNER, "const a = 1;\n"],
  ["GocciaTestRunner", TESTRUNNER, 'test("t", () => { expect(1).toBe(1); });\n'],
] as const) {
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "a.js"), source);
    const expectCoverage = (what: string, base: object, child: object, args: string[], expected: boolean) => {
      writeFileSync(join(tmp, "base.json"), JSON.stringify(base));
      writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ extends: "./base.json", ...child }));
      const { exitCode, combined } = runCwd(bin, [...args, "a.js"], tmp);
      const written = existsSync(join(tmp, "c.info"));
      rmSync(join(tmp, "c.info"), { force: true });
      if (exitCode !== 0 || written !== expected || combined.includes("Coverage Summary") !== expected)
        throw new Error(`${label}, ${what}: coverage should be ${expected ? "on" : "off"}, got: ${combined}`);
    };
    const lcov = { "coverage-format": "lcov", "coverage-output": "c.info" };
    expectCoverage("the base asks for a file", { coverage: true, ...lcov }, { coverage: false }, [], false);
    expectCoverage("one config says both", {}, { coverage: false, ...lcov }, [], false);
    expectCoverage("the child asks for a file", { coverage: false }, lcov, [], true);
    expectCoverage("the command line asks", lcov, { coverage: false }, ["--coverage"], true);
    expectCoverage("the command line names the format", lcov, { coverage: false }, ["--coverage-format=lcov"], true);
  } finally {
    clean(tmp);
  }
}

// -- Config extends loads the file it names, whatever the locale's encoding -----

if (process.platform !== "win32") {
  console.log("Config extends never loads another file than the one it names...");
  const tmp = makeTmp();
  try {
    const proj = join(tmp, "proj");
    const outside = join(tmp, "outside");
    mkdirSync(proj, { recursive: true });
    mkdirSync(outside, { recursive: true });

    writeFileSync(join(proj, "ext-e.json"), '{"compat-asi": true}\n');
    writeFileSync(join(proj, "ext-?.json"), '{"compat-asi": true}\n');
    writeFileSync(join(outside, "ext-e.json"), '{"compat-asi": true}\n');
    writeFileSync(join(proj, "plain.json"), '{"extends": "./ext-e.json"}\n');
    writeFileSync(join(proj, "dotdot.json"), '{"extends": "./d-\\u00e9/../ext-e.json"}\n');
    writeFileSync(join(proj, "surr.json"), '{"extends": "./ext-\\uD800e.json"}\n');
    writeFileSync(join(proj, "out-surr.json"), '{"extends": "./.\\uD800./outside/ext-e.json"}\n');
    writeFileSync(join(proj, "accent.json"), '{"extends": "./ext-\\u00e9.json"}\n');
    mkdirSync(join(proj, "acc"));
    writeFileSync(join(proj, "acc", "ext-é.json"), '{"compat-asi": true}\n');
    writeFileSync(join(proj, "bytes.json"), '{"extends": "./acc/ext-\\u00c3\\u00a9.json"}\n');
    writeFileSync(join(proj, "accok.json"), '{"extends": "./acc/ext-\\u00e9.json"}\n');
    writeFileSync(join(proj, "app.js"), "const x = 7\nx\n");

    const args = (configFile: string): string[] => ["--print", `--config=${configFile}`, "app.js"];
    const NOT_FOUND = "Config extends target not found:";
    // The message names the path and then the reason, since the path it shows may be that of a file that exists.
    const expectNotFound = (configFile: string, env: Record<string, string>, label: string, reason: string): void => {
      const res = runCwd(RUNNER, args(configFile), proj, { env, expectFail: true });
      if (!res.combined.includes("Config extends target not found:") || !res.combined.includes(reason))
        throw new Error(`${label} should fail as not found ${reason}, got exit ${res.exitCode}: ${res.combined}`);
    };

    // Guard: plain extends still loads under LC_ALL=C.
    const plain = runCwd(RUNNER, args("plain.json"), proj, { env: ASCII_LOCALE });
    if (!containsLine(plain.stdout, "7"))
      throw new Error(`Plain extends should load under LC_ALL=C, got: ${plain.combined}`);

    // An accented component cancelled by '..' leaves an ASCII target path and loads under LC_ALL=C.
    const dotdot = runCwd(RUNNER, args("dotdot.json"), proj, { env: ASCII_LOCALE });
    if (!containsLine(dotdot.stdout, "7"))
      throw new Error(`Extends with accented component cancelled by '..' should load under LC_ALL=C, got: ${dotdot.combined}`);

    // A lone surrogate must never resolve to an existing file whose name lacks it.
    expectNotFound("surr.json", ASCII_LOCALE, "extends with lone surrogate in filename under LC_ALL=C", MALFORMED_PATH);
    expectNotFound(
      "out-surr.json",
      ASCII_LOCALE,
      "extends with lone surrogate in parent segment under LC_ALL=C",
      MALFORMED_PATH,
    );

    // A file name is the UTF-8 of its text in every locale (ADR 0340): an accented base config loads under C and
    // ISO-8859-1 as under UTF-8, and a name that is not there is never read as the '?'-named file beside it.
    for (const env of [ASCII_LOCALE, LATIN1_LOCALE]) {
      const accented = runCwd(RUNNER, args("accok.json"), proj, { env });
      if (!containsLine(accented.stdout, "7"))
        throw new Error(`extends naming acc/ext-é.json should load under LC_ALL=${env.LC_ALL}, got: ${accented.combined}`);
    }
    expectNotFound(
      "accent.json",
      ASCII_LOCALE,
      "extends with an accented name that is not there, beside a ?-named config, under LC_ALL=C",
      NOT_FOUND,
    );

    // The characters U+00C3 U+00A9 are the name C3 83 C2 A9, not C3 A9 (the UTF-8 of U+00E9), so a config that
    // spells acc/ext-é.json as those two characters does not load it under ISO-8859-1.
    expectNotFound(
      "bytes.json",
      LATIN1_LOCALE,
      "extends naming an accented config by its bytes in Latin-1 under ISO-8859-1",
      NOT_FOUND,
    );

    // On Linux a file name is any byte string. A base config named with the single byte E9, which is U+00E9 in
    // ISO-8859-1, has no text, so ext-é.json does not name it under ISO-8859-1 either.
    if (process.platform === "linux") {
      const made = spawnSync(
        ["sh", "-c", 'cp "$1" "$(printf \'%s/ext-\\351.json\' "$2")"', "sh", join(proj, "ext-e.json"), proj],
        { stdout: "pipe", stderr: "pipe" },
      );
      if (made.exitCode !== 0)
        throw new Error(`could not create a config named with the byte E9: ${made.stderr.toString()}`);
      expectNotFound(
        "accent.json",
        LATIN1_LOCALE,
        "extends naming a file by the byte E9 under ISO-8859-1",
        NOT_FOUND,
      );
    }
  } finally {
    clean(tmp);
  }
}

// -- Confined config outputs and sandbox paths reject lone surrogates and ? collisions --

console.log("Confined config outputs and sandbox paths reject lone surrogates and never alias '?'...");
{
  const tmp = makeTmp();
  try {
    const proj = join(tmp, "proj");
    const outside = join(tmp, "outside");
    mkdirSync(proj, { recursive: true });
    mkdirSync(outside, { recursive: true });

    const outsideSecretPath = join(outside, "s-e.txt");
    writeFileSync(outsideSecretPath, "OUTSIDE_SECRET\n");
    writeFileSync(join(proj, "app.js"), 'console.log("RAN");\n');
    writeFileSync(join(proj, "app.jsx"), "const h = () => null;\nconst v = <div />;\n");
    writeFileSync(join(proj, "a.test.js"), 'test("t", () => { expect(1).toBe(1); });\n');
    writeFileSync(
      join(proj, "b.js"),
      microbenchScript(['group("g", () => {', '  bench("b", () => 1 + 1);', "});"]),
    );
    writeFileSync(
      join(proj, "sb-read.js"),
      'import fs from "fs";\nconsole.log(fs.readFileSync("/s.txt", "utf8"));\n',
    );
    writeFileSync(
      join(proj, "sb-dir.js"),
      'import fs from "fs";\nconsole.log(fs.readFileSync("/out/s-e.txt", "utf8"));\n',
    );
    writeFileSync(
      join(proj, "sb-write.js"),
      'import fs from "fs";\nfs.writeFileSync("/a.txt", "changed");\n',
    );
    writeFileSync(
      join(proj, "sb-accent.js"),
      'import fs from "fs";\nconsole.log(fs.readFileSync("/s.txt", "utf8").trim());\nfs.writeFileSync("/s.txt", "ACCENT_UPDATED\\n");\n',
    );

    const localeEnv = process.platform === "win32" ? {} : ASCII_LOCALE;
    const utf8Env = process.platform === "win32" ? {} : UTF8_LOCALE;
    const baselineProj = new Set(readdirSync(proj));
    baselineProj.add("goccia.json");

    const assertOutsideUntouched = (label: string, combined: string): void => {
      if (combined.includes("OUTSIDE_SECRET"))
        throw new Error(`${label} leaked OUTSIDE_SECRET: ${combined}`);
      const outsideFiles = readdirSync(outside);
      if (outsideFiles.length !== 1 || outsideFiles[0] !== "s-e.txt")
        throw new Error(`${label} created files in outside/: ${JSON.stringify(outsideFiles)}`);
      if (readFileSync(outsideSecretPath, "utf8") !== "OUTSIDE_SECRET\n")
        throw new Error(`${label} modified outside/s-e.txt`);
    };

    const assertNoExtraProjEntries = (label: string): void => {
      const extras = readdirSync(proj).filter((name) => !baselineProj.has(name));
      if (extras.length > 0)
        throw new Error(`${label} created unexpected entries in proj/: ${JSON.stringify(extras)}`);
    };

    // Every key ConfineConfigOutputPaths confines and every caller of PinInsideConfigDirectory
    // must refuse a lone surrogate rather than dropping it into '..' or replacing it with U+FFFD/'?',
    // and an embedded NUL rather than writing or copying the file named before it.
    const surrogateCases: { label: string; config: string; bin: string; args: string[] }[] = [
      {
        label: "config log with lone surrogate parent escape",
        config: '{"log": "./.\\uD800./outside/pwn.log"}\n',
        bin: RUNNER,
        args: ["app.js"],
      },
      {
        label: "config log with lone surrogate in filename",
        config: '{"log": "./pwn-\\uD800.log"}\n',
        bin: RUNNER,
        args: ["app.js"],
      },
      {
        label: "config audit-log with lone surrogate parent escape",
        config: '{"audit-log": "./.\\uD800./outside/pwn.audit"}\n',
        bin: RUNNER,
        args: ["app.js"],
      },
      {
        label: "config coverage-output with lone surrogate parent escape",
        config: '{"coverage-output": "./.\\uD800./outside/pwn.lcov", "coverage-format": "lcov"}\n',
        bin: RUNNER,
        args: ["app.js"],
      },
      {
        label: "config profile-output with lone surrogate parent escape",
        config: '{"profile-output": "./.\\uD800./outside/pwn.json", "profile": "functions"}\n',
        bin: RUNNER,
        args: ["app.js"],
      },
      {
        label: "config runner source-map with lone surrogate parent escape",
        config: '{"source-map": "./.\\uD800./outside/pwn.map"}\n',
        bin: RUNNER,
        args: ["app.jsx"],
      },
      {
        label: "config bundler source-map with lone surrogate parent escape",
        config: '{"source-map": "./.\\uD800./outside/pwn.map"}\n',
        bin: BUNDLER,
        args: ["app.jsx"],
      },
      {
        label: "config testrunner output with lone surrogate parent escape",
        config: '{"output": "./.\\uD800./outside/pwn.json"}\n',
        bin: TESTRUNNER,
        args: ["a.test.js", "--no-progress"],
      },
      {
        label: "config benchmarkrunner output with lone surrogate parent escape",
        config: '{"output": "./.\\uD800./outside/pwn.json", "format": ["json"]}\n',
        bin: BENCHRUNNER,
        args: ["b.js", "--no-progress"],
      },
      {
        label: "config bundler output with lone surrogate parent escape",
        config: '{"output": "./.\\uD800./outside/pwn.gbc"}\n',
        bin: BUNDLER,
        args: ["app.js"],
      },
      {
        label: "config bundler output with lone surrogate in filename",
        config: '{"output": "./pwn-\\uD800.gbc"}\n',
        bin: BUNDLER,
        args: ["app.js"],
      },
      {
        label: "config sandbox.copy file with lone surrogate parent escape",
        config: '{"sandbox": {"copy": ["./.\\uD800./outside/s-e.txt=/s.txt"]}}\n',
        bin: RUNNER,
        args: ["-P", "sb-read.js"],
      },
      {
        label: "config sandbox.copy-rw file with lone surrogate parent escape",
        config: '{"sandbox": {"copy-rw": ["./.\\uD800./outside/s-e.txt=/s.txt"]}}\n',
        bin: RUNNER,
        args: ["-P", "sb-read.js"],
      },
      {
        label: "config sandbox.copy-rw directory with lone surrogate parent escape",
        config: '{"sandbox": {"copy-rw": ["./.\\uD800./outside=/out"]}}\n',
        bin: RUNNER,
        args: ["-P", "sb-dir.js"],
      },
      {
        label: "config sandbox.diff-file with lone surrogate parent escape",
        config: '{"sandbox": {"diff-file": "./.\\uD800./outside/pwn.json"}}\n',
        bin: RUNNER,
        args: ["-P", "sb-write.js"],
      },
      {
        label: "config sandbox.diff-file with lone surrogate in filename",
        config: '{"sandbox": {"diff-file": "./diff-\\uD800.json"}}\n',
        bin: RUNNER,
        args: ["-P", "sb-write.js"],
      },
      {
        label: "config log with an embedded NUL in its filename",
        config: '{"log": "./pwn.log\\u0000zzz"}\n',
        bin: RUNNER,
        args: ["app.js"],
      },
      {
        label: "config sandbox.copy file with an embedded NUL",
        config: '{"sandbox": {"copy": ["./app.js\\u0000zzz=/s.txt"]}}\n',
        bin: RUNNER,
        args: ["-P", "sb-read.js"],
      },
      {
        label: "config sandbox.copy-rw file with an embedded NUL",
        config: '{"sandbox": {"copy-rw": ["./app.js\\u0000zzz=/s.txt"]}}\n',
        bin: RUNNER,
        args: ["-P", "sb-read.js"],
      },
    ];

    for (const c of surrogateCases) {
      writeFileSync(join(proj, "goccia.json"), c.config);
      const res = runCwd(c.bin, c.args, proj, { env: localeEnv, expectFail: true });
      if (res.exitCode !== 1)
        throw new Error(`${c.label} should exit 1, got ${res.exitCode}: ${res.combined}`);
      if (!res.combined.includes(MALFORMED_PATH))
        throw new Error(`${c.label} should fail with ${MALFORMED_PATH}, got exit ${res.exitCode}: ${res.combined}`);
      if (res.combined.includes("RAN"))
        throw new Error(`${c.label} should refuse before running the script: ${res.combined}`);
      assertOutsideUntouched(c.label, res.combined);
      assertNoExtraProjEntries(c.label);
    }

    // Under LC_ALL=C, a path with an accented character must never be converted to '?' and hit
    // an existing file or directory named '?'.
    if (process.platform !== "win32") {
      // Guard: GocciaBundler opens confined config outputs through CreateHostOutputStream, so a
      // hard-linked leaf pointing outside the config directory is refused instead of overwritten.
      const hardlinkGbc = join(proj, "hardlink.gbc");
      linkSync(outsideSecretPath, hardlinkGbc);
      try {
        writeFileSync(join(proj, "goccia.json"), '{"output": "./hardlink.gbc"}\n');
        const hardlinkRes = runCwd(BUNDLER, ["app.js"], proj, { env: ASCII_LOCALE, expectFail: true });
        if (!hardlinkRes.combined.includes("not a plain file with a single link"))
          throw new Error(
            `config bundler output to hard-linked file should be refused by CreateHostOutputStream, got exit ${hardlinkRes.exitCode}: ${hardlinkRes.combined}`,
          );
        assertOutsideUntouched("config bundler output to hard-linked file", hardlinkRes.combined);
      } finally {
        rmSync(hardlinkGbc, { force: true });
      }

      // Guard: when a config sets output and source-map derives its default path beside it, the
      // derived .map goes through the same pinned, no-follow route as the .gbc beside it.
      const derivedGbc = join(proj, "derived.gbc");
      const derivedMap = join(proj, "derived.map");
      linkSync(outsideSecretPath, derivedMap);
      try {
        writeFileSync(join(proj, "goccia.json"), '{"output": "./derived.gbc", "source-map": ""}\n');
        const derivedHardlinkRes = runCwd(BUNDLER, ["app.jsx"], proj, { env: ASCII_LOCALE, expectFail: true });
        if (derivedHardlinkRes.exitCode !== 1 || !derivedHardlinkRes.combined.includes("not a plain file with a single link"))
          throw new Error(
            `config bundler derived source map to hard-linked file should exit 1 and be refused by CreateHostOutputStream, got exit ${derivedHardlinkRes.exitCode}: ${derivedHardlinkRes.combined}`,
          );
        assertOutsideUntouched("config bundler derived source map to hard-linked file", derivedHardlinkRes.combined);

        // Bare CLI --source-map deriving beside a config-set output stays confined too.
        writeFileSync(join(proj, "goccia.json"), '{"output": "./derived.gbc"}\n');
        const bareCliMapRes = runCwd(BUNDLER, ["--source-map", "app.jsx"], proj, {
          env: ASCII_LOCALE,
          expectFail: true,
        });
        if (bareCliMapRes.exitCode !== 1 || !bareCliMapRes.combined.includes("not a plain file with a single link"))
          throw new Error(
            `config bundler output with bare --source-map to hard-linked map should exit 1 and be refused by CreateHostOutputStream, got exit ${bareCliMapRes.exitCode}: ${bareCliMapRes.combined}`,
          );
        assertOutsideUntouched(
          "config bundler output with bare --source-map to hard-linked map",
          bareCliMapRes.combined,
        );
      } finally {
        rmSync(derivedGbc, { force: true });
        rmSync(derivedMap, { force: true });
      }

      // Guard: a symlink at the derived .map path is refused at config confinement time before compiling,
      // both with config "source-map": "" (naming "source-map") and bare CLI --source-map (naming "output").
      symlinkSync(outsideSecretPath, derivedMap);
      try {
        for (const row of [
          {
            label: "config bundler derived source map to symlink",
            config: '{"output": "./derived.gbc", "source-map": ""}\n',
            args: ["app.jsx"],
            expectedKey: '"source-map"',
          },
          {
            label: "config bundler output with bare --source-map to symlink",
            config: '{"output": "./derived.gbc"}\n',
            args: ["--source-map", "app.jsx"],
            expectedKey: '"output"',
          },
        ]) {
          writeFileSync(join(proj, "goccia.json"), row.config);
          const derivedSymlinkRes = runCwd(BUNDLER, row.args, proj, { env: ASCII_LOCALE, expectFail: true });
          if (
            derivedSymlinkRes.exitCode !== 1 ||
            !derivedSymlinkRes.combined.includes(row.expectedKey) ||
            !derivedSymlinkRes.combined.includes("is a symbolic link") ||
            !derivedSymlinkRes.combined.includes("--source-map=<path>")
          )
            throw new Error(
              `${row.label} should exit 1 naming ${row.expectedKey} with 'is a symbolic link' and '--source-map=<path>', got exit ${derivedSymlinkRes.exitCode}: ${derivedSymlinkRes.combined}`,
            );
          if (existsSync(derivedGbc))
            throw new Error(`${row.label} should refuse before writing derived.gbc`);
          assertOutsideUntouched(row.label, derivedSymlinkRes.combined);
        }
      } finally {
        rmSync(derivedGbc, { force: true });
        rmSync(derivedMap, { force: true });
      }

      // Guard: directory output in config already confines derived .map descendants.
      const dirOut = join(proj, "dir-out");
      mkdirSync(dirOut);
      const dirOutMap = join(dirOut, "app.map");
      linkSync(outsideSecretPath, dirOutMap);
      try {
        writeFileSync(join(proj, "goccia.json"), '{"output": "./dir-out", "source-map": ""}\n');
        const dirDerivedRes = runCwd(BUNDLER, ["app.jsx"], proj, { env: ASCII_LOCALE, expectFail: true });
        if (dirDerivedRes.exitCode !== 1 || !dirDerivedRes.combined.includes("not a plain file with a single link"))
          throw new Error(
            `config bundler directory output derived source map to hard-linked file should exit 1 and be refused, got exit ${dirDerivedRes.exitCode}: ${dirDerivedRes.combined}`,
          );
        assertOutsideUntouched(
          "config bundler directory output derived source map to hard-linked file",
          dirDerivedRes.combined,
        );
      } finally {
        rmSync(dirOut, { recursive: true, force: true });
      }

      // Guard: under extends, a derived map is confined to the config directory that declared output.
      const extChild = join(proj, "ext-child");
      mkdirSync(extChild);
      const extGbc = join(proj, "ext-out.gbc");
      const extMap = join(proj, "ext-out.map");
      try {
        writeFileSync(join(proj, "ext-base.json"), '{"output": "./ext-out.gbc"}\n');
        writeFileSync(join(extChild, "goccia.json"), '{"extends": "../ext-base.json", "source-map": ""}\n');
        writeFileSync(join(extChild, "sub.jsx"), "const h = () => null;\nconst v = <div />;\n");
        runCwd(BUNDLER, ["sub.jsx"], extChild, { env: ASCII_LOCALE });
        if (!existsSync(extGbc) || !existsSync(extMap))
          throw new Error("config extends derived source map should write ext-out.gbc and ext-out.map in base dir");
        rmSync(extGbc, { force: true });
        rmSync(extMap, { force: true });

        linkSync(outsideSecretPath, extMap);
        const extHardlinkRes = runCwd(BUNDLER, ["sub.jsx"], extChild, { env: ASCII_LOCALE, expectFail: true });
        if (extHardlinkRes.exitCode !== 1 || !extHardlinkRes.combined.includes("not a plain file with a single link"))
          throw new Error(
            `config extends derived source map to hard-linked file should exit 1 and be refused, got exit ${extHardlinkRes.exitCode}: ${extHardlinkRes.combined}`,
          );
        assertOutsideUntouched("config extends derived source map to hard-linked file", extHardlinkRes.combined);
        rmSync(extGbc, { force: true });
        rmSync(extMap, { force: true });

        symlinkSync(outsideSecretPath, extMap);
        for (const row of [
          {
            label: "config extends derived source map to symlink",
            childConfig: '{"extends": "../ext-base.json", "source-map": ""}\n',
            args: ["sub.jsx"],
          },
          {
            label: "config extends bare --source-map to symlink",
            childConfig: '{"extends": "../ext-base.json"}\n',
            args: ["--source-map", "sub.jsx"],
          },
        ]) {
          writeFileSync(join(extChild, "goccia.json"), row.childConfig);
          const extSymlinkRes = runCwd(BUNDLER, row.args, extChild, { env: ASCII_LOCALE, expectFail: true });
          if (
            extSymlinkRes.exitCode !== 1 ||
            !extSymlinkRes.combined.includes('"output"') ||
            !extSymlinkRes.combined.includes("is a symbolic link") ||
            !extSymlinkRes.combined.includes("--source-map=<path>")
          )
            throw new Error(
              `${row.label} should exit 1 naming "output" with 'is a symbolic link' and '--source-map=<path>', got exit ${extSymlinkRes.exitCode}: ${extSymlinkRes.combined}`,
            );
          if (existsSync(extGbc))
            throw new Error(`${row.label} should refuse before writing ext-out.gbc`);
          assertOutsideUntouched(row.label, extSymlinkRes.combined);
        }
      } finally {
        rmSync(extGbc, { force: true });
        rmSync(extMap, { force: true });
        rmSync(join(proj, "ext-base.json"), { force: true });
        rmSync(extChild, { recursive: true, force: true });
      }

      const qDir = join(proj, "?");
      const qLog = join(proj, "log-?.log");
      const qGbc = join(proj, "out-?.gbc");
      const qDiff = join(proj, "diff-?.json");
      const qCopy = join(proj, "f-?.txt");
      mkdirSync(qDir);
      writeFileSync(qLog, "EXISTING_LOG\n");
      writeFileSync(qGbc, "EXISTING_GBC\n");
      writeFileSync(qDiff, "EXISTING_DIFF\n");
      writeFileSync(qCopy, "Q_SECRET\n");
      for (const name of ["?", "log-?.log", "out-?.gbc", "diff-?.json", "f-?.txt"])
        baselineProj.add(name);

      const encodingCases: {
        label: string; config: string; bin: string; args: string[]; env: Record<string, string>; expect: string;
        // for a path in the directory é, the one file written there
        inside?: string;
      }[] = [
        {
          label: "config log with accented directory beside '?' under LC_ALL=C",
          config: '{"log": "./\\u00e9/out.log"}\n',
          bin: RUNNER,
          args: ["app.js"],
          env: ASCII_LOCALE,
          expect: "é",
          inside: "out.log",
        },
        {
          label: "config log with accented filename beside 'log-?.log' under LC_ALL=C",
          config: '{"log": "./log-\\u00e9.log"}\n',
          bin: RUNNER,
          args: ["app.js"],
          env: ASCII_LOCALE,
          expect: "log-é.log",
        },
        {
          label: "config bundler output with accented directory beside '?' under LC_ALL=C",
          config: '{"output": "./\\u00e9/out.gbc"}\n',
          bin: BUNDLER,
          args: ["app.js"],
          env: ASCII_LOCALE,
          expect: "é",
          inside: "out.gbc",
        },
        {
          label: "config bundler output targeting accented directory beside '?' under LC_ALL=C",
          config: '{"output": "./\\u00e9"}\n',
          bin: BUNDLER,
          args: ["app.js"],
          env: ASCII_LOCALE,
          expect: "é",
          inside: "app.gbc",
        },
        {
          label: "config bundler output with accented filename beside 'out-?.gbc' under LC_ALL=C",
          config: '{"output": "./out-\\u00e9.gbc"}\n',
          bin: BUNDLER,
          args: ["app.js"],
          env: ASCII_LOCALE,
          expect: "out-é.gbc",
        },
        {
          label: "config sandbox.diff-file with accented directory beside '?' under LC_ALL=C",
          config: '{"sandbox": {"diff-file": "./\\u00e9/diff.json"}}\n',
          bin: RUNNER,
          args: ["-P", "sb-write.js"],
          env: ASCII_LOCALE,
          expect: "é",
          inside: "diff.json",
        },
        {
          label: "config sandbox.diff-file with accented filename beside 'diff-?.json' under LC_ALL=C",
          config: '{"sandbox": {"diff-file": "./diff-\\u00e9.json"}}\n',
          bin: RUNNER,
          args: ["-P", "sb-write.js"],
          env: ASCII_LOCALE,
          expect: "diff-é.json",
        },
        {
          label: "config log with euro sign under ISO-8859-1",
          config: '{"log": "./\\u20ac.log"}\n',
          bin: RUNNER,
          args: ["app.js"],
          env: LATIN1_LOCALE,
          expect: "€.log",
        },
        {
          label: "config sandbox.diff-file with euro sign under ISO-8859-1",
          config: '{"sandbox": {"diff-file": "./\\u20ac.json"}}\n',
          bin: RUNNER,
          args: ["-P", "sb-write.js"],
          env: LATIN1_LOCALE,
          expect: "€.json",
        },
      ];

      // A file name is the UTF-8 of its text in every locale (ADR 0340): each path is written under its own name,
      // é and € alike, and never as the '?'-named file beside it.
      const accentedDir = join(proj, "é");
      mkdirSync(accentedDir);
      baselineProj.add("é");
      for (const c of encodingCases) {
        writeFileSync(join(proj, "goccia.json"), c.config);
        const res = runCwd(c.bin, c.args, proj, { env: c.env });
        if (res.exitCode !== 0)
          throw new Error(`${c.label} should exit 0, got ${res.exitCode}: ${res.combined}`);
        assertOutsideUntouched(c.label, res.combined);
        const extras = readdirSync(proj).filter((name) => !baselineProj.has(name));
        const wrote = c.expect === "é"
          ? JSON.stringify(readdirSync(accentedDir)) === JSON.stringify([c.inside])
          : extras.includes(c.expect);
        if (!wrote)
          throw new Error(`${c.label} should write ${c.expect}, got proj/ ${JSON.stringify(extras)} and é/ ` +
            `${JSON.stringify(readdirSync(accentedDir))}: ${res.combined}`);
        if (extras.some((name) => name !== c.expect))
          throw new Error(`${c.label} created unexpected entries in proj/: ${JSON.stringify(extras)}`);
        for (const name of extras) rmSync(join(proj, name), { recursive: true, force: true });
        for (const name of readdirSync(accentedDir)) rmSync(join(accentedDir, name), { recursive: true, force: true });
      }

      // sandbox.copy-rw looks up host names by UTF-8 bytes even under LC_ALL=C, so f-é.txt
      // must fail as missing and never read f-?.txt.
      writeFileSync(join(proj, "goccia.json"), '{"sandbox": {"copy-rw": ["./f-\\u00e9.txt=/s.txt"]}}\n');
      const qCopyRes = runCwd(RUNNER, ["-P", "sb-read.js"], proj, { env: ASCII_LOCALE, expectFail: true });
      if (!qCopyRes.combined.includes("copy path does not exist"))
        throw new Error(`config sandbox.copy-rw with accented name should fail as missing, got exit ${qCopyRes.exitCode}: ${qCopyRes.combined}`);
      if (qCopyRes.combined.includes("Q_SECRET"))
        throw new Error(`config sandbox.copy-rw with accented name read f-?.txt: ${qCopyRes.combined}`);

      if (readdirSync(qDir).length !== 0)
        throw new Error(`Accented config path wrote inside proj/?: ${JSON.stringify(readdirSync(qDir))}`);
      if (readFileSync(qLog, "utf8") !== "EXISTING_LOG\n")
        throw new Error("Accented config log overwrote proj/log-?.log");
      if (readFileSync(qGbc, "utf8") !== "EXISTING_GBC\n")
        throw new Error("Accented config bundler output overwrote proj/out-?.gbc");
      if (readFileSync(qDiff, "utf8") !== "EXISTING_DIFF\n")
        throw new Error("Accented config sandbox.diff-file overwrote proj/diff-?.json");
      if (readFileSync(qCopy, "utf8") !== "Q_SECRET\n")
        throw new Error("Accented config sandbox.copy-rw modified proj/f-?.txt");

      // Guard: an accented component cancelled by '..' leaves an ASCII target inside proj/ and still works under LC_ALL=C.
      writeFileSync(join(proj, "goccia.json"), '{"log": "./d-\\u00e9/../dotdot.log"}\n');
      runCwd(RUNNER, ["app.js"], proj, { env: ASCII_LOCALE });
      if (!existsSync(join(proj, "dotdot.log")))
        throw new Error("Config log with accented component cancelled by '..' should work under LC_ALL=C");

      // Guard: accented output paths whose characters ISO-8859-1 spells keep working under ISO-8859-1.
      writeFileSync(join(proj, "goccia.json"), '{"log": "./latin1-\\u00e9.log"}\n');
      runCwd(RUNNER, ["app.js"], proj, { env: LATIN1_LOCALE });
      if (!existsSync(join(proj, "latin1-é.log")))
        throw new Error("Config log with Latin-1 accented path should work under ISO-8859-1");

      writeFileSync(join(proj, "goccia.json"), '{"output": "./latin1-\\u00e9.gbc"}\n');
      runCwd(BUNDLER, ["app.js"], proj, { env: LATIN1_LOCALE });
      if (!existsSync(join(proj, "latin1-é.gbc")))
        throw new Error("Config bundler output with Latin-1 accented path should work under ISO-8859-1");

      writeFileSync(join(proj, "goccia.json"), '{"sandbox": {"diff-file": "./latin1-\\u00e9.json"}}\n');
      runCwd(RUNNER, ["-P", "sb-write.js"], proj, { env: LATIN1_LOCALE });
      if (!existsSync(join(proj, "latin1-é.json")))
        throw new Error("Config sandbox.diff-file with Latin-1 accented path should work under ISO-8859-1");
    }

    // Guard: accented config paths still work under a UTF-8 locale.
    writeFileSync(join(proj, "goccia.json"), '{"log": "./caf\\u00e9.log"}\n');
    runCwd(RUNNER, ["app.js"], proj, { env: utf8Env });
    if (!existsSync(join(proj, "café.log")) || !readFileSync(join(proj, "café.log"), "utf8").includes("RAN"))
      throw new Error("Config log with accented path should write café.log under UTF-8");

    writeFileSync(join(proj, "goccia.json"), '{"output": "./caf\\u00e9.gbc"}\n');
    runCwd(BUNDLER, ["app.js"], proj, { env: utf8Env });
    if (!existsSync(join(proj, "café.gbc")))
      throw new Error("Config bundler output with accented path should write café.gbc under UTF-8");

    // Guard: config-set bundler output with derived and explicit source-map writes cleanly,
    // including "." as a directory output, while a command-line --output stays unconfined.
    writeFileSync(join(proj, "goccia.json"), '{"output": "./ok-derived.gbc", "source-map": ""}\n');
    runCwd(BUNDLER, ["app.jsx"], proj, { env: utf8Env });
    if (!existsSync(join(proj, "ok-derived.gbc")) || !existsSync(join(proj, "ok-derived.map")))
      throw new Error("Config bundler output with derived source-map should write ok-derived.gbc and ok-derived.map");
    const derivedMapJson = JSON.parse(readFileSync(join(proj, "ok-derived.map"), "utf8"));
    if (derivedMapJson.version !== 3)
      throw new Error(`Derived source map should be valid v3 JSON, got: ${JSON.stringify(derivedMapJson)}`);

    writeFileSync(join(proj, "goccia.json"), '{"output": "./ok-explicit.gbc", "source-map": "./custom.map"}\n');
    runCwd(BUNDLER, ["app.jsx"], proj, { env: utf8Env });
    if (!existsSync(join(proj, "ok-explicit.gbc")) || !existsSync(join(proj, "custom.map")))
      throw new Error("Config bundler explicit source-map should write ok-explicit.gbc and custom.map");

    writeFileSync(join(proj, "goccia.json"), '{"output": ".", "source-map": ""}\n');
    runCwd(BUNDLER, ["app.jsx"], proj, { env: utf8Env });
    if (!existsSync(join(proj, "app.gbc")) || !existsSync(join(proj, "app.map")))
      throw new Error("Config bundler output '.' with derived source-map should write app.gbc and app.map");

    const cliOutDir = join(tmp, "cli-out");
    mkdirSync(cliOutDir, { recursive: true });
    const cliOutGbc = join(cliOutDir, "cli.gbc");
    const cliOutMap = join(cliOutDir, "cli.map");
    writeFileSync(join(proj, "goccia.json"), '{"output": "./ignored.gbc", "source-map": ""}\n');
    runCwd(BUNDLER, [`--output=${cliOutGbc}`, "app.jsx"], proj, { env: utf8Env });
    if (!existsSync(cliOutGbc) || !existsSync(cliOutMap))
      throw new Error("CLI --output with config derived source-map should stay unconfined and write cli.gbc and cli.map");
    if (existsSync(join(proj, "ignored.gbc")) || existsSync(join(proj, "ignored.map")))
      throw new Error("CLI --output should override config output and not write ignored.gbc or ignored.map");

    writeFileSync(join(proj, "café.txt"), "ACCENT_OK\n");
    writeFileSync(
      join(proj, "goccia.json"),
      '{"sandbox": {"copy-rw": ["./caf\\u00e9.txt=/s.txt"], "diff-file": "./caf\\u00e9.json"}}\n',
    );
    const sbAccent = runCwd(RUNNER, ["-P", "sb-accent.js"], proj, { env: utf8Env });
    if (!containsLine(sbAccent.stdout, "ACCENT_OK"))
      throw new Error(`Config sandbox.copy-rw with accented path should read café.txt under UTF-8, got: ${sbAccent.combined}`);
    if (readFileSync(join(proj, "café.txt"), "utf8") !== "ACCENT_UPDATED\n")
      throw new Error("Config sandbox.copy-rw with accented path should write back café.txt under UTF-8");
    if (!existsSync(join(proj, "café.json")))
      throw new Error("Config sandbox.diff-file with accented path should write café.json under UTF-8");
  } finally {
    clean(tmp);
  }
}

// -- TestRunner respects config -------------------------------------------------

console.log("TestRunner respects config...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), '{"compat-asi": true}\n');
    writeFileSync(
      join(tmp, "test.js"),
      [
        'describe("config", () => {',
        '  test("works", () => {',
        "    expect(2 + 2).toBe(4)",
        "  })",
        "})",
      ].join("\n") + "\n",
    );

    const resultsPath = join(tmp, "results.json");
    runCwd(TESTRUNNER, ["test.js", "--no-progress", `--output=${resultsPath}`], tmp);
    const results = readFileSync(resultsPath, "utf-8");
    if (!results.includes('"passed": 1')) throw new Error(`TestRunner results should show 1 passed`);
    const resultsJson = JSON.parse(results);
    if (typeof resultsJson.build?.version !== "string") throw new Error("TestRunner JSON build.version should be present");
    if (resultsJson.fileName !== undefined) throw new Error(`TestRunner JSON fileName should only be present per-file, got ${resultsJson.fileName}`);
    if (!Array.isArray(resultsJson.output)) throw new Error("TestRunner JSON output should be an array");
    if (resultsJson.error !== null) throw new Error("TestRunner JSON error should be null");
    if (typeof resultsJson.timing?.total_ns !== "number") throw new Error("TestRunner JSON timing.total_ns should be present");
    if (typeof resultsJson.files?.[0]?.timing?.total_ns !== "number") throw new Error("TestRunner JSON per-file timing.total_ns should be present");
    if (typeof resultsJson.memory?.gc?.liveBytes !== "number") throw new Error("TestRunner JSON memory.gc.liveBytes should be present");
    if (typeof resultsJson.workers?.used !== "number") throw new Error("TestRunner JSON workers.used should be present");
  } finally {
    clean(tmp);
  }
}

console.log("TestRunner JSON load errors include per-file error...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "bad.js"), "const broken = ;\n");

    const resultsPath = join(tmp, "load-error.json");
    const args = ["bad.js", "--no-progress", `--output=${resultsPath}`];
    runCwd(TESTRUNNER, args, tmp, { expectFail: true });

    const resultsJson = JSON.parse(readFileSync(resultsPath, "utf-8"));
    const file = resultsJson.files?.[0];
    const result = resultsJson.results?.[0];
    if (resultsJson.ok !== false) throw new Error(`TestRunner load error should mark ok=false`);
    if (file?.ok !== false) throw new Error(`TestRunner load error file should mark ok=false`);
    if (typeof file?.error?.message !== "string" || file.error.message.length === 0)
      throw new Error(`TestRunner load error should include files[].error.message`);
    if (file.error.type !== "SyntaxError" || file.error.line !== 1 || file.error.column !== 16)
      throw new Error(`TestRunner load error should report SyntaxError at 1:16, got ${JSON.stringify(file.error)}`);
    if (typeof result?.error?.message !== "string" || result.error.message.length === 0)
      throw new Error(`TestRunner load error should include results[].error.message`);
  } finally {
    clean(tmp);
  }
}

// -- Per-file ASI config across all apps ----------------------------------------

console.log("Per-file ASI config across all apps...");
{
  const tmp = makeTmp();
  try {
    // ASI subdirectory
    const asiDir = join(tmp, "asi");
    mkdirSync(asiDir);
    writeFileSync(join(asiDir, "goccia.json"), '{"compat-asi": true}\n');
    writeFileSync(join(asiDir, "test.js"), "const x = 42\nx\n");
    writeFileSync(
      join(asiDir, "test-runner.js"),
      [
        'describe("asi", () => {',
        '  test("works", () => {',
        "    const v = 1",
        "    expect(v).toBe(1)",
        "  })",
        "})",
      ].join("\n") + "\n",
    );
    writeFileSync(
      join(asiDir, "bench.js"),
      microbenchScript([
        'group("asi", () => {',
        '  bench("sum", () => 1 + 1)',
        "})",
      ]),
    );

    // Strict subdirectory (no config)
    const strictDir = join(tmp, "strict");
    mkdirSync(strictDir);
    writeFileSync(join(strictDir, "test.js"), "const y = 99;\ny;\n");
    writeFileSync(join(strictDir, "bad.js"), "const z = 1\nz\n");

    // Loader
    const loaderOut = await $`${RUNNER} --print ${join(asiDir, "test.js")} 2>&1`.text();
    if (!containsLine(loaderOut, "42")) throw new Error(`Loader ASI should produce 42 on its own line, got: ${loaderOut}`);

    const strictOk = await $`${RUNNER} --print ${join(strictDir, "test.js")} 2>&1`.text();
    if (!containsLine(strictOk, "99")) throw new Error(`Strict subdir should produce 99 on its own line, got: ${strictOk}`);

    const strictBad = await $`${RUNNER} ${join(strictDir, "bad.js")} 2>&1`.nothrow();
    if (!strictBad.text().includes("SyntaxError")) throw new Error("Strict subdir should reject missing semicolons");

    // TestRunner
    const trOut = await $`${TESTRUNNER} ${join(asiDir, "test-runner.js")} --no-progress 2>&1`.text();
    if (!trOut.includes("Passed: 1")) throw new Error(`TestRunner ASI should pass, got: ${trOut}`);

    // Bundler
    await $`${BUNDLER} ${join(asiDir, "test.js")}`.quiet();
    if (!existsSync(join(asiDir, "test.gbc"))) throw new Error("Bundler ASI should compile");

    await $`${BUNDLER} ${join(strictDir, "test.js")}`.quiet();
    if (!existsSync(join(strictDir, "test.gbc"))) throw new Error("Bundler strict should compile");

    const bundleStrictBad = await $`${BUNDLER} ${join(strictDir, "bad.js")} 2>&1`.nothrow();
    if (bundleStrictBad.exitCode === 0) throw new Error("Bundler strict should reject bad.js");

    await $`${BUNDLER} ${join(strictDir, "bad.js")} --compat-asi`.quiet();
    if (!existsSync(join(strictDir, "bad.gbc"))) throw new Error("Bundler --compat-asi override should compile");

    // BenchmarkRunner
    const bench = spawnSync(
      [resolve(BENCHRUNNER), join(asiDir, "bench.js"), "--no-progress"],
      {
        stdout: "pipe",
        stderr: "pipe",
        env: { ...process.env, GOCCIA_BENCH_CALIBRATION_MS: "50", GOCCIA_BENCH_ROUNDS: "3" } as Record<string, string>,
        timeout: 60_000,
      },
    );
    if (bench.exitCode !== 0) throw new Error(`BenchmarkRunner ASI exited ${bench.exitCode}: ${bench.stderr.toString()}`);
    if (!bench.stdout.toString().includes("asi")) throw new Error("BenchmarkRunner ASI should mention 'asi'");
  } finally {
    clean(tmp);
  }
}

// -- Per-file allow-ffi permission across runtime apps -------------------------

console.log("Per-file allow-ffi config across runtime apps...");
{
  const tmp = makeTmp();
  const noConfigDir = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), '{"permissions": {"allow-ffi": true}}\n');
    writeFileSync(join(tmp, "test.js"), "typeof FFI;\n");
    writeFileSync(join(noConfigDir, "test.js"), "typeof FFI;\n");
    writeFileSync(
      join(tmp, "test-runner.js"),
      'test("allow-ffi config", () => { expect(typeof FFI).toBe("object"); });\n',
    );
    writeFileSync(
      join(tmp, "bench.js"),
      microbenchScript([
        'group("allow-ffi", () => {',
        '  bench("global", () => {',
        '      if (typeof FFI !== "object") throw new Error("FFI missing");',
        "      return FFI.suffix;",
        "  });",
        "});",
      ]),
    );

    const loaderNoConfig = await $`${RUNNER} --print ${join(noConfigDir, "test.js")} 2>&1`.text();
    if (!containsLine(loaderNoConfig, "undefined")) throw new Error(`Loader without allow-ffi config should leave FFI undefined, got: ${loaderNoConfig}`);

    const loaderOut = await $`${RUNNER} -P --print ${join(tmp, "test.js")} 2>&1`.text();
    if (!containsLine(loaderOut, "object")) throw new Error(`Loader allow-ffi config should expose FFI, got: ${loaderOut}`);

    const trOut = await $`${TESTRUNNER} -P ${join(tmp, "test-runner.js")} --no-progress 2>&1`.text();
    if (!trOut.includes("Passed: 1")) throw new Error(`TestRunner allow-ffi config should pass, got: ${trOut}`);

    const parallelLoaderDir = join(tmp, "loader-parallel");
    mkdirSync(parallelLoaderDir);
    writeFileSync(join(parallelLoaderDir, "goccia.json"), '{"permissions": {"allow-ffi": true}}\n');
    writeFileSync(
      join(parallelLoaderDir, "a.js"),
      'if (typeof FFI !== "object") throw new Error("FFI missing");\n',
    );
    writeFileSync(
      join(parallelLoaderDir, "b.js"),
      'if (typeof FFI !== "object") throw new Error("FFI missing");\n',
    );
    runCwd(RUNNER, ["-P", "a.js", "b.js", "--jobs=2", "--output=compact-json"], parallelLoaderDir);

    const parallelTestDir = join(tmp, "test-parallel");
    mkdirSync(parallelTestDir);
    writeFileSync(join(parallelTestDir, "goccia.json"), '{"permissions": {"allow-ffi": true}}\n');
    writeFileSync(
      join(parallelTestDir, "a.js"),
      'test("allow-ffi config a", () => { expect(typeof FFI).toBe("object"); });\n',
    );
    writeFileSync(
      join(parallelTestDir, "b.js"),
      'test("allow-ffi config b", () => { expect(typeof FFI).toBe("object"); });\n',
    );
    const trParallel = runCwd(TESTRUNNER, ["-P", ".", "--jobs=2", "--no-progress"], parallelTestDir);
    if (!trParallel.combined.includes("Passed: 2"))
      throw new Error(`TestRunner parallel allow-ffi config should pass, got: ${trParallel.combined}`);

    // The documented short form: `-j N` takes the next argument, `-jN` an attached one.
    for (const jobsArgs of [["-j", "2"], ["-j2"]]) {
      const trShortJobs = runCwd(TESTRUNNER, ["-P", ".", ...jobsArgs, "--no-progress"], parallelTestDir);
      if (!trShortJobs.combined.includes("Passed: 2"))
        throw new Error(`TestRunner ${jobsArgs.join(" ")} should run both files, got: ${trShortJobs.combined}`);
    }

    const bench = spawnSync(
      [resolve(BENCHRUNNER), "-P", join(tmp, "bench.js"), "--no-progress"],
      {
        stdout: "pipe",
        stderr: "pipe",
        env: { ...process.env, GOCCIA_BENCH_CALIBRATION_MS: "50", GOCCIA_BENCH_ROUNDS: "3" } as Record<string, string>,
        timeout: 60_000,
      },
    );
    if (bench.exitCode !== 0)
      throw new Error(`BenchmarkRunner allow-ffi config exited ${bench.exitCode}: ${bench.stderr.toString()}`);
    if (!bench.stdout.toString().includes("allow-ffi"))
      throw new Error(`BenchmarkRunner allow-ffi config output should mention 'allow-ffi', got: ${bench.stdout.toString()}`);

    const parallelBenchDir = join(tmp, "bench-parallel");
    mkdirSync(parallelBenchDir);
    writeFileSync(join(parallelBenchDir, "goccia.json"), '{"permissions": {"allow-ffi": true}}\n');
    for (const name of ["a", "b"]) {
      writeFileSync(
        join(parallelBenchDir, `${name}.js`),
        microbenchScript([
          `group("allow-ffi-${name}", () => {`,
          '  bench("global", () => {',
          '      if (typeof FFI !== "object") throw new Error("FFI missing");',
          "      return FFI.suffix;",
          "  });",
          "});",
        ]),
      );
    }
    const benchParallel = spawnSync(
      [resolve(BENCHRUNNER), "-P", parallelBenchDir, "--jobs=2", "--no-progress"],
      {
        stdout: "pipe",
        stderr: "pipe",
        env: { ...process.env, GOCCIA_BENCH_CALIBRATION_MS: "50", GOCCIA_BENCH_ROUNDS: "3" } as Record<string, string>,
        timeout: 60_000,
      },
    );
    if (benchParallel.exitCode !== 0)
      throw new Error(`BenchmarkRunner parallel allow-ffi config exited ${benchParallel.exitCode}: ${benchParallel.stderr.toString()}`);

    const replOut = runCwd(REPL, ["-P", `--config=${join(tmp, "goccia.json")}`], tmp, {
      stdin: "typeof FFI;\n",
    });
    if (!replOut.combined.includes("object")) throw new Error(`REPL allow-ffi config should expose FFI, got: ${replOut.combined}`);
  } finally {
    clean(tmp);
    clean(noConfigDir);
  }
}

// -- Per-file compat-var config across all apps --------------------------------

const nonStrictSource = [
  "function f(a) {",
  "  if (this !== globalThis) return -1;",
  "  with ({ extra: 5 }) {",
  "    return arguments.length + extra;",
  "  }",
  "}",
  "f(1, 2);",
].join("\n") + "\n";

for (const testCase of [
  {
    name: "warning-unsupported-features",
    config: '{"warning-unsupported-features": true}\n',
    loaderSource: "while (false) {}\n42;\n",
    loaderExpectedLine: "42",
    testRunnerSource: [
      "while (false) {}",
      'test("warning recovery", () => { expect(2 + 2).toBe(4); });',
    ].join("\n") + "\n",
    benchSource: microbenchScript([
      "while (false) {}",
      'group("warning", () => {',
      '  bench("recovery", () => 1 + 1);',
      "});",
    ]),
    benchNeedle: "warning",
  },
  {
    name: "compat-var",
    config: '{"compat-var": true}\n',
    loaderSource: "var x = 10;\nx;\n",
    loaderExpectedLine: "10",
    testRunnerSource: [
      "var y = 20;",
      'describe("var", () => {',
      '  test("works", () => {',
      "    expect(y).toBe(20);",
      "  });",
      "});",
    ].join("\n") + "\n",
    benchSource: microbenchScript([
      "var z = 1;",
      'group("var", () => {',
      '  bench("add", () => z + 1);',
      "});",
    ]),
    benchNeedle: "var",
  },
  {
    name: "compat-traditional-for-loop",
    config: '{"compat-traditional-for-loop": true}\n',
    loaderSource: "let s = 0;\nfor (let i = 0; i < 5; i++) { s += i; }\ns;\n",
    loaderExpectedLine: "10",
    testRunnerSource: [
      'describe("for", () => {',
      '  test("counts", () => {',
      "    let s = 0;",
      "    for (let i = 0; i < 5; i++) s += i;",
      "    expect(s).toBe(10);",
      "  });",
      "});",
    ].join("\n") + "\n",
    benchSource: microbenchScript([
      'group("for", () => {',
      '  bench("count", () => {',
      "      let s = 0;",
      "      for (let i = 0; i < 10; i++) s += i;",
      "      return s;",
      "  });",
      "});",
    ]),
    benchNeedle: "for",
  },
  {
    name: "compat-while-loops",
    config: '{"compat-while-loops": true}\n',
    loaderSource: "let s = 0;\nlet i = 0;\nwhile (i < 5) { s += i; i++; }\ns;\n",
    loaderExpectedLine: "10",
    testRunnerSource: [
      'describe("while", () => {',
      '  test("counts", () => {',
      "    let s = 0;",
      "    let i = 0;",
      "    do {",
      "      s += i;",
      "      i++;",
      "    } while (i < 5);",
      "    expect(s).toBe(10);",
      "  });",
      "});",
    ].join("\n") + "\n",
    benchSource: microbenchScript([
      'group("while", () => {',
      '  bench("count", () => {',
      "      let s = 0;",
      "      let i = 0;",
      "      while (i < 10) {",
      "        s += i;",
      "        i++;",
      "      }",
      "      return s;",
      "  });",
      "});",
    ]),
    benchNeedle: "while",
  },
  {
    name: "compat-loose-equality",
    config: '{"compat-loose-equality": true}\n',
    loaderSource: '"1" == 1;\n',
    loaderExpectedLine: "true",
    testRunnerSource: 'test("loose equality", () => { expect("1" == 1).toBe(true); });\n',
    benchSource: microbenchScript([
      'group("loose", () => {',
      '  bench("eq", () => "1" == 1);',
      "});",
    ]),
    benchNeedle: "loose",
  },
  {
    name: "compat-non-strict-mode",
    config: '{"compat-function": true, "compat-non-strict-mode": true, "compat-arguments-object": true}\n',
    loaderSource: nonStrictSource,
    loaderExpectedLine: "7",
    testRunnerSource: nonStrictSource + 'test("nonstrict", () => { expect(f(1, 2)).toBe(7); });\n',
    benchSource: microbenchScript([
      nonStrictSource,
      'group("nonstrict", () => {',
      '  bench("call", () => f(1, 2));',
      "});",
    ]),
    benchNeedle: "nonstrict",
  },
]) {
  console.log(`Per-file ${testCase.name} config across all apps...`);
  await runCompatAcrossAppsCase(testCase);
}

// -- compat-traditional-for-loop off -> SyntaxError by default ------------------

console.log("compat-traditional-for-loop OFF errors by default...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(
      join(tmp, "no-flag.js"),
      "for (let i = 0; i < 3; i++) { console.log('should not run'); }\n",
    );
    const defaultRes = await $`${RUNNER} ${join(tmp, "no-flag.js")} 2>&1`.nothrow();
    const defaultOutput = defaultRes.text();
    if (defaultRes.exitCode === 0) {
      throw new Error(`Loader without flag should fail for traditional for-loop`);
    }
    if (!defaultOutput.includes("SyntaxError") ||
        !defaultOutput.includes("Traditional 'for(;;)' loops are not supported")) {
      throw new Error(`Loader without flag should emit SyntaxError, got: ${defaultOutput}`);
    }
    const warningRes = await $`${RUNNER} ${join(tmp, "no-flag.js")} --warning-unsupported-features 2>&1`.nothrow();
    const warningOutput = warningRes.text();
    if (warningRes.exitCode !== 0) {
      throw new Error(`Loader with warning flag should recover, got: ${warningOutput}`);
    }
    if (!warningOutput.includes("Warning: Traditional 'for(;;)' loops are not supported")) {
      throw new Error(`Loader with warning flag should emit warning, got: ${warningOutput}`);
    }
    if (warningOutput.includes("should not run")) {
      throw new Error(`Loader with warning flag should not execute the loop body, got: ${warningOutput}`);
    }
  } finally {
    clean(tmp);
  }
}

// -- compat-while-loops off -> SyntaxError by default --------------------------

console.log("compat-while-loops OFF errors by default...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(
      join(tmp, "no-flag.js"),
      "let x = 0;\nwhile (x < 3) { console.log('should not run'); x++; }\n",
    );
    const defaultRes = await $`${RUNNER} ${join(tmp, "no-flag.js")} 2>&1`.nothrow();
    const defaultOutput = defaultRes.text();
    if (defaultRes.exitCode === 0) {
      throw new Error(`Loader without flag should fail for while loop`);
    }
    if (!defaultOutput.includes("SyntaxError") ||
        !defaultOutput.includes("'while' loops are not supported by default")) {
      throw new Error(`Loader without flag should emit SyntaxError, got: ${defaultOutput}`);
    }
    const warningRes = await $`${RUNNER} ${join(tmp, "no-flag.js")} --warning-unsupported-features 2>&1`.nothrow();
    const warningOutput = warningRes.text();
    if (warningRes.exitCode !== 0) {
      throw new Error(`Loader with warning flag should recover, got: ${warningOutput}`);
    }
    if (!warningOutput.includes("Warning: 'while' loops are not supported by default")) {
      throw new Error(`Loader with warning flag should emit warning, got: ${warningOutput}`);
    }
    if (warningOutput.includes("should not run")) {
      throw new Error(`Loader with warning flag should not execute the loop body, got: ${warningOutput}`);
    }
  } finally {
    clean(tmp);
  }
}

// -- Multi-directory TestRunner (lenient + strict) ------------------------------

console.log("Multi-directory TestRunner...");
{
  const tmp = makeTmp();
  try {
    // Lenient subdirectory: ASI + compat-var
    const lenientDir = join(tmp, "lenient");
    mkdirSync(lenientDir);
    writeFileSync(join(lenientDir, "goccia.json"), '{"compat-asi": true, "compat-var": true}\n');
    writeFileSync(
      join(lenientDir, "test.js"),
      [
        "var x = 1",
        'describe("lenient", () => {',
        '  test("asi + var", () => {',
        "    expect(x).toBe(1)",
        "  })",
        "})",
      ].join("\n") + "\n",
    );

    // Strict subdirectory (no config)
    const strictDir = join(tmp, "strict");
    mkdirSync(strictDir);
    writeFileSync(
      join(strictDir, "test.js"),
      [
        'describe("strict", () => {',
        '  test("works", () => {',
        "    expect(2 + 2).toBe(4);",
        "  });",
        "});",
      ].join("\n") + "\n",
    );

    // TestRunner: both subdirs
    const trOut = await $`${TESTRUNNER} ${lenientDir} ${strictDir} --no-progress 2>&1`.text();
    if (!trOut.includes("Passed: 2")) throw new Error(`TestRunner multi-dir should pass 2, got: ${trOut}`);
    if (!trOut.includes("Failed: 0")) throw new Error(`TestRunner multi-dir should fail 0, got: ${trOut}`);
  } finally {
    clean(tmp);
  }
}

console.log("Explicit multi-file TestRunner config isolation...");
{
  const tmp = makeTmp();
  try {
    const argsDir = join(tmp, "arguments");
    const nonStrictDir = join(tmp, "non-strict");
    mkdirSync(argsDir);
    mkdirSync(nonStrictDir);

    writeFileSync(
      join(argsDir, "goccia.json"),
      '{"compat-function": true, "compat-non-strict-mode": true, "compat-arguments-object": true}\n',
    );
    writeFileSync(
      join(argsDir, "test.js"),
      [
        "function count() { return arguments.length; }",
        'test("arguments object enabled", () => {',
        "  expect(count(1, 2)).toBe(2);",
        "});",
      ].join("\n") + "\n",
    );

    writeFileSync(
      join(nonStrictDir, "goccia.json"),
      '{"compat-function": true, "compat-non-strict-mode": true}\n',
    );
    writeFileSync(
      join(nonStrictDir, "test.js"),
      [
        "function probe() { return [typeof arguments, this === globalThis]; }",
        'test("non-strict without implicit arguments", () => {',
        '  expect(probe()).toEqual(["undefined", true]);',
        "});",
      ].join("\n") + "\n",
    );

    const first = join(argsDir, "test.js");
    const second = join(nonStrictDir, "test.js");
    const trOut = runCwd(TESTRUNNER, [first, second, "--jobs=1", "--no-progress"], tmp);
    if (!trOut.combined.includes("Passed: 2"))
      throw new Error(`TestRunner explicit multi-file config isolation should pass 2, got: ${trOut.combined}`);
    if (!trOut.combined.includes("Failed: 0"))
      throw new Error(`TestRunner explicit multi-file config isolation should fail 0, got: ${trOut.combined}`);
  } finally {
    clean(tmp);
  }
}

// -- CLI options override file config -------------------------------------------

console.log("CLI options override file config...");
{
  const tmp = makeTmp();
  const noConfigDir = makeTmp();
  try {
    // Config enables ASI
    writeFileSync(join(tmp, "goccia.json"), '{"compat-asi": true}\n');
    writeFileSync(join(tmp, "test.js"), "const x = 1\nx\n");

    // No config dir
    writeFileSync(join(noConfigDir, "test.js"), "const x = 1\nx\n");

    // File config ASI works
    const configOut = await $`${RUNNER} --print ${join(tmp, "test.js")} 2>&1`.text();
    if (!containsLine(configOut, "1")) throw new Error(`File config ASI should work, got: ${configOut}`);

    // Without config should fail
    const noConfigRes = await $`${RUNNER} ${join(noConfigDir, "test.js")} 2>&1`.nothrow();
    if (!noConfigRes.text().includes("SyntaxError")) throw new Error("No config should reject");

    // CLI --compat-asi overrides no-config
    const cliAsi = await $`${RUNNER} --print ${join(noConfigDir, "test.js")} --compat-asi 2>&1`.text();
    if (!containsLine(cliAsi, "1")) throw new Error(`CLI --compat-asi should override, got: ${cliAsi}`);

    // CLI --max-stack overrides config max-stack
    writeFileSync(join(tmp, "goccia.json"), '{"compat-asi": true, "max-stack": 50}\n');
    writeFileSync(
      join(tmp, "stack.js"),
      "let n=0; const f=()=>{n++;f()}; try{f()}catch(e){console.log(n)};\n",
    );
    const overrideStack = await $`${RUNNER} ${join(tmp, "stack.js")} --max-stack=100 2>&1`.text();
    if (!containsLine(overrideStack, "100")) throw new Error(`CLI --max-stack should override config, got: ${overrideStack}`);

    // Bundler CLI --compat-asi overrides no-config
    await $`${BUNDLER} ${join(noConfigDir, "test.js")} --compat-asi`.quiet();
    if (!existsSync(join(noConfigDir, "test.gbc"))) throw new Error("Bundler CLI --compat-asi should compile");
  } finally {
    clean(tmp);
    clean(noConfigDir);
  }
}

// -- Config permissions: allow-net ---------------------------------------------

console.log("Config allow-net blocks unlisted host...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), '{"permissions": {"allow-net": ["example.com"]}}\n');
    writeFileSync(join(tmp, "test.js"), 'fetch("http://blocked.test");\n');

    const res = runCwd(RUNNER, ["-P", "test.js"], tmp, { expectFail: true });
    if (!res.combined.includes("blocked.test")) throw new Error(`Error should mention blocked host, got: ${res.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Config allow-net allows listed host...");
{
  const tmp = makeTmp();
  try {
    // 0.0.0.0:1 is unreachable, so the promise rejects with a network error
    // rather than a host-not-allowed TypeError.
    writeFileSync(join(tmp, "goccia.json"), '{"permissions": {"allow-net": ["0.0.0.0"]}}\n');
    writeFileSync(
      join(tmp, "test.js"),
      'const p = fetch("http://0.0.0.0:1/"); p.catch(() => {}); typeof p.then;\n',
    );

    const out = runCwd(RUNNER, ["-P", "--print", "test.js"], tmp);
    if (!out.combined.includes("function")) throw new Error(`Allowed host should return promise, got: ${out.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Config allow-net per-file overrides root...");
{
  const tmp = makeTmp();
  try {
    // Root config allows example.com
    writeFileSync(join(tmp, "goccia.json"), '{"permissions": {"allow-net": ["example.com"]}}\n');
    // Subdirectory config allows only other.com
    const subDir = join(tmp, "sub");
    mkdirSync(subDir);
    writeFileSync(join(subDir, "goccia.json"), '{"permissions": {"allow-net": ["other.com"]}}\n');
    writeFileSync(join(subDir, "test.js"), 'fetch("http://example.com");\n');

    // example.com is NOT in the subdirectory config, so it should be blocked
    const res = runCwd(RUNNER, ["-P", join(subDir, "test.js")], tmp, { expectFail: true });
    if (!res.combined.includes("example.com")) throw new Error(`Per-file config should override root, got: ${res.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("CLI --allow-net adds to and --deny-net subtracts from config permissions...");
{
  const tmp = makeTmp();
  try {
    // The net check refuses a host before the request exists, and fetch()
    // rejects with PermissionDenied. An allowed .invalid host fails at once
    // without a DNS query (RFC 6761 section 6.4), with a TypeError, so the run
    // does not wait on the network.
    writeFileSync(join(tmp, "goccia.json"), '{"permissions": {"allow-net": ["config.invalid"]}}\n');
    writeFileSync(
      join(tmp, "test.js"),
      [
        'for (const host of ["config.invalid", "cli.invalid", "other.invalid"]) {',
        '  fetch("http://" + host + "/").then(',
        '    () => console.log(host + " unexpected fulfilment"),',
        '    (error) => console.log(host + " " + (error.name === "PermissionDenied" ? error.name' +
          ' : error.message.includes("an .invalid name never resolves") ? "allowed" : "unexpected " + error.message)),',
        "  );",
        "}",
      ].join("\n") + "\n",
    );

    // A CLI allow adds to the config's grants rather than replacing them.
    const added = runCwd(RUNNER, ["-P", "test.js", "--allow-net=cli.invalid"], tmp);
    for (const line of ["config.invalid allowed", "cli.invalid allowed", "other.invalid PermissionDenied"])
      if (!containsLine(added.stdout, line))
        throw new Error(`CLI allow should add to the config's grants (${line}), got: ${added.combined}`);

    // A CLI deny subtracts from the config's grants.
    const subtracted = runCwd(RUNNER, ["-P", "test.js", "--allow-net=cli.invalid", "--deny-net=config.invalid"], tmp);
    for (const line of ["config.invalid PermissionDenied", "cli.invalid allowed", "other.invalid PermissionDenied"])
      if (!containsLine(subtracted.stdout, line))
        throw new Error(`CLI deny should subtract a config-granted host (${line}), got: ${subtracted.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Config allow-net false cancels a parent's grant via extends...");
{
  const tmp = makeTmp();
  try {
    // Base config allows example.com
    writeFileSync(join(tmp, "base.json"), '{"permissions": {"allow-net": ["example.com"]}}\n');
    // Child config extends base but cancels the grant
    writeFileSync(join(tmp, "goccia.json"), '{"extends": "base.json", "permissions": {"allow-net": false}}\n');
    writeFileSync(join(tmp, "test.js"), 'fetch("http://example.com");\n');

    const res = runCwd(RUNNER, ["test.js"], tmp, { expectFail: true });
    if (!res.combined.includes("PermissionDenied: net: example.com"))
      throw new Error(`allow-net false should block fetch, got: ${res.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Config allow-net TestRunner integration...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), '{"permissions": {"allow-net": ["example.com"]}}\n');
    writeFileSync(
      join(tmp, "test.js"),
      [
        'describe("allow-net", () => {',
        '  test("blocks unlisted host", async () => {',
        '    await expect(fetch("http://blocked.test")).rejects.toThrow(PermissionDenied);',
        "  });",
        "});",
      ].join("\n") + "\n",
    );

    const out = runCwd(TESTRUNNER, ["-P", "test.js", "--no-progress"], tmp);
    if (!out.combined.includes("Passed: 1")) throw new Error(`TestRunner should pass with allow-net permission, got: ${out.combined}`);
  } finally {
    clean(tmp);
  }
}

// -- --config=<file> ------------------------------------------------------------
//
// The --config option points at a specific config file and skips auto-discovery
// entirely.  All three supported extensions must work because the parser is
// chosen by extension.

console.log("--config=<file> loads .json explicitly...");
{
  const tmp = makeTmp();
  const cfgDir = makeTmp();
  try {
    // Script lives in tmp with no goccia.* anywhere on its parent chain.
    writeFileSync(join(tmp, "test.js"), "const x = 11\nx\n");
    // Config lives in a sibling directory; auto-discovery would never find it.
    writeFileSync(join(cfgDir, "custom.json"), '{"compat-asi": true}\n');

    const out = await $`${RUNNER} --print ${join(tmp, "test.js")} --config=${join(cfgDir, "custom.json")} 2>&1`.text();
    if (!containsLine(out, "11")) throw new Error(`--config=.json should enable ASI (11 on its own line), got: ${out}`);
  } finally {
    clean(tmp);
    clean(cfgDir);
  }
}

console.log("--config=<file> loads .toml explicitly...");
{
  const tmp = makeTmp();
  const cfgDir = makeTmp();
  try {
    writeFileSync(join(tmp, "test.js"), "const x = 21\nx\n");
    writeFileSync(join(cfgDir, "custom.toml"), 'compat-asi = true\n');

    const out = await $`${RUNNER} --print ${join(tmp, "test.js")} --config=${join(cfgDir, "custom.toml")} 2>&1`.text();
    if (!containsLine(out, "21")) throw new Error(`--config=.toml should enable ASI (21 on its own line), got: ${out}`);
  } finally {
    clean(tmp);
    clean(cfgDir);
  }
}

console.log("--config=<file> loads .json5 explicitly...");
{
  const tmp = makeTmp();
  const cfgDir = makeTmp();
  try {
    writeFileSync(join(tmp, "test.js"), "const x = 31\nx\n");
    writeFileSync(join(cfgDir, "custom.json5"), "{'compat-asi': true}\n");

    const out = await $`${RUNNER} --print ${join(tmp, "test.js")} --config=${join(cfgDir, "custom.json5")} 2>&1`.text();
    if (!containsLine(out, "31")) throw new Error(`--config=.json5 should enable ASI (31 on its own line), got: ${out}`);
  } finally {
    clean(tmp);
    clean(cfgDir);
  }
}

console.log("--config=<file> with relative path resolves against cwd...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "test.js"), "const x = 41\nx\n");
    writeFileSync(join(tmp, "custom.json"), '{"compat-asi": true}\n');

    // Relative path; cwd is tmp.
    const out = runCwd(RUNNER, ["--print", "test.js", "--config=./custom.json"], tmp);
    if (!containsLine(out.combined, "41")) throw new Error(`Relative --config should resolve and enable ASI, got: ${out.combined}`);
  } finally {
    clean(tmp);
  }
}

// -- --config=<dir> -------------------------------------------------------------
//
// A directory path expands to goccia.{toml,json5,json} inside that directory,
// preserving the same priority as auto-discovery.  The lookup must NOT walk
// upward — that's the point of an explicit override.

console.log("--config=<dir> finds goccia.json...");
{
  const tmp = makeTmp();
  const cfgDir = makeTmp();
  try {
    writeFileSync(join(tmp, "test.js"), "const x = 51\nx\n");
    writeFileSync(join(cfgDir, "goccia.json"), '{"compat-asi": true}\n');

    const out = await $`${RUNNER} --print ${join(tmp, "test.js")} --config=${cfgDir} 2>&1`.text();
    if (!containsLine(out, "51")) throw new Error(`--config=<dir> with goccia.json should enable ASI, got: ${out}`);
  } finally {
    clean(tmp);
    clean(cfgDir);
  }
}

console.log("--config=<dir> respects priority TOML > JSON5 > JSON...");
{
  const tmp = makeTmp();
  const cfgDir = makeTmp();
  try {
    // Parses only with ASI; the printed result is built at run time, as above.
    writeFileSync(join(tmp, "test.js"), 'const x = "config-dir-" + "toml-wins"\nx\n');
    // All three present; TOML must win (matches auto-discovery priority).
    writeFileSync(join(cfgDir, "goccia.json"), '{"compat-asi": false}\n');
    writeFileSync(join(cfgDir, "goccia.json5"), "{'compat-asi': false}\n");
    writeFileSync(join(cfgDir, "goccia.toml"), 'compat-asi = true\n');

    const res = await $`${RUNNER} --print ${join(tmp, "test.js")} --config=${cfgDir} 2>&1`.nothrow();
    const out = res.text();
    if (res.exitCode !== 0 || !containsLine(out, "config-dir-toml-wins")) {
      throw new Error(`--config=<dir> should pick TOML over JSON5/JSON, got exit ${res.exitCode}: ${out}`);
    }
  } finally {
    clean(tmp);
    clean(cfgDir);
  }
}

console.log("--config=<dir> with trailing slash works...");
{
  const tmp = makeTmp();
  const cfgDir = makeTmp();
  try {
    writeFileSync(join(tmp, "test.js"), "const x = 71\nx\n");
    writeFileSync(join(cfgDir, "goccia.toml"), 'compat-asi = true\n');

    // Some shells/users will pass the directory with a trailing slash.
    const out = await $`${RUNNER} --print ${join(tmp, "test.js")} --config=${cfgDir + "/"} 2>&1`.text();
    if (!containsLine(out, "71")) throw new Error(`--config=<dir>/ should still find config, got: ${out}`);
  } finally {
    clean(tmp);
    clean(cfgDir);
  }
}

console.log("--config=<dir> does not walk upward...");
{
  const tmp = makeTmp();
  try {
    // Place a config in tmp; pass an empty subdirectory as --config.
    // Auto-discovery would walk up and find tmp/goccia.toml, but the
    // explicit directory form must NOT — it should error out.
    writeFileSync(join(tmp, "goccia.toml"), 'compat-asi = true\n');
    const empty = join(tmp, "empty");
    mkdirSync(empty);
    writeFileSync(join(tmp, "test.js"), "const x = 81\nx\n");

    const res = await $`${RUNNER} ${join(tmp, "test.js")} --config=${empty} 2>&1`.nothrow();
    if (res.exitCode === 0) throw new Error("--config=<empty-dir> should not silently walk up to parent");
    if (!res.text().includes("No goccia.")) throw new Error(`Error should mention missing goccia.* file, got: ${res.text()}`);
  } finally {
    clean(tmp);
  }
}

// -- --config error handling ----------------------------------------------------

console.log("--config=<missing path> is a hard error...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "test.js"), "const x = 91;\nx;\n");

    const res = await $`${RUNNER} ${join(tmp, "test.js")} --config=${join(tmp, "does-not-exist.json")} 2>&1`.nothrow();
    if (res.exitCode === 0) throw new Error("--config pointing to nonexistent path should fail");
    if (!res.text().includes("not found")) throw new Error(`Error should mention "not found", got: ${res.text()}`);
  } finally {
    clean(tmp);
  }
}

// -- --config skips auto-discovery ---------------------------------------------
//
// With --config given, the root-config walk-up MUST be skipped.  We prove
// this by placing a hostile goccia.json near the entry file whose `silent`
// (read from the root config only) would hide the output, and showing that
// the explicit config is the root.  The nearby file is still the entry's
// per-file config, which ranks above the root config.

console.log("--config skips auto-discovery of nearby goccia.*...");
{
  const tmp = makeTmp();
  const cfgDir = makeTmp();
  try {
    // Hostile config alongside the script; auto-discovery would pick this up.
    writeFileSync(join(tmp, "goccia.json"), '{"compat-asi": true, "silent": true}\n');
    writeFileSync(join(tmp, "test.js"), "const x = 101\nconsole.log(x)\n");
    writeFileSync(
      join(tmp, "stack.js"),
      "let n=0; const f=()=>{n++;f()}; try{f()}catch(e){console.log(n)};\n",
    );
    // Explicit config selects max-stack 50.
    writeFileSync(join(cfgDir, "good.toml"), 'compat-asi = true\nmax-stack = 50\n');

    const stackOut = await $`${RUNNER} ${join(tmp, "stack.js")} --config=${join(cfgDir, "good.toml")} 2>&1`.text();
    if (!containsLine(stackOut, "50")) throw new Error(`--config should skip nearby goccia.json, got: ${stackOut}`);
    const out = await $`${RUNNER} ${join(tmp, "test.js")} --config=${join(cfgDir, "good.toml")} 2>&1`.text();
    if (!containsLine(out, "101")) throw new Error(`--config should still apply ASI, got: ${out}`);
    const silent = await $`${RUNNER} ${join(tmp, "test.js")} 2>&1`.text();
    if (containsLine(silent, "101")) throw new Error(`without --config the nearby goccia.json is the root, got: ${silent}`);

    // the nearby goccia.json, the entry's per-file config, outranks --config
    writeFileSync(join(tmp, "goccia.json"), '{"compat-asi": true, "max-stack": 10}\n');
    const perFile = await $`${RUNNER} ${join(tmp, "stack.js")} --config=${join(cfgDir, "good.toml")} 2>&1`.text();
    if (!containsLine(perFile, "10"))
      throw new Error(`the nearby goccia.json's max-stack should win over --config's, got: ${perFile}`);
  } finally {
    clean(tmp);
    clean(cfgDir);
  }
}

// -- CLI options still beat --config --------------------------------------------

console.log("CLI options override values from --config...");
{
  const tmp = makeTmp();
  const cfgDir = makeTmp();
  try {
    writeFileSync(join(tmp, "test.js"), "const x = 111\nx\n");
    writeFileSync(
      join(tmp, "stack.js"),
      "let n=0; const f=()=>{n++;f()}; try{f()}catch(e){console.log(n)};\n",
    );
    // --config says max-stack 50...
    writeFileSync(join(cfgDir, "custom.toml"), 'compat-asi = true\nmax-stack = 50\n');

    // ...but a direct --max-stack=100 on the CLI must win.
    const stackOut = await $`${RUNNER} ${join(tmp, "stack.js")} --config=${join(cfgDir, "custom.toml")} --max-stack=100 2>&1`.text();
    if (!containsLine(stackOut, "100")) throw new Error(`CLI --max-stack should override --config value, got: ${stackOut}`);
    const out = await $`${RUNNER} --print ${join(tmp, "test.js")} --config=${join(cfgDir, "custom.toml")} --max-stack=100 2>&1`.text();
    if (!containsLine(out, "111")) throw new Error(`ASI from --config should still apply, got: ${out}`);
  } finally {
    clean(tmp);
    clean(cfgDir);
  }
}

// -- --config across the other CLI tools ---------------------------------------
//
// The option lives in the shared base class, so smoke-test that each consumer
// actually honors it.  The Loader is covered above; here we hit the rest.

console.log("--config works on TestRunner...");
{
  const tmp = makeTmp();
  const cfgDir = makeTmp();
  try {
    writeFileSync(join(cfgDir, "ci.toml"), 'compat-asi = true\n');
    writeFileSync(
      join(tmp, "test.js"),
      [
        'describe("config-flag", () => {',
        '  test("works", () => {',
        "    expect(2 + 2).toBe(4)",
        "  })",
        "})",
      ].join("\n") + "\n",
    );

    const out = runCwd(TESTRUNNER, [join(tmp, "test.js"), "--no-progress", `--config=${join(cfgDir, "ci.toml")}`], tmp);
    if (!out.combined.includes("Passed: 1")) throw new Error(`TestRunner --config should pass, got: ${out.combined}`);
  } finally {
    clean(tmp);
    clean(cfgDir);
  }
}

console.log("--config works on Bundler...");
{
  const tmp = makeTmp();
  const cfgDir = makeTmp();
  try {
    // Bad-without-ASI source; --config supplies ASI so compile must succeed.
    writeFileSync(join(tmp, "test.js"), "const x = 1\nx\n");
    writeFileSync(join(cfgDir, "goccia.json"), '{"compat-asi": true}\n');

    // Sanity: without --config, compile rejects (no goccia.* near tmp).
    const noCfg = await $`${BUNDLER} ${join(tmp, "test.js")} 2>&1`.nothrow();
    if (noCfg.exitCode === 0) throw new Error("Bundler without ASI/--config should reject missing semicolons");

    // With --config=<dir>, compile succeeds.
    await $`${BUNDLER} ${join(tmp, "test.js")} --config=${cfgDir}`.quiet();
    if (!existsSync(join(tmp, "test.gbc"))) throw new Error("Bundler --config=<dir> should compile");
  } finally {
    clean(tmp);
    clean(cfgDir);
  }
}

console.log("--config works on BenchmarkRunner...");
{
  const tmp = makeTmp();
  const cfgDir = makeTmp();
  try {
    writeFileSync(join(cfgDir, "goccia.toml"), 'compat-asi = true\n');
    writeFileSync(
      join(tmp, "bench.js"),
      microbenchScript([
        // No semicolons — proves --config-supplied ASI is in effect.
        'group("config-flag", () => {',
        '  bench("sum", () => 1 + 1)',
        "})",
      ]),
    );

    const proc = spawnSync(
      [resolve(BENCHRUNNER), join(tmp, "bench.js"), "--no-progress", `--config=${cfgDir}`],
      {
        stdout: "pipe",
        stderr: "pipe",
        env: { ...process.env, GOCCIA_BENCH_CALIBRATION_MS: "50", GOCCIA_BENCH_ROUNDS: "3" } as Record<string, string>,
        timeout: 60_000,
      },
    );
    if (proc.exitCode !== 0)
      throw new Error(`BenchmarkRunner --config exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (!proc.stdout.toString().includes("config-flag"))
      throw new Error(`BenchmarkRunner --config output should mention 'config-flag', got: ${proc.stdout.toString()}`);
  } finally {
    clean(tmp);
    clean(cfgDir);
  }
}

console.log("Virtual modules in goccia.json...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(
      join(tmp, "goccia.json"),
      JSON.stringify({
        "source-type": "module",
        modules: {
          "host:settings": { type: "json", content: { version: 3 } },
          "host:main": {
            content:
              'import settings from "host:settings"; export default settings.version;',
          },
        },
      }),
    );
    writeFileSync(
      join(tmp, "entry.js"),
      'import value from "host:main"; value;\n',
    );
    const out = runCwd(
      RUNNER,
      [join(tmp, "entry.js"), "--print"],
      tmp,
    );
    if (!containsLine(out.stdout, "3"))
      throw new Error(`Config virtual module expected 3, got: ${out.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("--modules manifests (JSON, JSON5, TOML, YAML, JavaScript, TypeScript)...");
{
  const tmp = makeTmp();
  try {
    const manifests = new Map<string, string>([
      ["modules.json", '{"host:manifest":{"content":"export default 23;"}}'],
      ["modules.json5", '{"host:manifest": {content: "export default 23;"}}'],
      ["modules.toml", '["host:manifest"]\ncontent = "export default 23;"\n'],
      ["modules.yaml", '"host:manifest":\n  content: "export default 23;"\n'],
      ["modules.js", 'export default {"host:manifest": {content: "export default 23;"}};\n'],
      ["modules.ts", 'export default {"host:manifest": {type: "typescript", content: "export default 23;"}};\n'],
    ]);
    writeFileSync(
      join(tmp, "entry.mjs"),
      'import value from "host:manifest"; value;\n',
    );
    for (const [name, content] of manifests) {
      const path = join(tmp, name);
      writeFileSync(path, content);
      const out = runCwd(
        RUNNER,
        [join(tmp, "entry.mjs"), "--print", "--modules", path],
        tmp,
      );
      if (!containsLine(out.stdout, "23"))
        throw new Error(`${name} virtual module manifest expected 23, got: ${out.combined}`);
    }
  } finally {
    clean(tmp);
  }
}

console.log("Executable manifests keep --deny-read in force...");
{
  const tmp = makeTmp();
  const projDir = join(tmp, "proj");
  const configDir = join(tmp, "configured");
  try {
    mkdirSync(projDir, { recursive: true });
    mkdirSync(configDir, { recursive: true });
    const outside = join(tmp, "outside.js");
    writeFileSync(outside, 'export const secret = "HOST-FILE-READ";\n');
    const manifestSource =
      'export default {"host:virtual": {content: "export default 31;"}};\n';
    writeFileSync(join(projDir, "modules.js"), manifestSource);
    writeFileSync(join(projDir, "modules.ts"), manifestSource);
    writeFileSync(join(configDir, "modules.js"), manifestSource);
    writeFileSync(
      join(configDir, "goccia.json"),
      JSON.stringify({ modules: "modules.js" }),
    );
    const hostImport =
      `import { secret } from ${JSON.stringify(outside)}; secret;\n`;
    const virtualImport = 'import value from "host:virtual"; value;\n';
    writeFileSync(join(projDir, "host.mjs"), hostImport);
    writeFileSync(join(projDir, "virtual.mjs"), virtualImport);
    writeFileSync(join(configDir, "host.mjs"), hostImport);
    writeFileSync(join(configDir, "virtual.mjs"), virtualImport);

    const cases = [
      { name: "JavaScript --modules", dir: projDir, args: ["--modules", join(projDir, "modules.js")] },
      { name: "TypeScript --modules", dir: projDir, args: ["--modules", join(projDir, "modules.ts")] },
    ];
    // A manifest the config names is read under the script's own set, so an
    // outright --deny-read refuses the manifest itself, before any import.
    for (const entry of ["host.mjs", "virtual.mjs"]) {
      const refused = runCwd(
        RUNNER,
        [join(configDir, entry), "--print", "--deny-read"],
        tmp,
        { expectFail: true },
      );
      if (refused.combined.includes("HOST-FILE-READ"))
        throw new Error(`config modules manifest re-enabled host filesystem loading: ${refused.combined}`);
      if (!refused.combined.includes("PermissionDenied: read: modules.js"))
        throw new Error(`config modules manifest should be refused under --deny-read: ${refused.combined}`);
    }
    for (const { name, dir, args } of cases) {
      const blocked = runCwd(
        RUNNER,
        [join(dir, "host.mjs"), "--print", "--deny-read", ...args],
        tmp,
        { expectFail: true },
      );
      if (blocked.combined.includes("HOST-FILE-READ"))
        throw new Error(`${name} manifest re-enabled host filesystem loading: ${blocked.combined}`);
      // --deny-read denies read outright, so the import is refused
      // with a PermissionDenied naming the specifier as written.
      if (!blocked.combined.includes(`PermissionDenied: read: ${outside}`))
        throw new Error(`${name} host import should be refused by the read capability: ${blocked.combined}`);

      const resolved = runCwd(
        RUNNER,
        [join(dir, "virtual.mjs"), "--print", "--deny-read", ...args],
        tmp,
      );
      if (!containsLine(resolved.stdout, "31"))
        throw new Error(`${name} manifest modules should resolve under --deny-read: ${resolved.combined}`);
    }

    // A JavaScript manifest runs host code. Under --deny-read it is
    // evaluated in an isolated loader, so a function it leaves on the global
    // object imports as the guest, not as the host that loaded the manifest.
    writeFileSync(
      join(projDir, "trampoline.js"),
      `globalThis.readLater = () => import(${JSON.stringify(outside)});\n` +
        manifestSource,
    );
    writeFileSync(
      join(projDir, "trampoline.mjs"),
      "const m = await readLater(); console.log(m.secret);\n",
    );
    const trampoline = runCwd(
      RUNNER,
      [
        join(projDir, "trampoline.mjs"),
        "--deny-read",
        "--modules",
        join(projDir, "trampoline.js"),
      ],
      tmp,
      { expectFail: true },
    );
    if (trampoline.combined.includes("HOST-FILE-READ"))
      throw new Error(`A manifest's global function imported as the host under --deny-read: ${trampoline.combined}`);
    if (!trampoline.combined.includes(`PermissionDenied: read: ${outside}`))
      throw new Error(`A manifest's global function import should be refused by the read capability: ${trampoline.combined}`);
    // Without the deny the manifest is evaluated in place, but a function
    // it leaves behind still runs later as guest code: its import() is a
    // guest read, refused without a grant and allowed with one.
    const inPlaceDenied = runCwd(
      RUNNER,
      [
        join(projDir, "trampoline.mjs"),
        "--modules",
        join(projDir, "trampoline.js"),
      ],
      tmp,
      { expectFail: true },
    );
    if (!inPlaceDenied.combined.includes(`PermissionDenied: read: ${outside}`))
      throw new Error(`A manifest function's later import is a guest read: ${inPlaceDenied.combined}`);
    const inPlace = runCwd(
      RUNNER,
      [
        join(projDir, "trampoline.mjs"),
        `--allow-read=${outside}`,
        "--modules",
        join(projDir, "trampoline.js"),
      ],
      tmp,
    );
    if (!containsLine(inPlace.stdout, "HOST-FILE-READ"))
      throw new Error(`A granted guest read from a manifest function succeeds: ${inPlace.combined}`);

    // The same holds for a --globals module: host code while it is enrolled,
    // but a function it exports runs later as guest code, so its import()
    // is a guest read the deny refuses.
    writeFileSync(
      join(projDir, "host-globals.js"),
      `export const readLater = () => import(${JSON.stringify(outside)});\n`,
    );
    const late = runCwd(
      RUNNER,
      [
        join(projDir, "trampoline.mjs"),
        "--deny-read",
        `--globals=${join(projDir, "host-globals.js")}`,
      ],
      tmp,
      { expectFail: true },
    );
    if (late.combined.includes("HOST-FILE-READ"))
      throw new Error(`A --globals function imported as the host under --deny-read: ${late.combined}`);
    if (!late.combined.includes(`PermissionDenied: read: ${outside}`))
      throw new Error(`A --globals function import should be refused by the read capability: ${late.combined}`);

    writeFileSync(
      join(projDir, "manifest.test.js"),
      [
        'import value from "host:virtual";',
        'test("manifest modules resolve", () => { expect(value).toBe(31); });',
        'test("host imports stay blocked", async () => {',
        `  await expect(import(${JSON.stringify(outside)})).rejects.toThrow();`,
        "});",
        "",
      ].join("\n"),
    );
    const out = runCwd(
      TESTRUNNER,
      [
        join(projDir, "manifest.test.js"),
        "--no-progress",
        "--deny-read",
        "--modules",
        join(projDir, "modules.js"),
      ],
      tmp,
    );
    if (!out.stdout.includes("Passed: 2"))
      throw new Error(`TestRunner manifest should keep --deny-read in force: ${out.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("A manifest's relative address is a module even with no file at that path...");
{
  const tmp = makeTmp();
  try {
    const directory = join(tmp, "real");
    const aliasParent = join(tmp, "links");
    const alias = join(aliasParent, "alias");
    mkdirSync(directory);
    mkdirSync(aliasParent);
    symlinkSync(directory, alias, process.platform === "win32" ? "junction" : "dir");
    const manifest = join(directory, "modules.mjs");
    const entry = join(directory, "entry.mjs");
    writeFileSync(
      manifest,
      `export default {
        "./nested/virt.js": {content: "export default 42;"},
        "./overlay.js": {content: "export default 17;"},
        "../neighbor.js": {content: "export default 23;"}
      };\n`,
    );
    writeFileSync(join(directory, "overlay.js"), 'export default -1;\n');
    const virtualAlias = JSON.stringify(join(alias, "nested", "virt.js"));
    const virtualUrl = JSON.stringify(pathToFileURL(join(realpathSync.native(directory), "nested", "virt.js")).href);
    writeFileSync(entry, [
      'import * as relative from "./nested/virt.js";',
      `import * as absolute from ${virtualAlias};`,
      `import value from ${JSON.stringify(join(alias, "overlay.js"))};`,
      'import neighbor from "../neighbor.js";',
      `const canonical = import.meta.resolve(${virtualAlias}) === ${virtualUrl};`,
      'console.log("virtual", relative === absolute, canonical, relative.default, value, neighbor);',
    ].join("\n"));
    for (const root of [directory, alias]) {
      const out = runCwd(RUNNER, [join(root, "entry.mjs"), "--modules", join(root, "modules.mjs")], tmp);
      if (!containsLine(out.stdout, "virtual true true 42 17 23") || !out.stderr.includes("shadows module"))
        throw new Error(`Virtual module aliases should share a record and shadow files: ${out.combined}`);
    }
  } finally {
    clean(tmp);
  }
}

console.log("Executable manifests cannot replace an already loaded module record...");
{
  const tmp = makeTmp();
  try {
    const manifest = join(tmp, "modules.mjs");
    const entry = join(tmp, "entry.mjs");
    writeFileSync(
      manifest,
      'export default {"./modules.mjs": {content: "export default 17;"}};\n',
    );
    writeFileSync(entry, 'import value from "./modules.mjs"; value;\n');
    const out = runCwd(
      RUNNER,
      [entry, "--print", "--modules", manifest],
      tmp,
      { expectFail: true },
    );
    if (out.exitCode === 0 || !out.combined.includes("cannot be replaced after it has been loaded"))
      throw new Error(`Loaded module replacement should be rejected: ${out.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Executable manifests inherit effective engine configuration...");
{
  const tmp = makeTmp();
  try {
    const manifest = join(tmp, "modules.mjs");
    const entry = join(tmp, "entry.mjs");
    writeFileSync(
      join(tmp, "goccia.json"),
      JSON.stringify({ "compat-function": true }),
    );
    writeFileSync(
      manifest,
      'function createModules() { return {"host:configured": {content: "export default 29;"}}; } export default createModules();\n',
    );
    writeFileSync(entry, 'import value from "host:configured"; value;\n');
    const out = runCwd(
      RUNNER,
      [entry, "--print", "--modules", manifest],
      tmp,
    );
    if (!containsLine(out.stdout, "29"))
      throw new Error(`Executable manifest did not inherit config: ${out.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Virtual module config precedence and inherited manifest origins...");
{
  const tmp = makeTmp();
  const baseDir = join(tmp, "base");
  const appDir = join(tmp, "app");
  try {
    mkdirSync(baseDir, { recursive: true });
    mkdirSync(appDir, { recursive: true });
    writeFileSync(
      join(tmp, "root.json"),
      JSON.stringify({
        modules: {
          "host:choice": { content: "export default 1;" },
        },
      }),
    );
    writeFileSync(
      join(baseDir, "goccia.json"),
      JSON.stringify({ modules: ["modules.json"] }),
    );
    writeFileSync(
      join(baseDir, "modules.json"),
      JSON.stringify({
        "host:inherited": { content: "export default 10;" },
      }),
    );
    writeFileSync(
      join(appDir, "goccia.json"),
      JSON.stringify({
        extends: "../base/goccia.json",
        module: "host:choice=export default 2;",
      }),
    );
    writeFileSync(
      join(appDir, "entry.mjs"),
      'import choice from "host:choice"; import inherited from "host:inherited"; choice + inherited;\n',
    );

    // base/goccia.json names modules.json beside itself: judged against the
    // config that names it, it needs no grant though it is outside app/.
    const perFile = runCwd(
      RUNNER,
      [join(appDir, "entry.mjs"), "--print", "--config", join(tmp, "root.json")],
      tmp,
    );
    if (!containsLine(perFile.stdout, "12"))
      throw new Error(`Per-file virtual module config should override root and retain inherited origins: ${perFile.combined}`);

    const cli = runCwd(
      RUNNER,
      [
        join(appDir, "entry.mjs"),
        "--print",
        "--config",
        join(tmp, "root.json"),
        "--module",
        "host:choice=export default 3;",
      ],
      tmp,
    );
    if (!containsLine(cli.stdout, "13"))
      throw new Error(`CLI virtual module config should override per-file and root config: ${cli.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Config extends: an empty modules or module list clears the virtual modules of the configs it extends...");
{
  const parent = makeTmp();
  const tmp = join(parent, "project");
  try {
    mkdirSync(join(tmp, "shared"), { recursive: true });
    mkdirSync(join(parent, "outside"));
    const manifest = JSON.stringify({ "host:manifest": { content: "export default 1;" } });
    writeFileSync(join(tmp, "shared", "m.json"), manifest);
    writeFileSync(join(parent, "outside", "m.json"), manifest);
    writeFileSync(
      join(tmp, "a.mjs"),
      'const found = [];\nfor (const name of ["manifest", "inline", "own"]) {\n' +
        "  try { await import(`host:${name}`); found.push(name); } catch {}\n}\n" +
        'console.log(`found=${found.join(" ")}`);\n',
    );
    const own = { modules: { "host:own": { content: "export default 1;" } } };
    const inline = { module: ["host:inline=export default 1;"] };
    const writeChain = (root: object, middle: object, base: object) => {
      writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ extends: "./middle.json", ...root }));
      writeFileSync(join(tmp, "middle.json"), JSON.stringify({ extends: "./shared/base.json", ...middle }));
      writeFileSync(join(tmp, "shared", "base.json"), JSON.stringify({ ...base, ...inline }));
    };
    const expectFound = (label: string, expected: string) => {
      const { stdout, combined } = runCwd(RUNNER, ["a.mjs"], tmp);
      if (!containsLine(stdout, `found=${expected}`))
        throw new Error(`${label}: expected the modules "${expected}", got: ${combined}`);
    };

    const cases: [label: string, root: object, middle: object, expected: string][] = [
      ["no config clears", {}, {}, "manifest inline"],
      ["the root config clears modules", { modules: [] }, {}, "inline"],
      ["a middle config clears modules", {}, { modules: [] }, "inline"],
      ["both clear modules", { modules: [] }, { modules: [] }, "inline"],
      ["the root config clears module", { module: [] }, {}, "manifest"],
      ["a middle config clears module", {}, { module: [] }, "manifest"],
      ["both clear module", { module: [] }, { module: [] }, "manifest"],
      ["one clears each key", { modules: [] }, { module: [] }, ""],
      ["a config nearer than the one that clears", own, { modules: [] }, "inline own"],
      ["a config the clearing one extends", { modules: [] }, own, "inline"],
      ["an empty map", { modules: {} }, { modules: {} }, "manifest inline"],
    ];
    const bases: [form: string, base: object][] = [
      ["a list of paths", { modules: ["./m.json"] }],
      ["a path", { modules: "./m.json" }],
      ["a map", { modules: JSON.parse(manifest) }],
    ];
    for (const [form, base] of bases)
      for (const [label, root, middle, expected] of cases) {
        writeChain(root, middle, base);
        expectFound(`${label}, the base's modules as ${form}`, expected);
      }

    writeChain({}, {}, { modules: "./m.json" });
    rmSync(join(tmp, "goccia.json"));
    writeFileSync(join(tmp, "goccia.toml"), 'extends = "./middle.json"\nmodules = []\nmodule = []\n');
    expectFound("a TOML config clears both", "");
    rmSync(join(tmp, "goccia.toml"));

    // A cleared manifest is not read, so no capability is asked for it.
    const outside = { modules: ["../../outside/m.json"] };
    writeChain({}, {}, outside);
    const denied = runCwd(RUNNER, ["a.mjs"], tmp, { expectFail: true });
    if (!denied.combined.includes("PermissionDenied: read: ../../outside/m.json"))
      throw new Error(`A manifest outside the project needs a read grant, got: ${denied.combined}`);
    writeChain({ modules: [] }, {}, outside);
    runCwd(RUNNER, ["--audit-log=audit.jsonl", "a.mjs"], tmp);
    const audited = readFileSync(join(tmp, "audit.jsonl"), "utf8");
    if (audited.includes("m.json")) throw new Error(`A cleared manifest was judged: ${audited}`);
    writeChain({}, { modules: [] }, { modules: ["./missing.json"] });
    expectFound("a cleared manifest that does not exist", "inline");

    // A file's own config clears what it extends, and the root config's modules stay.
    mkdirSync(join(tmp, "sub"));
    writeFileSync(join(tmp, "goccia.json"), JSON.stringify(own));
    writeFileSync(join(tmp, "shared", "base.json"), JSON.stringify({ modules: ["./m.json"], ...inline }));
    writeFileSync(join(tmp, "sub", "goccia.json"), '{"extends": "../shared/base.json", "modules": []}\n');
    writeFileSync(join(tmp, "sub", "a.mjs"), readFileSync(join(tmp, "a.mjs")));
    const perFile = runCwd(RUNNER, ["--config=goccia.json", join("sub", "a.mjs")], tmp);
    if (!containsLine(perFile.stdout, "found=inline own"))
      throw new Error(`A per-file config should clear only what it extends, got: ${perFile.combined}`);

    // Nothing opens these pipes, so a hang here is the failure (Windows has no named pipe files).
    if (process.platform !== "win32") {
      const pipe = join(tmp, "shared", "pipe.json");
      const made = spawnSync(["mkfifo", pipe], { stdout: "pipe", stderr: "pipe" });
      if (made.exitCode !== 0) throw new Error(`mkfifo ${pipe} failed: ${made.stderr.toString()}`);
      writeFileSync(join(tmp, "b.mjs"), readFileSync(join(tmp, "a.mjs")));
      writeChain({}, {}, { modules: ["./pipe.json"] });
      // Only an empty array clears: with any other value the engine reads the base's manifest. The last of two equal
      // keys is the config's value.
      const keeping = [
        "",
        '"modules": {}',
        '"modules": {"": []}',
        '"modules": ""',
        '"modules": [""]',
        '"modules": [], "modules": {}',
      ];
      for (const modules of keeping) {
        writeFileSync(join(tmp, "goccia.json"), `{${[`"extends": "./middle.json"`, modules].filter(Boolean).join(", ")}}\n`);
        const refused = runCwd(RUNNER, ["a.mjs", "b.mjs"], tmp, { expectFail: true });
        if (!refused.combined.includes("pipe.json\" is not a regular file"))
          throw new Error(`With ${modules || "no modules"}, a base's pipe should be refused for two files, got: ${refused.combined}`);
      }
      const expectCleared = (label: string) => {
        const ran = runCwd(RUNNER, ["a.mjs", "b.mjs"], tmp);
        if (ran.stdout.split(/\r?\n/).filter((line) => line === "found=inline").length !== 2)
          throw new Error(`A pipe cleared by ${label} should be neither refused nor read, got: ${ran.combined}`);
      };
      writeFileSync(join(tmp, "goccia.json"), '{"extends": "./middle.json", "modules": ["./own.json"], "modules": []}\n');
      expectCleared("the last of two equal keys");
      writeChain({}, { modules: [] }, { modules: ["./pipe.json"] });
      expectCleared("the middle config");
    }
  } finally {
    clean(parent);
  }
}

console.log("Virtual modules win filesystem collisions with a warning...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(
      join(tmp, "goccia.json"),
      JSON.stringify({
        imports: { "virtual-dep": "./dep.js" },
        modules: {
          "./dep.js": { content: "export default 2;" },
        },
      }),
    );
    writeFileSync(join(tmp, "dep.js"), "export default 1;\n");
    writeFileSync(
      join(tmp, "entry.mjs"),
      'import value from "virtual-dep"; value;\n',
    );
    const out = runCwd(
      RUNNER,
      [join(tmp, "entry.mjs"), "--print"],
      tmp,
    );
    if (!containsLine(out.stdout, "2"))
      throw new Error(`Virtual module should win filesystem collision: ${out.combined}`);
    if (!out.stderr.includes("shadows module"))
      throw new Error(`Virtual/filesystem collision should warn: ${out.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Config globals module that throws is located as --globals locates it...");
{
  // A globals module a config names runs in an engine of its own. That engine
  // runs it on the script's kind of executor, so its throw reports the same
  // diagnostic as the same module passed with --globals (#1494 item 8).
  // Resolved, because config discovery reports the canonical path: on macOS
  // the temp directory sits under the /var -> /private/var symlink.
  const tmp = realpathSync.native(makeTmp());
  try {
    // Sibling directories, so the --globals run discovers no config.
    const cfgDir = join(tmp, "cfg");
    const cliDir = join(tmp, "cli");
    mkdirSync(cfgDir);
    mkdirSync(cliDir);
    const globalsPath = join(cfgDir, "g.js");
    writeFileSync(globalsPath, "const a = 1;\nnull.y;\n");
    writeFileSync(join(cfgDir, "main.js"), 'console.log("ran");\n');
    writeFileSync(join(cliDir, "main.js"), 'console.log("ran");\n');
    writeFileSync(join(cfgDir, "goccia.json"), JSON.stringify({ globals: "./g.js" }));
    const header = "TypeError: Cannot read properties of null (reading 'y')";
    const fromConfig = runCwd(RUNNER, ["main.js"], cfgDir, {
      expectFail: true,
    });
    const fromCli = runCwd(
      RUNNER,
      ["main.js", `--globals=${globalsPath}`],
      cliDir,
      { expectFail: true },
    );
    if (!fromConfig.combined.includes(header))
      throw new Error(`Config globals throw should report ${header}: ${fromConfig.combined}`);
    if (fromConfig.combined.includes("ran") || fromCli.combined.includes("ran"))
      throw new Error(`A throwing globals module must stop the run: ${fromConfig.combined}${fromCli.combined}`);
    if (fromConfig.stderr !== fromCli.stderr || fromConfig.stdout !== fromCli.stdout)
      throw new Error(
        `Config globals throw should match the --globals form.\nconfig:\n${fromConfig.combined}\n--globals:\n${fromCli.combined}`,
      );
    // A top-level throw is located at the property whose read failed
    // (ADR 0135).
    if (!fromConfig.combined.includes(`--> ${globalsPath}:2:6`))
      throw new Error(`Config globals throw should be located at g.js:2:6: ${fromConfig.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("\nAll test-cli-config.ts tests passed.");
