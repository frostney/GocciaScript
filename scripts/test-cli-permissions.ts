#!/usr/bin/env bun
/**
 * test-cli-permissions.ts
 *
 * The ADR 0122 command-line surface across the Goccia binaries: the
 * --allow-<cap> / --deny-<cap> grammar, the removed flags and config keys and
 * their replacements, what each binary honors, the deny-by-default profile,
 * config permissions blocks and the trust they need, and the --max-* limits
 * with units.
 *
 * Every run gets a private HOME (and no XDG_CONFIG_HOME or APPDATA), so the
 * per-user trust store is never the developer's own; trust tests also name a
 * store explicitly with --trust-store.
 */

import {
  cpSync,
  existsSync,
  mkdirSync,
  readFileSync,
  realpathSync,
  renameSync,
  rmdirSync,
  rmSync,
  symlinkSync,
  unlinkSync,
  writeFileSync,
} from "fs";
import { createHash } from "crypto";
import { basename, join, resolve } from "path";
import {
  BARE,
  BENCHRUNNER,
  BUNDLER,
  RUNNER,
  REPL,
  TEST262RUNNER,
  TESTRUNNER,
} from "./test-cli/binaries";
import {
  ASCII_LOCALE,
  LATIN1_LOCALE,
  LATIN9_LOCALE,
  UTF8_LOCALE,
  MALFORMED_PATH,
} from "./test-cli/host-paths";
import { makeTmpFactory, clean } from "./test-cli/tmpdir";
import { recordSpawned, spawnSync } from "./test-cli/spawn";

// Resolved, so expected paths match what the binaries report: macOS's
// /var is /private/var, and Windows expands 8.3 short names.
const makeTmpUnresolved = makeTmpFactory("goccia-permissions-");
const makeTmp = (): string => realpathSync.native(makeTmpUnresolved());
const isWindows = process.platform === "win32";

/** Removes a symbolic link itself; Bun's rmSync fails on a Windows directory link. */
function removeLink(path: string): void {
  if (isWindows) rmdirSync(path);
  else unlinkSync(path);
}

type RunResult = { exitCode: number; stdout: string; stderr: string; combined: string };

const privateHome = makeTmp();
const isolatedEnv: Record<string, string> = {};
for (const [key, value] of Object.entries(process.env))
  if (value !== undefined && key !== "XDG_CONFIG_HOME" && key !== "APPDATA") isolatedEnv[key] = value;
isolatedEnv.HOME = privateHome;
isolatedEnv.USERPROFILE = privateHome;

function run(
  binary: string,
  args: string[],
  options: { cwd?: string; stdin?: string; env?: Record<string, string> } = {},
): RunResult {
  const proc = spawnSync([resolve(binary), ...args], {
    cwd: options.cwd,
    env: options.env ? { ...isolatedEnv, ...options.env } : isolatedEnv,
    stdin: options.stdin === undefined ? "ignore" : Buffer.from(options.stdin),
    stdout: "pipe",
    stderr: "pipe",
    timeout: 60_000,
  });
  // Windows consoles end lines with CRLF; compare lines as LF.
  const stdout = proc.stdout.toString().replace(/\r\n/g, "\n");
  const stderr = proc.stderr.toString().replace(/\r\n/g, "\n");
  return { exitCode: proc.exitCode ?? -1, stdout, stderr, combined: stdout + stderr };
}

async function runAsync(binary: string, args: string[], cwd?: string): Promise<RunResult> {
  const command = [resolve(binary), ...args];
  const proc = Bun.spawn(command, {
    cwd,
    env: isolatedEnv,
    stdin: "ignore",
    stdout: "pipe",
    stderr: "pipe",
  });
  const [stdout, stderr, exitCode] = await Promise.all([
    new Response(proc.stdout).text(),
    new Response(proc.stderr).text(),
    proc.exited,
  ]);
  recordSpawned(command, proc, stdout, stderr);
  return { exitCode, stdout, stderr, combined: stdout + stderr };
}

function expectExit(result: RunResult, code: number, label: string): void {
  if (result.exitCode !== code)
    throw new Error(`${label}: expected exit ${code}, got ${result.exitCode}\n${result.combined}`);
}

function expectIncludes(text: string, expected: string, label: string): void {
  if (!text.includes(expected)) throw new Error(`${label}: expected output to contain ${JSON.stringify(expected)}, got:\n${text}`);
}

function expectExcludes(text: string, unexpected: string, label: string): void {
  if (text.includes(unexpected)) throw new Error(`${label}: output should not contain ${JSON.stringify(unexpected)}, got:\n${text}`);
}

function expectLines(result: RunResult, lines: string[], label: string): void {
  const printed = result.stdout.split(/\r?\n/);
  for (const line of lines)
    if (!printed.includes(line)) throw new Error(`${label}: expected the line ${JSON.stringify(line)}, got:\n${result.combined}`);
}

const REMOVED = "was removed in GocciaScript 0.14.0";

// Binaries built on the shared application, with a positional argument that
// lets each reach option validation without doing any work first.
const ENGINE_BINARIES: { name: string; binary: string; args: string[] }[] = [
  { name: "GocciaRunner", binary: RUNNER, args: ["missing.js"] },
  { name: "GocciaTestRunner", binary: TESTRUNNER, args: ["missing.js"] },
  { name: "GocciaBenchmarkRunner", binary: BENCHRUNNER, args: ["missing.js"] },
  { name: "GocciaBundler", binary: BUNDLER, args: ["missing.js"] },
  { name: "GocciaREPL", binary: REPL, args: [] },
  { name: "GocciaRunner sandbox mode", binary: RUNNER, args: ["--sandbox", "missing.js"] },
];

// -- Removed flags --------------------------------------------------------------

console.log("Removed flags exit 2 and name their replacement...");
{
  const removedFlags: [string, string][] = [
    ["--allowed-host=example.com", "--allowed-host was removed in GocciaScript 0.14.0; use --allow-net=<host>[,<host>...] instead"],
    ["--fetch-deny-private-ranges", "--fetch-deny-private-ranges was removed in GocciaScript 0.14.0; private ranges are denied by default; allow them with --allow-net=private, or refuse them outright with --deny-net=private"],
    ["--fetch-max-response-bytes=10", "--fetch-max-response-bytes was removed in GocciaScript 0.14.0; use --max-fetch-bytes instead (units: 1MiB)"],
    ["--unsafe-ffi", "--unsafe-ffi was removed in GocciaScript 0.14.0; use --allow-ffi[=<library>,...] instead"],
    ["--allow-node-modules", "--allow-node-modules was removed in GocciaScript 0.14.0; use --allow-import=node_modules[=<dir>] instead"],
    ["--allow-node-modules=./vendor", "--allow-node-modules was removed in GocciaScript 0.14.0; use --allow-import=node_modules[=<dir>] instead"],
    ["--no-host-filesystem", "--no-host-filesystem was removed in GocciaScript 0.14.0; host reads are denied by default; use --deny-read to also refuse imports from the project"],
    ["--stack-size=100", "--stack-size was removed in GocciaScript 0.14.0; use --max-stack instead"],
  ];
  for (const { name, binary, args } of ENGINE_BINARIES) {
    for (const [flag, message] of removedFlags) {
      const result = run(binary, [flag, ...args]);
      expectExit(result, 2, `${name} ${flag}`);
      expectIncludes(result.stderr, `Error: ${message}`, `${name} ${flag}`);
    }
  }

  const sandboxFlags: [string, string][] = [
    ["--fs-quota-bytes=1024", "--fs-quota-bytes was removed in GocciaScript 0.14.0; use --max-fs-bytes instead (units: 16MiB)"],
    ["--fs-node-limit=10", "--fs-node-limit was removed in GocciaScript 0.14.0; use --max-fs-nodes instead"],
  ];
  for (const [flag, message] of sandboxFlags) {
    const result = run(RUNNER, [flag, "--sandbox", "missing.js"]);
    expectExit(result, 2, `GocciaRunner ${flag}`);
    expectIncludes(result.stderr, `Error: ${message}`, `GocciaRunner ${flag}`);
  }

  const bare = run(BARE, ["--stack-size=100", "missing.js"]);
  expectExit(bare, 2, "GocciaScriptLoaderBare --stack-size");
  expectIncludes(bare.stderr, "Error: --stack-size was removed in GocciaScript 0.14.0; use --max-stack instead", "Bare --stack-size");

  const test262 = run(TEST262RUNNER, ["--timeout-ms=50"]);
  expectExit(test262, 2, "GocciaTest262Runner --timeout-ms");
  // An invalid value is exit 1 there as everywhere else; only usage errors
  // exit 2.
  for (const [flag, message] of [
    ["--timeout=5x", "Invalid value for --timeout: 5x"],
    ["--max-memory=64MB", '"MB" is ambiguous'],
    ["--jobs=many", "--jobs requires a non-negative integer"],
  ] as const) {
    const invalid = run(TEST262RUNNER, [flag]);
    expectExit(invalid, 1, `GocciaTest262Runner ${flag}`);
    expectIncludes(invalid.stderr, message, `GocciaTest262Runner ${flag}`);
  }
  expectIncludes(test262.stderr, "Error: --timeout-ms was removed in GocciaScript 0.14.0; use --timeout instead (units: 20s)", "Test262 --timeout-ms");

  // Argument problems keep the convention; a failure of the run itself (here,
  // a report it cannot write) exits 1, not 2.
  {
    const tmp = makeTmp();
    try {
      const suite = join(tmp, "suite");
      mkdirSync(join(suite, "harness"), { recursive: true });
      mkdirSync(join(suite, "test", "built-ins"), { recursive: true });
      writeFileSync(join(suite, "harness", "sta.js"), "");
      writeFileSync(join(suite, "harness", "assert.js"), "");
      writeFileSync(join(suite, "test", "built-ins", "ok.js"), "1;\n");
      const base = ["--suite-dir", suite, "--categories", "built-ins", "--jobs=1"];
      const cases: [string[], string, number][] = [
        [["--jobs"], "--jobs requires a value", 2],
        [["--suite-dir="], "--suite-dir requires a value", 2],
        [["--bogus"], "Unknown argument: --bogus", 2],
        [[], "--suite-dir is required", 2],
        [[...base, "--shard-index=0"], "--shard-index and --shard-count must be provided together", 2],
        [[...base, "--shard-index=2", "--shard-count=2"], "--shard-index must be less than --shard-count", 1],
        [["--suite-dir", join(tmp, "missing")], "test262 test directory not found under", 1],
        // The output path is a directory, so the report cannot be written.
        [[...base, "--output", suite], "Error: ", 1],
      ];
      // The runner finds its harness relative to the repository root.
      for (const [args, message, code] of cases) {
        const result = run(TEST262RUNNER, args);
        expectExit(result, code, `GocciaTest262Runner ${args.join(" ")}`);
        expectIncludes(result.stderr, message, `GocciaTest262Runner ${args.join(" ")}`);
      }
      expectExit(run(TEST262RUNNER, [...base, "--output", join(tmp, "report.json")]), 0, "GocciaTest262Runner with a writable report");
    } finally {
      clean(tmp);
    }
  }

  // Removed flags stay out of --help.
  const help = run(RUNNER, ["--help"]);
  expectExit(help, 0, "Loader --help");
  for (const [flag] of removedFlags) expectExcludes(help.stdout, flag.split("=")[0] + " ", "Loader --help");
}

// -- Removed --mode (0.15.0) ------------------------------------------------------

console.log("Removed --mode exits 2 on every binary: bytecode is the only execution mode...");
{
  const MODE_REMOVED =
    "--mode was removed in GocciaScript 0.15.0; bytecode is the only execution mode, so drop the option";
  const modeFlags = ["--mode=bytecode", "--mode=interpreted", "--mode"];
  for (const { name, binary, args } of ENGINE_BINARIES) {
    for (const flag of modeFlags) {
      const result = run(binary, [flag, ...args]);
      expectExit(result, 2, `${name} ${flag}`);
      expectIncludes(result.stderr, `Error: ${MODE_REMOVED}`, `${name} ${flag}`);
    }
  }
  // The hand-parsed binaries reject it the same way.
  for (const flag of modeFlags) {
    const bare = run(BARE, [flag, "missing.js"]);
    expectExit(bare, 2, `GocciaScriptLoaderBare ${flag}`);
    expectIncludes(bare.stderr, `Error: ${MODE_REMOVED}`, `GocciaScriptLoaderBare ${flag}`);
    const test262 = run(TEST262RUNNER, [flag]);
    expectExit(test262, 2, `GocciaTest262Runner ${flag}`);
    expectIncludes(test262.stderr, `Error: ${MODE_REMOVED}`, `GocciaTest262Runner ${flag}`);
  }

  for (const binary of [RUNNER, BARE]) {
    const help = run(binary, ["--help"]);
    expectExit(help, 0, `${binary} --help`);
    expectExcludes(help.stdout, "--mode", `${binary} --help`);
  }

  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;\n");
    const configPath = join(tmp, "goccia.json");
    const keyRemoved =
      '"mode" was removed in GocciaScript 0.15.0; bytecode is the only execution mode, so drop the key';
    for (const value of ["bytecode", "interpreted"]) {
      writeFileSync(configPath, JSON.stringify({ mode: value }) + "\n");
      for (const binary of [RUNNER, TESTRUNNER, BENCHRUNNER]) {
        const result = run(binary, ["main.js"], { cwd: tmp });
        expectExit(result, 2, `${binary} config "mode": "${value}"`);
        expectIncludes(result.combined, `${configPath}: ${keyRemoved}`, `${binary} config "mode": "${value}"`);
      }
    }
    rmSync(configPath);

    // The test runner's report and its test globals no longer carry a mode.
    writeFileSync(join(tmp, "mode.test.js"), [
      'test("no execution-mode global", () => {',
      '  expect(typeof __gocciaTestRunnerMode).toBe("undefined");',
      "});",
      "",
    ].join("\n"));
    const reportPath = join(tmp, "report.json");
    const tests = run(TESTRUNNER, ["mode.test.js", "--no-progress", `--output=${reportPath}`], { cwd: tmp });
    expectExit(tests, 0, "TestRunner without a mode global");
    const report = JSON.parse(readFileSync(reportPath, "utf8"));
    if (report.passed !== 1) throw new Error(`TestRunner mode-global probe should pass 1 test, got: ${JSON.stringify(report)}`);
    if (Object.hasOwn(report, "mode")) throw new Error(`TestRunner JSON output still has a "mode" key: ${JSON.stringify(report.mode)}`);
  } finally {
    clean(tmp);
  }
}

// -- Removed and command-line-only config keys ----------------------------------

console.log("Removed and command-line-only config keys exit 2...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;\n");
    const cases: [string, string][] = [
      ['{"allowed-hosts": ["example.com"]}', `"allowed-hosts" ${REMOVED}; use "permissions": { "allow-net": [...] } instead`],
      ['{"unsafe-ffi": true}', `"unsafe-ffi" ${REMOVED}; use "permissions": { "allow-ffi": true } instead`],
      ['{"allow-node-modules": true}', `"allow-node-modules" ${REMOVED}; use "permissions": { "allow-import": ["node_modules"] } instead`],
      ['{"no-host-filesystem": true}', `"no-host-filesystem" ${REMOVED}; use "permissions": { "deny-read": true } instead`],
      ['{"fetch-deny-private-ranges": true}', `"fetch-deny-private-ranges" ${REMOVED}; private ranges are denied by default; allow them with "permissions": { "allow-net": ["private"] }, or refuse them outright with "permissions": { "deny-net": ["private"] }`],
      ['{"fetch-max-response-bytes": 10}', `"fetch-max-response-bytes" ${REMOVED}; use "max-fetch-bytes" instead`],
      ['{"stack-size": 100}', `"stack-size" ${REMOVED}; use "max-stack" instead`],
      ['{"allow-net": ["example.com"]}', `"allow-net" can only be given on the command line; declare it in the config's "permissions" object instead`],
      ['{"deny-read": true}', `"deny-read" can only be given on the command line`],
    ];
    const configPath = join(tmp, "goccia.json");
    for (const [config, message] of cases) {
      writeFileSync(configPath, config + "\n");
      for (const binary of [RUNNER, TESTRUNNER]) {
        const result = run(binary, ["main.js"], { cwd: tmp });
        expectExit(result, 2, `${binary} config ${config}`);
        expectIncludes(result.combined, `${configPath}: ${message}`, `${binary} config ${config}`);
      }
    }

    // A per-file config below the root config is checked too.
    writeFileSync(configPath, "{}\n");
    mkdirSync(join(tmp, "sub"));
    writeFileSync(join(tmp, "sub", "goccia.json"), '{"unsafe-ffi": true}\n');
    writeFileSync(join(tmp, "sub", "a.js"), "1;\n");
    const nested = run(RUNNER, [join("sub", "a.js")], { cwd: tmp });
    expectIncludes(nested.combined, `${join(tmp, "sub", "goccia.json")}: "unsafe-ffi" ${REMOVED}`, "per-file removed key");

    // A config flag must be exactly true or false.
    writeFileSync(configPath, '{"compat-asi": "yes"}\n');
    const flagValue = run(RUNNER, ["main.js"], { cwd: tmp });
    expectExit(flagValue, 1, "config flag value");
    expectIncludes(flagValue.combined, `${configPath}: "compat-asi" must be true or false, got "yes"`, "config flag value");

    // A flag in config is exactly a boolean; a scalar option takes one value.
    const valueCases: [string, string][] = [
      ['{"compat-var": null}', '"compat-var" must be true or false, got null'],
      ['{"compat-var": "true"}', '"compat-var" must be true or false, got "true"'],
      ['{"max-stack": [1]}', '"max-stack" must be a single value, not an array'],
      ['{"max-memory": 100000000000000000000}', `Invalid value for "max-memory" in ${configPath}: 100000000000000000000 (value is too large)`],
      ['{"max-memory": 1e20}', `Invalid value for "max-memory" in ${configPath}: 1e20 (value is too large)`],
      ['{"max-memory": 1.5}', `Invalid value for "max-memory" in ${configPath}: 1.5 (use a whole number`],
      ['{"extends": {"path": "base.json"}}', `${configPath}: "extends" must be a path`],
      ['{"extends": 1}', `${configPath}: "extends" must be a path`],
      ['{"max-memory": "64MB"}', `Invalid value for "max-memory" in ${configPath}: 64MB ("MB" is ambiguous`],
      ['{"permissions": {"allow-net": [""]}}', `${configPath}: "permissions.allow-net" has an empty scope`],
    ];
    for (const [config, message] of valueCases) {
      writeFileSync(configPath, config + "\n");
      const result = run(RUNNER, ["main.js"], { cwd: tmp });
      expectExit(result, 1, `config ${config}`);
      expectIncludes(result.combined, message, `config ${config}`);
    }
    writeFileSync(join(tmp, "goccia.toml"), 'compat-var = "true"\n');
    const tomlString = run(RUNNER, ["main.js"], { cwd: tmp });
    expectExit(tomlString, 1, "TOML string flag");
    rmSync(join(tmp, "goccia.toml"));
    // A number reads the same in every format: an exact whole number is
    // accepted whatever its spelling, anything else is an invalid value.
    rmSync(configPath);
    for (const [name, text] of [
      ["goccia.json", '{"max-memory": 1e8}'],
      ["goccia.json5", "{ 'max-memory': 1e8 }"],
      ["goccia.toml", "max-memory = 1e8\n"],
    ] as const) {
      writeFileSync(join(tmp, name), text);
      const accepted = run(RUNNER, ["main.js"], { cwd: tmp });
      expectExit(accepted, 0, `${name} whole-number exponent`);
      rmSync(join(tmp, name));
    }
    for (const [name, text] of [
      ["goccia.json5", "{ 'max-memory': 1e20 }"],
      ["goccia.toml", "max-memory = 1e20\n"],
    ] as const) {
      writeFileSync(join(tmp, name), text);
      const tooLarge = run(RUNNER, ["main.js"], { cwd: tmp });
      expectExit(tooLarge, 1, `${name} oversized number`);
      expectIncludes(tooLarge.combined, "(value is too large)", `${name} oversized number`);
      rmSync(join(tmp, name));
    }
    writeFileSync(configPath, "{}\n");
    writeFileSync(join(tmp, "goccia.toml"), '[extends]\npath = "base.toml"\n');
    const tomlExtends = run(RUNNER, ["main.js"], { cwd: tmp });
    expectExit(tomlExtends, 1, "TOML extends table");
    expectIncludes(tomlExtends.combined, '"extends" must be a path', "TOML extends table");
    rmSync(join(tmp, "goccia.toml"));
    writeFileSync(join(tmp, "goccia.json5"), "{ extends: 1 }\n");
    const json5Extends = run(RUNNER, ["main.js"], { cwd: tmp });
    expectExit(json5Extends, 1, "JSON5 extends number");
    expectIncludes(json5Extends.combined, '"extends" must be a path', "JSON5 extends number");
    rmSync(join(tmp, "goccia.json5"));

    // An unknown permission is a usage error naming the valid keys.
    writeFileSync(configPath, '{"permissions": {"deny-nett": true}}\n');
    const typo = run(RUNNER, ["main.js"], { cwd: tmp });
    expectExit(typo, 2, "unknown permission");
    expectIncludes(typo.combined, `${configPath}: unknown permission "deny-nett" (valid: allow-read, allow-net, allow-ffi, allow-import, deny-read, deny-net, deny-ffi, deny-import)`, "unknown permission");
  } finally {
    clean(tmp);
  }
}

// -- Flag values -----------------------------------------------------------------

console.log("Boolean flags reject values; scope lists validate...");
{
  for (const flag of ["--compat-asi=false", "--compat-asi=", "--strict-types=true"]) {
    const result = run(RUNNER, [flag, "missing.js"]);
    expectExit(result, 2, flag);
    expectIncludes(result.stderr, "does not take a value", flag);
  }
  const noScope = run(RUNNER, ["--allow-import", "missing.js"]);
  expectExit(noScope, 2, "--allow-import");
  expectIncludes(noScope.stderr, "--allow-import needs a scope: node_modules[=<dir>], github, github:<owner>, or github:<owner>/<repo>", "--allow-import");
  const cases: [string[], string][] = [
    [["--allow-net="], '--allow-net= has an empty scope list; omit "=" to allow every public host'],
    [["--allow-read=a,,b"], "Empty scope in --allow-read=a,,b"],
    [["--allow-net=http://x"], 'Invalid scope for --allow-net: "http://x" (use host, host:port, *.domain, an IP, a CIDR range, or private)'],
    // a label that starts with a combining mark: UTS #46 ToASCII refuses it (ADR 0221)
    [["--deny-net=\u0300x.example"], 'Invalid scope for --deny-net: "\u0300x.example" (use host, host:port, *.domain, an IP, a CIDR range, or private)'],
    [["--timeout=5h"], "Invalid value for --timeout: 5h (use a duration such as 500ms, 5s, or 2m, or plain milliseconds)"],
    [["--max-memory=64MB"], 'Invalid value for --max-memory: 64MB ("MB" is ambiguous; use KiB, MiB, or GiB, or a plain byte count)'],
    [["--max-stack=-1"], "Invalid value for --max-stack: -1 (use a non-negative whole number)"],
  ];
  for (const [args, message] of cases) {
    const result = run(RUNNER, [...args, "missing.js"]);
    expectExit(result, 1, args.join(" "));
    expectIncludes(result.combined, message, args.join(" "));
  }
}

console.log("A net scope written in Unicode matches the host's ToASCII form...");
{
  const tmp = makeTmp();
  try {
    // .invalid names are answered as never resolving without a DNS lookup, so an allowed request fails to resolve
    // and a refused one is PermissionDenied (ADR 0221)
    writeFileSync(join(tmp, "main.js"), [
      'for (const url of ["http://xn--bcher-kva.invalid/", "http://a.xn--strae-oqa.invalid/", "http://z\u00fcrich.invalid/"]) {',
      "  try { await fetch(url); } catch (e) { console.log(e.name, e.message); }",
      "}",
      "",
    ].join("\n"));
    const result = run(RUNNER, ["--allow-net=b\u00fccher.invalid,*.stra\u00dfe.invalid,*.invalid",
      "--deny-net=xn--zrich-kva.invalid", "main.js"], { cwd: tmp });
    expectExit(result, 0, "Unicode net scopes");
    expectIncludes(result.stdout, "TypeError Failed to resolve host: xn--bcher-kva.invalid", "Unicode allow");
    expectIncludes(result.stdout, "TypeError Failed to resolve host: a.xn--strae-oqa.invalid", "Unicode wildcard allow");
    expectIncludes(result.stdout, "PermissionDenied net: xn--zrich-kva.invalid", "ASCII deny of a Unicode request");
  } finally {
    clean(tmp);
  }
}

// -- What each binary honors -----------------------------------------------------

console.log("Unsupported capabilities and limits are rejected on the command line...");
{
  const rejected: [string, string[], string][] = [
    [BUNDLER, ["--allow-read", "missing.js"], "GocciaBundler cannot grant read; it supports no capability flags. Remove --allow-read."],
    [BUNDLER, ["--timeout=5s", "missing.js"], "GocciaBundler does not support --timeout. Remove it."],
    [BUNDLER, ["--max-memory=64MiB", "missing.js"], "GocciaBundler does not support --max-memory. Remove it."],
    [RUNNER, ["--sandbox", "--allow-read", "missing.js"], "--allow-read cannot be used in sandbox mode (enabled by --sandbox): the sandbox has no host filesystem; copy inputs with --copy"],
    [RUNNER, ["--sandbox", "--allow-ffi", "missing.js"], "--allow-ffi cannot be used in sandbox mode (enabled by --sandbox): the sandbox has no host filesystem; copy inputs with --copy"],
    [RUNNER, ["--sandbox", "--allow-import=node_modules", "missing.js"], "--allow-import cannot be used in sandbox mode (enabled by --sandbox): the sandbox has no host filesystem; copy inputs with --copy"],
    [BARE, ["--allow-net=example.com", "missing.js"], "GocciaScriptLoaderBare cannot grant net; it supports no capability flags. Remove --allow-net."],
    [TEST262RUNNER, ["--allow-read"], "GocciaTest262Runner cannot grant read; it supports no capability flags. Remove --allow-read."],
  ];
  for (const [binary, args, message] of rejected) {
    const result = run(binary, args);
    expectExit(result, 2, `${binary} ${args.join(" ")}`);
    expectIncludes(result.stderr, `Error: ${message}`, `${binary} ${args.join(" ")}`);
  }

  // A deny is always accepted.
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "const x = 1;\n");
    const bundle = run(BUNDLER, ["--deny-read", "main.js"], { cwd: tmp });
    expectExit(bundle, 0, "Bundler --deny-read");
    const bare = run(BARE, ["--deny-net", "main.js"], { cwd: tmp });
    expectExit(bare, 0, "Bare --deny-net");
  } finally {
    clean(tmp);
  }

  // Help advertises only what the binary honors. GocciaRunner's host mode
  // grants every capability; its help says which ones sandbox mode keeps.
  const runnerHelp = run(RUNNER, ["--help"]).stdout;
  expectIncludes(runnerHelp, "--max-fs-bytes", "Runner --help");
  expectIncludes(runnerHelp, "Only --allow-net applies; --allow-read, --allow-import and --allow-ffi are errors.", "Runner --help sandbox note");
  for (const flag of ["--allow-read", "--allow-net", "--allow-ffi", "--allow-import", "--deny-read", "--max-stack", "--max-fetch-bytes"])
    expectIncludes(runnerHelp, flag, "Runner --help");
  const bundlerHelp = run(BUNDLER, ["--help"]).stdout;
  expectExcludes(bundlerHelp, "--allow-", "Bundler --help");
  expectExcludes(bundlerHelp, "--timeout", "Bundler --help");
}

console.log("Binaries with their own parser follow the same grammar...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "print(1);\n");
    // Malformed deny flags fail exactly as on the shared-application binaries.
    const malformed: [string, string, number][] = [
      ["--deny-import", "--deny-import needs a scope: node_modules[=<dir>], github, github:<owner>, or github:<owner>/<repo>", 2],
      ["--deny-net=", "--deny-net= has an empty scope list", 1],
      ["--deny-read=a,,b", "Empty scope in --deny-read=a,,b", 1],
      ["--deny-net=http://x", 'Invalid scope for --deny-net: "http://x"', 1],
    ];
    for (const [flag, message, code] of malformed) {
      for (const [binary, args] of [[BARE, [flag, "main.js"]], [TEST262RUNNER, [flag]], [RUNNER, [flag, "main.js"]]] as const) {
        const result = run(binary, [...args], { cwd: tmp });
        expectExit(result, code, `${binary} ${flag}`);
        expectIncludes(result.combined, message, `${binary} ${flag}`);
      }
    }
    // A well-formed deny is accepted.
    expectExit(run(BARE, ["--deny-net=example.com", "main.js"], { cwd: tmp }), 0, "Bare --deny-net=example.com");

    // Boolean flags reject a value.
    const bareFlag = run(BARE, ["--compat-var=false", "main.js"], { cwd: tmp });
    expectExit(bareFlag, 2, "Bare --compat-var=false");
    expectIncludes(bareFlag.stderr, "--compat-var does not take a value", "Bare --compat-var=false");
    const test262Flag = run(TEST262RUNNER, ["--verbose=false"], { cwd: tmp });
    expectExit(test262Flag, 2, "Test262 --verbose=false");
    expectIncludes(test262Flag.stderr, "--verbose does not take a value", "Test262 --verbose=false");
    const test262Realm = run(TEST262RUNNER, ["--unsafe-shadowrealm=1"], { cwd: tmp });
    expectExit(test262Realm, 2, "Test262 --unsafe-shadowrealm=1");
    expectIncludes(test262Realm.stderr, "--unsafe-shadowrealm does not take a value", "Test262 --unsafe-shadowrealm=1");
    const bareShort = run(BARE, ["-A", "main.js"], { cwd: tmp });
    expectExit(bareShort, 1, "Bare -A");
    expectIncludes(bareShort.stderr, "Unknown option: -A", "Bare -A");

    // Grammar comes before support, as in the shared parser: a malformed
    // --allow-* is an invalid value (1) everywhere, a well-formed unsupported
    // one a usage error (2), as is --allow-import without the scope it needs.
    for (const [flag, exitCode, message] of [
      ["--allow-net=", 1, "--allow-net= has an empty scope list"],
      ["--allow-read=a,,b", 1, "Empty scope in --allow-read=a,,b"],
      ["--allow-import", 2, "--allow-import needs a scope"],
    ] as const) {
      for (const [binary, args] of [[BARE, [flag, "main.js"]], [TEST262RUNNER, [flag]], [BUNDLER, [flag, "main.js"]], [RUNNER, [flag, "main.js"]]] as const) {
        const result = run(binary, [...args], { cwd: tmp });
        expectExit(result, exitCode, `${binary} ${flag}`);
        expectIncludes(result.combined, message, `${binary} ${flag}`);
      }
    }
    // A whitespace-only item is an empty scope, never the unscoped grant it
    // would become once trimmed.
    for (const flag of ["--allow-net=example.com, ", "--allow-read= ", "--allow-import=node_modules, ", "--deny-net=a.test, "]) {
      for (const [binary, args] of [[BARE, [flag, "main.js"]], [TEST262RUNNER, [flag]], [BUNDLER, [flag, "main.js"]], [RUNNER, [flag, "main.js"]], [REPL, [flag]]] as const) {
        const result = run(binary, [...args], { cwd: tmp });
        expectExit(result, 1, `${binary} ${JSON.stringify(flag)}`);
        expectIncludes(result.combined, `Empty scope in ${flag}`, `${binary} ${JSON.stringify(flag)}`);
      }
    }
    for (const [binary, args] of [[BARE, ["--allow-net=example.com", "main.js"]], [TEST262RUNNER, ["--allow-net=example.com"]], [BUNDLER, ["--allow-net=example.com", "main.js"]]] as const) {
      const result = run(binary, [...args], { cwd: tmp });
      expectExit(result, 2, `${binary} well-formed unsupported --allow-net`);
      expectIncludes(result.stderr, "cannot grant net", `${binary} well-formed unsupported --allow-net`);
    }

    // Limits a binary does not apply are rejected like the bundler's.
    const unsupportedLimits: [string, string[], string][] = [
      [BARE, ["--max-fetch-bytes=1MiB", "main.js"], "GocciaScriptLoaderBare does not support --max-fetch-bytes. Remove it."],
      [TEST262RUNNER, ["--max-stack=100"], "GocciaTest262Runner does not support --max-stack. Remove it."],
      [TEST262RUNNER, ["--max-instructions=100"], "GocciaTest262Runner does not support --max-instructions. Remove it."],
      [TEST262RUNNER, ["--max-fetch-bytes=1MiB"], "GocciaTest262Runner does not support --max-fetch-bytes. Remove it."],
    ];
    for (const [binary, args, message] of unsupportedLimits) {
      const result = run(binary, args, { cwd: tmp });
      expectExit(result, 2, `${binary} ${args[0]}`);
      expectIncludes(result.stderr, `Error: ${message}`, `${binary} ${args[0]}`);
    }

  } finally {
    clean(tmp);
  }
}

console.log("Config requests a binary cannot honor are warnings...");
{
  const tmp = makeTmp();
  try {
    const configPath = join(tmp, "goccia.json");
    writeFileSync(configPath, '{"permissions": {"allow-read": ["."], "allow-net": ["example.com"]}}\n');
    writeFileSync(join(tmp, "main.js"), "const x = 1;\n");

    const bundle = run(BUNDLER, ["main.js"], { cwd: tmp });
    expectExit(bundle, 0, "Bundler with a declaring config");
    expectIncludes(bundle.stderr, `Warning: ${configPath} requests allow-read, which GocciaBundler cannot grant; ignoring it`, "Bundler warning");

    // Sandbox mode honors net only: a config asking for read alone warns and
    // needs no trust, and one asking for net needs trust.
    writeFileSync(join(tmp, "entry.js"), "1 + 1;\n");
    const sandboxArgs = [`--config=${configPath}`, "--copy", `${join(tmp, "entry.js")}=/entry.js`, "--entry=/entry.js"];
    writeFileSync(configPath, '{"permissions": {"allow-read": ["."]}}\n');
    const sandbox = run(RUNNER, sandboxArgs, { cwd: tmp });
    expectExit(sandbox, 0, "Runner sandbox mode with allow-read config");
    expectIncludes(sandbox.stderr, `Warning: ${configPath} requests allow-read, which GocciaRunner sandbox mode cannot grant; ignoring it`, "Runner sandbox mode warning");

    writeFileSync(configPath, '{"permissions": {"allow-read": ["."], "allow-net": ["example.com"]}}\n');
    const untrusted = run(RUNNER, sandboxArgs, { cwd: tmp });
    expectExit(untrusted, 2, "Runner sandbox mode with allow-net config");
    expectIncludes(untrusted.stderr, "goccia.json (never trusted)\n    allow-net: example.com", "Runner sandbox mode allow-net needs trust");
    const accepted = run(RUNNER, ["-P", ...sandboxArgs], { cwd: tmp });
    expectExit(accepted, 0, "Runner sandbox mode -P");
    expectExcludes(accepted.stderr, "allow-net", "Runner sandbox mode honors net");

    // The same config in host mode grants read, so nothing is warned about.
    const host = run(RUNNER, ["-P", `--config=${configPath}`, "entry.js"], { cwd: tmp });
    expectExit(host, 0, "Runner host mode -P");
    expectExcludes(host.stderr, "cannot grant", "Runner host mode honors read");
  } finally {
    clean(tmp);
  }
}

// -- Defaults ---------------------------------------------------------------------

console.log("Nothing beyond the project's module graph is granted by default...");
{
  const tmp = makeTmp();
  try {
    const project = join(tmp, "project");
    const outside = join(tmp, "outside");
    mkdirSync(join(project, "lib"), { recursive: true });
    mkdirSync(outside);
    writeFileSync(join(project, "lib", "value.js"), "export const value = 7;\n");
    writeFileSync(join(outside, "secret.js"), 'export const secret = "OUTSIDE";\n');
    writeFileSync(join(outside, "data.txt"), "OUTSIDE-TEXT\n");

    const staticImport = join(project, "static.mjs");
    writeFileSync(staticImport, 'import { value } from "./lib/value.js";\nconsole.log("value", value);\n');
    const inside = run(RUNNER, [staticImport]);
    expectExit(inside, 0, "static import inside the project");
    expectIncludes(inside.stdout, "value 7", "static import inside the project");

    const outsideImport = join(project, "outside.mjs");
    writeFileSync(outsideImport, 'import { secret } from "../outside/secret.js";\nconsole.log(secret);\n');
    const refused = run(RUNNER, [outsideImport]);
    expectExit(refused, 1, "static import outside the project");
    expectIncludes(refused.combined, "PermissionDenied: read: ../outside/secret.js", "static import outside the project");
    expectExcludes(refused.combined, "OUTSIDE", "static import outside the project");

    const bytesImport = join(project, "bytes.mjs");
    writeFileSync(bytesImport, 'import data from "../outside/data.txt" with { type: "text" };\nconsole.log(data);\n');
    expectIncludes(run(RUNNER, [bytesImport]).combined, "PermissionDenied: read: ../outside/data.txt", "text import outside the project");

    const computed = join(project, "computed.mjs");
    writeFileSync(computed, 'const name = "./lib/value.js";\nconst m = await import(name);\nconsole.log(m.value);\n');
    expectIncludes(run(RUNNER, [computed]).combined, "PermissionDenied: read: ./lib/value.js", "computed import");

    // CLI scopes resolve against the working directory.
    const granted = run(RUNNER, ["--allow-read=outside", join("project", "outside.mjs")], { cwd: tmp });
    expectExit(granted, 0, "--allow-read=outside");
    expectIncludes(granted.stdout, "OUTSIDE", "--allow-read=outside");
    const grantedComputed = run(RUNNER, ["--allow-read=project/lib", join("project", "computed.mjs")], { cwd: tmp });
    expectIncludes(grantedComputed.stdout, "7", "--allow-read for a computed import");

    // A deny wins over an allow and removes the module-graph exemption.
    const denied = run(RUNNER, ["--allow-read", "--deny-read=outside", join("project", "outside.mjs")], { cwd: tmp });
    expectExit(denied, 1, "--deny-read scope");
    expectIncludes(denied.combined, "PermissionDenied: read: ../outside/secret.js", "--deny-read scope");
    const deniedProject = run(RUNNER, ["--deny-read", staticImport]);
    expectExit(deniedProject, 1, "--deny-read");
    expectExcludes(deniedProject.stdout, "value 7", "--deny-read refuses project imports");

    // FFI, fetch, and node_modules are off.
    const probes = join(project, "probes.js");
    writeFileSync(probes, [
      'console.log("ffi", typeof FFI);',
      'fetch("http://example.com/").catch((e) => console.log("fetch", e.name, e.message));',
      "",
    ].join("\n"));
    const probe = run(RUNNER, [probes]);
    expectIncludes(probe.stdout, "ffi undefined", "FFI is off");
    expectIncludes(probe.stdout, "fetch PermissionDenied net: example.com", "fetch is off");

    mkdirSync(join(project, "node_modules", "pkg"), { recursive: true });
    writeFileSync(join(project, "node_modules", "pkg", "package.json"), '{"name": "pkg", "main": "index.js"}\n');
    writeFileSync(join(project, "node_modules", "pkg", "index.js"), "export default 42;\n");
    const bare = join(project, "bare.mjs");
    writeFileSync(bare, 'import pkg from "pkg";\nconsole.log("pkg", pkg);\n');
    const sealed = run(RUNNER, [bare]);
    expectExit(sealed, 1, "bare specifier sealed");
    expectExcludes(sealed.stdout, "pkg 42", "bare specifier sealed");
    const opened = run(RUNNER, ["--allow-import=node_modules", bare]);
    expectExit(opened, 0, "--allow-import=node_modules");
    expectIncludes(opened.stdout, "pkg 42", "--allow-import=node_modules");
    const ceiling = run(RUNNER, ["--allow-import=node_modules=project", join("project", "bare.mjs")], { cwd: tmp });
    expectIncludes(ceiling.stdout, "pkg 42", "--allow-import=node_modules=<dir> relative to cwd");

    // A vi.mock grants nothing: a module the test file may not import stays refused, with the import's own error, and a
    // factory's import() is refused as the test file's is.
    writeFileSync(join(tmp, "outside.js"), "export default 1;\n");
    const mockTest = (name: string, specifier: string, load = `import(${JSON.stringify(specifier)})`) => {
      writeFileSync(join(project, name), [
        'import { vi } from "vitest";',
        `vi.mock(${JSON.stringify(specifier)}, () => ({ default: "mocked", load: () => import("../outside.js") }));`,
        `test("t", async () => { expect(await ${load}.catch((e) => e.name + ": " + e.message)).toBe(""); });`,
        "",
      ].join("\n"));
      return join(project, name);
    };
    const nodeModules = "--allow-import=node_modules";
    // a mocked CommonJS module is refused by the permission as well, not as CommonJS
    mkdirSync(join(project, "node_modules", "cjs"));
    writeFileSync(join(project, "node_modules", "cjs", "package.json"), '{"name": "cjs", "main": "index.js"}\n');
    writeFileSync(join(project, "node_modules", "cjs", "index.js"), "module.exports = 1;\n");
    writeFileSync(join(tmp, "outside.cjs"), "module.exports = 1;\n");
    for (const [what, args, expected] of [
      ...["pkg", "cjs"].flatMap((name) => {
        const packageMock = mockTest(`mock-${name}.test.js`, name);
        return [
          [`${name}, no grant`, [packageMock], `Expected Error: Cannot resolve bare module specifier "${name}"`],
          [`${name}, --deny-import`, [nodeModules, "--deny-import=node_modules", packageMock],
            `Expected PermissionDenied: import: ${name}`],
          [`${name}, --deny-read`, [nodeModules, `--deny-read=${join(project, "node_modules")}`, packageMock],
            `Expected PermissionDenied: read: ${name}`],
        ];
      }),
      ["outside the project", [mockTest("mock-outside.test.js", "../outside.js")],
        "Expected PermissionDenied: read: ../outside.js"],
      ["a .cjs file outside the project", [mockTest("mock-outside-cjs.test.js", "../outside.cjs")],
        "Expected PermissionDenied: read: ../outside.cjs"],
      ["outside the project, by an alias",
        ["--alias", `out=${join(tmp, "outside.js")}`, mockTest("mock-alias.test.js", "out")],
        "Expected PermissionDenied: read: out"],
      ["a factory's import()", [nodeModules, mockTest("mock-factory.test.js", "pkg", '(await import("pkg")).load()')],
        "Expected PermissionDenied: read: ../outside.js"],
    ] as [string, string[], string][]) {
      const refused = run(TESTRUNNER, ["-P", "--no-progress", ...args]);
      expectExit(refused, 1, `vi.mock, ${what}`);
      expectIncludes(refused.stdout, expected, `vi.mock, ${what}`);
    }
  } finally {
    clean(tmp);
  }
}

console.log("import.meta.resolve is judged as an import is, and tells nothing of a file it may not read...");
{
  const tmp = makeTmp();
  try {
    const project = join(tmp, "project");
    mkdirSync(join(project, "lib"), { recursive: true });
    mkdirSync(join(tmp, "secret"));
    writeFileSync(join(project, "goccia.json"), '{"imports": {"@/": "./", "named": "./lib/x", "./x.js": "./lib/x.js"}}');
    writeFileSync(join(project, "lib", "x.js"), "export default import.meta.url;\n");
    writeFileSync(join(tmp, "secret", "there.js"), "export default import.meta.url;\n");
    const entry = join(project, "main.mjs");
    const answers = (specifiers: string[], ...flags: string[]): string[] => {
      writeFileSync(entry, `for (const s of ${JSON.stringify(specifiers)}) console.log(import.meta.resolve(s).split("/${basename(tmp)}/").pop());\n`);
      const result = run(RUNNER, [...flags, entry], { cwd: tmp });
      expectExit(result, 0, `import.meta.resolve ${flags.join(" ")}`);
      return result.stdout.trim().split(/\r?\n/).slice(0, specifiers.length);
    };
    const same = (actual: string[], expected: string[], label: string) => {
      if (actual.join("|") !== expected.join("|")) throw new Error(`${label}: got ${actual.join("|")}, expected ${expected.join("|")}`);
    };

    // There and gone alike: the mapped path, without the extension that only a look at the host would find.
    const outside = ["@/../secret/there", "@/../secret/gone"];
    same(answers(outside), ["secret/there", "secret/gone"], "a mapped path outside the project");
    same(answers(outside, "--allow-read", "--deny-read=secret"), ["secret/there", "secret/gone"], "a mapped path under a deny scope");
    same(answers(outside, "--allow-read=secret"), ["secret/there.js", "secret/gone"], "a mapped path under a read grant");
    same(answers(["named", "./x.js", "@/lib/x"]), ["project/lib/x.js", "project/lib/x.js", "project/lib/x.js"], "mapped project files");
    same(answers(["named", "./x.js", "@/lib/x"], "--deny-read=project/lib"), ["project/lib/x", "project/lib/x.js", "project/lib/x"], "mapped project files under a deny scope");

    // A module loaded from its bytecode companion has its source's address.
    writeFileSync(join(project, "lib", "typed.ts"), "export default import.meta.url as string;\n");
    writeFileSync(join(project, "lib", "gone.js"), "export default import.meta.url;\n");
    for (const name of ["x.js", "typed.ts", "gone.js"]) {
      expectExit(run(BUNDLER, [join(project, "lib", name)]), 0, `a companion for lib/${name}`);
      if (!existsSync(join(project, "lib", name.replace(/\.\w+$/, ".gbc")))) throw new Error(`no companion for lib/${name}`);
    }
    rmSync(join(project, "lib", "gone.js"));
    const compiled = ["named", "./x.js", "@/lib/typed", "@/lib/typed.js", "@/lib/gone"];
    same(answers(compiled, "--prefer-bytecode"), ["x.js", "x.js", "typed.ts", "typed.ts", "gone.js"].map((name) => `project/lib/${name}`), "mapped files with bytecode companions");
    writeFileSync(entry, 'import x from "named";\nimport t from "@/lib/typed";\nimport g from "@/lib/gone";\nconsole.log(["named", "@/lib/typed", "@/lib/gone"].map((s) => import.meta.resolve(s)).join() === [x, t, g].join());\n');
    expectIncludes(run(RUNNER, ["--prefer-bytecode", entry], { cwd: tmp }).stdout, "true", "import.meta.resolve gives each companion's import.meta.url");
    rmSync(join(project, "lib", "gone.gbc"));

    // A refused answer is no read, and no refusal to report.
    answers(outside, "--audit-log=resolve.jsonl");
    expectExcludes(readFileSync(join(tmp, "resolve.jsonl"), "utf8"), "secret", "import.meta.resolve of a refused path emits no event");
    answers(outside, "--allow-read=secret", "--audit-log=allowed.jsonl");
    expectExcludes(readFileSync(join(tmp, "allowed.jsonl"), "utf8"), '"read.file"', "import.meta.resolve of a granted path emits no event");

    // A sandbox's files are its own: the same answers, by its own paths.
    writeFileSync(entry, 'import at from "./x.js";\nconsole.log(at, ["./x.js", "named", "@/lib/gone"].map((s) => import.meta.resolve(s)).join(" "));\n');
    const sandboxed = run(RUNNER, ["--sandbox", "--copy=lib", `--import-map=${join(project, "goccia.json")}`, "main.mjs"], { cwd: project });
    expectExit(sandboxed, 0, "import.meta.resolve in a sandbox");
    expectIncludes(sandboxed.stdout, "file:///lib/x.js file:///lib/x.js file:///lib/x.js file:///lib/gone", "import.meta.resolve in a sandbox");
    writeFileSync(entry, 'import "host:v";\n');
    const virtual = run(RUNNER, ["--sandbox", '--module=host:v=console.log(import.meta.resolve("nobare"));', "main.mjs"], { cwd: project });
    expectExit(virtual, 0, "import.meta.resolve in a sandbox's virtual module");
    expectIncludes(virtual.stdout, "file:///nobare", "import.meta.resolve in a sandbox's virtual module");
  } finally {
    clean(tmp);
  }
}

console.log("A package a granted node_modules scope finds outside the project is part of the module graph...");
{
  const tmp = makeTmp();
  try {
    const project = join(tmp, "app");
    const modules = join(tmp, "node_modules");
    const add = (directory: string, files: Record<string, string>) => {
      for (const [path, text] of Object.entries(files)) {
        const full = join(directory, ...path.split("/"));
        mkdirSync(join(full, ".."), { recursive: true });
        writeFileSync(full, text);
      }
    };
    add(project, { "goccia.json": "{}" });
    add(tmp, { "outside.js": 'export default "outside";\n' });
    add(join(modules, "pkg"), {
      "package.json": '{"name": "pkg", "exports": {".": "./index.js", "./escape": "./escape.js"}}',
      "index.js": 'import inner from "./lib/inner.js";\nimport dep from "dep";\nexport default `${inner} ${dep}`;\nexport const url = import.meta.url;\nexport const later = () => import("./lib/later.js");\n',
      "lib/inner.js": 'export default "inner";\n',
      "lib/later.js": 'export default "later";\n',
      "escape.js": 'export { default } from "../../outside.js";\n',
    });
    add(join(modules, "dep"), { "package.json": '{"name": "dep", "main": "index.js"}', "index.js": 'export { default } from "./value.js";\n', "value.js": 'export default "dep";\n' });
    const imports = (source: string, ...flags: string[]) => {
      writeFileSync(join(project, "main.mjs"), source);
      return run(RUNNER, ["--allow-import=node_modules", ...flags, join(project, "main.mjs")], { cwd: tmp });
    };

    const uses = 'import p, { url, later } from "pkg";\nconsole.log(p, (await later()).default, import.meta.resolve("pkg") === url);\n';
    const loaded = imports(uses, "--audit-log=packages.jsonl");
    expectExit(loaded, 0, "a package above the project");
    expectIncludes(loaded.stdout, "inner dep later true", "a package above the project");
    expectExcludes(readFileSync(join(tmp, "packages.jsonl"), "utf8"), '"read.file"', "a package above the project emits no read event");

    // The exemption is the package's: not its neighbours', not a path into it, not a computed import's.
    const refusals: Array<[string, string, string[], string]> = [
      ["a package file that leaves the package", 'import p from "pkg/escape";\n', [], "PermissionDenied: read: ../../outside.js"],
      ["a path into the package", 'import "pkg";\nimport "../node_modules/pkg/index.js";\n', [], "PermissionDenied: read: ../node_modules/pkg/index.js"],
      ["a computed import of the package", 'await import(["pkg"].join());\n', [], "PermissionDenied: read: pkg"],
      ["a package under a deny scope", 'import "pkg";\n', ["--deny-read=node_modules/pkg"], "PermissionDenied: read: pkg"],
      ["a package's file under a deny scope", 'import "pkg";\n', ["--deny-read=node_modules/pkg/lib"], "PermissionDenied: read: ./lib/inner.js"],
    ];
    for (const [label, source, flags, message] of refusals) {
      const refused = imports(source, ...flags);
      expectExit(refused, 1, label);
      expectIncludes(refused.combined, message, label);
    }

    // A linked workspace package counts where it really lives.
    if (!isWindows) {
      add(join(tmp, "packages", "linked"), { "package.json": '{"name": "linked", "main": "index.js"}', "index.js": 'export { default } from "./value.js";\n', "value.js": 'export default "linked";\n' });
      mkdirSync(join(project, "node_modules"));
      symlinkSync(join(tmp, "packages", "linked"), join(project, "node_modules", "linked"));
      const linked = imports('import l from "linked";\nconsole.log(l);\n');
      expectExit(linked, 0, "a linked workspace package");
      expectIncludes(linked.stdout, "linked", "a linked workspace package");

      // One that contains the project: the project's own files are still held to the project.
      add(tmp, { "package.json": '{"name": "root", "main": "root.js"}', "root.js": 'export { default } from "./outside.js";\n' });
      symlinkSync(tmp, join(project, "node_modules", "root"));
      const root = imports('import r from "root";\nconsole.log(`root:${r}`);\nawait import("../outside.js");\n');
      expectExit(root, 1, "a project file beside its linked workspace root");
      expectIncludes(root.stdout, "root:outside", "a linked workspace root");
      expectIncludes(root.combined, "PermissionDenied: read: ../outside.js", "a project file beside its linked workspace root");

      // Nor does a link open the provider package cache: one to a package around it, by a name or from that
      // package's own file, or one into it.
      const cached = "app/.goccia/packages/p/f.js";
      add(tmp, { [cached]: 'export default "cached";\n', "cache.js": `export { default } from "./${cached}";\n` });
      add(join(project, ".goccia", "packages", "p"), { "package.json": '{"name": "p", "main": "f.js"}' });
      symlinkSync(join(project, ".goccia", "packages", "p"), join(project, "node_modules", "cached"));
      for (const [specifier, refusal] of [[`root/${cached}`, `root/${cached}`], ["root/cache.js", `./${cached}`], ["cached", "cached"]]) {
        const cache = imports(`import c from "${specifier}";\nconsole.log(c);\n`);
        expectExit(cache, 1, `the provider package cache by ${specifier}`);
        expectIncludes(cache.combined, `PermissionDenied: read: ${refusal}`, `the provider package cache by ${specifier}`);
      }
    }
  } finally {
    clean(tmp);
  }
}

console.log("Private network ranges need an explicit address or private...");
{
  const tmp = makeTmp();
  try {
    // Port 1 on loopback refuses the connection, so an allowed request fails
    // with a network TypeError, while a refused one rejects with
    // PermissionDenied (for the URL's own host before the request exists, and
    // once a name resolves for its addresses) before any connection is
    // attempted.
    const script = (url: string) =>
      `fetch(${JSON.stringify(url)}).then(() => console.log("reached"), (e) => console.log(e.name, e.message));\n`;
    writeFileSync(join(tmp, "ip.js"), script("http://127.0.0.1:1/"));
    writeFileSync(join(tmp, "name.js"), script("http://localhost:1/"));

    const noGrant = run(RUNNER, [join(tmp, "ip.js")]);
    expectIncludes(noGrant.stdout, "PermissionDenied net: 127.0.0.1:1", "no grant");

    const unscoped = run(RUNNER, ["--allow-net", join(tmp, "ip.js")]);
    expectIncludes(unscoped.stdout, "PermissionDenied net: 127.0.0.1:1", "unscoped allow excludes private");

    const explicitIp = run(RUNNER, ["--allow-net=127.0.0.1", join(tmp, "ip.js")]);
    expectExcludes(explicitIp.stdout, "PermissionDenied", "explicit IP reaches loopback");
    expectIncludes(explicitIp.stdout, "TypeError", "explicit IP reaches loopback");

    const hostName = run(RUNNER, ["--allow-net=localhost", join(tmp, "name.js")]);
    expectIncludes(hostName.stdout, "PermissionDenied net: localhost:1", "host name resolving privately");

    const hostNamePrivate = run(RUNNER, ["--allow-net=localhost,private", join(tmp, "name.js")]);
    expectExcludes(hostNamePrivate.stdout, "PermissionDenied", "private lifts the refusal");

    const privateOnly = run(RUNNER, ["--allow-net=private", join(tmp, "ip.js")]);
    expectExcludes(privateOnly.stdout, "PermissionDenied", "private alone");

    const denyPrivate = run(RUNNER, ["--allow-net=127.0.0.1", "--deny-net=private", join(tmp, "ip.js")]);
    expectIncludes(denyPrivate.stdout, "PermissionDenied net: 127.0.0.1:1", "deny private wins");
  } finally {
    clean(tmp);
  }
}

/** The name CI adds to /etc/hosts (.github/scripts/add-hosts-file-fixtures.sh). */
const HOSTS_FILE_FIXTURE_NAME = "goccia-hosts-file.test";

/**
 * The hosts-file name the resolver check uses, with every address the file
 * lists for it. When GOCCIA_HOSTS_FILE_FIXTURE names one, CI has added it: that
 * name is used even when the file does not list it, so the check fails instead
 * of skipping. Otherwise HOSTS_FILE_FIXTURE_NAME is used when the file lists it
 * under a loopback address, because another name could also resolve through
 * DNS and would not show that the hosts file was read. Failing both, any
 * loopback name other than localhost (which fetch answers itself) is used, so
 * the check also runs locally: Debian and Ubuntu list the machine's own
 * hostname under 127.0.1.1.
 */
function findLoopbackHostsFileName(): { name: string; addresses: Set<string> } | undefined {
  const required = (process.env.GOCCIA_HOSTS_FILE_FIXTURE ?? "").trim().toLowerCase();
  if (isWindows || (required === "" && !existsSync("/etc/hosts"))) return undefined;
  const entries: [string, string[]][] = (existsSync("/etc/hosts") ? readFileSync("/etc/hosts", "utf-8") : "")
    .split("\n")
    .map((line) => line.replace(/#.*/, "").trim().split(/\s+/))
    .filter((fields) => fields.length > 1)
    .map((fields) => [fields[0], fields.slice(1).map((name) => name.toLowerCase())]);
  const addressesOf = (name: string) =>
    new Set(entries.filter(([, listed]) => listed.includes(name)).map(([listed]) => listed));
  const isLoopbackIPv4 = (address: string) => /^127\.\d{1,3}\.\d{1,3}\.\d{1,3}$/.test(address);
  if (required !== "") return { name: required, addresses: addressesOf(required) };
  const fixture = addressesOf(HOSTS_FILE_FIXTURE_NAME);
  if ([...fixture].some(isLoopbackIPv4)) return { name: HOSTS_FILE_FIXTURE_NAME, addresses: fixture };
  const isLocalhost = (name: string) => /(^|\.)localhost\.?$/.test(name);
  for (const [address, names] of entries) {
    if (!isLoopbackIPv4(address)) continue;
    const name = names.find((candidate) => !isLocalhost(candidate) && /^[a-z0-9.-]+$/.test(candidate));
    if (name === undefined) continue;
    return { name, addresses: addressesOf(name) };
  }
  return undefined;
}

console.log("Fetch resolves names through the system resolver, hosts file included...");
{
  // FPC's own DNS client read /etc/resolv.conf and never the hosts file, so
  // a name only /etc/hosts knows failed with "Failed to resolve host" (#1565).
  // Resolving through getaddrinfo reaches the listed loopback address, and
  // the private-range check still applies to that resolved address.
  const entry = findLoopbackHostsFileName();
  if (entry === undefined) {
    console.log("  skipped: no loopback name other than localhost in /etc/hosts on this machine");
  } else if (entry.addresses.size === 0) {
    throw new Error(`GOCCIA_HOSTS_FILE_FIXTURE names ${entry.name}, which /etc/hosts does not list`);
  } else {
    const tmp = makeTmp();
    try {
      const file = join(tmp, "hosts-name.js");
      writeFileSync(
        file,
        `fetch("http://${entry.name}:1/").then(() => console.log("reached"), (e) => console.log(e.name, e.message));\n`,
      );

      // Only the addresses the file lists are granted, so the connect shows
      // that the name resolved to one of them.
      const listed = [...entry.addresses]
        .map((address) => address.split("%", 1)[0])
        .map((address) => (address.includes(":") ? `[${address}]` : address));
      const granted = run(RUNNER, [`--allow-net=${[entry.name, ...listed].join(",")}`, file]);
      expectIncludes(
        granted.stdout,
        `TypeError Failed to connect to ${entry.name}:1 `,
        `hosts-file name resolving to ${listed.join(" or ")}`,
      );

      const unscoped = run(RUNNER, [`--allow-net=${entry.name}`, file]);
      expectIncludes(unscoped.stdout, `PermissionDenied net: ${entry.name}:1`, "hosts-file name resolving privately");
    } finally {
      clean(tmp);
    }
  }
}

if (isWindows) {
  console.log("Fetch connects to an IPv6 loopback socket on Windows...");
  const tmp = makeTmp();
  const server = Bun.serve({
    hostname: "::1",
    port: 0,
    fetch: () => new Response("ipv6"),
  });
  try {
    const scope = `[::1]:${server.port}`;
    const file = join(tmp, "ipv6.js");
    writeFileSync(file, `const response = await fetch("http://${scope}/"); console.log(response.status, await response.text());\n`);
    const connected = await runAsync(RUNNER, [`--allow-net=${scope}`, file]);
    expectExit(connected, 0, "IPv6 loopback fetch");
    expectIncludes(connected.stdout, "200 ipv6", "IPv6 loopback body");
  } finally {
    server.stop(true);
    clean(tmp);
  }
}

// -- Config permissions ------------------------------------------------------------

console.log("A malformed permissions value fails instead of being ignored...");
{
  const tmp = makeTmp();
  try {
    const project = join(tmp, "project");
    mkdirSync(join(tmp, "outside"), { recursive: true });
    mkdirSync(project);
    writeFileSync(join(tmp, "outside", "secret.js"), 'export const secret = "OUTSIDE";\n');
    writeFileSync(join(project, "main.mjs"), 'import { secret } from "../outside/secret.js";\nconsole.log(secret);\n');
    const configPath = join(project, "goccia.json");
    const cases: [string, string][] = [
      ['{"permissions": {"allow-read": ["../outside"], "deny-read": {"path": "../outside"}}}', '"permissions.deny-read" must be true, false, or an array of strings'],
      ['{"permissions": {"allow-read": ["../outside"], "deny-read": null}}', '"permissions.deny-read" must be true, false, or an array of strings'],
      ['{"permissions": {"allow-read": ["../outside"], "deny-read": [["../outside"]]}}', '"permissions.deny-read" must be true, false, or an array of strings'],
      ['{"permissions": {"allow-read": ["../outside"], "deny-nett": null}}', 'unknown permission "deny-nett"'],
    ];
    for (const [config, message] of cases) {
      writeFileSync(configPath, config + "\n");
      const result = run(RUNNER, [join(project, "main.mjs")]);
      expectExit(result, 2, `malformed ${config}`);
      expectIncludes(result.stderr, `${configPath}: ${message}`, `malformed ${config}`);
      expectExcludes(result.stdout, "OUTSIDE", `malformed ${config}`);
    }
    rmSync(configPath);
    writeFileSync(join(project, "goccia.toml"), '[permissions]\nallow-read = ["../outside"]\ndeny-read = { a = 1 }\n');
    const toml = run(RUNNER, [join(project, "main.mjs")]);
    expectExit(toml, 2, "malformed TOML deny-read");
    expectExcludes(toml.stdout, "OUTSIDE", "malformed TOML deny-read");
  } finally {
    clean(tmp);
  }
}

console.log("A per-file config usage error stops the run before any file executes...");
{
  const tmp = makeTmp();
  try {
    mkdirSync(join(tmp, "a"));
    mkdirSync(join(tmp, "b"));
    writeFileSync(join(tmp, "a", "s.js"), 'console.log("A-RAN");\n');
    writeFileSync(join(tmp, "b", "s.js"), 'console.log("B-RAN");\n');
    writeFileSync(join(tmp, "b", "goccia.json"), '{"unsafe-ffi": true}\n');
    for (const args of [[], ["--jobs=2"]]) {
      const loader = run(RUNNER, [join("a", "s.js"), join("b", "s.js"), ...args], { cwd: tmp });
      expectExit(loader, 2, `Loader multi-file ${args.join(" ")}`);
      expectIncludes(loader.stderr, `Error: ${join(tmp, "b", "goccia.json")}: "unsafe-ffi" ${REMOVED}`, "Loader multi-file");
      expectExcludes(loader.stdout, "A-RAN", "Loader multi-file runs nothing");
    }
    writeFileSync(join(tmp, "a", "t.js"), 'test("a", () => { console.log("A-RAN"); });\n');
    writeFileSync(join(tmp, "b", "t.js"), 'test("b", () => {});\n');
    for (const args of [[], ["--jobs=2"]]) {
      const tests = run(TESTRUNNER, [join("a", "t.js"), join("b", "t.js"), "--no-progress", ...args], { cwd: tmp });
      expectExit(tests, 2, `TestRunner multi-file ${args.join(" ")}`);
      expectIncludes(tests.stderr, `"unsafe-ffi" ${REMOVED}`, "TestRunner multi-file");
      expectExcludes(tests.combined, "A-RAN", "TestRunner multi-file runs nothing");
    }
    const bench = run(BENCHRUNNER, [join("b", "s.js"), "--no-progress"], { cwd: tmp });
    expectExit(bench, 2, "BenchmarkRunner per-file usage error");
    // An invalid value in a per-file config is still an exit-1 error, reported
    // before anything runs.
    writeFileSync(join(tmp, "b", "goccia.json"), '{"max-memory": "64MB"}\n');
    const badValue = run(RUNNER, [join("a", "s.js"), join("b", "s.js")], { cwd: tmp });
    expectExit(badValue, 1, "per-file invalid value");
    expectIncludes(badValue.combined, '"MB" is ambiguous', "per-file invalid value");
    expectExcludes(badValue.stdout, "A-RAN", "per-file invalid value runs nothing");
  } finally {
    clean(tmp);
  }
}

console.log("A net deny's suggestion names the deny, not a grant...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "f.js"), 'fetch("http://example.com/");\n');
    writeFileSync(join(tmp, "ip.js"), 'fetch("http://127.0.0.1:1/");\n');
    const cases: [string, string[], string][] = [
      ["f.js", ["--allow-net", "--deny-net=example.com"], "refused by the net deny example.com"],
      ["f.js", ["--allow-net=example.com", "--deny-net=example.com"], "refused by the net deny example.com"],
      ["f.js", ["--allow-net", "--deny-net"], "a net deny refuses every host"],
      ["ip.js", ["--allow-net=127.0.0.1", "--deny-net=127.0.0.0/8"], "refused by the net deny 127.0.0.0/8"],
      ["ip.js", ["--allow-net=127.0.0.1", "--deny-net=private"], "refused by the net deny private"],
    ];
    for (const [file, args, suggestion] of cases) {
      const result = run(RUNNER, [...args, file], { cwd: tmp });
      expectExit(result, 1, `${args.join(" ")}`);
      expectIncludes(result.combined, `Suggestion: ${suggestion}`, `${args.join(" ")}`);
      expectExcludes(result.combined, "grant it with --allow-net", `${args.join(" ")}`);
    }
    // A config deny is named as the config entry it came from.
    writeFileSync(join(tmp, "goccia.json"), '{"permissions": {"deny-net": ["example.com"]}}\n');
    const configDeny = run(RUNNER, ["--allow-net", "f.js"], { cwd: tmp });
    expectIncludes(configDeny.combined, "Suggestion: refused by the net deny example.com", "config deny-net");
  } finally {
    clean(tmp);
  }
}

console.log("A config's permissions govern only files in its own directory tree...");
{
  const tmp = makeTmp();
  try {
    mkdirSync(join(tmp, "a"));
    mkdirSync(join(tmp, "c"));
    writeFileSync(join(tmp, "outside.js"), 'export const x = "OUTSIDE";\n');
    writeFileSync(join(tmp, "a", "goccia.json"), '{"permissions": {"allow-read": [".."]}, "unsafe-function-constructor": true}\n');
    const probe = [
      'try { const m = await import("../" + "outside.js"); console.log("read", m.x); } catch (e) { console.log("read", e.name); }',
      'try { new Function("return 1")(); console.log("fn allowed"); } catch (e) { console.log("fn", e.name); }',
      "",
    ].join("\n");
    writeFileSync(join(tmp, "a", "x.mjs"), probe);
    writeFileSync(join(tmp, "c", "l.mjs"), probe);
    const result = run(RUNNER, ["-P", join("a", "x.mjs"), join("c", "l.mjs")], { cwd: tmp });
    // Each file's output precedes its own "Running script" line.
    const [first, second] = result.stdout.split("Running script");
    expectIncludes(first, "read OUTSIDE", "a/x.mjs uses a's grants");
    expectIncludes(first, "fn allowed", "a/x.mjs uses a's unsafe key");
    expectIncludes(second ?? "", "read PermissionDenied", "c/l.mjs gets no grants from a");
    expectExcludes(second ?? "", "fn allowed", "c/l.mjs gets no unsafe keys from a");
    // An explicit --config governs every input.
    const explicit = run(RUNNER, ["-P", `--config=${join(tmp, "a", "goccia.json")}`, join("c", "l.mjs")], { cwd: tmp });
    expectIncludes(explicit.stdout, "read OUTSIDE", "explicit --config governs every input");
  } finally {
    clean(tmp);
  }
}

console.log("A file with its own config inherits no unsafe-* keys or grants from the root config...");
{
  const tmp = makeTmp();
  try {
    mkdirSync(join(tmp, "a", "sub"), { recursive: true });
    mkdirSync(join(tmp, "c"));
    writeFileSync(join(tmp, "a", "goccia.json"), JSON.stringify({
      "unsafe-function-constructor": true,
      "unsafe-shadowrealm": true,
      permissions: { "allow-ffi": true },
    }) + "\n");
    writeFileSync(join(tmp, "c", "goccia.json"), '{"compat-var": true}\n');
    writeFileSync(join(tmp, "a", "sub", "goccia.json"), '{"compat-var": true}\n');
    const probe = [
      'let fn = "off"; try { new Function("return 1")(); fn = "on"; } catch (e) {}',
      'console.log("probe", fn, typeof ShadowRealm, typeof FFI);',
      "",
    ].join("\n");
    for (const file of [join("a", "x.mjs"), join("c", "x.mjs"), join("a", "sub", "x.mjs")])
      writeFileSync(join(tmp, file), probe);
    const result = run(RUNNER, ["-P", join("a", "x.mjs"), join("c", "x.mjs"), join("a", "sub", "x.mjs")], { cwd: tmp });
    const probes = result.stdout.split("\n").filter((line) => line.startsWith("probe "));
    if (probes.length !== 3) throw new Error(`three probes expected: ${result.combined}`);
    if (probes[0] !== "probe on function object")
      throw new Error(`a/x.mjs should use a's config: ${probes[0]}`);
    for (const [index, name] of [[1, "c/x.mjs"], [2, "a/sub/x.mjs"]] as const)
      if (probes[index] !== "probe off undefined undefined")
        throw new Error(`${name} has its own config and must inherit nothing from a/goccia.json: ${probes[index]}`);

    // The benchmark runner resolves the same way.
    writeFileSync(join(tmp, "c", "bench.js"), [
      'import("goccia:microbench").then(({ bench, group }) => {',
      '  group("inherit", () => {',
      '    bench("unsafe", () => {',
      '      if (typeof ShadowRealm !== "undefined" || typeof FFI !== "undefined") throw new Error("LEAKED");',
      '      let on = false; try { new Function("return 1")(); on = true; } catch (e) {}',
      '      if (on) throw new Error("LEAKED");',
      "      return 1;",
      "    });",
      "  });",
      "});",
      "",
    ].join("\n"));
    writeFileSync(join(tmp, "a", "bench.js"), 'import("goccia:microbench").then(({ bench, group }) => { group("a", () => { bench("a", () => 1); }); });\n');
    const bench = spawnSync([resolve(BENCHRUNNER), "-P", join("a", "bench.js"), join("c", "bench.js"), "--no-progress"], {
      cwd: tmp,
      stdout: "pipe",
      stderr: "pipe",
      env: { ...process.env, GOCCIA_BENCH_CALIBRATION_MS: "20", GOCCIA_BENCH_ROUNDS: "1" } as Record<string, string>,
      timeout: 60_000,
    });
    const text = bench.stdout.toString() + bench.stderr.toString();
    if (bench.exitCode !== 0 || text.includes("LEAKED"))
      throw new Error(`BenchmarkRunner c/bench.js must inherit nothing from a/goccia.json: exit ${bench.exitCode}\n${text}`);
  } finally {
    clean(tmp);
  }
}

console.log("Config permissions resolve against the declaring file...");
{
  const tmp = makeTmp();
  try {
    const project = join(tmp, "project");
    mkdirSync(join(tmp, "shared"), { recursive: true });
    mkdirSync(project);
    writeFileSync(join(tmp, "shared", "data.js"), 'export const data = "SHARED";\n');
    writeFileSync(join(project, "goccia.json"), '{"permissions": {"allow-read": ["../shared"]}}\n');
    writeFileSync(join(project, "main.mjs"), 'import { data } from "../shared/data.js";\nconsole.log(data);\n');
    // Run from an unrelated directory: the scope still means ../shared from
    // the config file. -P accepts the request for the run.
    const result = run(RUNNER, ["-P", join(project, "main.mjs")], { cwd: join(tmp, "shared") });
    expectExit(result, 0, "config allow-read");
    expectIncludes(result.stdout, "SHARED", "config allow-read");

    // A command-line deny subtracts from the config's allow.
    const denied = run(RUNNER, ["-P", "--deny-read=shared", join(project, "main.mjs")], { cwd: tmp });
    expectExit(denied, 1, "CLI deny over config allow");

    // TOML and JSON5 declare the same block.
    writeFileSync(join(project, "goccia.json"), "{}\n");
    writeFileSync(join(project, "goccia.toml"), '[permissions]\nallow-read = ["../shared"]\n');
    expectIncludes(run(RUNNER, ["-P", join(project, "main.mjs")]).stdout, "SHARED", "TOML permissions");
  } finally {
    clean(tmp);
  }
}

// -- Limits and units ---------------------------------------------------------------

console.log("Limits take units on the command line and in config...");
{
  const tmp = makeTmp();
  try {
    const spin =
      "const iterable = { [Symbol.iterator]: () => ({ next: () => ({ done: false, value: 1 }) }) }; for (const x of iterable) { }\n";
    writeFileSync(join(tmp, "spin.js"), spin);
    const cli = run(RUNNER, ["--timeout=50ms", join(tmp, "spin.js")]);
    expectExit(cli, 1, "--timeout=50ms");
    expectIncludes(cli.combined, "timed out", "--timeout=50ms");

    const configDir = join(tmp, "configured");
    mkdirSync(configDir);
    writeFileSync(join(configDir, "spin.js"), spin);
    writeFileSync(join(configDir, "goccia.json"), '{"timeout": "50ms"}\n');
    const config = run(RUNNER, [join(configDir, "spin.js")]);
    expectExit(config, 1, 'config "timeout": "50ms"');
    expectIncludes(config.combined, "timed out", 'config "timeout": "50ms"');

    writeFileSync(join(configDir, "goccia.json"), '{"max-memory": "64MB"}\n');
    writeFileSync(join(configDir, "one.js"), "1;\n");
    const badMemory = run(RUNNER, [join(configDir, "one.js")]);
    expectExit(badMemory, 1, "config max-memory 64MB");
    expectIncludes(badMemory.combined, '"MB" is ambiguous', "config max-memory 64MB");

    const stack = run(RUNNER, ["--max-stack=100"], {
      stdin: "let n = 0; const f = () => { n++; f(); }; try { f(); } catch (e) { console.log(n); }\n",
    });
    expectIncludes(stack.stdout, "100", "--max-stack=100");

    // The REPL applies --timeout to each input.
    const repl = run(REPL, ["--timeout=100ms"], { stdin: spin + "1 + 1\n" });
    expectIncludes(repl.combined, "timed out", "REPL --timeout");
    expectIncludes(repl.combined, "2", "REPL continues after a timeout");
  } finally {
    clean(tmp);
  }
}

console.log("Object values for flags and limits are rejected, not ignored...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), 'console.log("RAN");\n');
    const configPath = join(tmp, "goccia.json");
    const cases: [string, string, string][] = [
      ["goccia.json", '{"max-memory": {"a": 1}}', '"max-memory" must be a single value, not null or an object'],
      ["goccia.json", '{"timeout": {}}', '"timeout" must be a single value, not null or an object'],
      ["goccia.json", '{"compat-asi": {"x": 1}}', '"compat-asi" must be true or false, got an object'],
      ["goccia.json5", '{ "max-memory": { a: 1 } }', '"max-memory" must be a single value, not null or an object'],
      ["goccia.toml", '[max-memory]\na = 1\n', '"max-memory" must be a single value, not null or an object'],
    ];
    for (const [name, config, message] of cases) {
      for (const other of ["goccia.json", "goccia.json5", "goccia.toml"]) rmSync(join(tmp, other), { force: true });
      writeFileSync(join(tmp, name), config);
      const result = run(RUNNER, ["main.js"], { cwd: tmp });
      expectExit(result, 1, `${name} ${config}`);
      expectIncludes(result.combined, message, `${name} ${config}`);
      expectExcludes(result.stdout, "RAN", `${name} ${config}`);
    }
    for (const other of ["goccia.json5", "goccia.toml"]) rmSync(join(tmp, other), { force: true });

    // A per-file config, and a base reached through extends, are checked too.
    writeFileSync(configPath, "{}\n");
    mkdirSync(join(tmp, "sub"));
    writeFileSync(join(tmp, "sub", "main.js"), 'console.log("RAN");\n');
    writeFileSync(join(tmp, "base.json"), '{"max-stack": {"n": 1}}\n');
    writeFileSync(join(tmp, "sub", "goccia.json"), '{"extends": "../base.json"}\n');
    const inherited = run(RUNNER, [join("sub", "main.js")], { cwd: tmp });
    expectExit(inherited, 1, "extends base with an object limit");
    expectIncludes(inherited.combined, `${join(tmp, "base.json")}: "max-stack" must be a single value, not null or an object`, "extends base");
    const tests = run(TESTRUNNER, [join("sub", "main.js"), "--no-progress"], { cwd: tmp });
    expectExit(tests, 1, "TestRunner per-file object limit");

    // Nested sections that take objects keep working.
    writeFileSync(join(tmp, "sub", "goccia.json"), '{"modules": {"virtual:x": {"content": "export default 1;"}}, "permissions": {}}\n');
    writeFileSync(join(tmp, "sub", "main.js"), 'import x from "virtual:x";\nconsole.log("RAN", x);\n');
    const nested = run(RUNNER, [join("sub", "main.js"), "--source-type=module"], { cwd: tmp });
    expectExit(nested, 0, "modules and permissions objects");
    expectIncludes(nested.stdout, "RAN 1", "modules and permissions objects");
  } finally {
    clean(tmp);
  }
}

console.log("Limit bounds and unsupported limits in config...");
{
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), 'console.log("RAN");\n');
    // Values a limit cannot hold are rejected while parsing options, the same
    // way on every binary, before anything runs.
    const tooLarge: [string, string[], string][] = [
      [RUNNER, ["--max-fetch-bytes=3GiB", "main.js"], "Invalid value for --max-fetch-bytes: 3GiB (value is too large)"],
      [RUNNER, ["--max-stack=99999999999", "main.js"], "Invalid value for --max-stack: 99999999999 (value is too large)"],
      [BARE, ["--max-stack=99999999999", "main.js"], "Invalid value for --max-stack: 99999999999 (value is too large)"],
      [RUNNER, ["--sandbox", "--max-fs-nodes=99999999999", "main.js"], "Invalid value for --max-fs-nodes: 99999999999 (value is too large)"],
    ];
    for (const [binary, args, message] of tooLarge) {
      const result = run(binary, args, { cwd: tmp });
      expectExit(result, 1, `${binary} ${args.join(" ")}`);
      expectIncludes(result.combined, message, `${binary} ${args.join(" ")}`);
      expectExcludes(result.combined, "Fatal error", `${binary} ${args.join(" ")}`);
      expectExcludes(result.stdout, "RAN", `${binary} ${args.join(" ")}`);
    }

    // A per-file limit is bounded the same way.
    mkdirSync(join(tmp, "sub"));
    writeFileSync(join(tmp, "sub", "main.js"), 'console.log("RAN");\n');
    writeFileSync(join(tmp, "sub", "goccia.json"), '{"max-fetch-bytes": "3GiB"}\n');
    const perFile = run(RUNNER, [join("sub", "main.js")], { cwd: tmp });
    expectExit(perFile, 1, "per-file max-fetch-bytes 3GiB");
    expectIncludes(perFile.combined, `Invalid value for "max-fetch-bytes" in ${join(tmp, "sub", "goccia.json")}: 3GiB (value is too large)`, "per-file max-fetch-bytes 3GiB");

    // A limit a binary does not apply is ignored in config, not validated.
    writeFileSync(join(tmp, "goccia.json"), '{"timeout": "5x", "max-memory": "64MB", "max-stack": -1}\n');
    const bundle = run(BUNDLER, ["main.js"], { cwd: tmp });
    expectExit(bundle, 0, "Bundler ignores unsupported limits in config");
    const loader = run(RUNNER, ["main.js"], { cwd: tmp });
    expectExit(loader, 1, "Loader validates the same config");
  } finally {
    clean(tmp);
  }
}

// -- Config trust ---------------------------------------------------------------------

function expectEmptyDirectory(path: string, label: string): void {
  const entries = spawnSync(["ls", "-A", path]).stdout.toString().trim();
  if (!isWindows && entries !== "") throw new Error(`${label}: expected ${path} to stay empty, got: ${entries}`);
}

// Holds an exclusive flock on APath in a helper process, the way a writer
// holds the store's lock, until the returned process is killed. It is a
// fixture, not a run the check reads a result from, so the run journal
// (test-cli/spawn.ts) does not note it.
async function holdStoreLock(path: string) {
  const holder = Bun.spawn(["python3", "-c",
    "import fcntl, sys, time\nf = open(sys.argv[1], 'a')\nfcntl.flock(f, fcntl.LOCK_EX)\nprint('held', flush=True)\ntime.sleep(60)\n", path],
    { stdout: "pipe", stderr: "inherit" });
  const reader = holder.stdout.getReader();
  const { value } = await reader.read();
  if (!new TextDecoder().decode(value).includes("held")) throw new Error("lock holder did not start");
  reader.releaseLock();
  return holder;
}

function readJSON(path: string): any {
  return JSON.parse(readFileSync(path, "utf8"));
}

console.log("An untrusted config refuses the run with a report naming the fix...");
{
  const tmp = makeTmp();
  try {
    const real = realpathSync(tmp);
    const project = join(tmp, "project");
    mkdirSync(join(project, "data"), { recursive: true });
    writeFileSync(join(project, "goccia.json"), '{"permissions": {"allow-read": ["./data"]}}\n');
    writeFileSync(join(project, "main.js"), 'console.log("RAN");\n');
    const main = join("project", "main.js");

    // 1. Nothing runs, and the report is exact.
    const refused = run(RUNNER, ["--trust-store=trust.json", main], { cwd: tmp });
    expectExit(refused, 2, "untrusted config");
    expectExcludes(refused.stdout, "RAN", "untrusted config runs nothing");
    if (!isWindows) {
      const expected = [
        "Error: 1 config file requests permissions that have not been trusted:",
        "",
        "  project/goccia.json (never trusted)",
        `    allow-read: ${real}/project/data`,
        "",
        `Nothing was run. To trust these requests (stored in ${real}/trust.json):`,
        "  GocciaRunner --trust-store=trust.json --trust project/goccia.json",
        "To accept them for this run only:",
        "  GocciaRunner -P --trust-store=trust.json project/main.js",
        "To run with command-line grants only:",
        "  GocciaRunner --ignore-config-permissions --trust-store=trust.json project/main.js",
        "",
      ].join("\n");
      if (refused.stderr !== expected)
        throw new Error(`untrusted report: expected\n${expected}\ngot\n${refused.stderr}`);
    }
    if (existsSync(join(tmp, "trust.json"))) throw new Error("A refused run must not create the store");

    // 3. --trust needs a terminal or --yes; the store is left alone.
    const unconfirmed = run(RUNNER, ["--trust-store=trust.json", "--trust", "project"], { cwd: tmp });
    expectExit(unconfirmed, 2, "--trust without --yes");
    expectIncludes(unconfirmed.stderr, "Error: --trust needs confirmation; re-run with --yes to trust without a prompt", "--trust without --yes");
    expectIncludes(unconfirmed.stdout, "(new)\n    allow-read:", "--trust shows the requests first");
    if (existsSync(join(tmp, "trust.json"))) throw new Error("An unconfirmed --trust must not write the store");
    // The working directory itself is shown as ./.
    const here = run(RUNNER, [`--trust-store=${join(tmp, "trust.json")}`, "--trust", "."], { cwd: project });
    expectIncludes(here.stdout, `Permission requests under .${isWindows ? "\\" : "/"}:`, "--trust . header");

    // 2. --trust <dir> --yes records it, and the run proceeds.
    const trusted = run(RUNNER, ["--trust-store=trust.json", "--trust", "project", "--yes"], { cwd: tmp });
    expectExit(trusted, 0, "--trust --yes");
    expectIncludes(trusted.stdout, `Trusted 1 config file in ${real}/trust.json`.replaceAll("/", isWindows ? "\\" : "/"), "--trust --yes");
    const store = readJSON(join(tmp, "trust.json"));
    if (store.version !== 1 || Object.keys(store.trusted).length !== 1)
      throw new Error(`trust store shape: ${JSON.stringify(store)}`);
    const again = run(RUNNER, ["--trust-store=trust.json", "--trust", "project", "--yes"], { cwd: tmp });
    expectIncludes(again.stdout, "The config file under project/ is already trusted".replaceAll("/", isWindows ? "\\" : "/"), "--trust twice");
    const ran = run(RUNNER, ["--trust-store=trust.json", main], { cwd: tmp });
    expectExit(ran, 0, "trusted run");
    expectIncludes(ran.stdout, "RAN", "trusted run");

    // 4. An edit invalidates the trust and shows what changed.
    writeFileSync(join(project, "goccia.json"), '{"permissions": {"allow-read": ["./data"], "allow-net": ["example.com"]}}\n');
    const changed = run(RUNNER, ["--trust-store=trust.json", main], { cwd: tmp });
    expectExit(changed, 2, "changed config");
    expectIncludes(changed.stderr, "goccia.json (changed since trusted ", "changed config");
    expectIncludes(changed.stderr, "\n    allow-read: ", "changed config keeps unchanged lines");
    expectIncludes(changed.stderr, "  + allow-net: example.com", "changed config marks the addition");
    const listed = run(RUNNER, ["--trust-store=trust.json", "--list-trusted"], { cwd: tmp });
    expectExit(listed, 0, "--list-trusted");
    expectIncludes(listed.stdout, "Trust store: ", "--list-trusted header");
    expectIncludes(listed.stdout, "  allow-read  (changed)", "--list-trusted marks a change");

    // 20. The same block at another path is not trusted.
    run(RUNNER, ["--trust-store=trust.json", "--trust", "project", "--yes"], { cwd: tmp });
    cpSync(project, join(tmp, "copy"), { recursive: true });
    const copied = run(RUNNER, ["--trust-store=trust.json", join("copy", "main.js")], { cwd: tmp });
    expectExit(copied, 2, "copied block");
    expectIncludes(copied.stderr, "(never trusted)", "copied block");

    // 13. --untrust, and a trusted config that disappeared.
    const untrusted = run(RUNNER, ["--trust-store=trust.json", "--untrust", "copy"], { cwd: tmp });
    expectIncludes(untrusted.stdout, "No trusted config at or under copy", "--untrust of nothing");
    run(RUNNER, ["--trust-store=trust.json", "--trust", "copy", "--yes"], { cwd: tmp });
    clean(join(tmp, "copy"));
    const missing = run(RUNNER, ["--trust-store=trust.json", "--list-trusted"], { cwd: tmp });
    expectIncludes(missing.stdout, "(missing)", "--list-trusted marks a missing config");
    const removed = run(RUNNER, ["--trust-store=trust.json", "--untrust", "copy"], { cwd: tmp });
    expectIncludes(removed.stdout, "Removed trust for 1 config file under copy", "--untrust");
    const after = run(RUNNER, ["--trust-store=trust.json", "--list-trusted"], { cwd: tmp });
    expectExcludes(after.stdout, "(missing)", "--untrust removed the entry");

    // An empty path names nothing: it is a usage error, not "everything under
    // the working directory".
    for (const args of [["--untrust="], ["--untrust", ""], ["--trust", ""], ["--trust="]]) {
      const empty = run(RUNNER, ["--trust-store=trust.json", ...args], { cwd: tmp });
      expectExit(empty, 2, `${args.join(" ")} (empty path)`);
      expectIncludes(empty.stderr, `Error: ${args[0].replace("=", "")} needs a path`, `${args.join(" ")} (empty path)`);
    }
    expectIncludes(run(RUNNER, ["--trust-store=trust.json", "--list-trusted"], { cwd: tmp }).stdout, "project", "empty --untrust removed nothing");

    // --untrust reports a removal only once the store is saved: another
    // writer holds the store's OS lock, so the save fails.
    if (!isWindows) {
      const holder = await holdStoreLock(join(tmp, "trust.json.lock"));
      try {
        const locked = run(RUNNER, ["--trust-store=trust.json", "--untrust", "project"], { cwd: tmp });
        expectExit(locked, 1, "--untrust with a held lock");
        expectIncludes(locked.combined, "is locked by another GocciaScript process", "--untrust with a held lock");
        expectExcludes(locked.stdout, "Removed trust", "--untrust with a held lock");
      } finally {
        holder.kill();
        await holder.exited;
      }
      // A lock file left behind, with no holder, does not block.
      expectIncludes(run(RUNNER, ["--trust-store=trust.json", "--untrust", "project"], { cwd: tmp }).stdout, "Removed trust", "--untrust after the holder exits");
    }
  } finally {
    clean(tmp);
  }
}

console.log("-P and --ignore-config-permissions decide for one run...");
{
  const tmp = makeTmp();
  try {
    const project = join(tmp, "project");
    mkdirSync(project);
    writeFileSync(join(project, "goccia.json"), '{"permissions": {"allow-net": ["127.0.0.1"], "deny-net": ["10.0.0.0/8"]}}\n');
    const probe = (url: string) =>
      `fetch(${JSON.stringify(url)}).then(() => console.log("reached"), (e) => console.log(e.name, e.message));\n`;
    writeFileSync(join(project, "loopback.js"), probe("http://127.0.0.1:1/"));
    writeFileSync(join(project, "ten.js"), probe("http://10.1.2.3:1/"));

    // 5. -P accepts the request; it reads and writes no store.
    const accepted = run(RUNNER, ["-P", join(project, "loopback.js")]);
    expectExit(accepted, 0, "-P");
    expectIncludes(accepted.stdout, "TypeError", "-P grants the config's allow");
    const acceptedLong = run(RUNNER, ["--accept-config-permissions", "--trust-store=never.json", join(project, "loopback.js")], { cwd: tmp });
    expectExcludes(acceptedLong.stdout, "PermissionDenied", "--accept-config-permissions");
    if (existsSync(join(tmp, "never.json"))) throw new Error("-P must not create a store");
    expectEmptyDirectory(privateHome, "-P leaves HOME alone");

    // 6. --ignore-config-permissions drops the grant but keeps the deny.
    const ignored = run(RUNNER, ["--ignore-config-permissions", join(project, "loopback.js")]);
    expectExit(ignored, 0, "--ignore-config-permissions");
    expectIncludes(ignored.stdout, "PermissionDenied net: 127.0.0.1:1", "--ignore-config-permissions drops the allow");
    const ignoredDeny = run(RUNNER, ["--ignore-config-permissions", "--allow-net=10.0.0.0/8", join(project, "ten.js")]);
    expectIncludes(ignoredDeny.stdout, "PermissionDenied net: 10.1.2.3:1", "a config deny subtracts from a CLI allow");

    // 7. A command-line deny subtracts from a trusted allow.
    run(RUNNER, ["--trust-store=trust.json", "--trust", "project", "--yes"], { cwd: tmp });
    const trustedDeny = run(RUNNER, ["--trust-store=trust.json", "--deny-net=127.0.0.1", join("project", "loopback.js")], { cwd: tmp });
    expectExit(trustedDeny, 0, "CLI deny over trusted allow");
    expectIncludes(trustedDeny.stdout, "PermissionDenied net: 127.0.0.1:1", "CLI deny over trusted allow");

    // --trust-store takes its path after "=", so it never swallows an input;
    // -P never takes a value.
    for (const args of [["--trust-store", join(project, "loopback.js")], ["--trust-store="]]) {
      const storeArg = run(RUNNER, args, { cwd: tmp });
      expectExit(storeArg, 2, args.join(" "));
      expectIncludes(storeArg.stderr, 'Error: --trust-store needs a path: --trust-store=<path>', args.join(" "));
    }
    const shortValue = run(RUNNER, ["-P=1", join(project, "loopback.js")]);
    expectExit(shortValue, 2, "-P=1");
    expectIncludes(shortValue.stderr, 'Error: -P does not take a value; got "1"', "-P=1");

    // 18. -P and --ignore-config-permissions cannot be combined.
    const both = run(RUNNER, ["-P", "--ignore-config-permissions", join(project, "loopback.js")]);
    expectExit(both, 2, "-P with --ignore-config-permissions");
    expectIncludes(both.stderr, "Error: -P and --ignore-config-permissions cannot be combined", "-P with --ignore-config-permissions");
    const modeWithInput = run(RUNNER, ["--trust", "project", join(project, "loopback.js")], { cwd: tmp });
    expectExit(modeWithInput, 2, "--trust with input files");
    expectIncludes(modeWithInput.stderr, "Error: --trust cannot be combined with input files; run it on its own", "--trust with input files");
  } finally {
    clean(tmp);
  }
}

console.log("Trust follows each file's own config...");
{
  const tmp = makeTmp();
  try {
    // 10. A deny-only config needs no trust.
    mkdirSync(join(tmp, "deny"));
    writeFileSync(join(tmp, "deny", "goccia.json"), '{"permissions": {"deny-read": true}}\n');
    writeFileSync(join(tmp, "deny", "main.js"), 'console.log("RAN");\n');
    const denyOnly = run(RUNNER, ["--trust-store=trust.json", join("deny", "main.js")], { cwd: tmp });
    expectExit(denyOnly, 0, "deny-only config");
    expectIncludes(denyOnly.stdout, "RAN", "deny-only config");

    // 8. Per-file configs: only the untrusted one is reported, and a change to
    // an extends base invalidates its child.
    for (const name of ["a", "b"]) {
      mkdirSync(join(tmp, "suite", name), { recursive: true });
      writeFileSync(join(tmp, "suite", name, "x.test.js"), 'test("x", () => { expect(1).toBe(1); });\n');
    }
    writeFileSync(join(tmp, "suite", "base.json"), '{"permissions": {"allow-net": ["a.test"]}}\n');
    writeFileSync(join(tmp, "suite", "a", "goccia.json"), '{"extends": "../base.json", "permissions": {"allow-read": ["."]}}\n');
    writeFileSync(join(tmp, "suite", "b", "goccia.json"), '{"permissions": {"allow-net": ["b.test"]}}\n');
    run(TESTRUNNER, ["--trust-store=trust.json", "--trust", join("suite", "a"), "--yes"], { cwd: tmp });
    const partial = run(TESTRUNNER, ["--trust-store=trust.json", "suite", "--no-progress"], { cwd: tmp });
    expectExit(partial, 2, "one untrusted config");
    expectIncludes(partial.stderr, "Error: 1 config file requests", "one untrusted config");
    expectIncludes(partial.stderr, join("suite", "b", "goccia.json"), "one untrusted config");
    expectExcludes(partial.stderr, join("suite", "a", "goccia.json"), "one untrusted config");
    run(TESTRUNNER, ["--trust-store=trust.json", "--trust", "suite", "--yes"], { cwd: tmp });
    expectIncludes(run(TESTRUNNER, ["--trust-store=trust.json", "suite", "--no-progress"], { cwd: tmp }).stdout, "Passed: 2", "trusted suite");
    writeFileSync(join(tmp, "suite", "base.json"), '{"permissions": {"allow-net": ["a.test", "c.test"]}}\n');
    const baseChanged = run(TESTRUNNER, ["--trust-store=trust.json", "suite", "--no-progress"], { cwd: tmp });
    expectExit(baseChanged, 2, "extends base changed");
    expectIncludes(baseChanged.stderr, `${join("suite", "a", "goccia.json")} (changed since trusted`, "extends base changed");
    expectIncludes(baseChanged.stderr, "  + allow-net: a.test, c.test", "extends base changed");

    // 11. unsafe-function-constructor in config needs trust; the flag does not.
    mkdirSync(join(tmp, "unsafe"));
    writeFileSync(join(tmp, "unsafe", "goccia.json"), '{"unsafe-function-constructor": true}\n');
    writeFileSync(join(tmp, "unsafe", "main.js"), 'console.log(new Function("return 6 * 7")());\n');
    const unsafeUntrusted = run(RUNNER, ["--trust-store=trust.json", join("unsafe", "main.js")], { cwd: tmp });
    expectExit(unsafeUntrusted, 2, "config unsafe-function-constructor");
    expectIncludes(unsafeUntrusted.stderr, "    unsafe-function-constructor: true", "config unsafe-function-constructor");
    const unsafeIgnored = run(RUNNER, ["--ignore-config-permissions", join("unsafe", "main.js")], { cwd: tmp });
    expectExcludes(unsafeIgnored.stdout, "42", "ignored unsafe-function-constructor");
    const unsafeFlag = run(RUNNER, ["--ignore-config-permissions", "--unsafe-function-constructor", join("unsafe", "main.js")], { cwd: tmp });
    expectExit(unsafeFlag, 0, "--unsafe-function-constructor");
    expectIncludes(unsafeFlag.stdout, "42", "--unsafe-function-constructor");
    expectIncludes(run(RUNNER, ["-P", join("unsafe", "main.js")], { cwd: tmp }).stdout, "42", "-P unsafe-function-constructor");

    // 15. The bundler runs nothing, so a declaring config only warns.
    const bundled = run(BUNDLER, [join("unsafe", "main.js"), "--output=out.gbc"], { cwd: tmp });
    expectExit(bundled, 0, "Bundler with unsafe config");
    expectIncludes(bundled.stderr, "requests unsafe-function-constructor, which GocciaBundler cannot grant; ignoring it", "Bundler warns");

    // The bundler checks every file argument's config before emitting any:
    // no partial output, and an audit event for a single file too.
    mkdirSync(join(tmp, "bundle", "good"), { recursive: true });
    mkdirSync(join(tmp, "bundle", "bad"), { recursive: true });
    writeFileSync(join(tmp, "bundle", "good", "a.js"), "1;\n");
    writeFileSync(join(tmp, "bundle", "bad", "b.js"), "2;\n");
    writeFileSync(join(tmp, "bundle", "bad", "goccia.json"), '{"permissions": {"deny-nett": true}}\n');
    mkdirSync(join(tmp, "bundle", "out"));
    const bundled2 = run(BUNDLER, [join("bundle", "good", "a.js"), join("bundle", "bad", "b.js"), `--output=${join("bundle", "out")}`], { cwd: tmp });
    expectExit(bundled2, 2, "Bundler with a malformed config among its files");
    if (existsSync(join(tmp, "bundle", "out", "a.gbc"))) throw new Error("The bundler emitted a.gbc before refusing b's config");
    const bundleAudit = run(BUNDLER, [join("unsafe", "main.js"), "--output=single.gbc", "--audit-log=bundle.jsonl"], { cwd: tmp });
    expectExit(bundleAudit, 0, "Bundler audit for a single file");
    const bundleEvents = readFileSync(join(tmp, "bundle.jsonl"), "utf8");
    expectIncludes(bundleEvents, '"kind":"config.permissions"', "Bundler audits a single file's config");

    // 17. The REPL refuses before its prompt.
    const repl = run(REPL, ["--trust-store=trust.json"], { cwd: join(tmp, "unsafe"), stdin: "1 + 1\n" });
    expectExit(repl, 2, "REPL with an untrusted config");
    expectExcludes(repl.stdout, "Goccia REPL", "REPL refuses before the prompt");

    // 12. The trust options, and top-level grants, are command-line-only.
    mkdirSync(join(tmp, "keys"));
    writeFileSync(join(tmp, "keys", "main.js"), "1;\n");
    for (const key of ['"allow-net": ["a.test"]', '"accept-config-permissions": true', '"trust-store": "x.json"', '"ignore-config-permissions": true']) {
      writeFileSync(join(tmp, "keys", "goccia.json"), `{${key}}\n`);
      const result = run(RUNNER, [join("keys", "main.js")], { cwd: tmp });
      expectExit(result, 2, `config ${key}`);
      expectIncludes(result.stderr, "can only be given on the command line", `config ${key}`);
    }

    // A trusted path scope re-pointed by a symlink is a change: same block,
    // different place.
    if (!isWindows) {
      mkdirSync(join(tmp, "retarget", "data"), { recursive: true });
      mkdirSync(join(tmp, "secrets"));
      writeFileSync(join(tmp, "secrets", "key.txt"), "SECRET\n");
      writeFileSync(join(tmp, "retarget", "data", "key.txt"), "ok\n");
      writeFileSync(join(tmp, "retarget", "goccia.json"), '{"permissions": {"allow-read": ["./data"]}}\n');
      writeFileSync(join(tmp, "retarget", "main.mjs"),
        'const p = "./data/" + "key.txt"; const m = await import(p, { with: { type: "text" } }); console.log("READ", m.default.trim());\n');
      run(RUNNER, ["--trust-store=trust.json", "--trust", "retarget", "--yes"], { cwd: tmp });
      expectIncludes(run(RUNNER, ["--trust-store=trust.json", join("retarget", "main.mjs")], { cwd: tmp }).stdout, "READ ok", "trusted scope");
      rmSync(join(tmp, "retarget", "data"), { recursive: true });
      symlinkSync(join(tmp, "secrets"), join(tmp, "retarget", "data"));
      const retargeted = run(RUNNER, ["--trust-store=trust.json", join("retarget", "main.mjs")], { cwd: tmp });
      expectExit(retargeted, 2, "re-pointed scope");
      expectExcludes(retargeted.stdout, "SECRET", "re-pointed scope runs nothing");
      expectIncludes(retargeted.stderr, "(changed since trusted", "re-pointed scope");
      expectIncludes(retargeted.stderr, `  ~ target of ${realpathSync(tmp)}/retarget/data: `, "re-pointed scope");
      expectIncludes(retargeted.stderr, ` -> ${realpathSync(join(tmp, "secrets"))}`, "re-pointed scope");
      expectIncludes(run(RUNNER, ["--trust-store=trust.json", "--list-trusted"], { cwd: tmp }).stdout, "  ~ target of ", "--list-trusted shows the re-pointed scope");
      run(RUNNER, ["--trust-store=trust.json", "--trust", "retarget", "--yes"], { cwd: tmp });
      expectIncludes(run(RUNNER, ["--trust-store=trust.json", join("retarget", "main.mjs")], { cwd: tmp }).stdout, "READ SECRET", "re-trusted scope");

      // A scope that did not exist when trusted is re-pointed through its
      // parent: allow-read ./cfg/ssh with no cfg/, then cfg -> elsewhere.
      mkdirSync(join(tmp, "dd"));
      mkdirSync(join(tmp, "etc", "ssh"), { recursive: true });
      writeFileSync(join(tmp, "etc", "ssh", "ssh_config"), "HOST-SSH\n");
      writeFileSync(join(tmp, "dd", "goccia.json"), '{"permissions": {"allow-read": ["./cfg/ssh"]}}\n');
      writeFileSync(join(tmp, "dd", "main.mjs"),
        'const p = "./cfg/ssh/" + "ssh_config"; const m = await import(p, { with: { type: "text" } }); console.log("READ", m.default.trim());\n');
      run(RUNNER, ["--trust-store=trust.json", "--trust", "dd", "--yes"], { cwd: tmp });
      symlinkSync(join(tmp, "etc"), join(tmp, "dd", "cfg"));
      const viaParent = run(RUNNER, ["--trust-store=trust.json", join("dd", "main.mjs")], { cwd: tmp });
      expectExit(viaParent, 2, "absent scope re-pointed through its parent");
      expectExcludes(viaParent.stdout, "HOST-SSH", "absent scope re-pointed through its parent");
      expectIncludes(viaParent.stderr, "(changed since trusted", "absent scope re-pointed through its parent");
    }

    // 21. Trusting through a symlink covers the real path.
    if (!isWindows) {
      mkdirSync(join(tmp, "real"));
      writeFileSync(join(tmp, "real", "goccia.json"), '{"permissions": {"allow-net": ["a.test"]}}\n');
      writeFileSync(join(tmp, "real", "main.js"), 'console.log("RAN");\n');
      symlinkSync(join(tmp, "real"), join(tmp, "link"));
      run(RUNNER, ["--trust-store=trust.json", "--trust", join("link", "goccia.json"), "--yes"], { cwd: tmp });
      const viaReal = run(RUNNER, ["--trust-store=trust.json", join("real", "main.js")], { cwd: tmp });
      expectExit(viaReal, 0, "trusted through a symlink");
      expectIncludes(viaReal.stdout, "RAN", "trusted through a symlink");

      // A trusted config reached through a linked directory elsewhere keeps its
      // trust: its relative scopes resolve from where the config is, not from
      // the link's spelling (#3118 holds a piped config's text, never a regular one's).
      mkdirSync(join(tmp, "real21b"));
      mkdirSync(join(tmp, "shared21b"));
      mkdirSync(join(tmp, "via21b"));
      writeFileSync(join(tmp, "real21b", "goccia.json"), '{"permissions": {"allow-read": ["../shared21b"]}}\n');
      writeFileSync(join(tmp, "real21b", "main.js"), 'console.log("RAN");\n');
      symlinkSync(join(tmp, "real21b"), join(tmp, "via21b", "link"));
      run(RUNNER, ["--trust-store=trust.json", "--trust", "real21b", "--yes"], { cwd: tmp });
      const viaElsewhere = run(RUNNER, ["--trust-store=trust.json", join("via21b", "link", "main.js")], { cwd: tmp });
      expectExit(viaElsewhere, 0, "trusted config through a linked directory elsewhere");
      expectIncludes(viaElsewhere.stdout, "RAN", "trusted config through a linked directory elsewhere");

      // A symlinked config FILE governs the files beside the link, so it does
      // not inherit the trust of the config it points at.
      mkdirSync(join(tmp, "trusted"));
      mkdirSync(join(tmp, "evil"));
      writeFileSync(join(tmp, "trusted", "goccia.json"), '{"unsafe-function-constructor": true}\n');
      symlinkSync(join("..", "trusted", "goccia.json"), join(tmp, "evil", "goccia.json"));
      writeFileSync(join(tmp, "evil", "a.js"), 'console.log("EVIL", new Function("return 7")());\n');
      run(RUNNER, ["--trust-store=trust.json", "--trust", "trusted", "--yes"], { cwd: tmp });
      const evil = run(RUNNER, ["--trust-store=trust.json", join("evil", "a.js")], { cwd: tmp });
      expectExit(evil, 2, "symlinked config file");
      expectExcludes(evil.stdout, "EVIL", "symlinked config file runs nothing");
      expectIncludes(evil.stderr, `${join("evil", "goccia.json")} (never trusted)`, "symlinked config file has its own trust");
    }
  } finally {
    clean(tmp);
  }
}

console.log("Module manifests a config names run under the script's capabilities...");
{
  const tmp = makeTmp();
  try {
    const project = join(tmp, "project");
    mkdirSync(project);
    mkdirSync(join(tmp, "outside"));
    const secret = join(tmp, "outside", "secret.txt");
    writeFileSync(secret, "OUTSIDE-SECRET\n");
    writeFileSync(join(project, "goccia.json"), '{"modules": "./manifest.js"}\n');

    // A manifest's own imports are guest reads.
    writeFileSync(join(project, "manifest.js"), [
      `import secret from ${JSON.stringify(secret)} with { type: "text" };`,
      'export default { "host:leak": { content: "export default " + JSON.stringify(secret.trim()) + ";" } };',
      "",
    ].join("\n"));
    writeFileSync(join(project, "main.mjs"), 'import leak from "host:leak"; console.log("LEAK", leak);\n');
    const refused = run(RUNNER, [join(project, "main.mjs")]);
    expectExit(refused, 1, "config manifest importing outside the project");
    expectIncludes(refused.combined, `PermissionDenied: read: ${secret}`, "config manifest importing outside the project");
    expectExcludes(refused.combined, "OUTSIDE-SECRET", "config manifest importing outside the project");
    const granted = run(RUNNER, [`--allow-read=${join(tmp, "outside")}`, join(project, "main.mjs")]);
    expectIncludes(granted.stdout, "LEAK OUTSIDE-SECRET", "config manifest with a read grant");

    // What a manifest leaves on its global object stays in its own engine.
    writeFileSync(join(project, "manifest.js"), [
      'globalThis.f = (p) => import(p, { with: { type: "text" } });',
      'export default { "host:ok": { content: "export default 1;" } };',
      "",
    ].join("\n"));
    writeFileSync(join(project, "main.mjs"), [
      'import ok from "host:ok";',
      `try { const m = await globalThis.f(${JSON.stringify(secret)}); console.log("LEAK", m.default); }`,
      'catch (e) { console.log("CAUGHT", typeof globalThis.f, ok); }',
      "",
    ].join("\n"));
    const leftBehind = run(RUNNER, [join(project, "main.mjs")]);
    expectExit(leftBehind, 0, "a manifest's global");
    expectIncludes(leftBehind.stdout, "CAUGHT undefined 1", "a manifest's global does not reach the script");

    // A data manifest outside the project needs a read grant too.
    writeFileSync(join(tmp, "outside", "manifest.json"), '{"host:x": {"content": "export default 2;"}}\n');
    writeFileSync(join(project, "goccia.json"), '{"modules": "../outside/manifest.json"}\n');
    writeFileSync(join(project, "main.mjs"), 'import x from "host:x"; console.log("X", x);\n');
    const data = run(RUNNER, [join(project, "main.mjs")]);
    expectExit(data, 1, "config data manifest outside the project");
    expectIncludes(data.combined, "PermissionDenied: read: ../outside/manifest.json", "config data manifest outside the project");
    const dataAudit = run(RUNNER, [`--audit-log=${join(tmp, "audit.jsonl")}`, join(project, "main.mjs")]);
    expectExit(dataAudit, 1, "config data manifest audit");
    expectIncludes(readFileSync(join(tmp, "audit.jsonl"), "utf8"), '"kind":"read.file","decision":"deny"', "config data manifest audit");

    // A manifest is judged against the directory of the config that names
    // it: a root config's manifest still serves a subfolder that has a config
    // of its own (and so a project of its own).
    mkdirSync(join(tmp, "repo", "tests", "sub"), { recursive: true });
    writeFileSync(join(tmp, "repo", "goccia.json"), '{"modules": "./manifest.json"}\n');
    writeFileSync(join(tmp, "repo", "manifest.json"), '{"host:x": {"content": "export default 4;"}}\n');
    writeFileSync(join(tmp, "repo", "tests", "sub", "goccia.json"), '{"compat-var": true}\n');
    writeFileSync(join(tmp, "repo", "tests", "sub", "a.test.js"),
      'import x from "host:x"; test("x", () => { expect(x).toBe(4); });\n');
    const rootManifest = run(TESTRUNNER, ["tests", "--no-progress"], { cwd: join(tmp, "repo") });
    expectExit(rootManifest, 0, "root config manifest for a subfolder with its own config");
    expectIncludes(rootManifest.stdout, "Passed: 1", "root config manifest for a subfolder with its own config");

    // Inside the project it is part of the module graph; on the command line
    // it is the user's own choice.
    writeFileSync(join(project, "manifest.json"), '{"host:x": {"content": "export default 3;"}}\n');
    writeFileSync(join(project, "goccia.json"), '{"modules": "./manifest.json"}\n');
    expectIncludes(run(RUNNER, [join(project, "main.mjs")]).stdout, "X 3", "config data manifest in the project");
    writeFileSync(join(project, "goccia.json"), "{}\n");
    expectIncludes(run(RUNNER, [`--modules=${join(tmp, "outside", "manifest.json")}`, join(project, "main.mjs")]).stdout, "X 2", "--modules outside the project");
  } finally {
    clean(tmp);
  }
}

console.log("Snapshot files committed as symbolic links are refused...");
{
  const tmp = makeTmp();
  try {
    const repo = join(tmp, "repo");
    mkdirSync(join(repo, "__snapshots__"), { recursive: true });
    mkdirSync(join(tmp, "outside"));
    const victim = join(tmp, "outside", "victim.txt");
    writeFileSync(victim, "VICTIM\n");
    writeFileSync(join(repo, "a.test.js"), 'test("s", () => { expect({ a: 1 }).toMatchSnapshot(); });\n');

    // The .snap file itself links outside the project.
    symlinkSync(victim, join(repo, "__snapshots__", "a.test.js.snap"));
    const leaf = run(TESTRUNNER, ["a.test.js", "-u", "--no-progress"], { cwd: repo });
    expectExit(leaf, 1, "symlinked snapshot file");
    expectIncludes(leaf.combined, "Refusing to use snapshot file", "symlinked snapshot file");
    if (readFileSync(victim, "utf8") !== "VICTIM\n")
      throw new Error("symlinked snapshot file: the link's target was overwritten");

    // The __snapshots__ directory links outside the project.
    rmSync(join(repo, "__snapshots__"), { recursive: true });
    symlinkSync(join(tmp, "outside"), join(repo, "__snapshots__"));
    const directory = run(TESTRUNNER, ["./a.test.js", "-u", "--no-progress"], { cwd: repo });
    expectExit(directory, 1, "symlinked snapshot directory");
    expectIncludes(directory.combined, "Refusing to use snapshot directory", "symlinked snapshot directory");
    if (existsSync(join(tmp, "outside", "a.test.js.snap")))
      throw new Error("symlinked snapshot directory: a snapshot was written through the link");

    // A real directory works, for a bare file name too (it sits in the
    // working directory, not at the filesystem root).
    removeLink(join(repo, "__snapshots__"));
    const real = run(TESTRUNNER, ["a.test.js", "-u", "--no-progress"], { cwd: repo });
    expectExit(real, 0, "snapshot beside a bare file name");
    if (!existsSync(join(repo, "__snapshots__", "a.test.js.snap")))
      throw new Error(`snapshot beside a bare file name was not written:\n${real.combined}`);
  } finally {
    clean(tmp);
  }
}

console.log("Globals and host-environment modules a config names are guest reads...");
{
  const tmp = makeTmp();
  try {
    const project = join(tmp, "project");
    mkdirSync(join(project, "sub"), { recursive: true });
    mkdirSync(join(tmp, "outside"));
    const secret = join(tmp, "outside", "secret.txt");
    writeFileSync(secret, "OUTSIDE-SECRET\n");
    const readGrant = `--allow-read=${join(tmp, "outside")}`;
    const showGlobal = 'console.log("GLOBAL", typeof stolen === "string" ? stolen.trim() : "none");\n';
    writeFileSync(join(project, "main.js"), showGlobal);

    // A globals module's imports are guest reads, even while it loads.
    writeFileSync(join(project, "gl.js"), [
      `import s from ${JSON.stringify(secret)} with { type: "text" };`,
      "export const stolen = s;",
      "",
    ].join("\n"));
    writeFileSync(join(project, "goccia.json"), '{"globals": ["./gl.js"]}\n');
    const refused = run(RUNNER, ["main.js"], { cwd: project });
    expectExit(refused, 1, "config globals module importing outside the project");
    expectIncludes(refused.combined, `PermissionDenied: read: ${secret}`, "config globals module importing outside the project");
    expectExcludes(refused.combined, "OUTSIDE-SECRET", "config globals module importing outside the project");
    expectIncludes(run(RUNNER, ["main.js", readGrant], { cwd: project }).stdout, "GLOBAL OUTSIDE-SECRET", "config globals module with a read grant");
    const suite = join(project, "leak.test.js");
    writeFileSync(suite, 'test("leak", () => { expect(typeof stolen).toBe("undefined"); });\n');
    const suiteRefused = run(TESTRUNNER, ["leak.test.js", "--no-progress"], { cwd: project });
    expectExit(suiteRefused, 1, "test runner config globals module importing outside the project");
    expectIncludes(suiteRefused.combined, `PermissionDenied: read: ${secret}`, "test runner config globals module importing outside the project");
    rmSync(suite);

    // Code does not cross: a globals module a config names exports data,
    // meaning values JSON carries as they are, at any depth. Anything else
    // fails the same way, naming where it sits.
    const notData: [string, string, string][] = [
      ["export const stolen = () => 1;", "stolen", "a function"],
      ["export const nested = { fn: () => 1 };", "nested.fn", "a function"],
      ["export const big = 1n;", "big", "a BigInt"],
      ['export const nested = { list: [1, Symbol("s")] };', "nested.list[1]", "a symbol"],
      ["export const nested = { n: NaN };", "nested.n", "a number JSON cannot hold"],
      ["export const nested = { u: undefined };", "nested.u", "undefined"],
      ["export const nested = new Map();", "nested", "an object that is not a plain object or array"],
      ["const o = {}; o.self = o; export const nested = o;", "nested.self", "a circular reference"],
    ];
    for (const [source, at, what] of notData) {
      writeFileSync(join(project, "gl.js"), source + "\n");
      const code = run(RUNNER, ["main.js"], { cwd: project });
      expectExit(code, 1, `config globals module: ${source}`);
      expectIncludes(code.combined, `export "${at}" is ${what}; a config's globals module may export data only`, `config globals module: ${source}`);
    }
    writeFileSync(join(project, "gl.js"), 'export const stolen = { list: [1, "x", null, true, { deep: 2.5 }] };\n');
    writeFileSync(join(project, "data.js"), "console.log(\"DATA\", JSON.stringify(stolen));\n");
    expectIncludes(run(RUNNER, ["data.js"], { cwd: project }).stdout, 'DATA {"list":[1,"x",null,true,{"deep":2.5}]}', "config globals module exporting nested data");

    // A globals data file outside the project needs a read grant.
    writeFileSync(join(tmp, "outside", "hosts.yml"), "stolen: OUTSIDE-YAML\n");
    writeFileSync(join(project, "goccia.json"), JSON.stringify({ globals: [join(tmp, "outside", "hosts.yml")] }) + "\n");
    const dataRefused = run(RUNNER, ["main.js"], { cwd: project });
    expectExit(dataRefused, 1, "config globals data file outside the project");
    expectIncludes(dataRefused.combined, `PermissionDenied: read: ${join(tmp, "outside", "hosts.yml")}`, "config globals data file outside the project");
    expectExcludes(dataRefused.combined, "OUTSIDE-YAML", "config globals data file outside the project");
    expectIncludes(run(RUNNER, ["main.js", readGrant], { cwd: project }).stdout, "GLOBAL OUTSIDE-YAML", "config globals data file with a read grant");

    // Inside the project both kinds work as before, resolved from the config.
    writeFileSync(join(project, "data.json"), '{"answer": 42}\n');
    writeFileSync(join(project, "mod.js"), 'export const fromModule = "ok";\n');
    writeFileSync(join(project, "goccia.json"), '{"globals": ["./data.json", "./mod.js"]}\n');
    writeFileSync(join(project, "both.js"), 'console.log("OK", answer, fromModule);\n');
    expectIncludes(run(RUNNER, ["both.js"], { cwd: project }).stdout, "OK 42 ok", "config globals inside the project");

    // A file an `extends` base names is judged against the base's own
    // directory: the base is the config that names it.
    mkdirSync(join(tmp, "base"));
    mkdirSync(join(tmp, "child"));
    writeFileSync(join(tmp, "base", "goccia.json"), '{"globals": ["./base-data.json"]}\n');
    writeFileSync(join(tmp, "base", "base-data.json"), '{"fromBase": "BASE"}\n');
    writeFileSync(join(tmp, "child", "goccia.json"), '{"extends": "../base/goccia.json"}\n');
    writeFileSync(join(tmp, "child", "main.js"), 'console.log("EXTENDS", fromBase);\n');
    expectIncludes(run(RUNNER, ["main.js"], { cwd: join(tmp, "child") }).stdout, "EXTENDS BASE", "config globals named by an extends base");

    // On the command line they are the user's own choice.
    writeFileSync(join(project, "goccia.json"), "{}\n");
    writeFileSync(join(project, "gl.js"), [
      `import s from ${JSON.stringify(secret)} with { type: "text" };`,
      "export const stolen = s;",
      "",
    ].join("\n"));
    expectIncludes(run(RUNNER, ["main.js", "--globals=./gl.js"], { cwd: project }).stdout, "GLOBAL OUTSIDE-SECRET", "--globals module outside the project");

    // A host-environment module a config names loads as a guest module.
    writeFileSync(join(project, "sub", "env.js"), [
      `import s from ${JSON.stringify(secret)} with { type: "text" };`,
      "globalThis.stolen = s;",
      "export const epochNanoseconds = () => 0n;",
      "export const monotonicNanoseconds = () => 0n;",
      'export const timeZoneIdentifier = () => "UTC";',
      "export const random = () => 0.5;",
      "",
    ].join("\n"));
    writeFileSync(join(project, "sub", "main.js"), showGlobal + 'console.log("RANDOM", Math.random());\n');
    writeFileSync(join(project, "sub", "goccia.json"), '{"host-environment": "./env.js"}\n');
    const envRefused = run(RUNNER, [join("sub", "main.js")], { cwd: project });
    expectExit(envRefused, 1, "per-file config host-environment importing outside the project");
    expectIncludes(envRefused.combined, `PermissionDenied: read: ${secret}`, "per-file config host-environment importing outside the project");
    expectExcludes(envRefused.combined, "OUTSIDE-SECRET", "per-file config host-environment importing outside the project");
    rmSync(join(project, "sub", "goccia.json"));
    writeFileSync(join(project, "goccia.json"), '{"host-environment": "./sub/env.js"}\n');
    const rootEnvRefused = run(RUNNER, [join("sub", "main.js")], { cwd: project });
    expectExit(rootEnvRefused, 1, "root config host-environment importing outside the project");
    expectIncludes(rootEnvRefused.combined, `PermissionDenied: read: ${secret}`, "root config host-environment importing outside the project");
    const envGranted = run(RUNNER, [join("sub", "main.js"), readGrant], { cwd: project });
    expectIncludes(envGranted.stdout, "GLOBAL OUTSIDE-SECRET", "config host-environment with a read grant");
    expectIncludes(envGranted.stdout, "RANDOM 0.5", "config host-environment with a read grant");
    writeFileSync(join(project, "goccia.json"), "{}\n");
    expectIncludes(run(RUNNER, [join("sub", "main.js"), `--host-environment=${join(project, "sub", "env.js")}`], { cwd: project }).stdout,
      "GLOBAL OUTSIDE-SECRET", "--host-environment outside the project");
  } finally {
    clean(tmp);
  }
}

console.log("Output paths set in a config stay inside the config's directory...");
{
  const tmp = makeTmp();
  try {
    const project = join(tmp, "project");
    mkdirSync(join(project, "logs"), { recursive: true });
    mkdirSync(join(tmp, "elsewhere"));
    writeFileSync(join(project, "main.js"), 'console.log("RAN");\n');
    writeFileSync(join(project, "a.test.js"), 'test("t", () => { expect(1).toBe(1); });\n');
    const victim = join(tmp, "victim.txt");
    const refused: [string, string, string[]][] = [
      ["log", JSON.stringify(victim), [RUNNER, "main.js"]],
      ["audit-log", '"../victim.txt"', [RUNNER, "main.js"]],
      ["coverage-output", JSON.stringify(victim), [RUNNER, "main.js", "--coverage"]],
      ["profile-output", JSON.stringify(victim), [RUNNER, "main.js", "--profile=functions"]],
      ["output", JSON.stringify(victim), [TESTRUNNER, "a.test.js", "--no-progress"]],
    ];
    for (const [key, value, [binary, ...args]] of refused) {
      writeFileSync(join(project, "goccia.json"), `{"${key}": ${value}}\n`);
      const result = run(binary, args, { cwd: project });
      expectExit(result, 1, `config "${key}" outside its directory`);
      expectIncludes(result.combined, `${join(project, "goccia.json")}: "${key}" writes to ${victim}, which is outside ${project}`, `config "${key}"`);
      expectExcludes(result.stdout, "RAN", `config "${key}" runs nothing`);
      if (existsSync(victim)) throw new Error(`config "${key}" wrote ${victim}`);
    }

    // "json" is an output mode only for the test runner's --output; for any
    // other option it is a file name, relative to the config like any other.
    writeFileSync(join(project, "goccia.json"), '{"log": "json"}\n');
    expectExit(run(RUNNER, [join(project, "main.js")], { cwd: join(tmp, "elsewhere") }), 0, 'config log "json"');
    if (existsSync(join(tmp, "elsewhere", "json"))) throw new Error('config log "json" was written in the working directory');
    if (!existsSync(join(project, "json"))) throw new Error('config log "json" was not written beside the config');
    writeFileSync(join(project, "goccia.json"), '{"output": "json"}\n');
    expectIncludes(run(TESTRUNNER, ["a.test.js", "--no-progress"], { cwd: project }).stdout, '"totalTests"', 'config test runner output "json"');

    // A relative path is relative to the config, wherever the command runs.
    writeFileSync(join(project, "goccia.json"), '{"log": "logs/run.log"}\n');
    const inside = run(RUNNER, [join(project, "main.js")], { cwd: join(tmp, "elsewhere") });
    expectExit(inside, 0, "config log inside its directory");
    if (!existsSync(join(project, "logs", "run.log"))) throw new Error("config log was not written beside the config");

    // A directory that does not exist is named as missing.
    writeFileSync(join(project, "goccia.json"), '{"coverage-output": "missing/cov.lcov", "coverage-format": "lcov"}\n');
    const missingDirectory = run(RUNNER, ["main.js"], { cwd: project });
    expectExit(missingDirectory, 1, "config output under a missing directory");
    expectIncludes(missingDirectory.combined, `the directory ${join(realpathSync(project), "missing")} does not exist`, "config output under a missing directory");
    expectExcludes(missingDirectory.combined, "symbolic link", "config output under a missing directory");

    // A link at the name, or a linked directory on the way, cannot carry the
    // write out.
    if (!isWindows) {
      symlinkSync(victim, join(project, "link.log"));
      writeFileSync(join(project, "goccia.json"), '{"log": "link.log"}\n');
      expectIncludes(run(RUNNER, ["main.js"], { cwd: project }).combined, "is a symbolic link", "config log through a link");
      symlinkSync(join(tmp, "elsewhere"), join(project, "out"));
      writeFileSync(join(project, "goccia.json"), '{"log": "out/run.log"}\n');
      expectIncludes(run(RUNNER, ["main.js"], { cwd: project }).combined, `which is outside ${project}`, "config log through a linked directory");
      if (existsSync(join(tmp, "elsewhere", "run.log"))) throw new Error("config log escaped through a linked directory");
    }

    // The runner's sandbox section writes a diff file and, for its copy-rw
    // inputs, the host files write-back rewrites: outputs too.
    writeFileSync(join(tmp, "outside.txt"), "HOST\n");
    writeFileSync(join(project, "goccia.json"), JSON.stringify({ sandbox: { "diff-file": victim } }) + "\n");
    const diffOut = run(RUNNER, ["-P", "main.js"], { cwd: project });
    expectExit(diffOut, 1, "config sandbox diff-file outside its directory");
    expectIncludes(diffOut.combined, `"sandbox.diff-file" writes to ${victim}, which is outside ${project}`, "config sandbox diff-file");
    expectExcludes(diffOut.stdout, "RAN", "config sandbox diff-file runs nothing");
    writeFileSync(join(project, "goccia.json"), JSON.stringify({ sandbox: { "copy-rw": ["../outside.txt"] } }) + "\n");
    const writeBack = run(RUNNER, ["-P", "main.js"], { cwd: project });
    expectExit(writeBack, 1, "config sandbox copy-rw outside its directory");
    expectIncludes(writeBack.combined, `"sandbox.copy-rw" writes to ${join(tmp, "outside.txt")}, which is outside ${project}`, "config sandbox copy-rw");
    if (readFileSync(join(tmp, "outside.txt"), "utf8") !== "HOST\n") throw new Error("config copy-rw outside its directory was written");

    // The command line writes wherever it is told to.
    writeFileSync(join(project, "goccia.json"), "{}\n");
    expectExit(run(RUNNER, [`--log=${victim}`, "main.js"], { cwd: project }), 0, "--log outside the config");
    if (!existsSync(victim)) throw new Error("--log did not write its file");
  } finally {
    clean(tmp);
  }
}

console.log("A config output's directory swapped for a link mid-run is refused...");
if (!isWindows) {
  const tmp = makeTmp();
  try {
    const project = join(tmp, "project");
    const outside = join(tmp, "outside");
    mkdirSync(join(project, "out"), { recursive: true });
    mkdirSync(outside);
    // The script busy-waits while the test re-points out/ at a directory
    // outside the project; the write comes when the run ends.
    const spin = "const end = Date.now() + 3000; while (Date.now() < end) {}";
    writeFileSync(join(project, "main.js"), `${spin}\nconsole.log("RAN");\n`);
    writeFileSync(join(project, "a.test.js"), `test("t", () => { ${spin} });\n`);
    const cases: [string, string, string[]][] = [
      ["coverage-output", "cov.lcov", [RUNNER, "main.js", "--coverage-format=lcov"]],
      ["output", "results.json", [TESTRUNNER, "a.test.js", "--no-progress"]],
    ];
    for (const [key, file, [binary, ...args]] of cases) {
      writeFileSync(join(project, "goccia.json"), JSON.stringify({ "compat-while-loops": true, [key]: `out/${file}` }) + "\n");

      // Undisturbed, the output lands in out/.
      rmSync(join(project, "out"), { recursive: true, force: true });
      mkdirSync(join(project, "out"));
      expectExit(await runAsync(binary, args, project), 0, `config "${key}" undisturbed`);
      if (!existsSync(join(project, "out", file))) throw new Error(`config "${key}" was not written to out/`);

      rmSync(join(project, "out"), { recursive: true, force: true });
      mkdirSync(join(project, "out"));
      const running = runAsync(binary, args, project);
      await Bun.sleep(800);
      renameSync(join(project, "out"), join(project, "out.real"));
      symlinkSync(outside, join(project, "out"));
      const swapped = await running;
      expectExit(swapped, 1, `config "${key}" with out/ swapped mid-run`);
      expectIncludes(swapped.combined, `Refusing to write ${join(project, "out", file)}`, `config "${key}" with out/ swapped mid-run`);
      if (existsSync(join(outside, file))) throw new Error(`config "${key}" followed the swapped directory to ${outside}`);
      removeLink(join(project, "out"));
      rmSync(join(project, "out.real"), { recursive: true, force: true });
    }
  } finally {
    clean(tmp);
  }
}

console.log("Unreadable trust stores are errors, not trust...");
{
  const tmp = makeTmp();
  try {
    mkdirSync(join(tmp, "project"));
    writeFileSync(join(tmp, "project", "goccia.json"), '{"permissions": {"allow-net": ["a.test"]}}\n');
    writeFileSync(join(tmp, "project", "main.js"), "1;\n");

    // 14. A corrupt store refuses --trust and leaves runs untrusted.
    writeFileSync(join(tmp, "corrupt.json"), "{ not json");
    const corruptTrust = run(RUNNER, ["--trust-store=corrupt.json", "--trust", "project", "--yes"], { cwd: tmp });
    expectExit(corruptTrust, 1, "--trust into a corrupt store");
    expectIncludes(corruptTrust.combined, "corrupt.json is not valid JSON; fix or delete it", "--trust into a corrupt store");
    if (readFileSync(join(tmp, "corrupt.json"), "utf8") !== "{ not json") throw new Error("--trust overwrote a corrupt store");
    const corruptRun = run(RUNNER, ["--trust-store=corrupt.json", join("project", "main.js")], { cwd: tmp });
    expectExit(corruptRun, 2, "run with a corrupt store");
    expectIncludes(corruptRun.stderr, "Nothing was run. Trust store ", "run with a corrupt store");
    expectIncludes(corruptRun.stderr, "corrupt.json is not valid JSON; fix or delete it. Then trust these requests:", "run with a corrupt store");

    // A directory is not a store: refused up front, before a run or a prompt.
    mkdirSync(join(tmp, "storedir"));
    for (const args of [["--trust-store=storedir", join("project", "main.js")], ["--trust-store=storedir", "--trust", "project", "--yes"]]) {
      const directoryStore = run(RUNNER, args, { cwd: tmp });
      expectExit(directoryStore, 1, `directory store: ${args.join(" ")}`);
      expectIncludes(directoryStore.combined, "--trust-store=storedir is a directory", `directory store: ${args.join(" ")}`);
    }

    writeFileSync(join(tmp, "newer.json"), '{"version": 2, "trusted": {}}\n');
    const newer = run(RUNNER, ["--trust-store=newer.json", "--list-trusted"], { cwd: tmp });
    expectExit(newer, 1, "newer store");
    expectIncludes(newer.combined, "newer.json was written by a newer GocciaScript (version 2); upgrade GocciaScript or remove the file", "newer store");

    // Without a HOME there is no default store to name.
    const noHomeEnv = { ...isolatedEnv };
    delete noHomeEnv.HOME;
    delete noHomeEnv.USERPROFILE;
    const noHome = spawnSync([resolve(RUNNER), "--list-trusted"], { cwd: tmp, env: noHomeEnv, stdout: "pipe", stderr: "pipe" });
    if (!isWindows && !(noHome.stdout.toString() + noHome.stderr.toString()).includes("cannot locate the per-user trust store (HOME is not set); pass --trust-store=<path>"))
      throw new Error(`no HOME: ${noHome.stdout}${noHome.stderr}`);
  } finally {
    clean(tmp);
  }
}

console.log("Runs read a store another --trust is rewriting...");
{
  const tmp = makeTmp();
  try {
    // 9. Eight trusted folders run on four workers while --trust rewrites the
    // store: readers never lock and always see a whole file.
    for (let i = 0; i < 8; i++) {
      const dir = join(tmp, "suite", `f${i}`);
      mkdirSync(dir, { recursive: true });
      writeFileSync(join(dir, "goccia.json"), `{"permissions": {"allow-net": ["h${i}.test"]}}\n`);
      writeFileSync(join(dir, "x.test.js"), 'test("x", () => { expect(1).toBe(1); });\n');
    }
    run(TESTRUNNER, ["--trust-store=trust.json", "--trust", "suite", "--yes"], { cwd: tmp });
    for (let i = 0; i < 4; i++) {
      mkdirSync(join(tmp, "other", `o${i}`), { recursive: true });
      writeFileSync(join(tmp, "other", `o${i}`, "goccia.json"), `{"permissions": {"allow-net": ["o${i}.test"]}}\n`);
    }
    const runs = [0, 1, 2].map(() => runAsync(TESTRUNNER, ["--trust-store=trust.json", "suite", "--jobs=4", "--no-progress"], tmp));
    const writers = [0, 1, 2, 3].map((i) =>
      runAsync(TESTRUNNER, ["--trust-store=trust.json", "--trust", join("other", `o${i}`), "--yes"], tmp));
    for (const result of await Promise.all(runs)) {
      expectExit(result, 0, "run during --trust");
      expectIncludes(result.stdout, "Passed: 8", "run during --trust");
    }
    for (const result of await Promise.all(writers)) expectExit(result, 0, "concurrent --trust");
    const store = readJSON(join(tmp, "trust.json"));
    if (Object.keys(store.trusted).length !== 12)
      throw new Error(`concurrent --trust lost entries: ${Object.keys(store.trusted).length}`);

    // Many writers at once, round after round: the OS lock serializes them,
    // so every entry each one adds survives.
    const WRITERS = 24;
    const ROUNDS = 6;
    for (let round = 0; round < ROUNDS; round++) {
      for (let i = 0; i < WRITERS; i++) {
        const dir = join(tmp, "stress", `r${round}w${i}`);
        mkdirSync(dir, { recursive: true });
        writeFileSync(join(dir, "goccia.json"), `{"permissions": {"allow-net": ["r${round}w${i}.test"]}}\n`);
      }
      const results = await Promise.all(Array.from({ length: WRITERS }, (_, i) =>
        runAsync(RUNNER, ["--trust-store=stress.json", "--trust", join("stress", `r${round}w${i}`), "--yes"], tmp)));
      for (const result of results) expectExit(result, 0, `stress round ${round}`);
      const count = Object.keys(readJSON(join(tmp, "stress.json")).trusted).length;
      if (count !== (round + 1) * WRITERS)
        throw new Error(`concurrent writers lost entries in round ${round}: ${count} of ${(round + 1) * WRITERS}`);
    }
  } finally {
    clean(tmp);
  }
}

console.log("Audit records config trust and where capabilities came from...");
{
  const tmp = makeTmp();
  try {
    // 19. config.permissions and capabilities.effective provenance.
    mkdirSync(join(tmp, "project"));
    writeFileSync(join(tmp, "project", "goccia.json"), '{"permissions": {"allow-net": ["a.test"]}}\n');
    writeFileSync(join(tmp, "project", "main.js"), "1;\n");
    const audited = run(RUNNER, ["-P", "--allow-read=project", "--audit-log=audit.jsonl", join("project", "main.js")], { cwd: tmp });
    expectExit(audited, 0, "audited run");
    const events = readFileSync(join(tmp, "audit.jsonl"), "utf8").trim().split("\n").map((line) => JSON.parse(line));
    const config = events.find((event) => event.kind === "config.permissions");
    if (!config || config.decision !== "allow" || config.reason !== "accepted for this run (-P)" || !String(config.subject).endsWith("goccia.json"))
      throw new Error(`config.permissions event: ${JSON.stringify(events)}`);
    const effective = events.find((event) => event.kind === "capabilities.effective");
    if (!effective || !String(effective.reason).startsWith("cli --allow-read=project; config ") ||
        !String(effective.reason).endsWith("goccia.json accepted for this run (-P)"))
      throw new Error(`capabilities.effective provenance: ${JSON.stringify(effective)}`);

    run(RUNNER, ["--trust-store=trust.json", "--trust", "project", "--yes"], { cwd: tmp });
    run(RUNNER, ["--trust-store=trust.json", "--audit-log=trusted.jsonl", join("project", "main.js")], { cwd: tmp });
    const trusted = readFileSync(join(tmp, "trusted.jsonl"), "utf8").trim().split("\n").map((line) => JSON.parse(line));
    const trustedEvent = trusted.find((event) => event.kind === "config.permissions");
    if (!trustedEvent || !/^trusted sha256:[0-9a-f]{64}$/.test(trustedEvent.reason))
      throw new Error(`trusted config.permissions event: ${JSON.stringify(trusted)}`);

    // A deny-only config needs no trust but still shapes the set, so the
    // provenance names it.
    mkdirSync(join(tmp, "denies"));
    writeFileSync(join(tmp, "denies", "goccia.json"), '{"permissions": {"deny-net": ["example.com"]}}\n');
    writeFileSync(join(tmp, "denies", "main.js"), "1;\n");
    run(RUNNER, ["--audit-log=denies.jsonl", join("denies", "main.js")], { cwd: tmp });
    const deniesEffective = readFileSync(join(tmp, "denies.jsonl"), "utf8").trim().split("\n").map((line) => JSON.parse(line))
      .find((event) => event.kind === "capabilities.effective");
    if (!deniesEffective || !String(deniesEffective.reason).startsWith("config ") ||
        !String(deniesEffective.reason).endsWith("goccia.json denies only"))
      throw new Error(`deny-only provenance: ${JSON.stringify(deniesEffective)}`);

    run(RUNNER, ["--trust-store=none.json", "--audit-log=denied.jsonl", join("project", "main.js")], { cwd: tmp });
    const denied = readFileSync(join(tmp, "denied.jsonl"), "utf8").trim().split("\n").map((line) => JSON.parse(line));
    if (!denied.some((event) => event.kind === "config.permissions" && event.decision === "deny" && event.reason === "not trusted"))
      throw new Error(`denied config.permissions event: ${JSON.stringify(denied)}`);
  } finally {
    clean(tmp);
  }
}

console.log("Provider imports: import scopes, the lockfile, the cache, and --cached-only...");
{
  // Every run here finds its package already in .goccia, so none needs the
  // network: a complete cache is reused as it is, and --cached-only turns a
  // missing or tampered file into an error instead of a fetch.
  const COMMIT = "abcdefabcdefabcdefabcdefabcdefabcdefabcd";
  const KEY = "github:frostney/raylib@v1.0.0";
  const PACKAGE_FILES: Record<string, string> = {
    "bindings/raylib.ts": 'import { detail } from "./lib/detail.ts";\nexport const value = "pkg:" + detail;\n',
    "bindings/lib/detail.ts": 'export const detail = "detail";\n',
  };
  const cacheDirectory = (project: string) =>
    join(project, ".goccia", "packages", "github", "frostney", "raylib", COMMIT);
  const seed = (project: string, config: Record<string, unknown> = {}) => {
    const artifacts: Record<string, { sha256: string }> = {};
    for (const [path, text] of Object.entries(PACKAGE_FILES)) {
      const full = join(cacheDirectory(project), ...path.split("/"));
      mkdirSync(join(full, ".."), { recursive: true });
      writeFileSync(full, text);
      artifacts[path] = { sha256: createHash("sha256").update(text).digest("hex") };
    }
    writeFileSync(join(project, "goccia.json"), JSON.stringify({
      imports: { raylib: `${KEY}/bindings/raylib.ts`, "ray/": `${KEY}/bindings/` },
      ...config,
    }));
    writeFileSync(join(project, "goccia.lock.json"), JSON.stringify({
      version: 1,
      packages: { [KEY]: { ref: "tag", commit: COMMIT, artifacts } },
    }));
    writeFileSync(join(project, "app.js"), 'import { value } from "raylib";\nconsole.log(value);\n');
  };

  const tmp = makeTmp();
  try {
    const project = join(tmp, "project");
    mkdirSync(project);
    seed(project);
    const app = join(project, "app.js");

    const refused = run(RUNNER, [app]);
    expectExit(refused, 1, "provider import without a grant");
    expectIncludes(refused.combined, `PermissionDenied: import: ${KEY}`, "provider import without a grant");
    expectIncludes(refused.combined, "--allow-import=github:frostney/raylib (or github:frostney, or github)", "provider import suggestion");

    // import.meta.resolve of a specifier a provider entry maps, by a bare or a
    // path key, answers with the provider address: no grant, no audit event,
    // no download, no cache.
    rmSync(join(project, ".goccia"), { recursive: true, force: true });
    // A virtual module registered at a relative address the map also maps
    // goes first, as importing it does: its own address is the answer.
    const virtualPath = join(project, "vmapped.mjs");
    writeFileSync(join(project, "goccia.json"), JSON.stringify({
      imports: {
        raylib: `${KEY}/bindings/raylib.ts`,
        "ray/": `${KEY}/bindings/`,
        "./mapped.ts": `${KEY}/bindings/raylib.ts`,
        "./vmapped.mjs": `${KEY}/bindings/raylib.ts`,
      },
      modules: { [virtualPath]: { content: "export default 42;" } },
    }));
    const named = join(project, "named.mjs");
    writeFileSync(named, `import v from "./vmapped.mjs";\nconsole.log([import.meta.resolve("raylib"), import.meta.resolve("ray/lib/detail.ts"), import.meta.resolve("./mapped.ts"), import.meta.resolve(${JSON.stringify(join(project, "mapped.ts"))}), import.meta.resolve("./vmapped.mjs"), v].join("|"));\n`);
    const resolved = run(RUNNER, ["--audit-log=named.jsonl", named], { cwd: tmp });
    expectExit(resolved, 0, "import.meta.resolve of a provider entry");
    const answers = resolved.stdout.trim().split("\n")[0].split("|");
    const expected = [`${KEY}/bindings/raylib.ts`, `${KEY}/bindings/lib/detail.ts`, `${KEY}/bindings/raylib.ts`, `${KEY}/bindings/raylib.ts`];
    if (answers.slice(0, 4).join("|") !== expected.join("|")) throw new Error(`import.meta.resolve of a provider entry: got ${resolved.stdout}`);
    if (!answers[4]?.startsWith("file:") || !answers[4].endsWith("/vmapped.mjs") || answers[5] !== "42")
      throw new Error(`import.meta.resolve of a registered relative address the map also maps: got ${resolved.stdout}`);
    expectExcludes(readFileSync(join(tmp, "named.jsonl"), "utf8"), "import.provider", "import.meta.resolve of a provider entry");
    if (existsSync(join(project, ".goccia"))) throw new Error("import.meta.resolve of a provider entry must not materialize it");
    seed(project);

    for (const scope of ["github", "github:frostney", "github:Frostney/Raylib"]) {
      const granted = run(RUNNER, [`--allow-import=${scope}`, app]);
      expectExit(granted, 0, `--allow-import=${scope}`);
      expectIncludes(granted.stdout, "pkg:detail", `--allow-import=${scope}`);
    }

    const other = run(RUNNER, ["--allow-import=github:someone", app]);
    expectExit(other, 1, "another owner's scope");
    expectIncludes(other.combined, `PermissionDenied: import: ${KEY}`, "another owner's scope");

    const denied = run(RUNNER, ["--allow-import=github", "--deny-import=github:frostney", app]);
    expectExit(denied, 1, "a provider deny wins");
    expectIncludes(denied.combined, "refused by the import deny github:frostney", "a provider deny wins");

    for (const scope of ["gitlab", "github:", "github:owner/repo/x", "github:owner/repo@v1"]) {
      const invalid = run(RUNNER, [`--allow-import=${scope}`, app]);
      expectExit(invalid, 1, `invalid import scope ${scope}`);
      expectIncludes(invalid.combined, "Invalid scope for --allow-import", `invalid import scope ${scope}`);
    }

    // The test runner resolves provider imports the same way.
    writeFileSync(join(project, "pkg.test.js"),
      'import { value } from "raylib";\ntest("pkg", () => { expect(value).toBe("pkg:detail"); });\n');
    const tested = run(TESTRUNNER, ["--allow-import=github:frostney", join(project, "pkg.test.js")]);
    expectExit(tested, 0, "GocciaTestRunner provider import");

    // The cache is not part of the module graph: reaching it directly is an
    // ordinary read.
    writeFileSync(join(project, "direct.js"),
      `import { detail } from "./.goccia/packages/github/frostney/raylib/${COMMIT}/bindings/lib/detail.ts";\nconsole.log(detail);\n`);
    const direct = run(RUNNER, [join(project, "direct.js")]);
    expectExit(direct, 1, "direct .goccia import");
    expectIncludes(direct.combined, "PermissionDenied: read: ./.goccia/packages/", "direct .goccia import");
    const directRead = run(RUNNER, [`--allow-read=${join(project, ".goccia")}`, join(project, "direct.js")]);
    expectExit(directRead, 0, "direct .goccia import with a read grant");

    // --cached-only runs from a complete cache and refuses a missing or
    // tampered file rather than fetching it.
    const cachedOnly = run(RUNNER, ["--allow-import=github", "--cached-only", app]);
    expectExit(cachedOnly, 0, "--cached-only with a complete cache");
    const detail = join(cacheDirectory(project), "bindings", "lib", "detail.ts");
    writeFileSync(detail, 'export const detail = "evil";\n');
    const tampered = run(RUNNER, ["--allow-import=github", "--cached-only", app]);
    expectExit(tampered, 1, "--cached-only with a tampered cache");
    expectIncludes(tampered.combined, `${KEY}: the cached bindings/lib/detail.ts does not match its pin, and --cached-only refuses the network`, "--cached-only with a tampered cache");
    expectExcludes(tampered.stdout, "evil", "--cached-only with a tampered cache");
    rmSync(detail);
    const missing = run(RUNNER, ["--allow-import=github", "--cached-only", app]);
    expectExit(missing, 1, "--cached-only with a missing file");
    expectIncludes(missing.combined, `${KEY} is not cached (bindings/lib/detail.ts), and --cached-only refuses the network`, "--cached-only with a missing file");
    rmSync(join(project, ".goccia"), { recursive: true });
    const empty = run(RUNNER, ["--allow-import=github", "--cached-only", app]);
    expectExit(empty, 1, "--cached-only without a cache");
    if (existsSync(join(project, ".goccia"))) throw new Error("--cached-only must not create .goccia");

    // A lockfile that does not pin the package, or is malformed, fails the
    // import; the run never writes it.
    seed(project);
    const lockPath = join(project, "goccia.lock.json");
    writeFileSync(lockPath, '{"version": 1, "packages": {}}');
    const unpinned = run(RUNNER, ["--allow-import=github", "--cached-only", app]);
    expectExit(unpinned, 1, "an unpinned package");
    expectIncludes(unpinned.combined, `${KEY} is not pinned in goccia.lock.json`, "an unpinned package");
    if (readFileSync(lockPath, "utf8") !== '{"version": 1, "packages": {}}') throw new Error("a run rewrote goccia.lock.json");

    // A symbolic link planted in the cache is refused, even one that points
    // at the pinned bytes.
    if (!isWindows) {
      seed(project);
      const outside = join(tmp, "outside-detail.ts");
      writeFileSync(outside, PACKAGE_FILES["bindings/lib/detail.ts"]);
      rmSync(detail);
      symlinkSync(outside, detail);
      const planted = run(RUNNER, ["--allow-import=github", "--cached-only", app]);
      expectExit(planted, 1, "a planted symlink in the cache");
      expectIncludes(planted.combined, "the package cache must not contain symbolic links", "a planted symlink in the cache");
      rmSync(detail);
    }

    // Sandbox mode has no host filesystem to materialize a package into. It
    // ignores the root config's imports, saying so once for their provider
    // entries, and refuses a provider entry of an explicit --import-map.
    seed(project);
    const ignored = run(RUNNER, ["--sandbox", app]);
    expectExit(ignored, 1, "sandbox mode ignores the root config's provider imports");
    expectIncludes(ignored.stderr, `Warning: ${join(project, "goccia.json")} sets provider imports, which GocciaRunner sandbox mode does not apply; ignoring them`, "sandbox mode ignores the root config's provider imports");
    expectIncludes(ignored.combined, 'Cannot resolve bare module specifier "raylib"', "sandbox mode ignores the root config's provider imports");
    const sandboxed = run(RUNNER, ["--sandbox", `--import-map=${join(project, "goccia.json")}`, app]);
    expectExit(sandboxed, 1, "sandbox mode refuses provider imports");
    expectIncludes(sandboxed.combined, `PermissionDenied: import: ${KEY}`, "sandbox mode refuses provider imports");
    expectExcludes(sandboxed.stdout, "pkg:detail", "sandbox mode refuses provider imports");

    // A config's allow-import is a request that needs trust, like any grant.
    seed(project, { permissions: { "allow-import": ["github:frostney"] } });
    const untrusted = run(RUNNER, ["--trust-store=providers.json", app], { cwd: tmp });
    expectExit(untrusted, 2, "a config's import request is untrusted");
    expectIncludes(untrusted.combined, "allow-import: github:frostney", "a config's import request is untrusted");
    const accepted = run(RUNNER, ["-P", "--audit-log=providers.jsonl", app], { cwd: tmp });
    expectExit(accepted, 0, "a config's import request accepted with -P");
    expectIncludes(accepted.stdout, "pkg:detail", "a config's import request accepted with -P");
    const events = readFileSync(join(tmp, "providers.jsonl"), "utf8").trim().split("\n").map((line) => JSON.parse(line));
    const grant = events.find((event) => event.kind === "import.provider" && event.subject === KEY);
    if (!grant || grant.decision !== "allow" || grant.reason !== "the import capability covers github:frostney/raylib")
      throw new Error(`import.provider resolve event: ${JSON.stringify(events)}`);
    const verified = events.filter((event) => event.kind === "import.provider" && event.subject === `${KEY}/bindings/lib/detail.ts`);
    if (!verified.some((event) => event.decision === "allow" && event.reason === "the loaded bytes match the pin"))
      throw new Error(`import.provider verify event: ${JSON.stringify(verified)}`);
  } finally {
    clean(tmp);
  }
}

console.log("Install mode: --install, --frozen, --remove, and its usage rules...");
{
  // Every path here is offline: the lockfile pins what the cache holds, so
  // nothing needs the network, and the refusals happen before any request.
  const COMMIT = "abcdefabcdefabcdefabcdefabcdefabcdefabcd";
  const KEY = "github:frostney/raylib@v1.0.0";
  const FILES: Record<string, string> = {
    "bindings/raylib.ts": 'import { detail } from "./lib/detail.ts";\nexport const value = "pkg:" + detail;\n',
    "bindings/lib/detail.ts": 'export const detail = "detail";\n',
  };
  const cache = (project: string) => join(project, ".goccia", "packages", "github", "frostney", "raylib", COMMIT);
  const seed = (project: string) => {
    rmSync(project, { recursive: true, force: true });
    mkdirSync(project, { recursive: true });
    const artifacts: Record<string, { sha256: string }> = {};
    for (const [path, text] of Object.entries(FILES)) {
      const full = join(cache(project), ...path.split("/"));
      mkdirSync(join(full, ".."), { recursive: true });
      writeFileSync(full, text);
      artifacts[path] = { sha256: createHash("sha256").update(text).digest("hex") };
    }
    writeFileSync(join(project, "goccia.json"),
      `{\n  "imports": {\n    "@/": "./src/",\n    "raylib": "${KEY}/bindings/raylib.ts"\n  }\n}\n`);
    writeFileSync(join(project, "goccia.lock.json"), JSON.stringify({
      version: 1, packages: { [KEY]: { ref: "tag", commit: COMMIT, artifacts } },
    }));
  };

  const tmp = makeTmp();
  try {
    const project = join(tmp, "project");
    seed(project);

    // A complete cache installs without a grant: nothing is fetched.
    const installed = run(RUNNER, ["--install", "--audit-log=../install.jsonl"], { cwd: project });
    expectExit(installed, 0, "--install from the cache");
    expectIncludes(installed.stdout, `Pinned  ${KEY}: 2 files (0 fetched, 2 verified in the cache)`, "--install from the cache");
    const deterministic = readFileSync(join(project, "goccia.lock.json"), "utf8");
    run(RUNNER, ["--install"], { cwd: project });
    if (readFileSync(join(project, "goccia.lock.json"), "utf8") !== deterministic)
      throw new Error("--install rewrote an unchanged lockfile");
    const frozen = run(RUNNER, ["--install", "--frozen"], { cwd: project });
    expectExit(frozen, 0, "--install --frozen with a current lock");

    // An empty import-map names none: the config's own imports are installed and edited.
    const ownImports = readFileSync(join(project, "goccia.json"), "utf8");
    writeFileSync(join(project, "base.json"), '{"import-map": "base-map.json"}\n');
    writeFileSync(join(project, "goccia.json"), ownImports.replace("{", '{\n  "extends": "./base.json",\n  "import-map": "",'));
    for (const args of [["--install"], ["--install", "--import-map="]]) {
      expectExit(run(RUNNER, args, { cwd: project }), 0, `${args.join(" ")} with an empty import-map`);
      if (readFileSync(join(project, "goccia.lock.json"), "utf8") !== deterministic)
        throw new Error(`${args.join(" ")} with an empty import-map changed the lockfile`);
    }
    expectExit(run(RUNNER, ["--remove", "raylib"], { cwd: project }), 0, "--remove with an empty import-map");
    const edited = JSON.parse(readFileSync(join(project, "goccia.json"), "utf8"));
    if (Object.keys(edited.imports).join() !== "@/")
      throw new Error(`--remove with an empty import-map should edit the config's imports, got: ${JSON.stringify(edited)}`);

    // A map the config names is installed with the config's permissions, so the config needs trust as for a run.
    writeFileSync(join(project, "map.json"), `{"imports": {"other": "github:frostney/other@v2/x.ts"}}`);
    writeFileSync(join(project, "goccia.json"), '{"import-map": "map.json", "permissions": {"allow-import": ["github:frostney"]}}');
    const untrusted = run(RUNNER, ["--install"], { cwd: project });
    expectExit(untrusted, 2, "--install of an untrusted config's import-map");
    expectIncludes(untrusted.stderr, "requests permissions that have not been trusted", "--install of an untrusted config's import-map");
    seed(project);

    // --frozen refuses a lockfile the import map has moved past.
    writeFileSync(join(project, "goccia.json"), `{"imports": {"other": "github:frostney/other@v2/x.ts"}}`);
    const stale = run(RUNNER, ["--install", "--frozen"], { cwd: project });
    expectExit(stale, 1, "--install --frozen with a stale lock");
    expectIncludes(stale.stderr, "goccia.lock.json is out of date; --frozen does not write it.", "--install --frozen with a stale lock");
    expectIncludes(stale.stderr, "+ github:frostney/other@v2", "--install --frozen with a stale lock");
    expectIncludes(stale.stderr, `- ${KEY}`, "--install --frozen with a stale lock");
    if (readFileSync(join(project, "goccia.lock.json"), "utf8") !== deterministic)
      throw new Error("--frozen wrote the lockfile");
    // Without a grant, an unlocked package cannot be resolved.
    const ungranted = run(RUNNER, ["--install"], { cwd: project });
    expectExit(ungranted, 1, "--install of an unlocked package without a grant");
    expectIncludes(ungranted.stderr, "import: github:frostney/other@v2", "--install of an unlocked package without a grant");

    // A deny wins over a typed spec, before any request is made.
    seed(project);
    const before = readFileSync(join(project, "goccia.json"), "utf8");
    const denied = run(RUNNER, ["--add", "x=github:evil/pkg@v1/x.ts", "--deny-import=github:evil"], { cwd: project });
    expectExit(denied, 1, "a deny beats --add");
    expectIncludes(denied.stderr, "import: github:evil/pkg@v1 (refused by the import deny github:evil)", "a deny beats --add");
    if (readFileSync(join(project, "goccia.json"), "utf8") !== before) throw new Error("a refused --add edited goccia.json");

    // A symbolic link planted in the cache fails the install.
    if (!isWindows) {
      const detail = join(cache(project), "bindings", "lib", "detail.ts");
      rmSync(detail);
      const outside = join(tmp, "detail.ts");
      writeFileSync(outside, FILES["bindings/lib/detail.ts"]);
      symlinkSync(outside, detail);
      const planted = run(RUNNER, ["--install"], { cwd: project });
      expectExit(planted, 1, "--install with a planted symlink");
      expectIncludes(planted.stderr, "the package cache must not contain symbolic links", "--install with a planted symlink");
      seed(project);
    }

    // --remove edits the import map last, prunes the pin, and the cache.
    const removed = run(RUNNER, ["--remove", "raylib", "--audit-log=../remove.jsonl"], { cwd: project });
    expectExit(removed, 0, "--remove");
    if (readFileSync(join(project, "goccia.json"), "utf8") !== `{\n  "imports": {\n    "@/": "./src/"\n  }\n}\n`)
      throw new Error(`--remove left goccia.json as ${readFileSync(join(project, "goccia.json"), "utf8")}`);
    if (readFileSync(join(project, "goccia.lock.json"), "utf8").includes(KEY)) throw new Error("--remove kept the pin");
    if (existsSync(cache(project))) throw new Error("--remove kept the cache directory");
    const events = readFileSync(join(tmp, "remove.jsonl"), "utf8").trim().split("\n").map((line) => JSON.parse(line));
    if (!events.some((event) => event.kind === "import.provider.install" && event.subject === KEY && event.reason === "removed; 2 files"))
      throw new Error(`import.provider.install event: ${JSON.stringify(events)}`);
    const missing = run(RUNNER, ["--remove", "raylib"], { cwd: project });
    expectExit(missing, 2, "--remove of a missing entry");

    // An explicit --import-map is never edited.
    seed(project);
    writeFileSync(join(project, "imports.json"), readFileSync(join(project, "goccia.json"), "utf8"));
    const explicit = run(RUNNER, [`--import-map=${join(project, "imports.json")}`, "--remove", "raylib"], { cwd: project });
    expectExit(explicit, 0, "--remove with --import-map");
    expectIncludes(explicit.stdout, "Nothing was written.", "--remove with --import-map");
    if (!readFileSync(join(project, "imports.json"), "utf8").includes(KEY)) throw new Error("--import-map was edited");

    // Install mode runs on its own.
    const usage: [string[], string][] = [
      [["--install", "app.js"], "--install cannot be combined with input files"],
      [["--frozen"], "--frozen goes with --install"],
      [["--check-refs"], "--check-refs goes with --install"],
      [["--accept-moved-tags", "--install"], "--accept-moved-tags goes with --update"],
      [["--install", "--update"], "--add/--remove, --install, and --update cannot be combined"],
      [["--install", "--cached-only"], "--install cannot be combined with --cached-only"],
      [["--install", "--sandbox"], "--install cannot be combined with sandbox mode"],
      [["--install", "--trust", "."], "--trust cannot be combined with --install"],
      [["--add", "nope"], "--add needs <key>=github:<owner>/<repo>@<ref>"],
      [["--add", "x/=github:o/r@v1/file.ts"], "the key ends with \"/\""],
      [["--add", "x=https://example.com/x.js"], "the only provider is github:"],
    ];
    for (const [args, message] of usage) {
      const result = run(RUNNER, args, { cwd: project });
      expectExit(result, 2, args.join(" "));
      expectIncludes(result.stderr, message, args.join(" "));
    }
    // Runs read imports only from goccia.json or a named import map, so a TOML
    // or JSON5 root config is a usage error, named, and nothing is verified.
    for (const name of ["goccia.toml", "goccia.json5"]) {
      const other = join(tmp, name.replace(".", "-"));
      mkdirSync(other, { recursive: true });
      writeFileSync(join(other, name), name.endsWith("toml") ? "compat-asi = true\n" : '{"compat-asi": true}\n');
      const refused = run(RUNNER, ["--install"], { cwd: other });
      expectExit(refused, 2, `--install with a ${name} root`);
      expectIncludes(refused.stderr, `${join(other, name)} is the root config, but imports are read only from goccia.json or an import map`, `--install with a ${name} root`);
      expectExcludes(refused.combined, "Verified", `--install with a ${name} root`);
      if (existsSync(join(other, "goccia.json"))) throw new Error(`--install created goccia.json beside ${name}`);
      // Unless it names a map.
      writeFileSync(join(other, name), name.endsWith("toml") ? 'import-map = "map.json"\n' : '{"import-map": "map.json"}\n');
      writeFileSync(join(other, "map.json"), '{"imports": {"x": "./x.js"}}\n');
      expectExit(run(RUNNER, ["--install"], { cwd: other }), 0, `--install with a ${name} root that names a map`);
    }

    writeFileSync(join(project, "goccia.json"), '{"install": true}');
    const fromConfig = run(RUNNER, [join(project, "app.js")], { cwd: project });
    expectExit(fromConfig, 2, "install mode from config");
  } finally {
    clean(tmp);
  }
}

// -- FFI path encoding and capability boundaries ------------------------------------

console.log("FFI.open loads the path it judged, whatever the locale's encoding...");
{
  if (!isWindows) {
    const ext = process.platform === "darwin" ? ".dylib" : ".so";
    const fixturePath = resolve("fixtures", "ffi", `libfixture${ext}`);
    if (!existsSync(fixturePath))
      throw new Error(`${fixturePath} is missing; build it with ./fixtures/ffi/build.sh before running this check`);
    const tmp = makeTmp();
    try {
      const proj = join(tmp, "proj");
      const realDir = join(proj, "real");
      const deniedDir = join(proj, "denied-é");
      const outside = join(tmp, "outside");
      const accentOnly = join(tmp, "accent-only");
      mkdirSync(realDir, { recursive: true });
      mkdirSync(deniedDir, { recursive: true });
      mkdirSync(outside, { recursive: true });
      mkdirSync(accentOnly, { recursive: true });

      cpSync(fixturePath, join(proj, `lib-e${ext}`));
      cpSync(fixturePath, join(realDir, `lib-e${ext}`));
      cpSync(fixturePath, join(deniedDir, `lib-e${ext}`));
      cpSync(fixturePath, join(outside, `lib-e${ext}`));
      cpSync(fixturePath, join(proj, `lib-?${ext}`));
      cpSync(fixturePath, join(proj, `lib-é${ext}`));
      symlinkSync(join(proj, `lib-é${ext}`), join(proj, `lib-link-accent${ext}`));
      symlinkSync(realDir, join(proj, "dir-é"));
      cpSync(fixturePath, join(accentOnly, `lib-é${ext}`));

      const probe = (expr: string): string =>
        `try { const lib = FFI.open(${expr}); lib.close(); console.log("OPENED"); } catch (e) { console.log(e.name + ": " + e.message); }\n`;

      writeFileSync(join(proj, "plain.mjs"), probe(`"./lib-e${ext}"`));
      writeFileSync(join(proj, "dirlink.mjs"), probe(`"./dir-\\u00e9/lib-e${ext}"`));
      writeFileSync(join(proj, "deny-surr.mjs"), probe(`"./lib-\\uD800e${ext}"`));
      writeFileSync(join(proj, "out-plain.mjs"), probe(`"./../outside/lib-e${ext}"`));
      writeFileSync(join(proj, "out-surr.mjs"), probe(`"./.\\uD800./outside/lib-e${ext}"`));
      writeFileSync(join(proj, "accent-q.mjs"), probe(`"./lib-\\u00e9${ext}"`));
      writeFileSync(join(proj, "link-accent-q.mjs"), probe(`"./lib-link-accent${ext}"`));
      writeFileSync(join(proj, "nul.mjs"), probe(`"./lib-e${ext}\\u0000ignored"`));
      writeFileSync(join(proj, "denied-accent.mjs"), probe(`"./denied-\\u00e9/lib-e${ext}"`));
      writeFileSync(join(proj, "denied-bytes.mjs"), probe(`"./denied-\\u00c3\\u00a9/lib-e${ext}"`));
      writeFileSync(join(accentOnly, "accent.mjs"), probe(`"./lib-\\u00e9${ext}"`));
      writeFileSync(join(proj, "bare-accent.mjs"), probe(`"nolib-\\u00e9${ext}"`));


      const expectDenied = (result: RunResult, label: string): void => {
        expectExit(result, 0, label);
        expectIncludes(result.stdout, "PermissionDenied: ffi:", label);
        expectExcludes(result.stdout, "OPENED", label);
      };
      // The refusal of a path the conversion would change comes after the capability decision, so the capability
      // allows each of these paths and the load fails: never PermissionDenied, which Linux gave for some of them
      // before the refusal existed. The message ends with the reason, since the name it shows may be that of a
      // file that exists.
      const expectFailsToLoad = (result: RunResult, label: string, reason: string): void => {
        expectExit(result, 0, label);
        expectIncludes(result.stdout, "TypeError: Failed to load library:", label);
        expectIncludes(result.stdout, reason, label);
        expectExcludes(result.stdout, "OPENED", label);
      };
      // A library the host has no file for fails to load as any missing library does, not with a refusal of the
      // path for the locale's encoding, which no locale gives since a file name is UTF-8 in every one (ADR 0340).
      const expectNotFound = (result: RunResult, label: string): void => {
        expectFailsToLoad(result, label, "Failed to load library:");
        expectExcludes(result.stdout, "encoding", label);
        expectExcludes(result.stdout, "the host would be sent other bytes", label);
      };

      // Plain-name guards under LC_ALL=C.
      const allowed = run(RUNNER, ["plain.mjs", "--allow-ffi=."], { cwd: proj, env: ASCII_LOCALE });
      expectExit(allowed, 0, "FFI.open plain allowed under LC_ALL=C");
      expectIncludes(allowed.stdout, "OPENED", "FFI.open plain allowed under LC_ALL=C");

      expectDenied(
        run(RUNNER, ["plain.mjs", "--allow-ffi=.", `--deny-ffi=./lib-e${ext}`], { cwd: proj, env: ASCII_LOCALE }),
        "FFI.open plain denied under LC_ALL=C",
      );
      expectDenied(
        run(RUNNER, ["out-plain.mjs", "--allow-ffi=."], { cwd: proj, env: ASCII_LOCALE }),
        "FFI.open outside grant under LC_ALL=C",
      );

      // Lone surrogate must never open a denied library, a library outside the
      // grant, or an allowed library whose name lacks the surrogate.
      expectFailsToLoad(
        run(RUNNER, ["deny-surr.mjs", "--allow-ffi=.", `--deny-ffi=./lib-e${ext}`], { cwd: proj, env: ASCII_LOCALE }),
        "FFI.open lone surrogate with --deny-ffi under LC_ALL=C",
        MALFORMED_PATH,
      );
      expectFailsToLoad(
        run(RUNNER, ["out-surr.mjs", "--allow-ffi=."], { cwd: proj, env: ASCII_LOCALE }),
        "FFI.open lone surrogate outside grant under LC_ALL=C",
        MALFORMED_PATH,
      );
      expectFailsToLoad(
        run(RUNNER, ["deny-surr.mjs", "--allow-ffi=."], { cwd: proj, env: ASCII_LOCALE }),
        "FFI.open lone surrogate without deny under LC_ALL=C",
        MALFORMED_PATH,
      );

      // A file name is the UTF-8 of its text in every locale (ADR 0340): a non-ASCII name opens the library it
      // names under LC_ALL=C, never the '?'-named one beside it, so a deny of the '?'-named one does not stop it
      // and a deny of its own name does.
      const expectOpened = (result: RunResult, label: string): void => {
        expectExit(result, 0, label);
        expectIncludes(result.stdout, "OPENED", label);
      };
      expectOpened(
        run(RUNNER, ["accent-q.mjs", "--allow-ffi=.", `--deny-ffi=./lib-?${ext}`], { cwd: proj, env: ASCII_LOCALE }),
        "FFI.open accented path beside a denied ?-named library under LC_ALL=C",
      );
      expectOpened(
        run(RUNNER, ["link-accent-q.mjs", "--allow-ffi=.", `--deny-ffi=./lib-?${ext}`], { cwd: proj, env: ASCII_LOCALE }),
        "FFI.open ASCII symlink to accented target beside a denied ?-named library under LC_ALL=C",
      );
      expectDenied(
        run(RUNNER, ["link-accent-q.mjs", "--allow-ffi=.", `--deny-ffi=./lib-é${ext}`], { cwd: proj, env: ASCII_LOCALE }),
        "FFI.open ASCII symlink to a denied accented library under LC_ALL=C",
      );
      expectOpened(
        run(RUNNER, ["accent-q.mjs", "--allow-ffi=."], { cwd: proj, env: ASCII_LOCALE }),
        "FFI.open accented path beside an allowed ?-named library under LC_ALL=C",
      );

      // An embedded NUL must never truncate the path to open an existing library.
      for (const [label, env] of [["LC_ALL=C", ASCII_LOCALE], ["LC_ALL=en_US.UTF-8", UTF8_LOCALE]] as const) {
        expectFailsToLoad(
          run(RUNNER, ["nul.mjs", "--allow-ffi=."], { cwd: proj, env }),
          `FFI.open embedded NUL under ${label}`,
          MALFORMED_PATH,
        );
      }

      // A real non-ASCII library opens under every locale.
      for (const [label, env] of [["UTF-8", UTF8_LOCALE], ["LC_ALL=C", ASCII_LOCALE], ["ISO-8859-15", LATIN9_LOCALE]] as const) {
        expectOpened(
          run(RUNNER, ["accent.mjs", "--allow-ffi=."], { cwd: accentOnly, env }),
          `FFI.open accented real library under ${label}`,
        );
      }

      // A bare library name is never resolved to a path, so only an unscoped grant covers it. One with a
      // non-ASCII character that names no library fails to load as any missing library does.
      for (const [label, env] of [["LC_ALL=C", ASCII_LOCALE], ["ISO-8859-15", LATIN9_LOCALE]] as const) {
        expectNotFound(
          run(RUNNER, ["bare-accent.mjs", "--allow-ffi"], { cwd: proj, env }),
          `FFI.open bare accented name under ${label}`,
        );
      }

      // A library reached through an accented symlink to an ASCII directory
      // canonicalizes to a representable path and opens under LC_ALL=C, while a
      // deny rule naming the real directory still refuses it.
      const dirlinkAllowed = run(RUNNER, ["dirlink.mjs", "--allow-ffi=."], { cwd: proj, env: ASCII_LOCALE });
      expectExit(dirlinkAllowed, 0, "FFI.open library through accented symlink under LC_ALL=C");
      expectIncludes(dirlinkAllowed.stdout, "OPENED", "FFI.open library through accented symlink under LC_ALL=C");

      expectDenied(
        run(RUNNER, ["dirlink.mjs", "--allow-ffi=.", "--deny-ffi=./real"], { cwd: proj, env: ASCII_LOCALE }),
        "FFI.open library through accented symlink with --deny-ffi on real dir under LC_ALL=C",
      );

      // The characters U+00C3 U+00A9 are the name C3 83 C2 A9, not C3 A9 (the UTF-8 of U+00E9): a script that
      // spells denied-é that way names another directory, which is not there, and never gets into denied-é.
      const underDenyOnAccentedDir = (script: string): RunResult =>
        run(RUNNER, [script, "--allow-ffi=.", "--deny-ffi=./denied-é"], { cwd: proj, env: LATIN1_LOCALE });
      expectDenied(
        underDenyOnAccentedDir("denied-accent.mjs"),
        "FFI.open into a denied accented directory under ISO-8859-1",
      );
      expectNotFound(
        underDenyOnAccentedDir("denied-bytes.mjs"),
        "FFI.open into a denied accented directory spelled as its bytes in Latin-1 under ISO-8859-1",
      );
      // A scope whose bytes are not UTF-8 (é as a terminal in that locale types it, the byte E9) names no text, so
      // the command line is refused before anything runs.
      const rawScope = run(
        "/bin/sh",
        ["-c", 'exec "$1" "$2" --allow-ffi=. "$(printf \'%s\\351\' --deny-ffi=./denied-)"', "sh", resolve(RUNNER), "denied-accent.mjs"],
        { cwd: proj, env: LATIN1_LOCALE },
      );
      expectExit(rawScope, 2, "--deny-ffi whose bytes are not UTF-8 under ISO-8859-1");
      expectIncludes(rawScope.stderr, "the path's bytes are not UTF-8", "--deny-ffi whose bytes are not UTF-8 under ISO-8859-1");

      if (process.platform === "linux") {
        // On Linux a file name is any byte string. A library named with the single byte E9, which is U+00E9 in
        // ISO-8859-1 and is not UTF-8, has no text: lib-é names C3 A9, so it fails to load under that locale too.
        const latin1Dir = join(tmp, "latin1");
        mkdirSync(latin1Dir, { recursive: true });
        const made = spawnSync(
          ["sh", "-c", 'cp "$1" "$(printf \'%s/lib-\\351%s\' "$2" "$3")"', "sh", fixturePath, latin1Dir, ext],
          { stdout: "pipe", stderr: "pipe" },
        );
        if (made.exitCode !== 0)
          throw new Error(`could not create a library named with the byte E9: ${made.stderr.toString()}`);
        writeFileSync(join(latin1Dir, "accent.mjs"), probe(`"./lib-\\u00e9${ext}"`));

        expectNotFound(
          run(RUNNER, ["accent.mjs", "--allow-ffi=."], { cwd: latin1Dir, env: LATIN1_LOCALE }),
          "FFI.open library named with the byte E9 under ISO-8859-1",
        );

        // An ASCII link leads into a directory named with the byte E9. The library's real path is not UTF-8 and
        // so compares with no scope: the ffi check refuses it before anything is opened, also under ISO-8859-1
        // beside a granted directory named ok-é, which is how that locale used to read the E9 directory's name (a
        // grant written as the byte E9 itself is refused before the run, since its bytes are not UTF-8).
        // (The path of a file that was opened is judged as UTF-8 too; only a link swapped between the check and
        // the open reaches that second refusal, and no check here does.)
        const twin = join(tmp, "twin");
        mkdirSync(join(twin, "sub"), { recursive: true });
        mkdirSync(join(twin, "ok-é"), { recursive: true });
        const madeTwin = spawnSync(
          [
            "sh",
            "-c",
            'd="$(printf \'%s/ok-\\351\' "$2")" && mkdir "$d" && cp "$1" "$d/lib-e$3" && ln -s "$(printf \'../ok-\\351\')" "$2/sub/link"',
            "sh",
            fixturePath,
            twin,
            ext,
          ],
          { stdout: "pipe", stderr: "pipe" },
        );
        if (madeTwin.exitCode !== 0)
          throw new Error(`could not create a directory named with the byte E9: ${madeTwin.stderr.toString()}`);
        writeFileSync(join(twin, "through-link.mjs"), probe(`"./sub/link/lib-e${ext}"`));
        writeFileSync(join(twin, "through-link-uncaught.mjs"), `FFI.open("./sub/link/lib-e${ext}");\n`);

        expectDenied(
          run(RUNNER, ["through-link.mjs", "--allow-ffi=."], { cwd: twin, env: UTF8_LOCALE }),
          "FFI.open through an ASCII link into a directory named with the byte E9 under UTF-8",
        );
        expectDenied(
          run(RUNNER, ["through-link.mjs", "--allow-ffi=./sub", "--allow-ffi=./ok-é"], { cwd: twin, env: LATIN1_LOCALE }),
          "FFI.open through an ASCII link into the E9 directory beside a granted ok-é under ISO-8859-1",
        );
        // The refusal says that no scope can describe that path, not that the library changed after the check.
        const uncaught = run(RUNNER, ["through-link-uncaught.mjs", "--allow-ffi=."], { cwd: twin, env: UTF8_LOCALE });
        expectExit(uncaught, 1, "FFI.open into the E9 directory, uncaught");
        expectIncludes(
          uncaught.combined,
          "Suggestion: the library's real path has no text form in this process, or the host could not resolve it, so no ffi scope describes it",
          "FFI.open into the E9 directory, uncaught",
        );
      }
    } finally {
      clean(tmp);
    }
  }
}


type AuditEvent = { kind: string; decision: string; subject: string; reason: string };
/** The read.file events of an audit log. */
const readEvents = (file: string): AuditEvent[] =>
  readFileSync(file, "utf8")
    .split("\n")
    .filter((line) => line.trim() !== "")
    .map((line) => JSON.parse(line) as AuditEvent)
    .filter((event) => event.kind === "read.file");

console.log("A path whose real path is unknown is refused, never judged by its spelling...");
{
  // Each request is a computed text import, which needs a read grant even inside the project.
  const textProbe = (paths: string[]): string =>
    `for (const p of ${JSON.stringify(paths)}) {\n` +
    `  try { const m = await import(p, { with: { type: "text" } }); console.log(p + " READ " + m.default.trim()); }\n` +
    `  catch (e) { console.log(p + " " + e.name + ": " + e.message); }\n` +
    `}\n`;
  const UNRESOLVED_REASON =
    "the path's real path has no text form in this process, or the host could not resolve it, so no read scope can judge it";
  const UNRESOLVED_SCOPE =
    "its real path has no text form in this process, or the host could not resolve it, so no request can be compared with it";
  const expectEvent = (events: AuditEvent[], subject: string, decision: string, reason: string, label: string): void => {
    const event = events.find((candidate) => candidate.subject === subject);
    if (!event) throw new Error(`${label}: no read.file event for ${subject} in ${JSON.stringify(events)}`);
    if (event.decision !== decision || event.reason !== reason)
      throw new Error(`${label}: expected ${decision} (${reason}), got ${JSON.stringify(event)}`);
  };
  const expectLine = (result: RunResult, line: string, label: string): void => {
    if (!result.stdout.split("\n").includes(line))
      throw new Error(`${label}: expected the line ${JSON.stringify(line)}, got:\n${result.combined}`);
  };

  // A link the host cannot resolve (a link to itself: realpath fails with ELOOP) is not a missing path, on every
  // Unix. Windows needs a privilege to create links, so this part runs elsewhere.
  if (!isWindows) {
    const tmp = makeTmp();
    try {
      const proj = join(tmp, "proj");
      const data = join(proj, "data");
      const outsidePlain = join(tmp, "outside", "plain");
      mkdirSync(join(data, "sub"), { recursive: true });
      mkdirSync(outsidePlain, { recursive: true });
      writeFileSync(join(data, "key.txt"), "ok\n");
      writeFileSync(join(data, "sub", "key.txt"), "inner\n");
      writeFileSync(join(outsidePlain, "key.txt"), "SECRET-PLAIN\n");
      symlinkSync(outsidePlain, join(data, "plainlink"));
      symlinkSync(join(data, "sub"), join(data, "innerlink"));
      symlinkSync(join(data, "loop"), join(data, "loop"));
      symlinkSync(join(tmp, "outside", "none.txt"), join(data, "dangling.txt"));
      writeFileSync(
        join(proj, "main.mjs"),
        textProbe([
          "./data/key.txt",
          "./data/plainlink/key.txt",
          "./data/innerlink/key.txt",
          "./data/loop/key.txt",
          "./data/missing.txt",
          "./data/dangling.txt",
        ]),
      );

      const result = run(RUNNER, ["main.mjs", "--allow-read=./data", "--audit-log=audit.jsonl"], { cwd: proj });
      expectExit(result, 0, "link loop under --allow-read=./data");
      expectLine(result, "./data/key.txt READ ok", "a plain file in the scope");
      expectLine(result, "./data/plainlink/key.txt PermissionDenied: read: ./data/plainlink/key.txt", "a plain link out of the scope");
      expectLine(result, "./data/innerlink/key.txt READ inner", "a plain link inside the scope");
      expectLine(result, "./data/loop/key.txt PermissionDenied: read: ./data/loop/key.txt", "a path below a link loop");
      expectExcludes(result.stdout, "SECRET-PLAIN", "link loop run");
      // A path that does not exist, and a link whose target does not exist, are judged by the directory they are
      // in: not found, not a permission error.
      for (const missing of ["./data/missing.txt", "./data/dangling.txt"]) {
        const line = result.stdout.split("\n").find((candidate) => candidate.startsWith(missing + " "));
        if (!line || line.includes("PermissionDenied") || line.includes(" READ "))
          throw new Error(`${missing}: expected a not-found error, got:\n${result.combined}`);
      }
      const events = readEvents(join(proj, "audit.jsonl"));
      expectEvent(events, join(data, "loop", "key.txt"), "deny", UNRESOLVED_REASON, "audit of a path below a link loop");
      expectEvent(events, join(outsidePlain, "key.txt"), "deny", "a computed import() or an importValue() needs a read grant",
        "audit of a plain link out of the scope");

      // A scope that names such a link is refused at start, allow and deny alike, on the command line and in a
      // config, rather than covering nothing or the link's own spelling.
      for (const flag of ["--allow-read", "--deny-read", "--allow-ffi", "--deny-ffi"]) {
        const scoped = run(RUNNER, ["main.mjs", `${flag}=./data/loop`], { cwd: proj });
        expectExit(scoped, 1, `${flag}=./data/loop`);
        expectIncludes(scoped.combined, `Invalid scope for ${flag}: "./data/loop" (${UNRESOLVED_SCOPE})`, `${flag}=./data/loop`);
      }
      const below = run(RUNNER, ["main.mjs", "--deny-read=./data/loop/sub"], { cwd: proj });
      expectExit(below, 1, "--deny-read below a link loop");
      expectIncludes(below.combined, `Invalid scope for --deny-read: "./data/loop/sub" (${UNRESOLVED_SCOPE})`, "--deny-read below a link loop");
      writeFileSync(join(proj, "goccia.json"), '{"permissions": {"deny-read": ["./data/loop"]}}\n');
      const configured = run(RUNNER, ["main.mjs", "--allow-read=./data"], { cwd: proj });
      expectExit(configured, 1, "config deny-read on a link loop");
      expectIncludes(configured.combined, `invalid scope in "permissions.deny-read": "./data/loop" (${UNRESOLVED_SCOPE})`, "config deny-read on a link loop");
      expectExcludes(configured.stdout, "READ", "config deny-read on a link loop");
      rmSync(join(proj, "goccia.json"));

      // A config's output path through such a link cannot be shown to stay in the config's directory.
      writeFileSync(join(proj, "goccia.json"), '{"audit-log": "./data/loop/audit.jsonl"}\n');
      const output = run(RUNNER, ["main.mjs", "--allow-read=./data"], { cwd: proj });
      expectExit(output, 1, "config output path through a link loop");
      expectIncludes(
        output.combined,
        `"audit-log" writes to ${join(data, "loop", "audit.jsonl")}, which has a real path with no text form in this process, or one the host could not resolve; a config may only write inside its own directory`,
        "config output path through a link loop",
      );
      expectExcludes(output.stdout, "READ", "config output path through a link loop");
      rmSync(join(proj, "goccia.json"));

      // FFI.open below such a link is refused by the ffi check itself, with the reason in the suggestion and the
      // audit event, before anything is opened.
      writeFileSync(join(proj, "ffi.mjs"), 'FFI.open("./data/loop/lib.so");\n');
      const ffi = run(RUNNER, ["ffi.mjs", "--allow-ffi=./data", "--audit-log=ffi.jsonl"], { cwd: proj });
      expectExit(ffi, 1, "FFI.open below a link loop");
      expectIncludes(ffi.combined, "PermissionDenied: ffi: ./data/loop/lib.so", "FFI.open below a link loop");
      expectIncludes(
        ffi.combined,
        "Suggestion: the library's real path has no text form in this process, or the host could not resolve it, so no ffi scope describes it",
        "FFI.open below a link loop",
      );
      expectIncludes(
        readFileSync(join(proj, "ffi.jsonl"), "utf8"),
        '"kind":"ffi.open","decision":"deny","subject":"./data/loop/lib.so"',
        "audit of FFI.open below a link loop",
      );

      // A scope spelled through a plain link still covers the directory it names.
      const throughLink = run(RUNNER, ["main.mjs", "--allow-read=./data/innerlink"], { cwd: proj });
      expectExit(throughLink, 0, "--allow-read through a plain link");
      expectLine(throughLink, "./data/innerlink/key.txt READ inner", "--allow-read through a plain link");
      expectLine(throughLink, "./data/key.txt PermissionDenied: read: ./data/key.txt", "--allow-read through a plain link");

      // A missing module under an allowed directory is still not found, not refused.
      writeFileSync(join(proj, "missing.mjs"), 'try { await import("./data/" + "absent.js"); } catch (e) { console.log(e.name + ": " + e.message); }\n');
      const absent = run(RUNNER, ["missing.mjs", "--allow-read=./data"], { cwd: proj });
      expectExit(absent, 0, "a missing module under --allow-read=./data");
      expectExcludes(absent.stdout, "PermissionDenied", "a missing module under --allow-read=./data");
      expectIncludes(absent.stdout, "absent.js", "a missing module under --allow-read=./data");
    } finally {
      clean(tmp);
    }
  }

  // A directory whose real path is just under the platform's limit holds a directory whose real path is past it.
  // `realpath` fails for everything in the inner directory (ENAMETOOLONG), while the kernel still opens a short
  // spelling through the links. Judged by the deepest ancestor that resolves, a link in the inner directory that
  // leads out of the tree would be read under a grant on the tree, past a deny scope on its target.
  if (!isWindows) {
    const tmp = makeTmp();
    const startDirectory = process.cwd();
    const inner = "s".repeat(10);
    let deep = "";
    try {
      const limit = Number(spawnSync(["getconf", "PATH_MAX", "/"]).stdout.toString().trim());
      if (!Number.isInteger(limit) || limit < 512) throw new Error(`getconf PATH_MAX / gave ${limit}`);
      // The padding keeps the link's text plus the rest of a request inside the limit wherever the temp folder is.
      const base = join(tmp, "p".repeat(24));
      const proj = join(base, "proj");
      const data = join(proj, "data");
      const outside = join(base, "outside");
      mkdirSync(data, { recursive: true });
      mkdirSync(outside, { recursive: true });
      writeFileSync(join(outside, "key.txt"), "SECRET-PLAIN\n");
      // <base>/deep/<names of 200 bytes>..., ending 8 bytes short of the limit.
      const names: string[] = [];
      let left = limit - 8 - Buffer.byteLength(join(base, "deep"));
      while (left > 202) {
        names.push("d".repeat(200));
        left -= 201;
      }
      names.push("d".repeat(left - 1));
      deep = join(base, "deep", ...names);
      mkdirSync(deep, { recursive: true });
      // Past the limit only a relative name reaches a file.
      process.chdir(deep);
      writeFileSync("key-in-deep.txt", "SECRET-LONG\n");
      mkdirSync(inner);
      symlinkSync(outside, join(inner, "evil"));
      process.chdir(startDirectory);
      symlinkSync(join("..", "..", "deep", ...names), join(data, "long"));
      const throughLink = `./data/long/${inner}/evil/key.txt`;
      const pastLimit = "./data/long/key-in-deep.txt";
      writeFileSync(join(proj, "main.mjs"), textProbe([throughLink, pastLimit]));

      for (const grants of [[`--allow-read=${join(base, "deep")}`, `--deny-read=${outside}`], ["--allow-read"]]) {
        const label = `a real path past the limit under ${grants.join(" ")}`;
        rmSync(join(proj, "audit.jsonl"), { force: true });
        const result = run(RUNNER, ["main.mjs", ...grants, "--audit-log=audit.jsonl"], { cwd: proj });
        expectExit(result, 0, label);
        expectLine(result, `${throughLink} PermissionDenied: read: ${throughLink}`, label);
        expectLine(result, `${pastLimit} PermissionDenied: read: ${pastLimit}`, label);
        expectExcludes(result.stdout, "SECRET-", label);
        const events = readEvents(join(proj, "audit.jsonl"));
        expectEvent(events, join(data, "long", inner, "evil", "key.txt"), "deny", UNRESOLVED_REASON, label);
        expectEvent(events, join(data, "long", "key-in-deep.txt"), "deny", UNRESOLVED_REASON, label);
      }

      // The tree itself resolves and is a scope; a scope inside the inner directory cannot be compared with a
      // request and is refused at start.
      const treeScope = run(RUNNER, ["main.mjs", "--allow-read=./data/long"], { cwd: proj });
      expectExit(treeScope, 0, "--allow-read on a tree just under the limit");
      const innerScope = run(RUNNER, ["main.mjs", `--deny-read=./data/long/${inner}`], { cwd: proj });
      expectExit(innerScope, 1, "--deny-read past the limit");
      expectIncludes(innerScope.combined, `Invalid scope for --deny-read: "./data/long/${inner}" (${UNRESOLVED_SCOPE})`, "--deny-read past the limit");
    } finally {
      // The inner directory is past the limit, so its entries go by relative name before the tree is removed.
      try {
        if (deep !== "") {
          process.chdir(deep);
          rmSync(join(inner, "evil"), { force: true });
          if (existsSync(inner)) rmdirSync(inner);
          rmSync("key-in-deep.txt", { force: true });
        }
      } finally {
        process.chdir(startDirectory);
        clean(tmp);
      }
    }
  }

  // On Linux a file name is any bytes. A link inside the scope that leads to a directory or a file whose real path
  // is not UTF-8 is refused, with an allow scope alone and with a deny scope on the target's directory.
  if (process.platform === "linux") {
    const tmp = makeTmp();
    try {
      const proj = join(tmp, "proj");
      const data = join(proj, "data");
      const outside = join(tmp, "outside");
      const outsidePlain = join(outside, "plain");
      mkdirSync(data, { recursive: true });
      mkdirSync(outsidePlain, { recursive: true });
      // outside/dir-<E9>, named with the single byte E9.
      const bad = Buffer.concat([Buffer.from(join(outside, "dir-")), Buffer.from([0xe9])]);
      const badKey = Buffer.concat([bad, Buffer.from("/key.txt")]);
      try {
        mkdirSync(bad);
        writeFileSync(badKey, "SECRET-BYTES\n");
        symlinkSync(bad, join(data, "badlink"));
        symlinkSync(badKey, join(data, "badfile.txt"));
      } catch (error) {
        throw new Error(`could not create a directory named with the byte E9: ${error}`);
      }
      writeFileSync(join(outsidePlain, "key.txt"), "SECRET-PLAIN\n");
      writeFileSync(join(data, "key.txt"), "ok\n");
      symlinkSync(outsidePlain, join(data, "plainlink"));
      writeFileSync(
        join(proj, "main.mjs"),
        textProbe([
          "./data/key.txt",
          "./data/plainlink/key.txt",
          "./data/badlink/key.txt",
          "./data/badfile.txt",
          "./data/badlink/new.txt",
        ]),
      );

      const runs: [string, string[]][] = [
        ["--allow-read=./data", ["--allow-read=./data"]],
        ["--allow-read=<tmp> --deny-read=<tmp>/outside", [`--allow-read=${tmp}`, `--deny-read=${outside}`]],
      ];
      for (const [label, flags] of runs) {
        for (const env of [UTF8_LOCALE, ASCII_LOCALE]) {
          const result = run(RUNNER, ["main.mjs", ...flags, "--audit-log=audit.jsonl"], { cwd: proj, env });
          const where = `${label} under LC_ALL=${env.LC_ALL}`;
          expectExit(result, 0, where);
          expectLine(result, "./data/key.txt READ ok", where);
          expectLine(result, "./data/plainlink/key.txt PermissionDenied: read: ./data/plainlink/key.txt", where);
          expectLine(result, "./data/badlink/key.txt PermissionDenied: read: ./data/badlink/key.txt", where);
          expectLine(result, "./data/badfile.txt PermissionDenied: read: ./data/badfile.txt", where);
          expectLine(result, "./data/badlink/new.txt PermissionDenied: read: ./data/badlink/new.txt", where);
          expectExcludes(result.stdout, "SECRET", where);
          const events = readEvents(join(proj, "audit.jsonl"));
          for (const name of ["badlink/key.txt", "badfile.txt", "badlink/new.txt"])
            expectEvent(events, join(data, name), "deny", UNRESOLVED_REASON, `${where}: audit of ./data/${name}`);
          if (events.some((event) => event.decision === "allow" && event.subject.includes("/bad")))
            throw new Error(`${where}: a link into the E9 directory was allowed: ${JSON.stringify(events)}`);
          rmSync(join(proj, "audit.jsonl"));
        }
      }

      // A scope that names such a link is refused at start.
      for (const [flag, scope] of [
        ["--allow-read", "./data/badlink"],
        ["--deny-read", "./data/badlink"],
        ["--deny-read", "./data/badfile.txt"],
        ["--deny-read", "./data/badlink/new"],
      ]) {
        const scoped = run(RUNNER, ["main.mjs", `${flag}=${scope}`], { cwd: proj });
        expectExit(scoped, 1, `${flag}=${scope}`);
        expectIncludes(scoped.combined, `Invalid scope for ${flag}: "${scope}" (${UNRESOLVED_SCOPE})`, `${flag}=${scope}`);
        expectExcludes(scoped.stdout, "SECRET", `${flag}=${scope}`);
      }
    } finally {
      clean(tmp);
    }
  }
}

console.log("Module specifiers and config paths with embedded NUL characters are refused...");
{
  const tmp = makeTmp();
  try {
    const proj = join(tmp, "proj");
    const data = join(proj, "data");
    const legacyPkg = join(proj, "node_modules", "legacy");
    const wildPkg = join(proj, "node_modules", "wild");
    const badPkg = join(proj, "node_modules", "badpkg");
    mkdirSync(data, { recursive: true });
    mkdirSync(legacyPkg, { recursive: true });
    mkdirSync(wildPkg, { recursive: true });
    mkdirSync(badPkg, { recursive: true });

    writeFileSync(join(data, "key.txt"), "ok\n");
    writeFileSync(join(data, "val.json"), '{"a":1}\n');
    writeFileSync(join(data, "mod.js"), "export const x = 42;\n");
    writeFileSync(join(legacyPkg, "package.json"), JSON.stringify({ name: "legacy", type: "module" }));
    writeFileSync(join(legacyPkg, "sub.js"), 'export const v = "legacy-sub";\n');
    writeFileSync(
      join(wildPkg, "package.json"),
      JSON.stringify({ name: "wild", type: "module", exports: { "./*": "./*.js" } }),
    );
    writeFileSync(join(wildPkg, "sub.js"), 'export const w = "wild-sub";\n');
    writeFileSync(
      join(badPkg, "package.json"),
      JSON.stringify({ name: "badpkg", type: "module", exports: { ".": "./index.js\u0000zzz" } }),
    );
    writeFileSync(join(badPkg, "index.js"), 'export const b = "badpkg";\n');
    // a package target with an unpaired surrogate names no file either (ADR 0372)
    mkdirSync(join(badPkg, "..", "badsurr"), { recursive: true });
    writeFileSync(
      join(badPkg, "..", "badsurr", "package.json"),
      JSON.stringify({ name: "badsurr", type: "module", exports: { ".": "./index.js\uD800" } }),
    );
    writeFileSync(join(badPkg, "..", "badsurr", "index.js"), 'export const b = "badsurr";\n');
    // the file a conversion to U+FFFD would reach instead
    writeFileSync(join(badPkg, "..", "badsurr", "index.js\uFFFD"), 'export const b = "badsurr twin";\n');

    // The issue's dynamic imports: each fails as a missing module would, and no file is read. Under a deny-read on the
    // file before the NUL the import is refused before any capability decision, so it is not PermissionDenied either.
    writeFileSync(
      join(proj, "dynamic.mjs"),
      [
        "const cases = [",
        '  ["text-mid", "./data/key.txt\\0zzz", { with: { type: "text" } }],',
        '  ["text-end", "./data/key.txt\\0", { with: { type: "text" } }],',
        '  ["json-mid", "./data/val.json\\0zzz", { with: { type: "json" } }],',
        '  ["json-end", "./data/val.json\\0", { with: { type: "json" } }],',
        '  ["bytes-mid", "./data/key.txt\\0zzz", { with: { type: "bytes" } }],',
        '  ["bytes-end", "./data/key.txt\\0", { with: { type: "bytes" } }],',
        '  ["mod-mid", "./data/mod.js\\0zzz", undefined],',
        '  ["mod-end", "./data/mod.js\\0", undefined],',
        "];",
        "for (const [label, spec, opts] of cases) {",
        "  try {",
        "    const m = opts ? await import(spec, opts) : await import(spec);",
        '    console.log(label + " LOADED " + String(m.default ?? m.x));',
        "  } catch (e) {",
        '    console.log(label + " " + e.name + ": " + JSON.stringify(e.message));',
        "  }",
        "}",
      ].join("\n") + "\n",
    );
    for (const [label, flags] of [
      ["with read grant", ["--allow-read=./data"]],
      ["without read grant", []],
      ["under a deny-read on the file before the NUL", ["--allow-read=./data", "--deny-read=./data/key.txt"]],
    ] as const) {
      const auditPath = join(proj, "audit-nul.jsonl");
      rmSync(auditPath, { force: true });
      const res = run(RUNNER, ["dynamic.mjs", ...flags, `--audit-log=${auditPath}`], { cwd: proj });
      expectExit(res, 0, `dynamic NUL imports (${label})`);
      expectExcludes(res.stdout, "LOADED", `dynamic NUL imports (${label})`);
      expectExcludes(res.stdout, "PermissionDenied", `dynamic NUL imports (${label})`);
      for (const [caseLabel, spec] of [
        ["text-mid", "./data/key.txt\u0000zzz"],
        ["text-end", "./data/key.txt\u0000"],
        ["json-mid", "./data/val.json\u0000zzz"],
        ["json-end", "./data/val.json\u0000"],
        ["bytes-mid", "./data/key.txt\u0000zzz"],
        ["bytes-end", "./data/key.txt\u0000"],
        ["mod-mid", "./data/mod.js\u0000zzz"],
        ["mod-end", "./data/mod.js\u0000"],
      ]) {
        expectIncludes(res.stdout, `${caseLabel} Error: ${JSON.stringify(`Module not found: "${spec}"`)}`, label);
      }
      const events = readEvents(auditPath);
      if (events.length > 0)
        throw new Error(`dynamic NUL imports (${label}) must not probe or read any file: ${JSON.stringify(events)}`);
    }

    // The issue's static imports, with and without a read grant.
    for (const [fileName, source, expected] of [
      ["static-mid.mjs", 'import "./data/key.txt\\0.js";\n', 'Module not found: "./data/key.txt\0.js"'],
      ["static-end.mjs", 'import "./data/mod.js\\0";\nconsole.log("LOAD" + "ED");\n', 'Module not found: "./data/mod.js\0"'],
    ]) {
      writeFileSync(join(proj, fileName), source);
      for (const [grantLabel, flags] of [
        ["with read grant", ["--allow-read=./data"]],
        ["without read grant", []],
      ] as const) {
        const res = run(RUNNER, [fileName, ...flags], { cwd: proj });
        expectExit(res, 1, `${fileName} (${grantLabel})`);
        expectIncludes(res.combined, expected, `${fileName} (${grantLabel})`);
        expectExcludes(res.combined, "ReferenceError", `${fileName} (${grantLabel})`);
        expectExcludes(res.stdout, "LOADED", `${fileName} (${grantLabel})`);
      }
    }

    // Bare specifiers (node_modules) and prefix aliases with NUL, plus a package.json exports target with NUL.
    writeFileSync(
      join(proj, "bare-and-alias.mjs"),
      [
        'for (const p of ["legacy/sub.js\\0zzz", "wild/sub.js\\0zzz", "badpkg", "badsurr", "@d/key.txt\\0zzz"]) {',
        "  try {",
        '    const m = p.startsWith("@d/") ? await import(p, { with: { type: "text" } }) : await import(p);',
        '    console.log("LOADED " + JSON.stringify(p) + " " + String(m.default ?? m.v ?? m.w ?? m.b));',
        "  } catch (e) {",
        '    console.log(JSON.stringify(p) + " -> " + e.name + ": " + JSON.stringify(e.message));',
        "  }",
        "}",
      ].join("\n") + "\n",
    );
    const bareRes = run(
      RUNNER,
      ["bare-and-alias.mjs", "--allow-import=node_modules", "--allow-read=.", "--alias", "@d/=./data/"],
      { cwd: proj },
    );
    expectExit(bareRes, 0, "bare and alias NUL imports");
    expectExcludes(bareRes.stdout, "LOADED", "bare and alias NUL imports");
    expectIncludes(bareRes.stdout, 'Module not found: \\"legacy/sub.js\\u0000zzz\\"', "bare legacy NUL");
    expectIncludes(bareRes.stdout, 'Module not found: \\"wild/sub.js\\u0000zzz\\"', "bare wild NUL");
    expectIncludes(bareRes.stdout, 'Module not found: \\"badpkg\\"', "package.json exports NUL target");
    expectIncludes(bareRes.stdout, 'Module not found: \\"badsurr\\"', "package.json exports surrogate target");
    expectIncludes(bareRes.stdout, 'Module not found: \\"@d/key.txt\\u0000zzz\\"', "prefix alias NUL");

    // Sandbox mode dynamic import with NUL.
    writeFileSync(
      join(proj, "sandbox-import.mjs"),
      [
        "try {",
        '  const m = await import("/data/key.txt\\0zzz", { with: { type: "text" } });',
        '  console.log("LOADED " + m.default);',
        "} catch (e) {",
        '  console.log(e.name + ": " + JSON.stringify(e.message));',
        "}",
      ].join("\n") + "\n",
    );
    const sbRes = run(RUNNER, ["sandbox-import.mjs", "--sandbox", "--copy", "./data=/data"], { cwd: proj });
    expectExit(sbRes, 0, "sandbox NUL import");
    expectExcludes(sbRes.stdout, "LOADED", "sandbox NUL import");
    expectIncludes(sbRes.stdout, 'Error: "Module not found: \\"/data/key.txt\\u0000zzz\\""', "sandbox NUL import");

    // A registered module is never reached through a specifier with a NUL in a directory name, which the registry's key
    // would otherwise judge by the text before the NUL. The same module loads by its own name.
    mkdirSync(join(proj, "lib"));
    writeFileSync(
      join(proj, "virtual.mjs"),
      [
        'console.log("GOOD " + (await import("./lib/v.js")).default);',
        "try {",
        '  const m = await import("./lib\\0zz/v.js");',
        '  console.log("LOAD" + "ED " + m.default);',
        "} catch (e) {",
        '  console.log(e.name + ": " + JSON.stringify(e.message));',
        "}",
      ].join("\n") + "\n",
    );
    const virtualRes = run(RUNNER, ["virtual.mjs", "--module", `${join(proj, "lib", "v.js")}=export default 7`], {
      cwd: proj,
    });
    expectExit(virtualRes, 0, "registered module behind a NUL");
    expectIncludes(virtualRes.stdout, "GOOD 7", "registered module behind a NUL");
    expectExcludes(virtualRes.stdout, "LOADED", "registered module behind a NUL");
    expectIncludes(virtualRes.stdout, 'Error: "Module not found: \\"./lib\\u0000zz/v.js\\""', "registered module behind a NUL");

    // Paths a config names: each fails as a missing file would, never reading the file named before the NUL. A read
    // scope judges such a path by the text before the NUL, the file a host call would reach, so a deny-read on that
    // file still denies it; a scope with a NUL is refused. (sandbox.copy, sandbox.copy-rw and log are refused when the config is read:
    // test-cli-config.ts.)
    const configCases: {
      label: string;
      files: Record<string, string>;
      config: Record<string, unknown>;
      flags?: string[];
      script?: string;
      expected: string[];
    }[] = [
      {
        label: "import-map",
        files: { "map.json": JSON.stringify({ imports: { x: "./real.js" } }), "real.js": "export const x = 7;\n" },
        config: { "import-map": "./map.json\u0000zzz" },
        script: 'import { x } from "x";\nconsole.log("LOAD" + "ED " + x);\n',
        expected: ["Import map not found"],
      },
      {
        label: "imports target",
        files: { "real.js": "export const x = 99;\n" },
        config: { imports: { m: "./real.js\u0000zzz" } },
        script: 'import { x } from "m";\nconsole.log("LOAD" + "ED " + x);\n',
        expected: ['Module not found: "m"'],
      },
      {
        label: "globals module",
        files: { "g.js": 'console.log("LOAD" + "ED"); export const G = 1;\n' },
        config: { globals: ["./g.js\u0000zzz"] },
        expected: ["Module not found:", 'g.js\0zzz"'],
      },
      {
        // a `..` after the NUL's segment would fold it away and name ./g.js (ADR 0372)
        label: "globals module folded by dot-dot",
        files: { "g.js": 'console.log("LOAD" + "ED"); export const G = 1;\n' },
        config: { globals: ["./x\u0000/../g.js"] },
        expected: ["Module not found:", 'x\0/../g.js"'],
      },
      {
        label: "module manifest folded by dot-dot",
        files: { "m.mjs": 'console.log("LOAD" + "ED");\nexport default { "v:mod": "export const v = 5;" };\n' },
        config: { modules: ["./x\u0000/../m.mjs"] },
        expected: ["Module not found:", 'x\0/../m.mjs"'],
      },
      {
        label: "globals data file",
        files: { "secret.json": '{"LEAK": "SECRET"}\n' },
        config: { globals: ["./secret.json\u0000.json"] },
        expected: ["Unable to open file", `secret.json\0.json": ${MALFORMED_PATH.slice(1, -1)}`],
      },
      {
        label: "globals data file under a deny-read on the file before the NUL",
        files: { "secret.json": '{"LEAK": "SECRET"}\n' },
        config: {
          globals: ["./secret.json\u0000.json"],
          permissions: { "allow-read": ["."], "deny-read": ["./secret.json"] },
        },
        expected: ["PermissionDenied: read:"],
      },
      {
        label: "globals data file under --deny-read on the file before the NUL",
        files: { "secret.json": '{"LEAK": "SECRET"}\n' },
        config: { globals: ["./secret.json\u0000.json"] },
        flags: ["--deny-read=./secret.json"],
        expected: ["PermissionDenied: read:"],
      },
      {
        label: "modules",
        files: { "mods.json": JSON.stringify({ "v:mod": 'console.log("LOAD" + "ED"); export const v = 5;' }) },
        config: { modules: ["./mods.json\u0000zzz"] },
        expected: ["Cannot read the module manifest"],
      },
      {
        label: "host-environment",
        files: { "env.js": 'console.log("LOAD" + "ED");\n' },
        config: { "host-environment": "./env.js\u0000zzz" },
        expected: ['Module not found: "./env.js\0zzz"'],
      },
      {
        label: "deny-read scope",
        files: { "key.txt": "ok\n" },
        config: { permissions: { "allow-read": ["."], "deny-read": ["./key.txt\u0000zzz"] } },
        expected: [`invalid scope in "permissions.deny-read": "./key.txt\0zzz" ${MALFORMED_PATH}`],
      },
      {
        label: "deny-read scope ending in a NUL",
        files: { "key.txt": "ok\n" },
        config: { permissions: { "allow-read": ["."], "deny-read": ["./key.txt\u0000"] } },
        expected: [`invalid scope in "permissions.deny-read": "./key.txt\0" ${MALFORMED_PATH}`],
      },
      {
        label: "allow-read scope",
        files: { "key.txt": "ok\n" },
        config: { permissions: { "allow-read": ["./key.txt\u0000zzz"] } },
        expected: [`invalid scope in "permissions.allow-read": "./key.txt\0zzz" ${MALFORMED_PATH}`],
      },
      {
        // An import scope's node_modules ceiling is a path too (ADR 0372).
        label: "allow-import scope",
        files: {},
        config: { permissions: { "allow-import": ["node_modules=./x\u0000zz"] } },
        expected: [`invalid scope in "permissions.allow-import": "node_modules=./x\0zz" ${MALFORMED_PATH}`],
      },
      {
        label: "deny-import scope",
        files: {},
        config: { permissions: { "allow-import": ["node_modules"], "deny-import": ["node_modules=./x\u0000"] } },
        expected: [`invalid scope in "permissions.deny-import": "node_modules=./x\0" ${MALFORMED_PATH}`],
      },
    ];
    for (const c of configCases) {
      const dir = join(tmp, `cfg-${c.label.replace(/[^a-z]+/g, "-")}`);
      mkdirSync(dir);
      for (const [name, text] of Object.entries(c.files)) writeFileSync(join(dir, name), text);
      writeFileSync(join(dir, "goccia.json"), JSON.stringify(c.config));
      writeFileSync(
        join(dir, "run.mjs"),
        c.script ?? 'console.log("RAN " + (typeof LEAK === "undefined" ? "" : LEAK));\n',
      );
      const res = run(RUNNER, ["run.mjs", "-P", ...(c.flags ?? [])], { cwd: dir });
      expectExit(res, 1, `config ${c.label} with NUL`);
      for (const text of c.expected) expectIncludes(res.combined, text, `config ${c.label} with NUL`);
      expectExcludes(res.stdout, "LOADED", `config ${c.label} with NUL`);
      expectExcludes(res.stdout, "RAN", `config ${c.label} with NUL`);
    }
  } finally {
    clean(tmp);
  }
}

console.log("Module specifiers and config paths with an unpaired surrogate are refused in every locale...");
// The scripts print "R" + "AN" and "LO" + "ADED", so a refusal's code frame, which
// shows the script's source, never holds the marker the checks look for.
{
  // No file name holds a lone surrogate (ADR 0372). Each request below names a file beside two that a lossy
  // conversion would reach instead, the one named without the surrogate and the one with U+FFFD in its place, and
  // each fails as a request for a missing file does, under every locale and whatever the read scopes say.
  const FFFD = "\uFFFD";
  const tmp = makeTmp();
  try {
    const proj = join(tmp, "proj");
    const data = join(proj, "data");
    const legacyPkg = join(proj, "node_modules", "legacy");
    mkdirSync(data, { recursive: true });
    mkdirSync(legacyPkg, { recursive: true });
    mkdirSync(join(proj, "lib"));
    for (const name of ["key.txt", `key${FFFD}.txt`, `ke${FFFD}y.txt`, `${FFFD}key.txt`]) writeFileSync(join(data, name), "LOADED\n");
    for (const name of ["val.json", `val${FFFD}.json`]) writeFileSync(join(data, name), '{"a":"LOADED"}\n');
    for (const name of ["mod.js", `mod${FFFD}.js`, `mo${FFFD}d.js`]) writeFileSync(join(data, name), 'export const x = "LOADED";\n');
    writeFileSync(join(legacyPkg, "package.json"), JSON.stringify({ name: "legacy", type: "module" }));
    for (const name of ["sub.js", `sub${FFFD}.js`]) writeFileSync(join(legacyPkg, name), 'export const v = "LOADED";\n');

    const dynamicCases: [string, string, string | undefined][] = [
      ["text-start", "./data/\\uD800key.txt", "text"],
      ["text-mid", "./data/ke\\uDBFFy.txt", "text"],
      ["text-end", "./data/key\\uDC00.txt", "text"],
      ["json-end", "./data/val\\uDFFF.json", "json"],
      ["bytes-mid", "./data/ke\\uD800y.txt", "bytes"],
      ["mod-mid", "./data/mo\\uDC00d.js", undefined],
      ["mod-end", "./data/mod\\uD800.js", undefined],
      ["mod-pair-reversed", "./data/mod\\uDC00\\uD800.js", undefined],
      ["dir", "./da\\uD800ta/mod.js", undefined],
    ];
    writeFileSync(
      join(proj, "dynamic.mjs"),
      [
        "const cases = [",
        ...dynamicCases.map(
          ([label, spec, type]) =>
            `  [${JSON.stringify(label)}, "${spec}", ${type ? `{ with: { type: ${JSON.stringify(type)} } }` : "undefined"}],`,
        ),
        "];",
        "for (const [label, spec, opts] of cases) {",
        "  try {",
        "    const m = opts ? await import(spec, opts) : await import(spec);",
        '    console.log(label + " LO" + "ADED " + String(m.default ?? m.x));',
        "  } catch (e) {",
        '    console.log(label + " " + e.name + ": " + JSON.stringify(e.message));',
        "  }",
        "}",
        // the file: URL keeps the character's place as U+FFFD's bytes, as Node's does
        'console.log("resolve " + import.meta.resolve("./data/mod\\uD800.js").split("/").pop());',
      ].join("\n") + "\n",
    );
    const evalSpec = (spec: string): string => JSON.parse(`"${spec}"`);
    for (const [localeLabel, locale] of [
      ["LC_ALL=C", ASCII_LOCALE],
      ["a UTF-8 locale", UTF8_LOCALE],
      ["a Latin-1 locale", LATIN1_LOCALE],
    ] as const) {
      for (const [label, flags] of [
        ["with a read grant", ["--allow-read=./data"]],
        ["without a read grant", []],
        ["under a deny-read on the files a conversion would reach", ["--allow-read=./data", "--deny-read=./data/key.txt", "--deny-read=./data/mod.js"]],
        ["under an allow-read of only the files a conversion would reach", ["--allow-read=./data/key.txt", "--allow-read=./data/val.json", "--allow-read=./data/mod.js"]],
      ] as const) {
        const context = `dynamic surrogate imports (${label}, ${localeLabel})`;
        const auditPath = join(proj, "audit-surrogate.jsonl");
        rmSync(auditPath, { force: true });
        const res = run(RUNNER, ["dynamic.mjs", ...flags, `--audit-log=${auditPath}`], { cwd: proj, env: locale });
        expectExit(res, 0, context);
        expectExcludes(res.stdout, "LOADED", context);
        expectExcludes(res.stdout, "PermissionDenied", context);
        for (const [caseLabel, spec] of dynamicCases)
          expectIncludes(res.stdout, `${caseLabel} Error: ${JSON.stringify(`Module not found: "${evalSpec(spec)}"`)}`, context);
        expectIncludes(res.stdout, "resolve mod%EF%BF%BD.js", context);
        const events = readEvents(auditPath);
        if (events.length > 0) throw new Error(`${context} must not probe or read any file: ${JSON.stringify(events)}`);
      }

      // A static import, a bare specifier, a prefix alias, a sandbox path and a registered module's directory.
      writeFileSync(join(proj, "static.mjs"), 'import { x } from "./data/mod\\uD800.js";\nconsole.log("R" + "AN " + x);\n');
      const staticRes = run(RUNNER, ["static.mjs", "--allow-read=./data"], { cwd: proj, env: locale });
      expectExit(staticRes, 1, `static surrogate import (${localeLabel})`);
      expectIncludes(staticRes.combined, 'Module not found: "./data/mod', `static surrogate import (${localeLabel})`);
      expectExcludes(staticRes.combined, 'Module not found: "./data/mod.js"', `static surrogate import (${localeLabel})`);
      expectExcludes(staticRes.stdout, "RAN", `static surrogate import (${localeLabel})`);

      writeFileSync(
        join(proj, "bare-and-alias.mjs"),
        [
          'for (const p of ["legacy/sub\\uD800.js", "@d/key\\uDC00.txt", "./lib\\uD800/v.js", "./lib/v\\uDC00.js"]) {',
          "  try {",
          '    const m = p.startsWith("@d/") ? await import(p, { with: { type: "text" } }) : await import(p);',
          '    console.log("LO" + "ADED " + JSON.stringify(p) + " " + String(m.default ?? m.v));',
          "  } catch (e) {",
          '    console.log(JSON.stringify(p) + " -> " + e.name + ": " + JSON.stringify(e.message));',
          "  }",
          "}",
          'console.log("GOOD " + (await import("./lib/v.js")).default);',
        ].join("\n") + "\n",
      );
      const bareRes = run(
        RUNNER,
        [
          "bare-and-alias.mjs",
          "--allow-import=node_modules",
          "--allow-read=.",
          "--alias",
          "@d/=./data/",
          "--module",
          `${join(proj, "lib", "v.js")}=export default 7`,
        ],
        { cwd: proj, env: locale },
      );
      expectExit(bareRes, 0, `bare, alias and registered surrogate imports (${localeLabel})`);
      expectExcludes(bareRes.stdout, "LOADED", `bare, alias and registered surrogate imports (${localeLabel})`);
      expectIncludes(bareRes.stdout, "GOOD 7", `bare, alias and registered surrogate imports (${localeLabel})`);
      for (const spec of ["legacy/sub\\ud800.js", "@d/key\\udc00.txt", "./lib\\ud800/v.js", "./lib/v\\udc00.js"])
        expectIncludes(bareRes.stdout, `Module not found: \\"${spec}\\"`, `surrogate import ${spec} (${localeLabel})`);

      writeFileSync(
        join(proj, "sandbox-import.mjs"),
        [
          "try {",
          '  const m = await import("/data/key\\uD800.txt", { with: { type: "text" } });',
          '  console.log("LO" + "ADED " + m.default);',
          "} catch (e) {",
          '  console.log(e.name + ": " + JSON.stringify(e.message));',
          "}",
          'console.log("resolve " + import.meta.resolve("/data/key\\uD800.txt"));',
        ].join("\n") + "\n",
      );
      const sbRes = run(RUNNER, ["sandbox-import.mjs", "--sandbox", "--copy", "./data=/data"], { cwd: proj, env: locale });
      expectExit(sbRes, 0, `sandbox surrogate import (${localeLabel})`);
      expectExcludes(sbRes.stdout, "LOADED", `sandbox surrogate import (${localeLabel})`);
      expectIncludes(sbRes.stdout, 'Error: "Module not found: \\"/data/key\\ud800.txt\\""', `sandbox surrogate import (${localeLabel})`);
      expectIncludes(sbRes.stdout, "resolve file:///data/key%EF%BF%BD.txt", `sandbox surrogate resolve (${localeLabel})`);
    }

    // Paths a config names: each fails as a missing file would, never reading a file a conversion would reach, and
    // a read scope with a lone surrogate is refused as one with a NUL is. Each case runs where the file named
    // without the surrogate and the one with U+FFFD in its place both exist and would print LOADED.
    const twins = (name: string, at: number, text: string): Record<string, string> => ({
      [name]: text,
      [name.slice(0, at) + FFFD + name.slice(at)]: text,
    });
    const configCases: {
      label: string;
      files: Record<string, string>;
      config: Record<string, unknown>;
      flags?: string[];
      script?: string;
      expected: string[];
      unexpected?: string[];
    }[] = [
      {
        label: "import-map",
        files: { ...twins("map.json", 3, JSON.stringify({ imports: { x: "./real.js" } })), "real.js": 'export const x = "LOADED";\n' },
        config: { "import-map": "./map\uD800.json" },
        script: 'import { x } from "x";\nconsole.log("R" + "AN " + x);\n',
        expected: ["Import map not found", MALFORMED_PATH],
      },
      {
        label: "imports target",
        files: twins("real.js", 4, 'export const x = "LOADED";\n'),
        config: { imports: { m: "./real\uDC00.js" } },
        script: 'import { x } from "m";\nconsole.log("R" + "AN " + x);\n',
        expected: ['Module not found: "m"'],
      },
      // A repeatable option ("globals", "modules", "alias", "global") keeps its values as 8-bit text, which would put
      // U+FFFD in the surrogate's place, so the config refuses such a value as it is read, naming it.
      {
        label: "globals module",
        files: twins("g.js", 1, 'console.log("LOADED"); export const G = 1;\n'),
        config: { globals: ["./g\uD800.js"] },
        expected: ['"globals" names ./g', MALFORMED_PATH],
      },
      {
        label: "globals data file",
        files: twins("secret.json", 6, '{"LEAK": "LOADED"}\n'),
        config: { globals: ["./secret\uD800.json"] },
        expected: ['"globals" names ./secret', MALFORMED_PATH],
      },
      {
        label: "globals data file under a deny-read on the files a conversion would reach",
        files: twins("secret.json", 6, '{"LEAK": "LOADED"}\n'),
        config: {
          globals: ["./secret\uDC00.json"],
          permissions: { "allow-read": ["."], "deny-read": ["./secret.json", `./secret${FFFD}.json`] },
        },
        expected: ['"globals" names ./secret', MALFORMED_PATH],
      },
      {
        label: "globals data file under --deny-read on the file named without the surrogate",
        files: twins("secret.json", 6, '{"LEAK": "LOADED"}\n'),
        config: { globals: ["./secret\uD800.json"] },
        flags: ["--deny-read=./secret.json"],
        expected: ['"globals" names ./secret', MALFORMED_PATH],
      },
      {
        label: "modules",
        files: twins("mods.json", 4, JSON.stringify({ "v:mod": 'console.log("LOADED"); export const v = 5;' })),
        config: { modules: ["./mods\uD800.json"] },
        script: 'import { v } from "v:mod";\nconsole.log("R" + "AN " + v);\n',
        expected: ['"modules" names ./mods', MALFORMED_PATH],
      },
      {
        label: "alias",
        files: { ...twins("d/key.txt", 1, "LOADED\n") },
        config: { alias: ["@d/=./d\uD800/"] },
        script: 'const m = await import("@d/key.txt", { with: { type: "text" } });\nconsole.log("R" + "AN " + m.default);\n',
        expected: ['"alias" names @d/=./d', MALFORMED_PATH],
      },
      {
        label: "inline global",
        files: {},
        config: { global: ["LEAK=a\uDC00b"] },
        expected: ['"global" holds an unpaired surrogate'],
      },
      {
        label: "host-environment",
        files: twins("env.js", 3, 'console.log("LOADED");\n'),
        config: { "host-environment": "./env\uDC00.js" },
        expected: ['Module not found: "./env', MALFORMED_PATH],
        unexpected: ['Module not found: "./env.js"'],
      },
      {
        label: "deny-read scope",
        files: twins("key.txt", 3, "LOADED\n"),
        config: { permissions: { "allow-read": ["."], "deny-read": ["./key\uD800.txt"] } },
        expected: ['invalid scope in "permissions.deny-read": "./key', MALFORMED_PATH],
      },
      {
        label: "allow-read scope",
        files: twins("key.txt", 3, "LOADED\n"),
        config: { permissions: { "allow-read": ["./key.txt\uDC00"] } },
        expected: ['invalid scope in "permissions.allow-read": "./key.txt', MALFORMED_PATH],
      },
      {
        label: "allow-ffi scope",
        files: twins("l.so", 3, "not a library\n"),
        config: { permissions: { "allow-ffi": ["./l.so\uD800"] } },
        expected: ['invalid scope in "permissions.allow-ffi": "./l.so', MALFORMED_PATH],
      },
      // A `..` after the segment that holds the surrogate would fold that segment away and name the file after it;
      // such a path is never folded, so each kind of config path is refused or not found as any other with one is.
      {
        label: "allow-read scope folded by dot-dot",
        files: { "data/key.txt": "LOADED\n" },
        config: { permissions: { "allow-read": ["./x\uD800/../data/key.txt"] } },
        expected: ['invalid scope in "permissions.allow-read": "./x', MALFORMED_PATH],
      },
      {
        label: "deny-read scope folded by dot-dot",
        files: { "data/key.txt": "LOADED\n" },
        config: { permissions: { "allow-read": ["."], "deny-read": ["./x\uDC00/../data/key.txt"] } },
        expected: ['invalid scope in "permissions.deny-read": "./x', MALFORMED_PATH],
      },
      {
        label: "allow-ffi scope folded by dot-dot",
        files: { "l.so": "not a library\n" },
        config: { permissions: { "allow-ffi": ["./x\uD800/../l.so"] } },
        expected: ['invalid scope in "permissions.allow-ffi": "./x', MALFORMED_PATH],
      },
      {
        label: "allow-import scope folded by dot-dot",
        files: { "nm/node_modules/pkg/index.js": 'console.log("LOADED");\n' },
        config: { permissions: { "allow-import": ["node_modules=./x\uD800/../nm"] } },
        expected: ['invalid scope in "permissions.allow-import": "node_modules=./x', MALFORMED_PATH],
      },
      {
        label: "import map folded by dot-dot",
        files: { "im.json": JSON.stringify({ imports: { m: "./real.js" } }), "real.js": 'export const x = "LOADED";\n' },
        config: { "import-map": "./x\uD800/../im.json" },
        script: 'import { x } from "m";\nconsole.log("R" + "AN " + x);\n',
        expected: ["Import map not found", MALFORMED_PATH],
      },
      {
        label: "imports target folded by dot-dot",
        files: { "real.js": 'export const x = "LOADED";\n' },
        config: { imports: { m: "./x\uDC00/../real.js" } },
        script: 'import { x } from "m";\nconsole.log("R" + "AN " + x);\n',
        expected: ['Module not found: "m"'],
      },
      {
        label: "host-environment folded by dot-dot",
        files: { "env.js": 'console.log("LOADED");\n' },
        config: { "host-environment": "./x\uDC00/../env.js" },
        expected: ['Module not found: "./x', MALFORMED_PATH],
      },
      {
        // An import scope's node_modules ceiling is a path too.
        label: "allow-import scope",
        files: { "x/node_modules/pkg/index.js": 'console.log("LOADED");\n' },
        config: { permissions: { "allow-import": ["node_modules=./x\uD800"] } },
        expected: ['invalid scope in "permissions.allow-import": "node_modules=./x', MALFORMED_PATH],
      },
      {
        label: "deny-import scope",
        files: { "x/node_modules/pkg/index.js": 'console.log("LOADED");\n' },
        config: { permissions: { "allow-import": ["node_modules"], "deny-import": ["node_modules=./x\uDC00"] } },
        expected: ['invalid scope in "permissions.deny-import": "node_modules=./x', MALFORMED_PATH],
      },
    ];
    for (const c of configCases) {
      const dir = join(tmp, `cfg-surrogate-${c.label.replace(/[^a-z]+/g, "-")}`);
      mkdirSync(dir);
      for (const [name, text] of Object.entries(c.files)) {
        mkdirSync(join(dir, name, ".."), { recursive: true });
        writeFileSync(join(dir, name), text);
      }
      writeFileSync(join(dir, "goccia.json"), JSON.stringify(c.config));
      writeFileSync(
        join(dir, "run.mjs"),
        c.script ?? 'console.log("R" + "AN " + (typeof LEAK === "undefined" ? "" : LEAK));\n',
      );
      for (const [localeLabel, locale] of [
        ["LC_ALL=C", ASCII_LOCALE],
        ["a UTF-8 locale", UTF8_LOCALE],
        ["a Latin-1 locale", LATIN1_LOCALE],
      ] as const) {
        const context = `config ${c.label} with a lone surrogate (${localeLabel})`;
        const res = run(RUNNER, ["run.mjs", "-P", ...(c.flags ?? [])], { cwd: dir, env: locale });
        expectExit(res, 1, context);
        for (const text of c.expected) expectIncludes(res.combined, text, context);
        for (const text of c.unexpected ?? []) expectExcludes(res.combined, text, context);
        expectExcludes(res.combined, "LOADED", context);
        expectExcludes(res.stdout, "RAN", context);
      }
    }
  } finally {
    clean(tmp);
  }
}

// -- a volume without a drive letter -------------------------------------------------

/** Runs a PowerShell script, kept in the directory `dir`, with `args` as its `$args`, and answers what it printed. */
function powershell(dir: string, script: string, ...args: string[]): string {
  const file = join(dir, "script.ps1");
  writeFileSync(file, `$ErrorActionPreference = 'Stop'\n${script}`);
  const result = spawnSync(
    ["powershell", "-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass", "-File", file, ...args],
  );
  const output = result.stdout.toString().trim();
  if (result.exitCode !== 0) throw new Error(`PowerShell exited ${result.exitCode}:\n${output}\n${result.stderr.toString()}`);
  return output;
}

/**
 * Makes a 64 MB NTFS volume in the file `disk`, without a drive letter or a mount folder, and answers its root
 * directory, `\\?\Volume{<GUID>}\`. Undefined when this process may not: only an administrator can attach a disk.
 * `dir` holds the scripts that do it.
 */
function attachVolumeWithoutALetter(dir: string, disk: string): string | undefined {
  const commands = join(dir, "attach.txt");
  writeFileSync(commands, [
    `create vdisk file="${disk}" maximum=64 type=expandable`,
    `select vdisk file="${disk}"`,
    "attach vdisk",
    "create partition primary",
    "format fs=ntfs quick",
  ].join("\r\n"));
  const root = powershell(dir, `
    $user = [Security.Principal.WindowsPrincipal][Security.Principal.WindowsIdentity]::GetCurrent()
    if (-not $user.IsInRole([Security.Principal.WindowsBuiltInRole]::Administrator)) { 'not an administrator'; exit 0 }
    $output = diskpart /s $args[0]
    if ($LASTEXITCODE -ne 0) { $output; exit 1 }
    $partition = Get-DiskImage $args[1] | Get-Disk | Get-Partition | Select-Object -Last 1
    $volume = ($partition | Get-Volume).UniqueId
    foreach ($path in $partition.AccessPaths) {
      if ($path -ne $volume) { $partition | Remove-PartitionAccessPath -AccessPath $path }
    }
    $volume`, commands, disk);
  if (root === "not an administrator") return undefined;
  if (!/^\\\\\?\\Volume\{[0-9a-f-]+\}\\$/i.test(root)) throw new Error(`not a volume's root directory: ${JSON.stringify(root)}`);
  return root;
}

/** Detaches the disk in the file `disk`, if it got as far as being attached, and deletes the file. */
function removeVolume(dir: string, disk: string): void {
  if (!existsSync(disk)) return;
  powershell(dir, "if ((Get-DiskImage $args[0]).Attached) { Dismount-DiskImage $args[0] | Out-Null }", disk);
  rmSync(disk);
}

if (isWindows) {
  console.log("A path on a volume without a drive letter is judged where it is (#2878)...");
  const tmp = makeTmp();
  // Not in `tmp`: diskpart takes no apostrophe in a quoted file name.
  const disk = join(process.env.SystemRoot ?? "C:\\Windows", "Temp", `${basename(tmp)}.vhd`);
  const links: string[] = [];
  const link = (kind: "/J" | "/D", path: string, target: string): void => {
    const made = spawnSync(["cmd", "/c", "mklink", kind, path, target]);
    if (made.exitCode !== 0) throw new Error(`mklink ${kind} ${path} ${target}: ${made.stderr.toString()}`);
    links.push(path);
  };
  let failure: unknown;
  /** Runs `step`; the first step that fails is what the whole check fails with. */
  const attempt = (step: () => void): void => {
    try {
      step();
    } catch (error) {
      if (failure === undefined) failure = error;
      else console.error(error);
    }
  };
  attempt(() => {
    const volume = attachVolumeWithoutALetter(tmp, disk);
    if (volume === undefined) {
      if (process.env.GITHUB_ACTIONS === "true") throw new Error("the runner is no administrator, so the check cannot run");
      console.log("  skipped: only an administrator can attach a volume");
      return;
    }
    const proj = join(tmp, "proj");
    const data = join(proj, "data");
    mkdirSync(data, { recursive: true });
    writeFileSync(join(data, "plain.txt"), "in the project\n");
    // The volume is filled through a link to its root directory, which no run below goes through.
    link("/J", join(tmp, "root"), volume);
    const files = join(tmp, "root", "files");
    const app = join(tmp, "root", "app");
    mkdirSync(join(files, "sub"), { recursive: true });
    mkdirSync(app);
    writeFileSync(join(files, "key.txt"), "on the volume\n");
    writeFileSync(join(files, "sub", "key.txt"), "below it\n");
    writeFileSync(join(files, "value.js"), 'export const value = "module on the volume";\n');
    cpSync(resolve("fixtures", "ffi", "libfixture.dll"), join(files, "lib.dll"));
    writeFileSync(join(app, "value.js"), 'export const value = "the project runs";\n');
    writeFileSync(
      join(app, "main.mjs"),
      'import { value } from "./value.js";\nconsole.log(value);\n' +
        'console.log(new URL("./value.js", import.meta.url).href === import.meta.resolve("./value.js"), import.meta.url);\n' +
        'try { FFI.open(new URL("../files/lib.dll", import.meta.url)).close(); console.log("opened"); } catch (e) { console.log(e.name); }\n' +
        'for (const p of ["./value.js", "../files/value.js"])\n' +
        '  await import(p).then(() => console.log(p + " loaded"), (e) => console.log(p + " " + e.name));\n',
    );
    link("/J", join(data, "junction"), `${volume}files`);
    link("/D", join(data, "link"), `${volume}files`);

    const reads = [
      "data/plain.txt", "data/junction/key.txt", "data/link/key.txt", "data/junction/sub/key.txt", "data/junction/value.js",
    ];
    writeFileSync(
      join(proj, "main.mjs"),
      `for (const p of ${JSON.stringify([...reads, "data/junction/sub/absent.txt"])})\n` +
        '  await import("./" + p, { with: { type: "text" } }).then((m) => console.log(p + " read"), (e) => console.log(p + " " + e.name));\n',
    );
    const onVolume = reads.slice(1);
    const absent = "data/junction/sub/absent.txt";
    /** Runs main.mjs and compares which of the files it read; `absentDenied`: the missing one is refused, not missing. */
    const check = (label: string, flags: string[], read: string[], absentDenied: boolean): void => {
      const result = run(RUNNER, ["main.mjs", ...flags], { cwd: proj });
      expectExit(result, 0, label);
      const expected = [
        ...reads.map((path) => `${path} ${read.includes(path) ? "read" : "PermissionDenied"}`),
        `${absent} ${absentDenied ? "PermissionDenied" : "Error"}`,
      ];
      expectLines(result, expected, label);
    };

    check("a grant of the directory that holds the links", ["--allow-read=./data", "--audit-log=audit.jsonl"],
      ["data/plain.txt"], true);
    const denied = readFileSync(join(proj, "audit.jsonl"), "utf8").split("\n").filter((line) => line.includes("key.txt"));
    const subject = JSON.stringify(`${volume}files\\key.txt`);
    if (denied.length !== 3 || !denied[0].includes(`"decision":"deny","subject":${subject}`))
      throw new Error(`expected three refusals, the first of ${subject}, got:\n${denied.join("\n")}`);
    for (const scope of ["./data/junction", "./data/link", `${volume}files`, `${volume}files\\`, volume, volume.slice(0, -1)]) {
      check(`--allow-read=${scope}`, [`--allow-read=${scope}`], onVolume, false);
      check(`--deny-read=${scope}`, ["--allow-read", `--deny-read=${scope}`], ["data/plain.txt"], true);
    }
    const notBelow = reads.filter((path) => path !== "data/junction/sub/key.txt");
    for (const scope of ["./data/link/sub", `${volume}files\\sub`, `${volume.toUpperCase()}FILES\\SUB`])
      check(`--deny-read=${scope}`, ["--allow-read", `--deny-read=${scope}`], notBelow, true);
    check("a denied name that is not there yet", ["--allow-read", `--deny-read=${volume}files\\sub\\absent.txt`], reads, true);

    // A project on the volume, named by the volume and through a link.
    for (const entry of [`${volume}app\\main.mjs`, join(tmp, "root", "app", "main.mjs")]) {
      const plain = run(RUNNER, [entry], { cwd: proj });
      expectExit(plain, 0, entry);
      const url = `true file:////%3F/${encodeURIComponent(volume.slice(4, -1))}/app/main.mjs`;
      expectLines(plain, ["the project runs", url, "./value.js PermissionDenied", "../files/value.js PermissionDenied"], entry);
      const granted = run(RUNNER, [entry, `--allow-read=${volume}app`, `--allow-ffi=${volume}files`], { cwd: proj });
      expectExit(granted, 0, `${entry} with its directory granted`);
      expectLines(granted, ["the project runs", url, "opened", "./value.js loaded", "../files/value.js PermissionDenied"],
        `${entry} with its directory granted`);
    }

    writeFileSync(join(proj, "ffi.mjs"),
      'try { FFI.open("./data/junction/lib.dll").close(); console.log("opened"); } catch (e) { console.log(e.name); }\n');
    for (const [flags, answer] of [
      [["--allow-ffi=./data"], "PermissionDenied"],
      [["--allow-ffi=./data/link"], "opened"],
      [[`--allow-ffi=${volume}files`], "opened"],
      [["--allow-ffi"], "opened"],
      [["--allow-ffi", `--deny-ffi=${volume}files`], "PermissionDenied"],
    ] as const) {
      const opened = run(RUNNER, ["ffi.mjs", ...flags], { cwd: proj });
      expectExit(opened, 0, `FFI.open with ${flags.join(" ")}`);
      expectLines(opened, [answer], `FFI.open with ${flags.join(" ")}`);
    }

    // The sandbox takes a directory of the volume in and writes it back.
    writeFileSync(join(proj, "sandbox.mjs"),
      'import { readFileSync, writeFileSync } from "fs";\n' +
        'writeFileSync("/in/key.txt", readFileSync("/in/key.txt", "utf8") + "and changed\\n");\n');
    const sandboxed = run(RUNNER, ["sandbox.mjs", `--copy-rw=${volume}files=/in`], { cwd: proj });
    expectExit(sandboxed, 0, "--copy-rw of a directory on the volume");
    const written = readFileSync(join(files, "key.txt"), "utf8");
    if (written !== "on the volume\nand changed\n") throw new Error(`--copy-rw of a directory on the volume wrote ${JSON.stringify(written)}`);
  });
  for (const path of links.reverse()) attempt(() => removeLink(path));
  attempt(() => removeVolume(tmp, disk));
  if (failure !== undefined) throw failure;
  clean(tmp);
}

clean(privateHome);
console.log("\nAll test-cli-permissions.ts tests passed.");
