#!/usr/bin/env node
// Checks the wasm32-wasip1 builds of GocciaRunner and GocciaTestRunner
// (docs/webassembly.md) beyond what the test suite covers:
// - each module imports only WASI preview 1;
// - GocciaRunner ends at its --timeout a script that never stops, and one
//   stuck in a BigInt operation, which on WebAssembly has no timer thread to
//   do it, and one whose deadline passes in a pass of a TextDecoder that
//   charges no instructions;
// - GocciaRunner's --max-instructions stops at the same instruction whether the
//   fast loop or the full interpreter charges it;
// - GocciaTestRunner runs a directory in one instance: a file that times out
//   leaves the next file's engine as fresh as the first one's;
// - a program from stdin runs, with its output, errors and exit code, when the
//   host preopens no directory, or none but /.goccia, and a run that names a
//   file then fails with an error naming it;
// - a script's imports, data files included, load when the host preopens its
//   directory under a relative name, or directly below or as /;
// - a run finds the directory the host preopens itself: as a --copy source, as
//   an argument, for --config, for a config's log file and for a snapshot;
// - GocciaRunner's fetch() goes through the host's fetch device when the host
//   offers one, and fails without connecting when it does not
//   (check-wasm-fetch.js);
// - a sandbox run (--sandbox) starts nested runs, on the module's one thread;
// - a built-in that walks a nested value, started again from inside it, ends in
//   a RangeError the script catches, not in a trap of the host's stack;
// - import() loads a module again after every save, also within one second
//   (lib/check-module-reload.js);
// - a run whose output has no reader any more ends with its own exit code, and
//   one whose output goes to a full device says so and fails;
// - with --icu-data, the directory of ICU's data from scripts/build-wasm-icu.sh:
//   GocciaRunner formats with a locale's data when the host offers the file,
//   formats as a module without ICU does when it offers none, and finds the
//   fetch device beside the data's directory.
//
//   node scripts/check-wasm-modules.js [--icu-data <directory>] <GocciaRunner module> <GocciaTestRunner module>

'use strict';

const { spawnSync } = require('child_process');
const fs = require('fs');
const os = require('os');
const path = require('path');

const { checkFetch } = require('./check-wasm-fetch');
const { checkModuleReload } = require('./lib/check-module-reload');

const RUN_WASI = path.join(__dirname, 'run-wasi.js');
const WASI_MODULE = 'wasi_snapshot_preview1';
const TIMEOUT_MS = 1000;

async function checkImports(module) {
  const compiled = await WebAssembly.compile(fs.readFileSync(module));
  const others = WebAssembly.Module.imports(compiled).filter((i) => i.module !== WASI_MODULE);
  if (others.length > 0) {
    throw new Error(`${module} imports beyond ${WASI_MODULE}: ` +
      others.map((i) => `${i.module}.${i.name}`).join(', '));
  }
  console.log(`${module}: imports only ${WASI_MODULE}`);
}

// dir null: the host preopens no directory for the run
function runModule(module, dir, args, hostOptions = [], input = '') {
  const started = Date.now();
  const result = spawnSync(process.execPath,
    ['--no-warnings', RUN_WASI, ...(dir === null ? ['--no-dir'] : ['--dir', dir]), ...hostOptions, path.resolve(module), ...args],
    { encoding: 'utf8', timeout: 60000, input });
  return { status: result.status, output: `${result.stdout}${result.stderr}`, elapsed: Date.now() - started };
}

function withScratch(files, check) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'goccia-wasm-check-'));
  try {
    for (const [name, text] of Object.entries(files)) {
      fs.mkdirSync(path.dirname(path.join(dir, name)), { recursive: true });
      fs.writeFileSync(path.join(dir, name), text);
    }
    check(dir);
  } finally {
    fs.rmSync(dir, { recursive: true, force: true });
  }
}

function checkTimeout(runner, name, source) {
  withScratch({ 'script.js': source }, (dir) => {
    const r = runModule(runner, dir, ['--compat-while-loops', `--timeout=${TIMEOUT_MS}`, path.join(dir, 'script.js')]);
    if (r.status !== 1 || !r.output.includes(`timed out after ${TIMEOUT_MS}ms`)) {
      throw new Error(`${name} did not time out (exit ${r.status}, ${r.elapsed} ms):\n${r.output}`);
    }
    console.log(`${runner}: ${name} times out after ${r.elapsed} ms`);
  });
}

// TextDecoder.prototype.decode first charges its bytes to the instruction counter, which reads the clock once in 8,192
// units: it counts the text, looks for a byte without a code point (a single-byte encoding), or copies the bytes of a
// SharedArrayBuffer. Then a pass only looks at the limits, once in 4,096 bytes: it writes the text, or looks for such a
// byte in the copy. The module's clock stands still here but for 1 ms at each reading, so nothing depends on the
// machine's speed. The run reads it about 120 times before the decode, 256 times in the first pass over 2^21 bytes and
// 512 times in the second. The limit falls in the middle of the second when its looks read the clock. When they do not,
// the run prints its last line and ends well
function checkUnchargedLooks(runner) {
  const decodes = [
    ['utf-8', 'new Uint8Array(2 ** 21)'],
    ['utf-16le', 'new Uint8Array(2 ** 21)'],
    ['gbk', 'new Uint8Array(2 ** 21)'],
    ['windows-1253', 'new Uint8Array(2 ** 21)'],
    ['windows-1253', 'new Uint8Array(new SharedArrayBuffer(2 ** 21))'],
  ];
  for (const [encoding, bytes] of decodes) {
    const source = `const bytes = ${bytes};\nconst decoder = new TextDecoder("${encoding}", { fatal: true });\n` +
      'console.log("decoding");\ndecoder.decode(bytes);\nconsole.log("decoded");\n';
    withScratch({ 'script.js': source }, (dir) => {
      const r = runModule(runner, dir, ['--timeout=640ms', path.join(dir, 'script.js')], ['--clock-step', '1']);
      if (r.status !== 1 || !r.output.includes('decoding') || !r.output.includes('timed out after 640ms')) {
        throw new Error(`a ${encoding} decode of ${bytes} did not time out in the pass that charges nothing ` +
          `(exit ${r.status}):\n${r.output}`);
      }
    });
  }
  console.log(`${runner}: ${decodes.length} decodes time out in a pass that charges nothing`);
}

// Loops, calls, accessors, constructors, generators, callbacks from built-ins, and caught throws
// from a plain instruction, an accessor, a built-in, its callback and a constructor
const COUNTED_SCRIPT = `
const add = (a, b) => a + b;
class Base { constructor(x) { this.x = x; } get double() { return this.x * 2; } }
class Derived extends Base { constructor(x) { super(x); this.y = x; } }
function* upTo(n) { let i = 0; while (i < n) { yield i; i = i + 1; } }
let n = 0;
let i = 0;
while (i < 9000) { n = add(n, i) | 0; i = i + 1; if (i % 7 === 0) continue; n = n ^ i; }
for (const v of upTo(500)) n = n + v;
for (const v of [3, 1, 2]) n = n + new Derived(v).double;
n = n + [5, 4, 9, 1].sort((a, b) => a - b).map((x) => x + 1)[0];
class Refuses { constructor() { throw 1; } get x() { throw 1; } }
const throwers = [() => null.x, () => Refuses.prototype.x, () => [].reduce(add), () => [1].map(() => { throw 1; }),
  () => new Refuses(), () => new Derived(1n).double];
for (const v of upTo(60)) try { throwers[v % 6](); } catch { n = n + 1; }
console.log("ran to its end");
`;

// Finds the smallest --max-instructions the script runs under, then runs it at that limit and one below with the
// function profile on, which keeps every instruction out of the fast loop
function checkInstructionCount(runner) {
  withScratch({ 'script.js': COUNTED_SCRIPT }, (dir) => {
    const finishes = (limit, ...flags) => {
      const r = runModule(runner, dir, ['--compat-while-loops', '--compat-function', `--max-instructions=${limit}`,
        ...flags, path.join(dir, 'script.js')]);
      if (r.status === 0 && r.output.includes('ran to its end')) return true;
      if (r.status === 1 && r.output.includes(`exceeded instruction limit of ${limit}`)) return false;
      throw new Error(`a run limited to ${limit} instructions neither finished nor stopped at its limit ` +
        `(exit ${r.status}):\n${r.output}`);
    };
    let below = 1;
    let enough = 1000000;
    if (finishes(below) || !finishes(enough)) throw new Error(`the script does not take 2 to ${enough} instructions`);
    while (enough - below > 1) {
      const middle = Math.floor((below + enough) / 2);
      if (finishes(middle)) enough = middle; else below = middle;
    }
    const interpreted = ['--profile=functions', `--profile-output=${path.join(dir, 'profile.json')}`];
    if (!finishes(enough, ...interpreted) || finishes(below, ...interpreted)) {
      throw new Error(`a script needs ${enough} instructions in the fast loop and another number outside it`);
    }
    console.log(`${runner}: a script takes ${enough} instructions with the fast loop and without it`);
  });
}

function checkDirectoryRun(testRunner) {
  withScratch({
    'a-spins.js': 'test("spins", () => { while (true) {} });\n',
    'b-passes.js': 'test("passes", () => { expect([1, 2].map((x) => x * 2)).toEqual([2, 4]); });\n',
  }, (dir) => {
    const r = runModule(testRunner, dir, ['-P', '--no-progress', '--compat-while-loops', `--timeout=${TIMEOUT_MS}`, dir]);
    if (!/Passed: 1\b/.test(r.output) || !/Failed: 1\b/.test(r.output)) {
      throw new Error(`a directory run did not fail the spinning file alone (exit ${r.status}):\n${r.output}`);
    }
    console.log(`${testRunner}: a directory run fails the file that times out and passes the next`);
  });
}

// FreePascal's runtime takes the first preopened directory as the current one and has none without: asking it for one
// (SysUtils.GetCurrentDir) then leaves an I/O error pending that drops the output that follows or ends the run
// (HostCurrentDirectory in source/shared/Goccia.FileUtils.pas)
function checkNoDirectory(runner, testRunner) {
  const logs = 'console.log("from stdin", 1 + 1);\n';
  const throws = 'console.log("before");\nthrow new TypeError("boom");\n';
  const spins = 'console.log("before");\nwhile (true) {}\n';
  const grows = 'console.log("before");\nconst all = [];\nwhile (true) { all.push(new Array(1000).fill(1)); }\n';
  const passes = 'test("adds", () => { console.log("in test"); expect(1 + 1).toBe(2); });\n';
  const fails = 'test("adds", () => { console.log("in test"); expect(1 + 1).toBe(3); });\n';
  const loops = '--compat-while-loops';
  // [module, arguments, stdin, exit code, what the output holds]
  const cases = [
    [runner, [], logs, 0, ['from stdin 2']],
    [runner, [`--timeout=${TIMEOUT_MS}`], logs, 0, ['from stdin 2']],
    [runner, ['--max-memory=64000000'], logs, 0, ['from stdin 2']],
    [runner, ['--output=json'], logs, 0, ['"ok":true', '"stdout":"from stdin 2\\n"']],
    [runner, ['--output=compact-json'], logs, 0, ['"ok":true', '"output":["from stdin 2"]']],
    [runner, ['--print'], '1 + 1;\n', 0, ['\n2\n']],
    [runner, [], throws, 1, ['before', 'TypeError: boom', '<stdin>:2']],
    [runner, ['--output=compact-json'], throws, 1, ['"ok":false', '"output":["before"]', '"message":"boom"']],
    [runner, [], 'let x = ;\n', 1, ['SyntaxError', '<stdin>:1:9']],
    [runner, [loops, `--timeout=${TIMEOUT_MS}`], spins, 1, ['before', `timed out after ${TIMEOUT_MS}ms`]],
    [runner, [loops, '--max-memory=8000000'], grows, 1, ['before', 'RangeError', 'memory limit']],
    [runner, [], 'import { a } from "./missing.js";\nconsole.log(a);\n', 1, ['Module not found: "./missing.js"']],
    [runner, ['missing.js'], '', 1, ['Path not found: missing.js']],
    [runner, ['--output=compact-json', 'missing.js'], '', 1, ['"ok":false', 'Path not found: missing.js']],
    [testRunner, [], passes, 0, ['in test', 'Passed: 1']],
    [testRunner, [], fails, 1, ['in test', 'Failed: 1', 'Expected 2 to be 3']],
    [testRunner, ['--output=compact-json'], passes, 0, ['"passed": 1', '"failed": 0']],
    [testRunner, [loops, `--timeout=${TIMEOUT_MS}`], 'test("spins", () => { while (true) {} });\n', 1,
      [`timed out after ${TIMEOUT_MS}ms`]],
    [testRunner, ['missing.js'], '', 1, ['Path not found: missing.js']],
  ];
  // --fetch-device preopens /.goccia, so that is then the only directory
  for (const [host, hostOptions] of [['no directory', []], ['only /.goccia', ['--fetch-device']]]) {
    for (const [module, args, input, status, expected] of cases) {
      const r = runModule(module, null, args, hostOptions, input);
      const missing = expected.filter((text) => !r.output.includes(text));
      if (r.status !== status || missing.length > 0) {
        throw new Error(`${[module, ...args].join(' ')} on a host that preopens ${host}, given\n${input}\n` +
          `exited ${r.status}, not ${status}, or lacks ${JSON.stringify(missing)}:\n${r.output}`);
      }
    }
    console.log(`${runner}, ${testRunner}: ${cases.length} runs report as elsewhere on a host that preopens ${host}`);
  }
}

// FreePascal's runtime keeps a preopened directory's name as the host spells it, so under a relative one an expanded
// path was not absolute, and the module loader took an imported data file for JavaScript
// (source/shared/Goccia.WASIPreopens.pas). Its ExpandFileName also got the first component of a path wrong.
function checkDirectoryNames(runner, testRunner) {
  const names = ['data.json', 'data.toml', 'data.yaml', 'table.csv', 'module.js'];
  const imports = (prefix) => ['{ json }', '{ toml }', '{ yaml }', '{ "0" as row }', '{ js }']
    .map((bindings, i) => `import ${bindings} from "${prefix}${names[i]}";\n`).join('');
  const prints = 'console.log("read", json, toml, yaml, row.csv, js);\n';
  const output = 'read 1 2 3 4 5';
  withScratch({
    'project/data.json': '{"json":1}\n',
    'project/data.toml': 'toml = 2\n',
    'project/data.yaml': 'yaml: 3\n',
    'project/table.csv': 'csv\n4\n',
    'project/module.js': 'export const js = 5;\n',
    'project/main.js': imports('./') + prints,
    'project/sub/main.js': imports('../') + prints,
    'project/throws.js': '\nthrow new TypeError("boom");\n',
    'project/missing.js': 'import { a } from "./nowhere.json";\nconsole.log(a);\n',
    'project/main.test.js': imports('./') +
      'test("reads", () => { expect([json, toml, yaml, js]).toEqual([1, 2, 3, 5]); });\n',
    'beside/data.json': '{"json":6}\n',
    'project/outside.js': 'import { json } from "../beside/data.json";\nconsole.log("beside", json);\n',
    ...Object.fromEntries([['app', '/app/'], ['js', '/js/'], ['root', '/'], ['drive', 'C:/p/'],
      ['drive-root', 'C:/']].map(([name, directory]) =>
      [`project/same-${name}.js`, `import * as a from "./module.js";\nimport * as b from "${directory}module.js";\n` +
        'console.log("same", a === b);\n'])),
    'project/base.json': '{"timeout": 60000}\n',
    'project/extends-drive.json': '{"extends": "C:/p/base.json"}\n',
    'project/extends-drive-root.json': '{"extends": "C:/base.json"}\n',
    'project/url.js': 'export const url = import.meta.url;\nconsole.log(url);\n',
    'project/nested.js': 'import { json } from "./shared/data.json";\nimport { json as rooted } from "/shared/data.json";\n' +
      'console.log("nested", json, rooted);\n',
  }, (dir) => {
    const project = path.join(dir, 'project');
    // [module, arguments, exit code, what the output holds]
    const cases = [
      [runner, ['main.js'], 0, [output]],
      [runner, ['./main.js'], 0, [output]],
      [runner, ['--allow-read', 'sub/main.js'], 0, [output]],
      [runner, ['throws.js'], 1, ['TypeError: boom', 'throws.js:2']],
      [runner, ['missing.js'], 1, ['Module not found: "./nowhere.json"', 'missing.js:1']],
      [runner, ['--copy=.=/copy', '--entry=/copy/main.js'], 0, [output]],
      [testRunner, ['-P', '--no-progress', 'main.test.js'], 0, ['Passed: 1', 'Failed: 0']],
    ];
    const rooted = [
      [runner, ['/main.js'], 0, [output]],
      [runner, ['--allow-read', '/sub/main.js'], 0, [output]],
      [runner, ['same-root.js'], 0, ['same true']],
    ];
    // on Windows, a host names a directory with its drive (#3361)
    const drive = (directory, name) => [
      [runner, [`${directory}main.js`], 0, [output]],
      [runner, ['--allow-read', `${directory}sub/main.js`], 0, [output]],
      [runner, ['url.js'], 0, [`file:///${directory}url.js`]],
      [runner, [`same-${name}.js`], 0, ['same true']],
      [runner, [`--config=extends-${name}.json`, 'main.js'], 0, [output]],
    ];
    const hosts = [
      ['.', [], cases],
      // also what WasmEdge makes of --dir /app:<host>
      ['app', [], [...cases, [runner, ['/app/main.js'], 0, [output]], [runner, ['same-app.js'], 0, ['same true']]]],
      ['/app', [], [...cases, [runner, ['/app/main.js'], 0, [output]]]],
      // FreePascal took the first two characters of a path for a drive before fpc-toolchain 3.3.1+19 (#3281)
      ['js', [], [...cases, [runner, ['/js/main.js'], 0, [output]], [runner, ['same-js.js'], 0, ['same true']]]],
      ['/js', [], [...cases, [runner, ['/js/main.js'], 0, [output]], [runner, ['same-js.js'], 0, ['same true']]]],
      ['/', [], [...cases, ...rooted]],
      // two levels or more above /host/cwd, so its name is /
      ['../..', [], [...cases, ...rooted]],
      ['../../..', [], [...cases, ...rooted]],
      ['C:\\p', [], [...cases, ...drive('C:/p/', 'drive'), [runner, ['C:\\p\\main.js'], 0, [output]]]],
      ['C:/p', [], [...cases, ...drive('C:/p/', 'drive')]],
      ['C:\\', [], [...cases, ...drive('C:/', 'drive-root')]],
      // Node's host does not find `.` in a directory whose name ends with a slash, which --copy asks for
      ['C:/', [], drive('C:/', 'drive-root')],
      ['.', ['--dir', `${path.join(dir, 'beside')}::../beside`],
        [[runner, ['--allow-read', 'outside.js'], 0, ['beside 6']]]],
      ['.', ['--dir', `${path.join(dir, 'beside')}::shared`],
        [[runner, ['--allow-read', 'nested.js'], 0, ['nested 6 6']]]],
    ];
    for (const [name, hostOptions, runs] of hosts) {
      for (const [module, args, status, expected] of runs) {
        const r = runModule(module, `${project}::${name}`, args, hostOptions);
        const missing = expected.filter((text) => !r.output.includes(text));
        if (r.status !== status || missing.length > 0) {
          throw new Error(`${[module, ...args].join(' ')} with its directory preopened as ${name} exited ${r.status}, ` +
            `not ${status}, or lacks ${JSON.stringify(missing)}:\n${r.output}`);
        }
      }
    }
    console.log(`${runner}, ${testRunner}: imports load from a directory preopened as ., app, /app, js, /js, /, ../.., ` +
      '../../.., C:\\p, C:/p, C:\\ or C:/, and from others beside and below it');
  });
}

// FreePascal's runtime finds what lies below a preopened directory, but not the directory at its own name
// (HostDirectoryExists in source/shared/Goccia.FileUtils.pas)
function checkPreopenedDirectory(runner, testRunner) {
  withScratch({
    'main.js': 'console.log("ran", typeof first);\n',
    'writes.js': 'import { writeFileSync } from "fs";\nwriteFileSync("/copy/written.txt", "back");\n',
    'main.test.js': 'test("matches", () => { expect(1).toMatchSnapshot(); });\n',
    'globals.json': '{"first":1}\n',
    'goccia.json': '{"log":"run.log","globals":["globals.json"]}\n',
  }, (dir) => {
    const main = path.join(dir, 'main.js');
    // [module, arguments, what the output holds, the file the run leaves and what that holds]
    const cases = [
      [runner, [`--copy=${dir}=/copy`, '--entry=/copy/main.js'], 'ran'],
      [runner, [`--copy=${dir}/=/copy`, '--entry=/copy/main.js'], 'ran'],
      [runner, ['--copy=.=/copy', '--entry=/copy/main.js'], 'ran'],
      [runner, [`--copy-rw=${dir}=/copy`, '--entry=/copy/writes.js'], '1 file(s) written', 'written.txt', 'back'],
      [runner, [`--config=${dir}`, main], 'ran number', 'run.log', 'ran number'],
      // on CI the test runner writes a new snapshot only when asked to
      [testRunner, ['-P', '--no-progress', '--update-snapshots', path.join(dir, 'main.test.js')], 'Passed: 1',
        path.join('__snapshots__', 'main.test.js.snap'), 'matches'],
    ];
    for (const [module, args, expected, file, text] of cases) {
      const r = runModule(module, dir, args);
      const left = file && fs.existsSync(path.join(dir, file)) ? fs.readFileSync(path.join(dir, file), 'utf8') : '';
      if (r.status !== 0 || !r.output.includes(expected) || (file && !left.includes(text))) {
        throw new Error(`${[module, ...args].join(' ')} with ${dir} preopened exited ${r.status}, not 0, or lacks ` +
          `${JSON.stringify(expected)}${file ? `, or left ${JSON.stringify(left)} in ${file}` : ''}:\n${r.output}`);
      }
    }
    console.log(`${runner}, ${testRunner}: --copy, --copy-rw, --config, a config's log and a snapshot find the ` +
      'preopened directory itself');
  });
}

// The data's file is read on the first use of Intl, so the script's output tells the two runs apart
function checkIntl(runner, icuData) {
  const script = [
    'console.log(new Intl.NumberFormat("de-DE").format(1234567.891));',
    'console.log(new Intl.DateTimeFormat("ja-JP", { timeZone: "UTC", dateStyle: "long" }).format(new Date(0)));',
    '',
  ].join('\n');
  withScratch({ 'intl.js': script }, (dir) => {
    const withData = runModule(runner, dir, [path.join(dir, 'intl.js')], ['--icu-data', icuData]);
    if (withData.status !== 0 || !withData.output.includes('1.234.567,891') ||
        !withData.output.includes('1970年1月1日')) {
      throw new Error(`Intl did not format with ICU's data (exit ${withData.status}):\n${withData.output}`);
    }
    console.log(`${runner}: formats de-DE and ja-JP with ICU's data in ${withData.elapsed} ms`);
    const withoutData = runModule(runner, dir, [path.join(dir, 'intl.js')]);
    if (withoutData.status !== 0 || withoutData.output.includes('1.234.567,891')) {
      throw new Error(`without ICU's data, Intl did not run as it does without ICU (exit ${withoutData.status}):\n` +
        withoutData.output);
    }
    console.log(`${runner}: without ICU's data, Intl runs without locale data`);
  });
}

function parseArguments(argv) {
  let icuData = null;
  const modules = [];
  for (let i = 0; i < argv.length; i++) {
    if (argv[i] === '--icu-data') {
      if (i + 1 >= argv.length) throw new Error('--icu-data needs a directory');
      icuData = path.resolve(argv[++i]);
    } else {
      modules.push(argv[i]);
    }
  }
  if (modules.length !== 2) {
    throw new Error('usage: node scripts/check-wasm-modules.js [--icu-data <directory>] ' +
      '<GocciaRunner module> <GocciaTestRunner module>');
  }
  return { icuData, runner: modules[0], testRunner: modules[1] };
}

// The levels a built-in walks count toward the native stack guard (NativeDepth in source/engine/Goccia.Core.pas):
// each call alone stays within its own limit, and all of them together were past the host's stack
const RECURSIONS = {
  'JSON.stringify of arrays from a getter':
    'const again = () => JSON.stringify(wrap({ get a() { calls++; return again(); } }, (v) => [v]));',
  'JSON.stringify of objects from toJSON':
    'const again = () => JSON.stringify(wrap({ toJSON() { calls++; return again(); } }, (v) => ({ v })));',
  'JSON.parse from a reviver':
    'const text = "[".repeat(100) + "]".repeat(100);\n' +
    'const again = () => JSON.parse(text, (key, value) => { calls++; return again(); });',
  'flat and JSON.stringify by turns':
    'const again = () => {\n  const a = [];\n' +
    '  const text = () => JSON.stringify(wrap({ get a() { calls++; return again(); } }, (v) => [v]));\n' +
    '  Object.defineProperty(a, 0, { get: text });\n' +
    '  return wrap(a, (v) => [v]).flat(Infinity);\n};',
};

function checkRecursion(runner) {
  for (const [name, again] of Object.entries(RECURSIONS)) {
    const source = 'let calls = 0;\n' +
      'const wrap = (v, around) => { for (const _ of Array(100).keys()) v = around(v); return v; };\n' +
      `${again}\ntry { again(); } catch (e) { console.log(e.name, calls > 5); }\n` +
      // what the failed calls counted is given back
      'const nest = "[".repeat(900) + "]".repeat(900);\nconsole.log(JSON.stringify(JSON.parse(nest)) === nest);\n';
    const r = runModule(runner, null, [], [], source);
    if (r.status !== 0 || !r.output.includes('RangeError true\ntrue')) {
      throw new Error(`${runner}: ${name}, nested until it is refused: exit ${r.status}\n${r.output.slice(0, 2000)}`);
    }
  }
  console.log(`${runner}: ${Object.keys(RECURSIONS).length} recursions through built-ins end in a RangeError`);
}

// A sandbox run and the runs its scripts start are all on the module's one thread (docs/sandbox-host.md)
function checkSandbox(runner) {
  const nested = 'import { runScript } from "goccia";\n';
  const files = {
    'value.js': '({ a: [1, 2] });\n',
    'nested.js': `${nested}const kept = [1, 2, 3];\nconst r = runScript("/value.js");\n` +
      'console.log(JSON.stringify(r.result), kept.join());\n',
    'shell.js': 'import { $ } from "goccia";\nconsole.log((await $`goccia /value.js && echo ran`.text()).trim());\n',
    'spins.js': 'console.log("spinning");\nwhile (true) {}\n',
    'late.js': `${nested}const r = runScript("/spins.js");\nconsole.log(r.failureKind);\n`,
    // each run starts the next until the host's stack or the nesting limit ends it
    'deep.js': `${nested}let how;\ntry { const r = runScript("/deep.js"); how = r.ok ? r.stdout.trim() : r.failureKind; }\n` +
      'catch (e) { how = e.name; }\nconsole.log(how);\n',
    // a value too deep for the stack that is left fails its run: no part of it is missing without an error
    'deep-value.js': 'let v = 1;\nfor (const _ of Array(900).keys()) v = [v];\nv;\n',
    'copies.js': `${nested}const depth = (v) => { let n = 0; for (const _ of Array(1000).keys()) if (Array.isArray(v)) { v = v[0]; n++; } return [n, v].join(); };\n` +
      'const at = (n) => n ? [n - 1].map(at)[0] : runScript("/deep-value.js");\n' +
      'const near = at(10), far = at(200);\n' +
      'console.log(depth(near.result), far.ok ? depth(far.result) : /RangeError/.exec(far.error)?.[0]);\n',
    // recurses until the stack is out, and tries a nested run on the way back until one works
    'dig.js': `${nested}const names = new Set();\nconst dig = () => {\n  let got = "low";\n` +
      '  try { got = [1].map(dig)[0]; } catch (e) { names.add(e.name); }\n' +
      '  if (got === "low") try { if (runScript("/value.js").ok) got = "ran"; } catch (e) { names.add(e.name); }\n' +
      '  return got;\n};\nconsole.log(dig(), [...names].join());\n',
  };
  // [arguments, exit codes, what the output holds: one of these]
  const cases = [
    [['--entry=/nested.js'], [0], ['{"a":[1,2]} 1,2,3']],
    [['--entry=/shell.js'], [0], ['ran']],
    [['--compat-while-loops', `--timeout=${TIMEOUT_MS}`, '--entry=/late.js'], [0, 1], ['timeout', 'timed out']],
    [['--entry=/deep.js'], [0], ['RangeError', 'resource-limit']],
    [['--entry=/copies.js'], [0], ['900,1 RangeError']],
    [['--entry=/dig.js'], [0], ['ran RangeError']],
  ];
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'wasm-sandbox-'));
  try {
    for (const [name, text] of Object.entries(files)) fs.writeFileSync(path.join(dir, name), text);
    for (const [args, statuses, texts] of cases) {
      const r = runModule(runner, dir, ['--sandbox', `--copy=${dir}=/`, ...args]);
      if (!statuses.includes(r.status) || !texts.some((text) => r.output.includes(text)))
        throw new Error(`${runner} --sandbox ${args.join(' ')}: exit ${r.status}, not ${statuses.join(' or ')} with ` +
          `${texts.join(' or ')}\n${r.output}`);
    }
  } finally {
    fs.rmSync(dir, { recursive: true, force: true });
  }
  console.log(`${runner}: a sandbox run and its nested runs work on the module's one thread`);
}

// WASI's fd_write says why a write failed: `pipe` for a reader that has gone, `nospc` for a full device
function checkFailedWrites(runner) {
  const source = 'const start = Date.now();\nwhile (Date.now() - start < 1000) {}\nconsole.log("line");\n"x".repeat(2000);\n';
  withScratch({ 'long.js': source }, (dir) => {
    const run = (line) => {
      const errors = path.join(dir, 'errors');
      const status = path.join(dir, 'status');
      const result = spawnSync('sh', ['-c', line, 'sh', process.execPath, '--no-warnings', RUN_WASI, '--dir', dir, path.resolve(runner),
        '--compat-while-loops', '--print', path.join(dir, 'long.js')],
      { encoding: 'utf8', timeout: 60000, env: { ...process.env, ERRORS: errors, STATUS: status } });
      if (result.error) throw result.error;
      return { status: fs.readFileSync(status, 'utf8').trim(), errors: fs.readFileSync(errors, 'utf8') };
    };
    const gone = run(`trap '' PIPE; { "$@" 2>"$ERRORS"; echo "$?" >"$STATUS"; } | :`);
    if (gone.status !== '0' || gone.errors !== '')
      throw new Error(`${runner}: with the reader of its output gone, expected exit 0 and no error, got ${gone.status}:\n${gone.errors}`);
    const full = run('"$@" >/dev/full 2>"$ERRORS"; echo "$?" >"$STATUS"');
    if (full.status !== '1' || !full.errors.includes('Error: cannot write to standard output: No space left on device'))
      throw new Error(`${runner}: with its output on a full device, expected exit 1 and an error, got ${full.status}:\n${full.errors}`);
  });
  console.log(`${runner}: a reader that has gone is no error, and a full device is one`);
}

async function checkReload(runner) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'goccia-wasm-check-'));
  try {
    await checkModuleReload([process.execPath, '--no-warnings', RUN_WASI, '--dir', dir, path.resolve(runner)], dir);
  } finally {
    fs.rmSync(dir, { recursive: true, force: true });
  }
  console.log(`${runner}: import() loads a module again after every save within one second`);
}

async function main() {
  const { icuData, runner, testRunner } = parseArguments(process.argv.slice(2));
  await checkImports(runner);
  await checkImports(testRunner);
  checkTimeout(runner, 'a script that never stops', 'let i = 0;\nwhile (true) { i++; }\n');
  checkTimeout(runner, 'a BigInt operation', 'const x = (1n << 4000000n) - 1n;\nconsole.log(String(x * x).length);\n');
  checkUnchargedLooks(runner);
  checkInstructionCount(runner);
  checkDirectoryRun(testRunner);
  checkNoDirectory(runner, testRunner);
  checkDirectoryNames(runner, testRunner);
  checkPreopenedDirectory(runner, testRunner);
  checkSandbox(runner);
  checkRecursion(runner);
  checkFailedWrites(runner);
  await checkReload(runner);
  if (icuData) checkIntl(runner, icuData);
  await checkFetch(runner, icuData ? ['--icu-data', icuData] : []);
}

main().catch((error) => {
  console.error(error.message ?? error);
  process.exitCode = 1;
});
