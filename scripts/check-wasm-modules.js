#!/usr/bin/env node
// Checks the wasm32-wasip1 builds of GocciaRunner and GocciaTestRunner
// (docs/webassembly.md) beyond what the test suite covers:
// - each module imports only WASI preview 1;
// - GocciaRunner ends at its --timeout a script that never stops, and one
//   stuck in a BigInt operation, which on WebAssembly has no timer thread to
//   do it;
// - GocciaTestRunner runs a directory in one instance: a file that times out
//   leaves the next file's engine as fresh as the first one's;
// - GocciaRunner's fetch() goes through the host's fetch device when the host
//   offers one, and fails without connecting when it does not
//   (check-wasm-fetch.js).
//
//   node scripts/check-wasm-modules.js <GocciaRunner module> <GocciaTestRunner module>

'use strict';

const { spawnSync } = require('child_process');
const fs = require('fs');
const os = require('os');
const path = require('path');

const { checkFetch } = require('./check-wasm-fetch');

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

function runModule(module, dir, args) {
  const started = Date.now();
  const result = spawnSync(process.execPath, ['--no-warnings', RUN_WASI, '--dir', dir, path.resolve(module), ...args],
    { encoding: 'utf8', timeout: 60000 });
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

function checkDirectoryRun(testRunner) {
  withScratch({
    'suite/a-spins.js': 'test("spins", () => { while (true) {} });\n',
    'suite/b-passes.js': 'test("passes", () => { expect([1, 2].map((x) => x * 2)).toEqual([2, 4]); });\n',
  }, (dir) => {
    // a directory below the preopened one: FPC's WASI runtime does not find the preopened directory itself
    const r = runModule(testRunner, dir, ['-P', '--no-progress', '--compat-while-loops', `--timeout=${TIMEOUT_MS}`,
      path.join(dir, 'suite')]);
    if (!/Passed: 1\b/.test(r.output) || !/Failed: 1\b/.test(r.output)) {
      throw new Error(`a directory run did not fail the spinning file alone (exit ${r.status}):\n${r.output}`);
    }
    console.log(`${testRunner}: a directory run fails the file that times out and passes the next`);
  });
}

async function main() {
  const [runner, testRunner] = process.argv.slice(2);
  if (!runner || !testRunner) {
    throw new Error('usage: node scripts/check-wasm-modules.js <GocciaRunner module> <GocciaTestRunner module>');
  }
  await checkImports(runner);
  await checkImports(testRunner);
  checkTimeout(runner, 'a script that never stops', 'let i = 0;\nwhile (true) { i++; }\n');
  checkTimeout(runner, 'a BigInt operation', 'const x = (1n << 4000000n) - 1n;\nconsole.log(String(x * x).length);\n');
  checkDirectoryRun(testRunner);
  await checkFetch(runner);
}

main().catch((error) => {
  console.error(error.message ?? error);
  process.exitCode = 1;
});
