#!/usr/bin/env node
// Checks the wasm32-wasip1 builds of GocciaRunner and GocciaTestRunner
// (docs/webassembly.md) beyond what the test suite covers: each module imports
// only WASI preview 1, and GocciaRunner ends a script that never stops at its
// --timeout, which on WebAssembly has no timer thread to do it.
//
//   node scripts/check-wasm-modules.js <GocciaRunner module> <GocciaTestRunner module>

'use strict';

const { spawnSync } = require('child_process');
const fs = require('fs');
const os = require('os');
const path = require('path');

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

function checkTimeout(runner) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'goccia-wasm-check-'));
  try {
    const script = path.join(dir, 'forever.js');
    fs.writeFileSync(script, 'let i = 0;\nwhile (true) { i++; }\n');
    const started = Date.now();
    const result = spawnSync(process.execPath, ['--no-warnings', RUN_WASI, '--dir', dir, path.resolve(runner),
      '--compat-while-loops', `--timeout=${TIMEOUT_MS}`, script], { encoding: 'utf8', timeout: 60000 });
    const elapsed = Date.now() - started;
    const output = `${result.stdout}${result.stderr}`;
    if (result.status !== 1 || !output.includes(`timed out after ${TIMEOUT_MS}ms`)) {
      throw new Error(`a script that never stops did not time out (exit ${result.status}, ${elapsed} ms):\n${output}`);
    }
    console.log(`${runner}: a script that never stops times out after ${elapsed} ms`);
  } finally {
    fs.rmSync(dir, { recursive: true, force: true });
  }
}

async function main() {
  const [runner, testRunner] = process.argv.slice(2);
  if (!runner || !testRunner) {
    throw new Error('usage: node scripts/check-wasm-modules.js <GocciaRunner module> <GocciaTestRunner module>');
  }
  await checkImports(runner);
  await checkImports(testRunner);
  checkTimeout(runner);
}

main().catch((error) => {
  console.error(error.message ?? error);
  process.exitCode = 1;
});
