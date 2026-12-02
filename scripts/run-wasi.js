#!/usr/bin/env node
// Runs a WASI preview 1 module, such as the wasm32-wasip1 build of
// GocciaRunner or GocciaTestRunner (docs/webassembly.md), under Node's
// node:wasi and exits with its exit code.
//
//   node scripts/run-wasi.js [--dir <path>]... <module> [arguments...]
//
// Each --dir preopens a host directory at the same path inside the module, so
// paths in the arguments mean what they mean outside it; without one, the
// current directory is preopened. The module's current directory is the
// first one preopened, so relative paths resolve from there. The environment
// passes through.

'use strict';

const fs = require('fs');
const path = require('path');
const { WASI } = require('node:wasi');

function parseArguments(argv) {
  const dirs = [];
  let i = 0;
  while (i < argv.length && argv[i] === '--dir') {
    if (i + 1 >= argv.length) throw new Error('--dir needs a directory');
    dirs.push(path.resolve(argv[i + 1]));
    i += 2;
  }
  if (i >= argv.length) {
    throw new Error('usage: node scripts/run-wasi.js [--dir <path>]... <module> [arguments...]');
  }
  if (dirs.length === 0) dirs.push(process.cwd());
  return { dirs, module: argv[i], args: argv.slice(i + 1) };
}

async function main() {
  const { dirs, module, args } = parseArguments(process.argv.slice(2));
  // the module's path means what it means where the script was started
  const modulePath = path.resolve(module);
  const preopens = {};
  for (const dir of dirs) preopens[dir] = dir;
  process.chdir(dirs[0]);
  const wasi = new WASI({
    version: 'preview1',
    args: [path.basename(module), ...args],
    env: process.env,
    preopens,
    returnOnExit: true,
  });
  const compiled = await WebAssembly.compile(fs.readFileSync(modulePath));
  const instance = await WebAssembly.instantiate(compiled, wasi.getImportObject());
  process.exitCode = wasi.start(instance);
}

main().catch((error) => {
  console.error(error);
  process.exitCode = 134;
});
