#!/usr/bin/env node
// Runs a WASI preview 1 module, such as the wasm32-wasip1 build of
// GocciaRunner or GocciaTestRunner (docs/webassembly.md), under Node's
// node:wasi and exits with its exit code.
//
//   node scripts/run-wasi.js [--dir <path>]... [--fetch-device [--fetch-device-log <file>]]
//     <module> [arguments...]
//
// Each --dir preopens a host directory at the same path inside the module, so
// paths in the arguments mean what they mean outside it; without one, the
// current directory is preopened. The module's current directory is the
// first one preopened, so relative paths resolve from there. The environment
// passes through.
//
// --fetch-device offers the module the fetch device (lib/wasi-fetch-device.js,
// docs/webassembly.md#fetch-through-the-host), so a script's fetch() goes over
// the network through Node; --fetch-device-log appends each request the device
// receives to a file, one JSON line each. Without it, fetch() fails without
// connecting, as in a host that offers nothing.

'use strict';

const fs = require('fs');
const path = require('path');
const { WASI } = require('node:wasi');
const { createFetchDevice } = require('./lib/wasi-fetch-device');

const USAGE = 'usage: node scripts/run-wasi.js [--dir <path>]... [--fetch-device [--fetch-device-log <file>]] ' +
  '<module> [arguments...]';

function parseArguments(argv) {
  const dirs = [];
  let fetchDevice = false;
  let fetchDeviceLog = null;
  let i = 0;
  while (i < argv.length && argv[i].startsWith('--')) {
    if (argv[i] === '--fetch-device') {
      fetchDevice = true;
      i += 1;
      continue;
    }
    if (argv[i] !== '--dir' && argv[i] !== '--fetch-device-log') break;
    if (i + 1 >= argv.length) throw new Error(`${argv[i]} needs a path`);
    if (argv[i] === '--dir') dirs.push(path.resolve(argv[i + 1]));
    else fetchDeviceLog = path.resolve(argv[i + 1]);
    i += 2;
  }
  if (i >= argv.length) throw new Error(USAGE);
  if (fetchDeviceLog && !fetchDevice) throw new Error('--fetch-device-log needs --fetch-device');
  if (dirs.length === 0) dirs.push(process.cwd());
  // a directory named twice is preopened once, so the device's descriptor follows the distinct ones
  return { dirs: [...new Set(dirs)], fetchDevice, fetchDeviceLog, module: argv[i], args: argv.slice(i + 1) };
}

async function main() {
  const { dirs, fetchDevice, fetchDeviceLog, module, args } = parseArguments(process.argv.slice(2));
  // the module's path means what it means where the script was started
  const modulePath = path.resolve(module);
  // the device's directory is preopened last: the first is the module's current directory
  const device = fetchDevice ? createFetchDevice({ log: fetchDeviceLog, directoryFd: 3 + dirs.length }) : null;
  try {
    const preopens = {};
    for (const dir of dirs) preopens[dir] = dir;
    if (device) Object.assign(preopens, device.preopens);
    process.chdir(dirs[0]);
    const wasi = new WASI({
      version: 'preview1',
      args: [path.basename(module), ...args],
      env: process.env,
      preopens,
      returnOnExit: true,
    });
    const compiled = await WebAssembly.compile(fs.readFileSync(modulePath));
    const imports = device ? device.wrap(wasi.getImportObject()) : wasi.getImportObject();
    const instance = await WebAssembly.instantiate(compiled, imports);
    if (device) device.setMemory(instance.exports.memory);
    process.exitCode = wasi.start(instance);
  } finally {
    if (device) device.close();
  }
}

main().catch((error) => {
  console.error(error);
  process.exitCode = 134;
});
