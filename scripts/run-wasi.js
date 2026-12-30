#!/usr/bin/env node
// Runs a WASI preview 1 module, such as the wasm32-wasip1 build of
// GocciaRunner or GocciaTestRunner (docs/webassembly.md), under Node's
// node:wasi and exits with its exit code. Modules built with native
// WebAssembly exceptions (-CTwasmexceptions, exnref / try_table) require
// Node.js 24.15.0+ or 25+ by default (--experimental-wasm-exnref on
// Node.js 22 through 24.14).
//
//   node scripts/run-wasi.js [--dir <path>[::<name>]]... | --no-dir [--icu-data <directory>]
//     [--fetch-device [--fetch-device-log <file>]] [--clock-step <ms>] <module> [arguments...]
//
// Each --dir preopens a host directory at the same path inside the module, so
// paths in the arguments mean what they mean outside it, or under the name
// after "::", as Wasmtime's --dir does; without one, the current directory is
// preopened. The module's current directory is the
// first one preopened, so relative paths resolve from there. --no-dir preopens
// none, as a host that shares no files with the module
// (docs/webassembly.md#files-the-host-preopens). The environment passes
// through.
//
// --fetch-device offers the module the fetch device (lib/wasi-fetch-device.js,
// docs/webassembly.md#fetch-through-the-host), so a script's fetch() goes over
// the network through Node; --fetch-device-log appends each request the device
// receives to a file, one JSON line each. Without it, fetch() fails without
// connecting, as in a host that offers nothing.
//
// --clock-step is for tests of a run's time limit: the module's clocks stand
// still, except that each reading is that many milliseconds after the one
// before, so where a deadline falls does not depend on the machine's speed.
//
// --icu-data preopens a directory holding ICU's data file (icudt<major>l.dat,
// from scripts/build-wasm-icu.sh) at /.goccia/icu, where a module that links
// ICU reads it on its first use of Intl (docs/webassembly.md#icu). Without it,
// such a module has Intl without locale data, as one without ICU.

'use strict';

const fs = require('fs');
const path = require('path');
const { WASI } = require('node:wasi');
const { createFetchDevice } = require('./lib/wasi-fetch-device');

const USAGE = 'usage: node scripts/run-wasi.js [--dir <path>[::<name>]]... | --no-dir [--icu-data <directory>] ' +
  '[--fetch-device [--fetch-device-log <file>]] [--clock-step <ms>] <module> [arguments...]';
// where a module that links ICU looks for its data (ICU_WASI_DATA_DIRECTORY in source/shared/Goccia.ICU.pas)
const ICU_DATA_DIRECTORY = '/.goccia/icu';
// Minimal valid WebAssembly module containing a tag and try_table (catch 0 0),
// used to explain a CompileError when the Node.js runtime lacks exnref support.
const WASM_EXNREF_PROBE = new Uint8Array([
  0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00,
  0x01, 0x04, 0x01, 0x60, 0x00, 0x00,
  0x03, 0x02, 0x01, 0x00,
  0x0d, 0x03, 0x01, 0x00, 0x00,
  0x0a, 0x0f, 0x01, 0x0d, 0x00, 0x02, 0x40, 0x1f, 0x40, 0x01, 0x00, 0x00, 0x00, 0x01, 0x0b, 0x0b, 0x0b,
]);

function parseArguments(argv) {
  // the name inside the module and the host directory: a name given twice is preopened once, so the device's
  // descriptor follows the distinct ones
  const dirs = new Map();
  let noDir = false;
  let fetchDevice = false;
  let fetchDeviceLog = null;
  let icuData = null;
  let clockStep = null;
  let i = 0;
  while (i < argv.length && argv[i].startsWith('--')) {
    if (argv[i] === '--no-dir') {
      noDir = true;
      i += 1;
      continue;
    }
    if (argv[i] === '--fetch-device') {
      fetchDevice = true;
      i += 1;
      continue;
    }
    if (argv[i] === '--clock-step') {
      clockStep = Number(argv[i + 1]);
      if (!Number.isInteger(clockStep) || clockStep < 1) throw new Error('--clock-step needs a whole number of milliseconds');
      i += 2;
      continue;
    }
    if (argv[i] !== '--dir' && argv[i] !== '--fetch-device-log' && argv[i] !== '--icu-data') break;
    if (i + 1 >= argv.length) throw new Error(`${argv[i]} needs a path`);
    if (argv[i] === '--dir') {
      const separator = argv[i + 1].lastIndexOf('::');
      const dir = path.resolve(separator < 0 ? argv[i + 1] : argv[i + 1].slice(0, separator));
      dirs.set(separator < 0 ? dir : argv[i + 1].slice(separator + 2), dir);
    }
    else if (argv[i] === '--icu-data') icuData = path.resolve(argv[i + 1]);
    else fetchDeviceLog = path.resolve(argv[i + 1]);
    i += 2;
  }
  if (i >= argv.length) throw new Error(USAGE);
  if (fetchDeviceLog && !fetchDevice) throw new Error('--fetch-device-log needs --fetch-device');
  if (icuData && !fs.statSync(icuData, { throwIfNoEntry: false })?.isDirectory()) {
    throw new Error(`--icu-data ${icuData} is not a directory`);
  }
  if (noDir && dirs.size > 0) throw new Error('--no-dir and --dir exclude each other');
  if (dirs.size === 0 && !noDir) dirs.set(process.cwd(), process.cwd());
  return { dirs, icuData, fetchDevice, fetchDeviceLog, clockStep, module: argv[i], args: argv.slice(i + 1) };
}

// A clock_time_get that answers one time for every clock, stepMs later at each call (--clock-step)
function steppingClock(imports, stepMs, memoryOf) {
  let now = BigInt(Date.now()) * 1000000n;
  imports.wasi_snapshot_preview1.clock_time_get = (_clock, _precision, resultPointer) => {
    now += BigInt(stepMs) * 1000000n;
    new DataView(memoryOf().buffer).setBigUint64(resultPointer, now, true);
    return 0;
  };
}

async function main() {
  const { dirs, icuData, fetchDevice, fetchDeviceLog, clockStep, module, args } = parseArguments(process.argv.slice(2));
  // the module's path means what it means where the script was started
  const modulePath = path.resolve(module);
  // the host's directories are preopened after the run's: the first is the module's current directory.
  // The device's comes last, as its descriptor number says.
  const device = fetchDevice
    ? createFetchDevice({ log: fetchDeviceLog, directoryFd: 3 + dirs.size + (icuData ? 1 : 0) })
    : null;
  try {
    const preopens = Object.fromEntries(dirs);
    if (icuData) preopens[ICU_DATA_DIRECTORY] = icuData;
    if (device) Object.assign(preopens, device.preopens);
    if (dirs.size > 0) process.chdir([...dirs.values()][0]);
    const wasi = new WASI({
      version: 'preview1',
      args: [path.basename(module), ...args],
      env: process.env,
      preopens,
      returnOnExit: true,
    });
    let compiled;
    try {
      compiled = await WebAssembly.compile(fs.readFileSync(modulePath));
    } catch (error) {
      if (error instanceof WebAssembly.CompileError && !WebAssembly.validate(WASM_EXNREF_PROBE)) {
        throw new Error(
          `${modulePath} requires native WebAssembly exceptions (exnref / try_table); ` +
          `this Node.js (${process.version}) does not have them enabled. ` +
          'Use Node.js 24.15+ or 25+, or pass --experimental-wasm-exnref on Node.js 22–24.14.',
          { cause: error },
        );
      }
      throw error;
    }
    const imports = device ? device.wrap(wasi.getImportObject()) : wasi.getImportObject();
    let instance = null;
    if (clockStep) steppingClock(imports, clockStep, () => instance.exports.memory);
    instance = await WebAssembly.instantiate(compiled, imports);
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
