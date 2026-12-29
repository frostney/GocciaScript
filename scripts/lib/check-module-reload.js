// Checks that a running program's import() loads a module again after every
// save, also when the saves fall within one second (#3936), and retries one
// that failed to load. scripts/test-cli-apps.ts runs it on the native runner
// and scripts/check-wasm-modules.js on the WebAssembly one.

'use strict';

const { spawn } = require('child_process');
const fs = require('fs');
const path = require('path');

// Imports the module over and over and prints what it gets, whenever that changes. GocciaRunner has no timers, so it
// pauses in Atomics.wait.
const PROGRAM = `
const pause = new Int32Array(new SharedArrayBuffer(4));
const load = async () => {
  try { return String((await import("./rules.js")).version); } catch (error) { return error.name; }
};
const stopAt = Date.now() + 30000;
let last = "";
for (const turn of Array(100000).keys()) {
  const now = await load();
  if (now !== last) console.log("import: " + now);
  last = now;
  if (now === "last" || Date.now() > stopAt) break;
  Atomics.wait(pause, 0, 0, 5);
}
`;

// [what the file holds, what the program then prints]
const SAVES = [
  ['export const version = "first";\n', 'first'],
  ['export const version = "second";\n', 'second'],
  ['export const version = ;\n', 'SyntaxError'],
  ['export const version = "last";\n', 'last'],
];

// The times of the saves, a tenth of a second apart. The second they fall in is even, so they are one time to a
// clock of two-second steps as well.
const SAVED_AT = Math.floor(Date.now() / 2000) * 2 - 60;

// How long a save waits for the program to close the file, in milliseconds.
const RENAME_LIMIT = 2000;

// A save is a rename, so the program sees the new text and its time at once. Windows refuses one while the program
// has the file open, which it has for a moment at each import, so a refused rename is tried again.
function save(directory, index) {
  const file = path.join(directory, 'rules.js');
  const time = SAVED_AT + (index + 1) / 10;
  fs.writeFileSync(`${file}.new`, SAVES[index][0]);
  fs.utimesSync(`${file}.new`, time, time);
  const stopAt = Date.now() + RENAME_LIMIT;
  for (;;) {
    try {
      fs.renameSync(`${file}.new`, file);
      return;
    } catch (error) {
      if (!['EPERM', 'EACCES', 'EBUSY'].includes(error.code) || Date.now() > stopAt) throw error;
    }
  }
}

// Runs [...command, the program] in the empty directory given and makes each save once the program has printed the
// one before it. note is called with the ended run: its command, exit code and signal, stdout and stderr.
function checkModuleReload(command, directory, note = () => {}) {
  const imported = (output) => Array.from(output.matchAll(/^import: (\w+)\r?\n/gm), (line) => line[1]);
  const program = path.join(directory, 'main.js');
  fs.writeFileSync(program, PROGRAM);
  save(directory, 0);
  return new Promise((resolve, reject) => {
    const child = spawn(command[0], [...command.slice(1), program], { stdio: ['ignore', 'pipe', 'pipe'], timeout: 60000 });
    let failure = null;
    let saved = 1;
    let stdout = '';
    let stderr = '';
    child.stderr.on('data', (chunk) => { stderr += chunk; });
    child.stdout.on('data', (chunk) => {
      stdout += chunk;
      try {
        while (!failure && saved < SAVES.length && imported(stdout).includes(SAVES[saved - 1][1])) {
          save(directory, saved);
          saved += 1;
        }
      } catch (error) {
        failure = error;
        child.kill();
      }
    });
    child.on('error', reject);
    child.on('close', (code, signal) => {
      note([...command, program], { exitCode: code, signalCode: signal }, stdout, stderr);
      const expected = SAVES.map(([, printed]) => printed).join(' ');
      const printed = imported(stdout).join(' ');
      if (failure) reject(failure);
      else if (code === 0 && printed === expected) resolve();
      else {
        reject(new Error(`a module saved ${SAVES.length} times within one second: import() gave ` +
          `${JSON.stringify(printed)}, not ${JSON.stringify(expected)} (exit ${code ?? signal})\n${stderr}`));
      }
    });
  });
}

module.exports = { checkModuleReload };
