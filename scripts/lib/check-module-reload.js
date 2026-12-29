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
const programFor = (version) => `
const pause = new Int32Array(new SharedArrayBuffer(4));
const load = async () => {
  try { return String(${version}); } catch (error) { return error.name; }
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

// A kind of module: its file, the expression that imports it and reads its version, and its saves, each as what the
// file then holds and what the program then prints. broken is a text that does not parse, for a kind that has one.
const kind = (file, version, textOf, broken) => ({
  file,
  version,
  saves: [
    [textOf('first'), 'first'],
    [textOf('second'), 'second'],
    ...(broken === undefined ? [] : [[broken, 'SyntaxError']]),
    [textOf('last'), 'last'],
  ],
});
const json = (version) => JSON.stringify({ version });
const plain = (version) => version;
const SOURCE_MODULE = kind('rules.js', '(await import("./rules.js")).version',
  (version) => `export const version = "${version}";\n`, 'export const version = ;\n');
// Every way a data file becomes a module: with a type, and without one by its extension.
const DATA_MODULES = [
  kind('typed.json', '(await import("./typed.json", { with: { type: "json" } })).default.version', json, '{ "version": }'),
  kind('typed.txt', '(await import("./typed.txt", { with: { type: "text" } })).default', plain),
  kind('typed.bin', 'new TextDecoder().decode((await import("./typed.bin", { with: { type: "bytes" } })).default)', plain),
  kind('rules.json', '(await import("./rules.json")).version', json, '{ "version": }'),
  kind('rules.txt', '(await import("./rules.txt")).content', plain),
  kind('rules.toml', '(await import("./rules.toml")).version', (version) => `version = "${version}"\n`, 'version = \n'),
  kind('rules.yaml', '(await import("./rules.yaml")).version', (version) => `version: ${version}\n`, 'version: [\n'),
];

// The times of the saves, a tenth of a second apart. The second they fall in is even, so they are one time to a
// clock of two-second steps as well.
const SAVED_AT = Math.floor(Date.now() / 2000) * 2 - 60;

// How long a save waits for the program to close the file, in milliseconds.
const RENAME_LIMIT = 2000;

// A save is a rename, so the program sees the new text and its time at once. Windows refuses one while the program
// has the file open, which it has for a moment at each import, so a refused rename is tried again.
function save(directory, tested, index) {
  const file = path.join(directory, tested.file);
  const time = SAVED_AT + (index + 1) / 10;
  fs.writeFileSync(`${file}.new`, tested.saves[index][0]);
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

// Runs [...command, the program] in the directory given, which has no such files yet, and makes each save of the module
// once the program has printed the one before it. note is called with the ended run: its command, exit code and signal,
// stdout and stderr.
function checkModuleReload(command, directory, note = () => {}, tested = SOURCE_MODULE) {
  const { file, saves } = tested;
  const imported = (output) => Array.from(output.matchAll(/^import: (\w+)\r?\n/gm), (line) => line[1]);
  const program = path.join(directory, `import-${file}.js`);
  fs.writeFileSync(program, programFor(tested.version));
  save(directory, tested, 0);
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
        while (!failure && saved < saves.length && imported(stdout).includes(saves[saved - 1][1])) {
          save(directory, tested, saved);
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
      const expected = saves.map(([, printed]) => printed).join(' ');
      const printed = imported(stdout).join(' ');
      if (failure) reject(failure);
      else if (code === 0 && printed === expected) resolve();
      else {
        reject(new Error(`${file} saved ${saves.length} times within one second: import() gave ` +
          `${JSON.stringify(printed)}, not ${JSON.stringify(expected)} (exit ${code ?? signal})\n${stderr}`));
      }
    });
  });
}

module.exports = { checkModuleReload, DATA_MODULES };
