#!/usr/bin/env node
// Temporary directories a script owns.
//
// makeOwnedTempDir(prefix) makes a directory under os.tmpdir(), writes an
// owner marker into it, and starts a reaper for it: a small detached Node
// process that holds one end of a pipe whose other end only the owner holds.
// However the owner ends (it returns, throws, is stopped by a signal, even
// SIGKILL), the system closes its end, and the reaper removes the directory.
// The owner keeps Node's own signal behaviour: a SIGINT or SIGTERM stops it at
// once, as before, and no JavaScript handler has to wait for the event loop of
// a script that runs its samples synchronously.
//
// Only a reaper that is itself killed, a power loss, or a signal in the moment
// between making the directory and starting its reaper leaves a directory
// behind. Its marker (pid, start time, PID namespace and boot of the owner;
// machine id and host) then shows that its owner has ended.
//
// A leftover is removed by its marker, never by a prefix glob: several runs of
// one script share a prefix, so `rm -rf /tmp/goccia-awfy-*` also deletes the
// live directories of every other run on the machine. Run
//
//   node scripts/lib/owned-temp-dir.js --clean-stale [--dry-run] [--include-kept]
//
// to remove the directories whose owner has ended. A directory its script was
// told to keep (--keep-temp) stays unless --include-kept is given. A directory
// whose marker is missing, unreadable or of another version, or whose owner
// this process cannot judge (another machine or PID namespace), is listed and
// left alone.

const fs = require('fs');
const os = require('os');
const path = require('path');
const { spawn } = require('child_process');

const OWNER_FILE = '.goccia-temp-owner.json';
const OWNER_VERSION = 2;
// A marker is a few hundred bytes; a larger file is not one.
const MAX_OWNER_FILE_BYTES = 64 * 1024;
const REAP_ARG = '--reap';

const tracked = new Set();
let exitHandlerInstalled = false;

function readText(file) {
  try {
    return fs.readFileSync(file, 'utf8');
  } catch {
    return null;
  }
}

function readLink(file) {
  try {
    return fs.readlinkSync(file);
  } catch {
    return null;
  }
}

// What tells this process's machine, boot and PID namespace from another's
// (Linux; null elsewhere).
function identity() {
  const machine = readText('/etc/machine-id');
  const boot = readText('/proc/sys/kernel/random/boot_id');
  return {
    host: os.hostname(),
    machineId: machine ? machine.trim() : null,
    bootId: boot ? boot.trim() : null,
    pidNamespace: readLink('/proc/self/ns/pid'),
  };
}

// The start time of a process in clock ticks since boot (field 22 of
// /proc/<pid>/stat), which tells a process from a later one given the same
// pid; null where /proc is not there.
function processStartTicks(pid) {
  const text = readText(`/proc/${pid}/stat`);
  if (!text) return null;
  // The command name (field 2) is in parentheses and may hold spaces.
  const fields = text.slice(text.lastIndexOf(')') + 2).split(' ');
  return fields[19] || null;
}

// Removes what the process still tracks when it exits normally or by an
// error, so the directory is gone before the exit status is seen; the reaper
// covers every other way out.
function removeTrackedAtExit() {
  for (const entry of tracked) {
    try {
      fs.rmSync(entry.dir, { recursive: true, force: true });
    } catch (error) {
      console.error(`owned-temp-dir: could not remove ${entry.dir}: ${error.message}; its reaper retries`);
    }
  }
}

function startReaper(dir) {
  const reaper = spawn(process.execPath, [__filename, REAP_ARG, dir], {
    detached: true,
    stdio: ['pipe', 'ignore', 'ignore'],
    windowsHide: true,
  });
  // Neither the reaper nor its pipe keeps the owner's event loop alive.
  reaper.unref();
  reaper.stdin.unref?.();
  reaper.stdin.on('error', () => {});
  return reaper;
}

// Makes os.tmpdir()/<prefix>XXXXXX with its owner marker. With keep, the
// directory outlives the process, for a caller asked to keep its files: it
// gets no reaper, and its marker says it was kept. Returns the directory and
// release(), which removes it now.
function makeOwnedTempDir(prefix, { keep = false } = {}) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), prefix));
  let reaper = null;
  const entry = { dir };
  try {
    const owner = {
      version: OWNER_VERSION,
      pid: process.pid,
      startTicks: processStartTicks(process.pid),
      ...identity(),
      script: process.argv[1] ? path.relative(process.cwd(), process.argv[1]) : null,
      startedAt: new Date().toISOString(),
      kept: keep,
    };
    fs.writeFileSync(path.join(dir, OWNER_FILE), `${JSON.stringify(owner, null, 2)}\n`);
    if (!keep) {
      reaper = startReaper(dir);
      tracked.add(entry);
      if (!exitHandlerInstalled) {
        exitHandlerInstalled = true;
        process.on('exit', removeTrackedAtExit);
      }
    }
  } catch (error) {
    fs.rmSync(dir, { recursive: true, force: true });
    throw error;
  }
  return {
    dir,
    // Removes the directory. When that fails, the reaper stays and retries
    // once the owner ends, and the error is reported here.
    release() {
      fs.rmSync(dir, { recursive: true, force: true });
      tracked.delete(entry);
      if (reaper) reaper.stdin.destroy();
    },
  };
}

// The reaper: waits for the owner's end of the pipe to close, then removes the
// directory, a few times if the removal fails (a file still open on Windows).
function reap(dir) {
  const done = () => {
    let attempt = 0;
    const tryRemove = () => {
      try {
        fs.rmSync(dir, { recursive: true, force: true });
      } catch {
        attempt += 1;
        if (attempt < 10) setTimeout(tryRemove, 500);
      }
    };
    tryRemove();
  };
  process.stdin.on('end', done);
  process.stdin.on('error', done);
  process.stdin.resume();
}

// A marker this version wrote, read from a regular file of marker size;
// null for anything else.
function readOwner(dir) {
  const file = path.join(dir, OWNER_FILE);
  let stats;
  try {
    stats = fs.lstatSync(file);
  } catch {
    return null;
  }
  if (!stats.isFile() || stats.size > MAX_OWNER_FILE_BYTES) return null;
  const text = readText(file);
  if (text === null) return null;
  let owner;
  try {
    owner = JSON.parse(text);
  } catch {
    return null;
  }
  if (!owner || typeof owner !== 'object' || owner.version !== OWNER_VERSION) return null;
  if (!Number.isSafeInteger(owner.pid) || owner.pid <= 0) return null;
  if (typeof owner.kept !== 'boolean' || typeof owner.host !== 'string') return null;
  return owner;
}

// 'running', 'gone', or 'unknown' when the system does not say.
function processState(pid) {
  try {
    process.kill(pid, 0);
    return 'running';
  } catch (error) {
    if (error.code === 'ESRCH') return 'gone';
    // EPERM: it exists and belongs to someone else.
    if (error.code === 'EPERM') return 'running';
    return 'unknown';
  }
}

// Whether the process that made the directory has ended: true only when this
// process can tell. An owner on another machine, or in another PID namespace,
// or one whose identity this process cannot read, is never judged ended.
function ownerEnded(owner, { current = identity(), state = processState, startTicks = processStartTicks } = {}) {
  if (owner.host !== current.host) return false;
  if (!owner.machineId || owner.machineId !== current.machineId) {
    // Without a machine id on both sides, the host name alone names the
    // machine (macOS, Windows); two machines of one name then share a marker
    // only if they share the temp directory, which no supported setup does.
    if (owner.machineId || current.machineId) return false;
  }
  if (owner.bootId && current.bootId && owner.bootId !== current.bootId) return true;
  if ((owner.pidNamespace || current.pidNamespace) && owner.pidNamespace !== current.pidNamespace) return false;
  const now = state(owner.pid);
  if (now === 'gone') return true;
  if (now !== 'running') return false;
  // The pid is in use: by the owner, or by a later process that got its pid.
  if (owner.startTicks) {
    const ticks = startTicks(owner.pid);
    if (ticks && ticks !== owner.startTicks) return true;
  }
  return false;
}

// The directories under root (os.tmpdir() by default) that carry a marker,
// and the goccia- ones that carry none this version can read. Throws when
// root cannot be read.
function scanOwnedTempDirs(root = os.tmpdir(), options = {}) {
  const owned = [];
  const unmarked = [];
  for (const entry of fs.readdirSync(root, { withFileTypes: true })) {
    if (!entry.isDirectory()) continue;
    const dir = path.join(root, entry.name);
    const owner = readOwner(dir);
    if (owner) owned.push({ dir, owner, ended: ownerEnded(owner, options) });
    else if (entry.name.startsWith('goccia-')) unmarked.push(dir);
  }
  return { owned, unmarked };
}

// Removes the marked directories whose owner has ended; a kept one only with
// includeKept. Returns what it removed, what it left, and what it could not
// remove.
function cleanStaleOwnedTempDirs({ root = os.tmpdir(), dryRun = false, includeKept = false, ...options } = {}) {
  const { owned, unmarked } = scanOwnedTempDirs(root, options);
  const removed = [];
  const left = [];
  const failed = [];
  for (const entry of owned) {
    if (!entry.ended || (entry.owner.kept && !includeKept)) {
      left.push(entry);
      continue;
    }
    try {
      if (!dryRun) fs.rmSync(entry.dir, { recursive: true, force: true });
      removed.push(entry);
    } catch (error) {
      failed.push({ ...entry, error });
    }
  }
  return { removed, left, failed, unmarked };
}

function main(argv) {
  if (argv[0] === REAP_ARG && argv.length === 2) {
    reap(argv[1]);
    return undefined;
  }
  const known = new Set(['--clean-stale', '--dry-run', '--include-kept']);
  const unknown = argv.filter((arg) => !known.has(arg));
  if (unknown.length > 0 || !argv.includes('--clean-stale')) {
    console.error('Usage: node scripts/lib/owned-temp-dir.js --clean-stale [--dry-run] [--include-kept]');
    return 2;
  }
  const dryRun = argv.includes('--dry-run');
  const root = os.tmpdir();
  let result;
  try {
    result = cleanStaleOwnedTempDirs({ root, dryRun, includeKept: argv.includes('--include-kept') });
  } catch (error) {
    console.error(`owned-temp-dir: cannot scan ${root}: ${error.message}`);
    return 1;
  }
  const { removed, left, failed, unmarked } = result;
  const verb = dryRun ? 'would remove' : 'removed';
  for (const entry of removed) console.log(`${verb} ${entry.dir} (pid ${entry.owner.pid}, ${entry.owner.script || 'unknown script'}, ended)`);
  for (const entry of left) {
    const why = entry.ended ? 'kept on request; --include-kept removes it' : `owner pid ${entry.owner.pid} running or not judged from here`;
    console.log(`left ${entry.dir} (${why})`);
  }
  for (const dir of unmarked) console.log(`left ${dir} (no owner marker this version reads: not known to be stale)`);
  for (const entry of failed) console.error(`could not remove ${entry.dir}: ${entry.error.message}`);
  return failed.length > 0 ? 1 : 0;
}

if (require.main === module) {
  const code = main(process.argv.slice(2));
  if (code !== undefined) process.exitCode = code;
}

module.exports = {
  OWNER_FILE,
  OWNER_VERSION,
  makeOwnedTempDir,
  ownerEnded,
  readOwner,
  scanOwnedTempDirs,
  cleanStaleOwnedTempDirs,
};
