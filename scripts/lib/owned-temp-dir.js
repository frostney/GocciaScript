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
// A directory is left behind only when its reaper is killed too, the machine
// loses power, a signal lands between making the directory and starting its
// reaper, or the reaper cannot remove a file within its retries (one a sample
// that outlived the driver still holds open on Windows). Removal takes the
// marker last, so what is left keeps it: the owner's pid, start time and PID
// namespace, and the machine id and host.
//
// A leftover is removed by its marker, never by a prefix glob: several runs of
// one script share a prefix, so `rm -rf /tmp/goccia-awfy-*` also deletes the
// live directories of every other run on the machine. Run
//
//   node scripts/lib/owned-temp-dir.js --clean-stale [--dry-run] [--include-kept]
//
// to remove the directories whose owner has ended; docs/contributing/
// temp-directories.md says which those are.

const fs = require('fs');
const os = require('os');
const path = require('path');
const { spawn } = require('child_process');

const OWNER_FILE = '.goccia-temp-owner.json';
const OWNER_VERSION = 3;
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

const MACHINE_ID_PATTERN = /^[0-9a-f]{32}$/;
// The machine id of a system with an /etc/machine-id this process could not
// read or that held something else: an owner with it is never judged.
const MACHINE_ID_UNREADABLE = 'unreadable';
const PID_NAMESPACE_PATTERN = /^pid:\[\d+\]$/;
const TICKS_PATTERN = /^\d+$/;

// The pid and start time of a process as /proc/<which>/stat gives them: the
// start in clock ticks since boot (field 22), which tells a process from a
// later one given the same pid. null where /proc is not there.
function procStat(which) {
  const text = readText(`/proc/${which}/stat`);
  if (!text) return null;
  // The command name (field 2) is in parentheses and may hold spaces.
  const fields = text.slice(text.lastIndexOf(')') + 2).split(' ');
  const pid = Number(text.slice(0, text.indexOf(' ')));
  return TICKS_PATTERN.test(fields[19] || '') ? { pid, startTicks: fields[19] } : null;
}

// What tells this process's machine and PID namespace from another's, and
// whether /proc shows the pids of that namespace (its /proc/self is this
// process). Linux; the fields are null elsewhere.
function machineIdentity() {
  let text;
  try {
    text = fs.readFileSync('/etc/machine-id', 'utf8').trim();
  } catch (error) {
    return error.code === 'ENOENT' ? null : MACHINE_ID_UNREADABLE;
  }
  return MACHINE_ID_PATTERN.test(text) ? text : MACHINE_ID_UNREADABLE;
}

function identity() {
  const namespace = readLink('/proc/self/ns/pid');
  const self = procStat('self');
  // /proc shows this process's own PID namespace when /proc/self is this
  // process and /proc/<its pid> is the same process (an ancestor's /proc
  // would give /proc/self another number, or /proc/<pid> another process).
  const byPid = procStat(String(process.pid));
  const procShowsOwnPids = Boolean(self && self.pid === process.pid && byPid &&
    byPid.pid === process.pid && byPid.startTicks === self.startTicks);
  return {
    host: os.hostname(),
    machineId: machineIdentity(),
    pidNamespace: namespace && PID_NAMESPACE_PATTERN.test(namespace) ? namespace : null,
    procShowsOwnPids,
    startTicks: procShowsOwnPids ? self.startTicks : null,
  };
}

// The device and inode of a real directory at dir (not a link to one), null
// when there is none.
function directoryIdentity(dir) {
  try {
    const stats = fs.lstatSync(dir);
    return stats.isDirectory() ? { dev: stats.dev, ino: stats.ino } : null;
  } catch {
    return null;
  }
}

// Removes a directory with its marker last, so a removal that fails part way
// leaves the marker that lets --clean-stale finish it later; a failure of the
// last step puts the marker back. With expected (directoryIdentity of the
// directory that was judged), it removes nothing unless dir is still that
// directory, so a link or another directory put in its place is left alone.
function removeOwnedDir(dir, expected = null) {
  const current = directoryIdentity(dir);
  if (!current) {
    if (fs.existsSync(dir)) throw new Error(`${dir} is no longer a directory`);
    return;
  }
  if (expected && (current.dev !== expected.dev || current.ino !== expected.ino))
    throw new Error(`${dir} is no longer the directory that was checked`);
  const marker = path.join(dir, OWNER_FILE);
  for (const name of fs.readdirSync(dir))
    if (name !== OWNER_FILE) fs.rmSync(path.join(dir, name), { recursive: true, force: true });
  let markerText = null;
  try {
    markerText = fs.readFileSync(marker);
  } catch {
    // no marker left to keep
  }
  fs.rmSync(marker, { force: true });
  try {
    fs.rmdirSync(dir);
  } catch (error) {
    if (markerText !== null) {
      try {
        fs.writeFileSync(marker, markerText);
      } catch {
        // the directory refuses writes too; the error below says why
      }
    }
    throw error;
  }
}

// Removes what the process still tracks when it exits normally or by an
// error, so the directory is gone before the exit status is seen; the reaper
// covers every other way out.
function removeTrackedAtExit() {
  for (const entry of tracked) {
    try {
      removeOwnedDir(entry.dir, entry.created);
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
  // A failed start also reports itself as an event, after the synchronous
  // work this is for; it is handled here, by the missing pid.
  reaper.on('error', () => {});
  reaper.stdin.on('error', () => {});
  if (!reaper.pid) throw new Error(`could not start the reaper for ${dir}`);
  // Neither the reaper nor its pipe keeps the owner's event loop alive.
  reaper.unref();
  reaper.stdin.unref?.();
  return reaper;
}

// Makes os.tmpdir()/<prefix>XXXXXX with its owner marker. With keep, the
// directory outlives the process, for a caller asked to keep its files: it
// gets no reaper, and its marker says it was kept. Returns the directory and
// release(), which removes it now.
function makeOwnedTempDir(prefix, { keep = false } = {}) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), prefix));
  const created = directoryIdentity(dir);
  let reaper = null;
  const entry = { dir, created };
  try {
    const { host, machineId, pidNamespace, startTicks } = identity();
    const owner = {
      version: OWNER_VERSION,
      pid: process.pid,
      startTicks,
      host,
      machineId,
      pidNamespace,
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
      removeOwnedDir(dir, created);
      tracked.delete(entry);
      if (reaper) reaper.stdin.destroy();
    },
  };
}

// The reaper: waits for the owner's end of the pipe to close, then removes the
// directory, up to ten times half a second apart if the removal fails (a file
// still open on Windows). After that the directory and its marker stay for
// --clean-stale.
function reap(dir) {
  // The directory as it is now, while its owner holds it.
  const expected = directoryIdentity(dir);
  const done = () => {
    let attempt = 0;
    const tryRemove = () => {
      if (!expected) return;
      try {
        removeOwnedDir(dir, expected);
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
  const { O_RDONLY, O_NOFOLLOW = 0, O_NONBLOCK = 0 } = fs.constants;
  let text;
  let fd;
  try {
    // One descriptor, checked and read: a link is not followed, a FIFO does
    // not block, and no more than the limit is read.
    fd = fs.openSync(file, O_RDONLY | O_NOFOLLOW | O_NONBLOCK);
    if (!fs.fstatSync(fd).isFile()) return null;
    const buffer = Buffer.alloc(MAX_OWNER_FILE_BYTES + 1);
    let length = 0;
    for (;;) {
      const read = fs.readSync(fd, buffer, length, buffer.length - length, null);
      if (read === 0) break;
      length += read;
      if (length > MAX_OWNER_FILE_BYTES) return null;
    }
    text = buffer.toString('utf8', 0, length);
  } catch {
    return null;
  } finally {
    if (fd !== undefined) fs.closeSync(fd);
  }
  let owner;
  try {
    owner = JSON.parse(text);
  } catch {
    return null;
  }
  if (!owner || typeof owner !== 'object' || owner.version !== OWNER_VERSION) return null;
  if (!Number.isSafeInteger(owner.pid) || owner.pid <= 0) return null;
  if (typeof owner.kept !== 'boolean' || typeof owner.host !== 'string') return null;
  // Each identity field is what the writer records, or null.
  const nullOr = (value, pattern) => value === null || (typeof value === 'string' && pattern.test(value));
  if (!(nullOr(owner.machineId, MACHINE_ID_PATTERN) || owner.machineId === MACHINE_ID_UNREADABLE) ||
      !nullOr(owner.pidNamespace, PID_NAMESPACE_PATTERN) || !nullOr(owner.startTicks, TICKS_PATTERN) ||
      !(owner.script === null || typeof owner.script === 'string')) return null;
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
// process can tell. It can tell for an owner on this host and machine (the
// same machine id, or none on either side where there is none to read), in
// this PID namespace on Linux, with /proc showing that namespace's pids: then
// the owner's pid is gone, or holds a process that started at another time.
// Anything else (another machine or namespace, an identity this process
// cannot read, an unclear process lookup) is never judged ended.
function ownerEnded(owner, { current = identity(), platform = process.platform, state = processState, stat = procStat } = {}) {
  if (owner.host !== current.host || owner.machineId !== current.machineId) return false;
  if (current.machineId === MACHINE_ID_UNREADABLE) return false;
  if (platform === 'linux') {
    if (!current.pidNamespace || owner.pidNamespace !== current.pidNamespace || !current.procShowsOwnPids) return false;
  } else if (owner.pidNamespace !== null) {
    return false;
  }
  const now = state(owner.pid);
  if (now === 'gone') return true;
  if (now !== 'running' || platform !== 'linux' || !owner.startTicks) return false;
  // The pid is in use: by the owner, or by a later process that got its pid.
  const seen = stat(owner.pid);
  return Boolean(seen && seen.pid === owner.pid && seen.startTicks !== owner.startTicks);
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
    const identityBefore = directoryIdentity(dir);
    const owner = identityBefore ? readOwner(dir) : null;
    if (owner) owned.push({ dir, owner, identity: identityBefore, ended: ownerEnded(owner, options) });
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
      if (!dryRun) removeOwnedDir(entry.dir, entry.identity);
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
  removeOwnedDir,
  scanOwnedTempDirs,
  cleanStaleOwnedTempDirs,
};
