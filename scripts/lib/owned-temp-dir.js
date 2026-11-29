#!/usr/bin/env node
// Temporary directories a script owns.
//
// makeOwnedTempDir(prefix) makes a directory under os.tmpdir() and writes an
// owner marker into it: the process that made it (pid, its start time on
// Linux, the boot it ran in and the host). The directory is removed when that
// process ends: normally, by an uncaught error, or by SIGINT, SIGTERM or
// SIGHUP. Only SIGKILL, a crash of node itself or a power loss leaves it
// behind, and the marker then shows that its owner is gone.
//
// A leftover is removed by its marker, never by a prefix glob: several runs of
// one script share a prefix, so `rm -rf /tmp/goccia-awfy-*` also deletes the
// live directories of every other run on the machine. Run
//
//   node scripts/lib/owned-temp-dir.js --clean-stale [--dry-run] [--include-kept]
//
// to remove the directories whose owner has ended. A directory its script was
// told to keep (--keep-temp) stays unless --include-kept is given, and a
// directory without a marker is listed and left alone: nothing says whose it is.

const fs = require('fs');
const os = require('os');
const path = require('path');

const OWNER_FILE = '.goccia-temp-owner.json';
const OWNER_VERSION = 1;
const CLEANUP_SIGNALS = ['SIGINT', 'SIGTERM', 'SIGHUP'];

const live = new Set();
let handlersInstalled = false;

function readText(file) {
  try {
    return fs.readFileSync(file, 'utf8');
  } catch {
    return null;
  }
}

function bootId() {
  const text = readText('/proc/sys/kernel/random/boot_id');
  return text ? text.trim() : null;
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

function removeLive() {
  for (const dir of live) fs.rmSync(dir, { recursive: true, force: true });
  live.clear();
}

function installHandlers() {
  if (handlersInstalled) return;
  handlersInstalled = true;
  process.on('exit', removeLive);
  for (const signal of CLEANUP_SIGNALS) {
    const handler = () => {
      removeLive();
      // End as the signal would have: with no listener left, the default
      // action, so the exit status still names the signal.
      process.removeListener(signal, handler);
      try {
        process.kill(process.pid, signal);
      } catch {
        // A platform that cannot send it (SIGHUP on Windows): the status a
        // shell gives a process the signal ended.
        process.exit(128 + os.constants.signals[signal]);
      }
    };
    process.on(signal, handler);
  }
}

function ownerRecord(kept) {
  return {
    version: OWNER_VERSION,
    pid: process.pid,
    startTicks: processStartTicks(process.pid),
    bootId: bootId(),
    host: os.hostname(),
    script: process.argv[1] ? path.relative(process.cwd(), process.argv[1]) : null,
    startedAt: new Date().toISOString(),
    kept,
  };
}

// Makes os.tmpdir()/<prefix>XXXXXX with its owner marker. With keep, the
// directory outlives the process, for a caller asked to keep its files, and
// its marker says so. Returns the directory and release(), which removes it
// now.
function makeOwnedTempDir(prefix, { keep = false } = {}) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), prefix));
  try {
    fs.writeFileSync(path.join(dir, OWNER_FILE), `${JSON.stringify(ownerRecord(keep), null, 2)}\n`);
  } catch (error) {
    fs.rmSync(dir, { recursive: true, force: true });
    throw error;
  }
  if (!keep) {
    installHandlers();
    live.add(dir);
  }
  return {
    dir,
    release() {
      live.delete(dir);
      fs.rmSync(dir, { recursive: true, force: true });
    },
  };
}

function readOwner(dir) {
  const text = readText(path.join(dir, OWNER_FILE));
  if (text === null) return null;
  try {
    const owner = JSON.parse(text);
    return owner && typeof owner === 'object' && Number.isInteger(owner.pid) ? owner : null;
  } catch {
    return null;
  }
}

function processExists(pid) {
  try {
    process.kill(pid, 0);
    return true;
  } catch (error) {
    // EPERM: it exists and belongs to someone else.
    return error.code === 'EPERM';
  }
}

// Whether the process that made the directory has ended. Only an owner on
// this host is judged; one from another host sharing the directory is alive
// as far as this host can tell.
function ownerEnded(owner, { host = os.hostname(), currentBootId = bootId(), exists = processExists, startTicks = processStartTicks } = {}) {
  if (owner.host !== host) return false;
  if (owner.bootId && currentBootId && owner.bootId !== currentBootId) return true;
  if (!exists(owner.pid)) return true;
  // The pid is in use: by the owner, or by a later process that got its pid.
  if (owner.startTicks) {
    const now = startTicks(owner.pid);
    if (now && now !== owner.startTicks) return true;
  }
  return false;
}

// The directories under ARoot (os.tmpdir() by default) that carry an owner
// marker, and those that look like a script's but carry none.
function scanOwnedTempDirs(root = os.tmpdir(), options = {}) {
  const owned = [];
  const unmarked = [];
  let entries = [];
  try {
    entries = fs.readdirSync(root, { withFileTypes: true });
  } catch {
    return { owned, unmarked };
  }
  for (const entry of entries) {
    if (!entry.isDirectory()) continue;
    const dir = path.join(root, entry.name);
    const owner = readOwner(dir);
    if (owner) owned.push({ dir, owner, ended: ownerEnded(owner, options) });
    else if (entry.name.startsWith('goccia-')) unmarked.push(dir);
  }
  return { owned, unmarked };
}

// Removes the marked directories whose owner has ended; a kept one only with
// includeKept. Returns what it removed and what it left.
function cleanStaleOwnedTempDirs({ root = os.tmpdir(), dryRun = false, includeKept = false, ...options } = {}) {
  const { owned, unmarked } = scanOwnedTempDirs(root, options);
  const removed = [];
  const left = [];
  for (const entry of owned) {
    if (entry.ended && (includeKept || !entry.owner.kept)) {
      if (!dryRun) fs.rmSync(entry.dir, { recursive: true, force: true });
      removed.push(entry);
    } else {
      left.push(entry);
    }
  }
  return { removed, left, unmarked };
}

function main(argv) {
  const known = new Set(['--clean-stale', '--dry-run', '--include-kept']);
  const unknown = argv.filter((arg) => !known.has(arg));
  if (unknown.length > 0 || !argv.includes('--clean-stale')) {
    console.error('Usage: node scripts/lib/owned-temp-dir.js --clean-stale [--dry-run] [--include-kept]');
    return 2;
  }
  const dryRun = argv.includes('--dry-run');
  const { removed, left, unmarked } = cleanStaleOwnedTempDirs({ dryRun, includeKept: argv.includes('--include-kept') });
  const verb = dryRun ? 'would remove' : 'removed';
  for (const entry of removed) console.log(`${verb} ${entry.dir} (pid ${entry.owner.pid}, ${entry.owner.script || 'unknown script'}, ended)`);
  for (const entry of left) {
    const why = entry.ended ? 'kept on request; --include-kept removes it' : `owner pid ${entry.owner.pid} still running`;
    console.log(`left ${entry.dir} (${why})`);
  }
  for (const dir of unmarked) console.log(`left ${dir} (no owner marker: not known to be stale)`);
  return 0;
}

if (require.main === module) process.exitCode = main(process.argv.slice(2));

module.exports = {
  OWNER_FILE,
  makeOwnedTempDir,
  ownerEnded,
  scanOwnedTempDirs,
  cleanStaleOwnedTempDirs,
};
