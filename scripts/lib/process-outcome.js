#!/usr/bin/env node
// What a benchmark sample's output says about how its process ended.
//
// GocciaRunner prints the failing source under an error ("  --> file:2:14",
// "   2 | code", "     |  ^") and may add a "  Suggestion:" line that names
// identifiers from it. A benchmark's source is arbitrary text, often minified,
// so a word such as `oom` in it says nothing about the run: outcome checks
// read only the lines outside that excerpt.

const EXCERPT_LINE = /^\s*(?:-->\s|\d*\s*\||suggestion:)/i;

// An engine that ran out of memory says so: Goccia's RangeError "...exceeds
// the configured memory limit", the sandbox host's "memory limit exceeded:",
// V8's "JavaScript heap out of memory", QuickJS's "out of memory".
const MEMORY_MESSAGE = /\bout[\s-]of[\s-]memory\b|\bexceeds the configured memory limit\b|\bmemory limit exceeded\b/;

// A JavaScript error's message quotes the program's own names
// ("ReferenceError: oom is not defined"), so a bare `oom` on such a line is
// not a report of one.
const ERROR_HEADER = /^\s*(?:uncaught\s+)?[a-z]*error\b/;
const OOM_MARKER = /\boom\b/;

function diagnosticText(stdout, stderr) {
  return `${stdout}\n${stderr}`
    .split('\n')
    .filter((line) => !EXCERPT_LINE.test(line))
    .join('\n')
    .toLowerCase();
}

// A definite memory failure: the kernel's OOM killer (SIGKILL) or an engine's
// own out-of-memory message.
function isMemoryFailure(proc, text) {
  return proc.signal === 'SIGKILL' || MEMORY_MESSAGE.test(text);
}

// A standalone `oom` outside any JavaScript error message: weaker evidence,
// for a failed process that gave no other reason.
function hasOomMarker(text) {
  return text.split('\n').some((line) => OOM_MARKER.test(line) && !ERROR_HEADER.test(line));
}

module.exports = {
  diagnosticText,
  hasOomMarker,
  isMemoryFailure,
};
