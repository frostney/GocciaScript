// What a benchmark sample's output says about how its process ended.
//
// A word such as `oom` in a sample's output says nothing about memory: a
// benchmark's source is arbitrary text, often minified, and engines print it
// back in errors. GocciaRunner prints the failing source under an error
// ("  --> file:2:14", "   2 | code", "     |  ^") and may add a
// "  Suggestion:" line that quotes paths or names; those lines are dropped
// before matching. Other engines' excerpts and stack frames are not, so only
// a definite signal or an engine's own out-of-memory message counts.

const GOCCIA_EXCERPT_LINE = /^\s*(?:-->\s|\d*\s*\||suggestion:)/i;

// An engine that ran out of memory says so: Goccia's RangeError "...exceeds
// the configured memory limit", its run-ending "Live heap of N bytes exceeds
// the memory limit of M bytes" and "An allocation of N bytes does not fit
// under the memory limit of M bytes", the sandbox host's "memory limit
// exceeded:", V8's "JavaScript heap out of memory", QuickJS's "out of memory".
const MEMORY_MESSAGE = new RegExp([
  /\bout[\s-]of[\s-]memory\b/.source,
  /\bexceeds the (?:configured )?memory limit\b/.source,
  /\bdoes not fit under the memory limit\b/.source,
  /\bmemory limit exceeded\b/.source,
].join('|'));

function diagnosticText(stdout, stderr) {
  return `${stdout}\n${stderr}`
    .split('\n')
    .filter((line) => !GOCCIA_EXCERPT_LINE.test(line))
    .join('\n')
    .toLowerCase();
}

// The kernel's OOM killer (SIGKILL), or a failed process whose engine reported
// running out of memory. A run that exits 0 only logged the phrase.
function isMemoryFailure(proc, text) {
  return proc.signal === 'SIGKILL' || (proc.status !== 0 && MEMORY_MESSAGE.test(text));
}

module.exports = {
  diagnosticText,
  isMemoryFailure,
};
