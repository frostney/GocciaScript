// What a benchmark sample's output says about how its process ended.
//
// A benchmark's source is arbitrary text, often minified, and engines print
// it back in errors, so a phrase such as "out of memory" or "SyntaxError:" in
// a source line says nothing about the run. GocciaRunner prints the failing
// source under an error ("  --> file:2:14", "   2 | code", "     |  ^");
// those lines are dropped before matching. Other engines' excerpts and stack
// frames are not, so a bare word such as `oom` never counts: only a definite
// signal or an engine's own out-of-memory message does.

const GOCCIA_EXCERPT_LINE = /^\s*(?:-->\s|\d*\s*\|)/;

// An engine that ran out of memory says so: Goccia's RangeError "...exceeds
// the configured memory limit", its run-ending "Live heap of N bytes exceeds
// the memory limit of M bytes" and "An allocation of N bytes does not fit
// under the memory limit of M bytes", the sandbox host's "memory limit
// exceeded:", V8's "JavaScript heap out of memory", QuickJS's "out of memory",
// and the suggestion Goccia adds when the call stack reached its memory limit.
const MEMORY_MESSAGE = new RegExp([
  /\bout[\s-]of[\s-]memory\b/.source,
  /\bexceeds the (?:configured )?memory limit\b/.source,
  /\bdoes not fit under the memory limit\b/.source,
  /\bmemory limit exceeded\b/.source,
  /\bcall stack reached the memory limit\b/.source,
].join('|'));

function diagnosticText(stdout, stderr) {
  return `${stdout}\n${stderr}`
    .split('\n')
    .filter((line) => !GOCCIA_EXCERPT_LINE.test(line))
    .join('\n')
    .toLowerCase();
}

// A sample killed with SIGKILL (the kernel's OOM killer; a timeout's kill is
// classified as a timeout before this), or a failed process whose engine
// reported running out of memory. A run that exits 0 only logged the phrase.
function isMemoryFailure(proc, text) {
  return proc.signal === 'SIGKILL' || (proc.status !== 0 && MEMORY_MESSAGE.test(text));
}

module.exports = {
  diagnosticText,
  isMemoryFailure,
};
