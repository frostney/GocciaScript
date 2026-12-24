const log =
  globalThis.__gocciaTLADetectLoopLog || (globalThis.__gocciaTLADetectLoopLog = []);
const target = {};

// for...in is off, so the loop is skipped with a warning, its head's await included.
for (target[await "key"] in { a: 1 }) {}

log.push("skipped-loop");

export const value = Object.keys(target).length;
