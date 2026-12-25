const log =
  globalThis.__gocciaTLADetectLoopLog || (globalThis.__gocciaTLADetectLoopLog = []);
const target = {};
const key = await "key";

for (target[await key] in { a: 1 }) {}

log.push("await-before-loop");

export const value = key;
