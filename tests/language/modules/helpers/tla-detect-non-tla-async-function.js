const log =
  globalThis.__gocciaTLADetectFnLog || (globalThis.__gocciaTLADetectFnLog = []);

async function loadValue() {
  return await Promise.resolve("async-function");
}

log.push("non-tla-async-function");

export const run = () => loadValue();
