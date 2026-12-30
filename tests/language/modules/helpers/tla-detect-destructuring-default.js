const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

const { a = await Promise.resolve("default-val") } = {};
log.push("destructuring-default");

export const value = a;
