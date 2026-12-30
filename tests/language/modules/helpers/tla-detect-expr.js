const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

const result = await Promise.resolve("expr");
log.push("expr");

export const value = result;
