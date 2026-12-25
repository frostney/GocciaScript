const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

const result = `tpl:${await Promise.resolve(42)}`;
log.push("template");

export const value = result;
