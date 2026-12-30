const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

const arrow = async () => await Promise.resolve("arrow");
const singleParam = async (x) => await Promise.resolve(x);

log.push("non-tla-async-arrow");

export const run = () => Promise.all([arrow(), singleParam("single")]);
