const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

class Holder {
  read = async () => await Promise.resolve("class-field");
}

log.push("non-tla-class-field");

export const run = () => new Holder().read();
