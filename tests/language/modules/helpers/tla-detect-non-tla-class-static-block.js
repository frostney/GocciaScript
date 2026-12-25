const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

class Holder {
  static run;
  static {
    Holder.run = async () => await Promise.resolve("static-block");
  }
}

log.push("non-tla-class-static-block");

export const run = () => Holder.run();
