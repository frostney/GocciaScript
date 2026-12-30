const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

class Computed {
  [await Promise.resolve("answer")]() {
    return "computed-key";
  }
}
log.push("computed-class-key");

export const value = new Computed().answer();
