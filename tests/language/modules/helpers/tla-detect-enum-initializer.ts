const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

enum Size {
  Small = await Promise.resolve(3),
}
log.push("enum-initializer");

export const value = Size.Small;
