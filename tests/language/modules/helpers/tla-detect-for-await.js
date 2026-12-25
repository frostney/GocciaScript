const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

let sum = 0;
for await (const n of [1, 2, 3]) {
  sum += n;
}
log.push("for-await");

export const value = sum;
