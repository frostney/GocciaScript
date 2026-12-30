const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

let count = 0;
for (await using _resource of [
  {
    async [Symbol.asyncDispose]() {
      await Promise.resolve();
      count += 1;
    },
  },
]) {
  // disposal happens on loop iteration exit
}
log.push("for-await-using");

export const value = count;
