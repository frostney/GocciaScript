const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

let disposed = false;
await using _resource = {
  async [Symbol.asyncDispose]() {
    await Promise.resolve();
    disposed = true;
  },
};
log.push("await-using");

export const wasDisposed = () => disposed;
