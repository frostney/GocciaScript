const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

const obj = {
  async read() {
    return await Promise.resolve("obj-method");
  },
};

class Reader {
  async read() {
    return await Promise.resolve("class-method");
  }
}

log.push("non-tla-async-method");

export const run = () => Promise.all([obj.read(), new Reader().read()]);
