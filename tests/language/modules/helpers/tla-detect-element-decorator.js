const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

const answering = (value) => () => () => value;

class Decorated {
  @(await Promise.resolve(answering("decorated-method")))
  read() {
    return "plain";
  }
}
log.push("element-decorator");

export const value = new Decorated().read();
