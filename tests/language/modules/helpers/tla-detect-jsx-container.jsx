const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

const createElement = (tag, props, ...children) => ({ tag, props, children });
const element = <p>{await Promise.resolve("contained")}</p>;
log.push("jsx-container");

export const value = element.children[0];
