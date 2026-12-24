const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

const tag = (label) => (cls) => {
  cls.tag = label;
  return cls;
};

@(await Promise.resolve(tag("decorated")))
class Decorated {}
log.push("decorator");

export const value = Decorated.tag;
