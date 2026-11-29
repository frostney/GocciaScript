/*---
description: Intl.Segmenter constructor
features: [Intl, Proxy, Reflect]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl && typeof Intl.Segmenter !== "undefined")("Intl.Segmenter constructor", () => {
  test("creates an instance with a locale argument", () => {
    const seg = new Intl.Segmenter("en");
    expect(seg).toBeInstanceOf(Intl.Segmenter);
  });

  test("creates an instance with no arguments", () => {
    const seg = new Intl.Segmenter();
    expect(seg).toBeInstanceOf(Intl.Segmenter);
  });

  test("segment property is a function", () => {
    const seg = new Intl.Segmenter("en");
    expect(typeof seg.segment).toBe("function");
  });

  test("resolvedOptions returns an object with locale and granularity", () => {
    const seg = new Intl.Segmenter("en");
    const options = seg.resolvedOptions();
    expect(typeof options.locale).toBe("string");
    expect(typeof options.granularity).toBe("string");
  });

  test("creates an instance with granularity 'word'", () => {
    const seg = new Intl.Segmenter("en", { granularity: "word" });
    const options = seg.resolvedOptions();
    expect(options.granularity).toBe("word");
  });
});

// a new.target that records each property read of it
const recordingNewTarget = (log) =>
  new Proxy(class {}, {
    get(target, key, receiver) {
      log.push(String(key));
      return Reflect.get(target, key, receiver);
    },
  });

describe.runIf(isIntl)("Intl.Segmenter constructor and new.target", () => {
  test("reads new.target.prototype once", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Intl.Segmenter, [], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(typeof Intl.Segmenter.prototype.resolvedOptions.call(value).locale).toBe("string");
  });

  test("rejects a revoked proxy behind a bound new.target before it reads its options", () => {
    const log = [];
    const revocable = Proxy.revocable(class {}, {});
    const newTarget = revocable.proxy.bind();
    revocable.revoke();
    expect(() => Reflect.construct(Intl.Segmenter, ["en", new Proxy({}, { get(target, key) { log.push(String(key)); return undefined; } })], newTarget)).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("takes Intl.Segmenter.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Intl.Segmenter, [], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Intl.Segmenter.prototype);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Intl.Segmenter {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(Object.prototype.toString.call(sub)).toBe("[object Intl.Segmenter]");
  });
});
