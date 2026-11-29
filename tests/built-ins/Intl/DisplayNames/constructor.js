/*---
description: Intl.DisplayNames constructor
features: [Intl, Proxy, Reflect]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl && typeof Intl.DisplayNames !== "undefined")("Intl.DisplayNames constructor", () => {
  test("creates an instance with locale and type 'region'", () => {
    const dn = new Intl.DisplayNames("en", { type: "region" });
    expect(dn).toBeInstanceOf(Intl.DisplayNames);
  });

  test("of returns a string for a valid region code", () => {
    const dn = new Intl.DisplayNames("en", { type: "region" });
    const result = dn.of("US");
    expect(typeof result).toBe("string");
    expect(result.length > 0).toBe(true);
  });

  test("creates an instance with type 'language'", () => {
    const dn = new Intl.DisplayNames("en", { type: "language" });
    expect(dn).toBeInstanceOf(Intl.DisplayNames);
  });

  test("throws TypeError when type option is missing", () => {
    expect(() => new Intl.DisplayNames("en")).toThrow(TypeError);
  });

  test("resolvedOptions returns an object with locale and type", () => {
    const dn = new Intl.DisplayNames("en", { type: "region" });
    const options = dn.resolvedOptions();
    expect(typeof options.locale).toBe("string");
    expect(options.type).toBe("region");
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

describe.runIf(isIntl)("Intl.DisplayNames constructor and new.target", () => {
  test("reads new.target.prototype once", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Intl.DisplayNames, ["en", { type: "region" }], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(typeof Intl.DisplayNames.prototype.resolvedOptions.call(value).locale).toBe("string");
  });

  test("rejects a revoked proxy behind a bound new.target before it reads its options", () => {
    const log = [];
    const revocable = Proxy.revocable(class {}, {});
    const newTarget = revocable.proxy.bind();
    revocable.revoke();
    expect(() => Reflect.construct(Intl.DisplayNames, ["en", new Proxy({}, { get(target, key) { log.push(String(key)); return undefined; } })], newTarget)).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("takes Intl.DisplayNames.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Intl.DisplayNames, ["en", { type: "region" }], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Intl.DisplayNames.prototype);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Intl.DisplayNames {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...["en", { type: "region" }]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(Object.prototype.toString.call(sub)).toBe("[object Intl.DisplayNames]");
  });
});
