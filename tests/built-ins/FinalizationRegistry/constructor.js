/*---
description: FinalizationRegistry constructor validates cleanup callbacks and exposes the expected shape
features: [FinalizationRegistry]
---*/

test("FinalizationRegistry constructor requires new", () => {
  expect(() => FinalizationRegistry(() => {})).toThrow(TypeError);
});

test("FinalizationRegistry constructor accepts callable cleanup callbacks", () => {
  const registry = new FinalizationRegistry(() => {});
  expect(registry instanceof FinalizationRegistry).toBe(true);
});

test("FinalizationRegistry constructor rejects non-callable cleanup callbacks", () => {
  expect(() => new FinalizationRegistry()).toThrow(TypeError);
  expect(() => new FinalizationRegistry(undefined)).toThrow(TypeError);
  expect(() => new FinalizationRegistry(null)).toThrow(TypeError);
  expect(() => new FinalizationRegistry({})).toThrow(TypeError);
  expect(() => new FinalizationRegistry(1)).toThrow(TypeError);
  expect(() => new FinalizationRegistry("callback")).toThrow(TypeError);
});

test("FinalizationRegistry.length is 1 with spec descriptor", () => {
  expect(FinalizationRegistry.length).toBe(1);
  const descriptor = Object.getOwnPropertyDescriptor(FinalizationRegistry, "length");
  expect(descriptor.value).toBe(1);
  expect(descriptor.writable).toBe(false);
  expect(descriptor.enumerable).toBe(false);
  expect(descriptor.configurable).toBe(true);
});

// a new.target that records each property read of it
const recordingNewTarget = (log) =>
  new Proxy(class {}, {
    get(target, key, receiver) {
      log.push(String(key));
      return Reflect.get(target, key, receiver);
    },
  });

test("FinalizationRegistry rejects its callback before it reads new.target.prototype", () => {
  const log = [];
  expect(() => Reflect.construct(FinalizationRegistry, [1], recordingNewTarget(log))).toThrow(TypeError);
  expect(() => Reflect.construct(FinalizationRegistry, [{}], recordingNewTarget(log))).toThrow(TypeError);
  expect(log).toEqual([]);
});

test("FinalizationRegistry reads new.target.prototype once for a callable callback", () => {
  const log = [];
  const newTarget = recordingNewTarget(log);
  const registry = Reflect.construct(FinalizationRegistry, [() => {}], newTarget);
  expect(log).toEqual(["prototype"]);
  expect(Object.getPrototypeOf(registry)).toBe(newTarget.prototype);
  expect(FinalizationRegistry.prototype.unregister.call(registry, {})).toBe(false);
});

test("FinalizationRegistry takes %FinalizationRegistry.prototype% when new.target.prototype is not an object", () => {
  const registry = Reflect.construct(FinalizationRegistry, [() => {}], (class {}).bind());
  expect(Object.getPrototypeOf(registry)).toBe(FinalizationRegistry.prototype);
});
