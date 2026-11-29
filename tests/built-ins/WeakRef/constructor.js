/*---
description: WeakRef constructor validates targets and exposes the expected shape
features: [WeakRef, Symbol]
---*/

test("WeakRef constructor requires new", () => {
  expect(() => WeakRef({})).toThrow(TypeError);
});

test("WeakRef constructor accepts objects and non-registered symbols", () => {
  const target = {};
  const symbol = Symbol("weak");

  expect(new WeakRef(target).deref()).toBe(target);
  expect(new WeakRef(symbol).deref()).toBe(symbol);
});

test("WeakRef constructor rejects primitives and registered symbols", () => {
  expect(() => new WeakRef()).toThrow(TypeError);
  expect(() => new WeakRef(null)).toThrow(TypeError);
  expect(() => new WeakRef(undefined)).toThrow(TypeError);
  expect(() => new WeakRef(1)).toThrow(TypeError);
  expect(() => new WeakRef("value")).toThrow(TypeError);
  expect(() => new WeakRef(true)).toThrow(TypeError);
  expect(() => new WeakRef(Symbol.for("registered"))).toThrow(TypeError);
});

test("WeakRef.length is 1 with spec descriptor", () => {
  expect(WeakRef.length).toBe(1);
  const descriptor = Object.getOwnPropertyDescriptor(WeakRef, "length");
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

test("WeakRef rejects a primitive target before it reads new.target.prototype", () => {
  const log = [];
  expect(() => Reflect.construct(WeakRef, [1], recordingNewTarget(log))).toThrow(TypeError);
  expect(log).toEqual([]);
});

test("WeakRef rejects a registered symbol before it reads new.target.prototype", () => {
  const log = [];
  expect(() => Reflect.construct(WeakRef, [Symbol.for("registered")], recordingNewTarget(log))).toThrow(TypeError);
  expect(log).toEqual([]);
});

test("WeakRef reads new.target.prototype once for a valid target", () => {
  const log = [];
  const newTarget = recordingNewTarget(log);
  const target = {};
  const ref = Reflect.construct(WeakRef, [target], newTarget);
  expect(log).toEqual(["prototype"]);
  expect(Object.getPrototypeOf(ref)).toBe(newTarget.prototype);
  expect(WeakRef.prototype.deref.call(ref)).toBe(target);
});

test("WeakRef takes %WeakRef.prototype% when new.target.prototype is not an object", () => {
  const ref = Reflect.construct(WeakRef, [{}], (class {}).bind());
  expect(Object.getPrototypeOf(ref)).toBe(WeakRef.prototype);
});
