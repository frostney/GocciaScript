/*---
description: >
  Built-in iterators, generators and async generators are ordinary extensible
  objects (ES2026 §27.5.3.8 CreateIteratorFromClosure makes the built-in
  iterators with OrdinaryObjectCreate, §15.5.2 EvaluateGeneratorBody and
  §15.6.2 EvaluateAsyncGeneratorBody make generators with
  OrdinaryCreateFromConstructor). Object.preventExtensions,
  Object.seal and Object.freeze make them non-extensible and leave them
  iterable, through next, for...of and spread, and they stay non-extensible
  while they run.
features: [Iterator, Object.preventExtensions]
---*/

const gen = ({ *gen() { yield 1; yield 2; } }).gen;
const asyncGen = ({ async *asyncGen() { yield 1; yield 2; } }).asyncGen;

// each kind of built-in iterator, made fresh, with the values it gives
const kinds = [
  ["Array values", () => [1, 2].values(), [1, 2]],
  ["Array keys", () => [1, 2].keys(), [0, 1]],
  ["Array entries", () => [1, 2].entries(), [[0, 1], [1, 2]]],
  ["Array @@iterator", () => [1, 2][Symbol.iterator](), [1, 2]],
  ["String", () => "ab"[Symbol.iterator](), ["a", "b"]],
  ["typed array values", () => new Uint8Array([1, 2]).values(), [1, 2]],
  ["typed array keys", () => new Uint8Array([1, 2]).keys(), [0, 1]],
  ["typed array entries", () => new Uint8Array([1, 2]).entries(), [[0, 1], [1, 2]]],
  ["Map keys", () => new Map([[1, "a"], [2, "b"]]).keys(), [1, 2]],
  ["Map values", () => new Map([[1, "a"], [2, "b"]]).values(), ["a", "b"]],
  ["Map entries", () => new Map([[1, "a"], [2, "b"]]).entries(), [[1, "a"], [2, "b"]]],
  ["Set values", () => new Set([1, 2]).values(), [1, 2]],
  ["Set keys", () => new Set([1, 2]).keys(), [1, 2]],
  ["Set entries", () => new Set([1, 2]).entries(), [[1, 1], [2, 2]]],
  ["RegExp String", () => "a1b2".matchAll(/\d/g), ["1", "2"]],
  ["generator", () => gen(), [1, 2]],
];

const forOf = (it) => {
  const out = [];
  for (const v of it) out.push(v);
  return out;
};

const normalize = (v) => (Array.isArray(v) && typeof v[0] === "string" && "index" in v ? v[0] : v);
const step = (it) => {
  const r = it.next();
  return { value: normalize(r.value), done: r.done };
};

describe.each(kinds)("%s iterator", (_, make, values) => {
  test("starts extensible and takes a new property", () => {
    const it = make();
    expect(Object.isExtensible(it)).toBe(true);
    expect(Object.isSealed(it)).toBe(false);
    expect(Object.isFrozen(it)).toBe(false);
    it.extra = 1;
    expect(it.extra).toBe(1);
    expect(forOf(it).map(normalize)).toEqual(values);
  });

  test("Object.preventExtensions leaves next working", () => {
    const it = make();
    expect(Object.preventExtensions(it)).toBe(it);
    expect(Object.isExtensible(it)).toBe(false);
    expect(step(it)).toEqual({ value: values[0], done: false });
    expect(step(it)).toEqual({ value: values[1], done: false });
    expect(step(it)).toEqual({ value: undefined, done: true });
    expect(Object.isExtensible(it)).toBe(false);
    expect(() => { it.extra = 1; }).toThrow(TypeError);
  });

  test("a non-extensible iterator runs through for...of and spread", () => {
    const viaForOf = Object.preventExtensions(make());
    expect(forOf(viaForOf).map(normalize)).toEqual(values);
    const viaSpread = Object.preventExtensions(make());
    expect([...viaSpread].map(normalize)).toEqual(values);
    const partly = Object.preventExtensions(make());
    expect(step(partly).value).toEqual(values[0]);
    expect(forOf(partly).map(normalize)).toEqual(values.slice(1));
    expect(Object.isExtensible(partly)).toBe(false);
  });

  test("an iterator with an index property, made non-extensible", () => {
    const it = make();
    it[0] = "own";
    Object.preventExtensions(it);
    expect(it[0]).toBe("own");
    expect(forOf(it).map(normalize)).toEqual(values);
    expect(Object.isExtensible(it)).toBe(false);
  });

  test("Object.freeze and Object.seal hold while it runs", () => {
    const frozen = Object.freeze(make());
    expect(Object.isFrozen(frozen)).toBe(true);
    expect(forOf(frozen).map(normalize)).toEqual(values);
    expect(Object.isFrozen(frozen)).toBe(true);
    const sealed = Object.seal(make());
    step(sealed);
    expect(Object.isSealed(sealed)).toBe(true);
    expect(Object.isExtensible(sealed)).toBe(false);
  });
});

describe("async generator", () => {
  test("starts extensible", () => {
    const it = asyncGen();
    expect(Object.isExtensible(it)).toBe(true);
    it.extra = 1;
    expect(it.extra).toBe(1);
  });

  test("Object.preventExtensions leaves next working", async () => {
    const it = Object.preventExtensions(asyncGen());
    expect(await it.next()).toEqual({ value: 1, done: false });
    expect(Object.isExtensible(it)).toBe(false);
    expect(await it.next()).toEqual({ value: 2, done: false });
    expect(await it.next()).toEqual({ value: undefined, done: true });
    expect(Object.isExtensible(it)).toBe(false);
  });

  test("a frozen async generator runs through for await", async () => {
    const it = Object.freeze(asyncGen());
    const out = [];
    for await (const v of it) out.push(v);
    expect(out).toEqual([1, 2]);
    expect(Object.isFrozen(it)).toBe(true);
  });

  test("Object.preventExtensions while it is suspended at a yield", async () => {
    const it = asyncGen();
    expect(await it.next()).toEqual({ value: 1, done: false });
    Object.preventExtensions(it);
    expect(await it.return(7)).toEqual({ value: 7, done: true });
    expect(Object.isExtensible(it)).toBe(false);
  });
});

describe("generator state", () => {
  test("return and throw on a non-extensible generator", () => {
    const returned = Object.preventExtensions(gen());
    returned.next();
    expect(returned.return(5)).toEqual({ value: 5, done: true });
    expect(returned.next()).toEqual({ value: undefined, done: true });
    const thrown = Object.preventExtensions(gen());
    expect(() => thrown.throw(new RangeError("x"))).toThrow(RangeError);
    expect(thrown.next()).toEqual({ value: undefined, done: true });
    expect(Object.isExtensible(returned)).toBe(false);
    expect(Object.isExtensible(thrown)).toBe(false);
  });

  test("a running generator made non-extensible from inside", () => {
    const holder = {};
    const g = ({
      *g() {
        Object.preventExtensions(holder.it);
        yield Object.isExtensible(holder.it);
        yield 2;
      },
    }).g;
    holder.it = g();
    expect(holder.it.next()).toEqual({ value: false, done: false });
    expect(holder.it.next()).toEqual({ value: 2, done: false });
    expect(Object.isExtensible(holder.it)).toBe(false);
  });
});
