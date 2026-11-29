/*---
description: >
  Deleting a property keeps the other keys in their order (ES2026 §10.1.11.1
  OrdinaryOwnPropertyKeys: array indices ascending, then strings and then
  symbols in creation order), keeps their values and attributes, and leaves
  property reads, writes and adds through inline caches correct afterwards.
features: [delete]
---*/

const keys = (o) => Reflect.ownKeys(o);
const range = (n) => Array.from({ length: n }, (_, i) => i);
const wide = (n) => {
  const o = {};
  for (const i of range(n)) o[`k${i}`] = i;
  return o;
};

describe("property order after delete", () => {
  test("deleting the last key added, then adding it again", () => {
    const o = { a: 1, b: 2, c: 3 };
    delete o.c;
    expect(keys(o)).toEqual(["a", "b"]);
    o.c = 4;
    o.d = 5;
    expect(keys(o)).toEqual(["a", "b", "c", "d"]);
    expect([o.a, o.b, o.c, o.d]).toEqual([1, 2, 4, 5]);
  });

  test("deleting a key in the middle and re-adding it puts it last", () => {
    const o = { a: 1, b: 2, c: 3, d: 4 };
    delete o.b;
    expect(keys(o)).toEqual(["a", "c", "d"]);
    expect([o.a, o.c, o.d]).toEqual([1, 3, 4]);
    o.b = 5;
    expect(keys(o)).toEqual(["a", "c", "d", "b"]);
    expect(o.b).toBe(5);
  });

  test("deleting the first key, then every key", () => {
    const o = { a: 1, b: 2, c: 3 };
    delete o.a;
    expect(keys(o)).toEqual(["b", "c"]);
    delete o.c;
    delete o.b;
    expect(keys(o)).toEqual([]);
    o.z = 1;
    expect(keys(o)).toEqual(["z"]);
  });

  test("index keys, string keys and symbols keep their order classes", () => {
    const s1 = Symbol("s1");
    const s2 = Symbol("s2");
    const o = { b: 1, [s1]: 2, 2: 3, a: 4, [s2]: 5, 0: 6 };
    delete o.b;
    delete o[s1];
    expect(keys(o)).toEqual(["0", "2", "a", s2]);
    o.b = 7;
    o[s1] = 8;
    o[1] = 9;
    expect(keys(o)).toEqual(["0", "1", "2", "a", "b", s2, s1]);
    expect([o[0], o[1], o[2], o.a, o.b, o[s1], o[s2]]).toEqual([6, 9, 3, 4, 7, 8, 5]);
  });

  test("attributes of the remaining keys are kept", () => {
    const o = { a: 1 };
    Object.defineProperty(o, "b", { value: 2, enumerable: false, writable: false, configurable: true });
    Object.defineProperty(o, "c", { get() { return 3; }, enumerable: true, configurable: true });
    o.d = 4;
    delete o.a;
    expect(Object.getOwnPropertyDescriptor(o, "b")).toEqual({ value: 2, writable: false, enumerable: false, configurable: true });
    expect(o.c).toBe(3);
    expect(Object.keys(o)).toEqual(["c", "d"]);
    delete o.c;
    expect(o.c).toBeUndefined();
    expect(keys(o)).toEqual(["b", "d"]);
    expect(o.d).toBe(4);
  });

  test("an object past 64 properties, deleted in every order", () => {
    const n = 150;
    const forward = wide(n);
    for (const i of range(n / 2)) delete forward[`k${2 * i}`];
    expect(keys(forward)).toEqual(Array.from({ length: n / 2 }, (_, i) => `k${2 * i + 1}`));
    expect(Object.values(forward)).toEqual(Array.from({ length: n / 2 }, (_, i) => 2 * i + 1));

    const backward = wide(n);
    for (const i of range(n - 10).toReversed()) delete backward[`k${i + 10}`];
    expect(keys(backward)).toEqual(Array.from({ length: 10 }, (_, i) => `k${i}`));
    backward.k5 = "again";
    backward.extra = "new";
    expect(keys(backward)).toEqual([...Array.from({ length: 10 }, (_, i) => `k${i}`), "extra"]);
    expect(backward.k5).toBe("again");

    const all = wide(n);
    for (const i of range(n)) delete all[`k${i}`];
    expect(keys(all)).toEqual([]);
    all.k3 = 3;
    expect(keys(all)).toEqual(["k3"]);
  });

  test("lookups of every remaining key after deletes from a wide object", () => {
    const o = wide(300);
    for (const i of range(100)) delete o[`k${3 * i}`];
    for (const i of range(300)) {
      if (i % 3 === 0) {
        expect(`k${i}` in o).toBe(false);
      } else {
        expect(o[`k${i}`]).toBe(i);
      }
    }
  });
});

describe("inline caches after delete", () => {
  test("a read site sees the slots move after a delete", () => {
    const read = (o) => o.c;
    const o = { a: 1, b: 2, c: 3 };
    for (const _ of range(20)) expect(read(o)).toBe(3);
    delete o.a;
    for (const _ of range(20)) expect(read(o)).toBe(3);
    delete o.b;
    for (const _ of range(20)) expect(read(o)).toBe(3);
    delete o.c;
    expect(read(o)).toBeUndefined();
  });

  test("a read site on a wide object sees the slots move after a delete", () => {
    const read = (o) => o.k100;
    const o = wide(120);
    for (const _ of range(20)) expect(read(o)).toBe(100);
    delete o.k3;
    for (const _ of range(20)) expect(read(o)).toBe(100);
    delete o.k100;
    expect(read(o)).toBeUndefined();
  });

  test("a write site writes the right slot after a delete", () => {
    const write = (o, v) => { o.c = v; };
    const o = { a: 1, b: 2, c: 3 };
    for (const i of range(20)) write(o, i);
    delete o.a;
    write(o, 42);
    expect(o).toEqual({ b: 2, c: 42 });
    expect(keys(o)).toEqual(["b", "c"]);
  });

  test("an add site after the last key is deleted and added again", () => {
    const add = (o) => { o.d = 4; };
    const objects = Array.from({ length: 20 }, () => ({ a: 1, b: 2, c: 3 }));
    for (const o of objects) add(o);
    for (const o of objects) {
      delete o.d;
      expect(keys(o)).toEqual(["a", "b", "c"]);
      add(o);
      expect(keys(o)).toEqual(["a", "b", "c", "d"]);
      delete o.c;
      add(o);
      expect(keys(o)).toEqual(["a", "b", "d"]);
    }
  });

  test("a non-extensible object stays non-extensible after a delete", () => {
    const add = (o) => { o.z = 1; };
    for (const _ of range(20)) add({ a: 1, b: 2 });
    const last = Object.preventExtensions({ a: 1, b: 2, c: 3 });
    delete last.c;
    expect(() => add(last)).toThrow(TypeError);
    const middle = Object.preventExtensions({ a: 1, b: 2, c: 3 });
    delete middle.a;
    expect(() => add(middle)).toThrow(TypeError);
    expect(keys(last)).toEqual(["a", "b"]);
    expect(keys(middle)).toEqual(["b", "c"]);
    expect(Object.isExtensible(last)).toBe(false);
    expect(Object.isExtensible(middle)).toBe(false);
  });

  test("a non-extensible object whose attributes changed stays non-extensible after a delete", () => {
    const add = (o) => { o.z = 1; };
    for (const _ of range(20)) add({ a: 1, b: 2 });
    const x = Object.preventExtensions({ a: 1, b: 2, c: 3 });
    Object.defineProperty(x, "c", { enumerable: false });
    delete x.c;
    expect(() => add(x)).toThrow(TypeError);
    expect(keys(x)).toEqual(["a", "b"]);
  });

  test("objects that reach 65 keys through one store site keep their own keys", () => {
    const add = (o) => { o.x = 1; };
    const c = wide(64);
    const d = wide(64);
    add(c);
    add(d);
    c.y = 5;
    expect("y" in d).toBe(false);
    delete c.k0;
    expect(Object.keys(d).length).toBe(65);
    expect(d.k0).toBe(0);
    expect(d.k5).toBe(5);
    expect(d.x).toBe(1);
    expect(Object.keys(c).length).toBe(65);
    expect("k0" in c).toBe(false);
  });

  test("a prototype read site misses once the prototype's property is deleted", () => {
    const proto = { a: 1, m: "inherited", z: 2 };
    const child = Object.create(proto);
    const read = (o) => o.m;
    for (const _ of range(20)) expect(read(child)).toBe("inherited");
    delete proto.m;
    expect(read(child)).toBeUndefined();
    proto.m = "again";
    expect(read(child)).toBe("again");
    delete proto.a;
    expect(read(child)).toBe("again");
    delete proto.m;
    expect(read(child)).toBeUndefined();
  });

  test("a wide prototype read site misses once the prototype's property is deleted", () => {
    const proto = wide(100);
    const child = Object.create(proto);
    const read = (o) => o.k50;
    for (const _ of range(20)) expect(read(child)).toBe(50);
    delete proto.k10;
    expect(read(child)).toBe(50);
    delete proto.k50;
    expect(read(child)).toBeUndefined();
    proto.k50 = "back";
    expect(read(child)).toBe("back");
  });

  test("similar objects that lose the same key share reads and writes", () => {
    const read = (o) => o.c + o.d;
    const write = (o, v) => { o.d = v; };
    const objects = Array.from({ length: 30 }, (_, i) => ({ a: i, b: 1, c: 2, d: 3 }));
    for (const o of objects) delete o.b;
    for (const o of objects) expect(read(o)).toBe(5);
    objects.forEach((o, i) => write(o, i));
    objects.forEach((o, i) => {
      expect(keys(o)).toEqual(["a", "c", "d"]);
      expect([o.a, o.c, o.d]).toEqual([i, 2, i]);
    });
  });

  test("several deletes in a row from similar objects", () => {
    const read = (o) => o.a + o.e;
    const objects = Array.from({ length: 30 }, () => ({ a: 1, b: 2, c: 3, d: 4, e: 5 }));
    for (const o of objects) {
      delete o.b;
      delete o.d;
      delete o.c;
      expect(keys(o)).toEqual(["a", "e"]);
      expect(read(o)).toBe(6);
      o.b = 7;
      expect(keys(o)).toEqual(["a", "e", "b"]);
      expect(o.a + o.b + o.e).toBe(13);
    }
  });

  test("a delete far from the end of a small object", () => {
    const read = (o) => o.k19;
    const objects = Array.from({ length: 30 }, () => wide(20));
    for (const o of objects) expect(read(o)).toBe(19);
    for (const o of objects) {
      delete o.k1;
      expect(read(o)).toBe(19);
      expect(keys(o)).toEqual(range(20).filter((i) => i !== 1).map((i) => `k${i}`));
      delete o.k19;
      expect(read(o)).toBeUndefined();
      o.k1 = "back";
      expect(keys(o).at(-1)).toBe("k1");
      expect(o.k1).toBe("back");
      expect(o.k18).toBe(18);
    }
  });

  test("an own property deleted uncovers the prototype's", () => {
    const proto = { m: "proto" };
    const o = Object.create(proto);
    o.x = 1;
    o.m = "own";
    o.y = 2;
    const read = (v) => v.m;
    for (const _ of range(20)) expect(read(o)).toBe("own");
    delete o.m;
    expect(read(o)).toBe("proto");
    expect(keys(o)).toEqual(["x", "y"]);
  });
});
