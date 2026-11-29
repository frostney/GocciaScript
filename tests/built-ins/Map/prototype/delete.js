/*---
description: Map.prototype.delete removes a key-value pair from the Map
features: [Map.prototype.delete]
---*/

test("delete returns true when key existed", () => {
  const map = new Map([["a", 1], ["b", 2]]);
  expect(map.delete("a")).toBe(true);
  expect(map.size).toBe(1);
  expect(map.has("a")).toBe(false);
  expect(map.get("a")).toBeUndefined();
});

test("delete returns false when key did not exist", () => {
  const map = new Map([["a", 1]]);
  expect(map.delete("b")).toBe(false);
  expect(map.size).toBe(1);
});

test("delete with NaN key", () => {
  const map = new Map([[NaN, "value"]]);
  expect(map.delete(NaN)).toBe(true);
  expect(map.size).toBe(0);
});

test("delete does not affect other entries", () => {
  const map = new Map([["a", 1], ["b", 2], ["c", 3]]);
  map.delete("b");
  expect(map.has("a")).toBe(true);
  expect(map.has("b")).toBe(false);
  expect(map.has("c")).toBe(true);
});

test("delete on empty Map", () => {
  const map = new Map();
  expect(map.delete("a")).toBe(false);
});

test("throws TypeError when called on non-Map", () => {
  const del = Map.prototype.delete;
  expect(() => del.call(Map.prototype, "key")).toThrow(TypeError);
  expect(() => del.call({}, "key")).toThrow(TypeError);
  expect(() => del.call(new Set(), "key")).toThrow(TypeError);
});

test("many deletes keep the order of the entries left, with and without an iterator open", () => {
  const range = (from, to) => Array.from({ length: to - from }, (_, k) => from + k);
  const map = new Map();
  for (const i of range(0, 300)) map.set(i, i * 2);
  for (const i of range(0, 300)) if (i % 4 !== 0) map.delete(i);
  const left = [...map.keys()];
  expect(left.length).toBe(75);
  expect(left[0]).toBe(0);
  expect(left[74]).toBe(296);
  expect(map.get(296)).toBe(592);

  const open = new Map();
  for (const i of range(0, 300)) open.set(i, i);
  const it = open.keys();
  expect(it.next().value).toBe(0);
  for (const i of range(1, 290)) open.delete(i);
  expect([...it]).toEqual(range(290, 300));
  for (const i of range(0, 1000)) { open.set("k" + i, i); open.delete("k" + i); }
  expect(open.size).toBe(11);
  expect([...open.keys()]).toEqual([0, ...range(290, 300)]);
});

test("an iterator left part-way does not hold the deleted entries, and goes on where it was", () => {
  const range = (from, to) => Array.from({ length: to - from }, (_, k) => from + k);
  const map = new Map();
  const held = map.keys();
  map.set(-1, -1);
  expect(held.next().value).toBe(-1);
  // an LRU cache: each eviction leaves its own iterator part-way, and the list compacts under all of them
  for (const i of range(0, 5000)) {
    map.set(i, i);
    if (map.size > 100) map.delete(map.keys().next().value);
  }
  expect(map.size).toBe(100);
  expect([...held]).toEqual(range(4900, 5000));
  expect(held.next()).toEqual({ value: undefined, done: true });
  map.set("late", 1);
  expect(held.next().done).toBe(true);
});

test("an iterator keeps its place while the list grows and compacts", () => {
  const range = (from, to) => Array.from({ length: to - from }, (_, k) => from + k);
  const map = new Map([["a", 0], ["b", 1], ["c", 2]]);
  const it = map.entries();
  expect(it.next().value).toEqual(["a", 0]);
  for (const i of range(0, 1000)) map.set(i, i);
  expect(it.next().value).toEqual(["b", 1]);
  // the entry it is on and most of the ones after it go: the list compacts past it
  map.delete("c");
  for (const i of range(0, 990)) map.delete(i);
  expect([...it]).toEqual(range(990, 1000).map((i) => [i, i]));
});

test("iterators part-way through agree with the specification's live entry list through deletes, sets and clears", () => {
  // ECMA-262 24.1.3 and 24.1.5.1: one list of records that deletes and clears leave ~empty~ and sets append to; an
  // iterator is an index into it, done for good once it runs out. The model keeps a key's live record in slot[key]
  // and a live flag per record, so that its next is ml.indexOf(1, pos)
  let seed = 2190;
  const random = (n) => {
    seed = (Math.imul(seed, 1103515245) + 12345) >>> 0;
    return (seed >>> 8) % n;
  };
  const KEYS = 150;
  const mk = [];
  const mv = [];
  const ml = [];
  const slot = Array.from({ length: KEYS }, () => -1);
  const map = new Map();
  const kinds = ["keys", "values", "entries"];
  const often = [];
  const seldom = [];
  const open = (kind) => ({ kind, it: map[kind](), pos: 0, done: false });
  const expected = (entry) => {
    if (entry.done) return { value: undefined, done: true };
    const i = ml.indexOf(1, entry.pos);
    if (i < 0) {
      entry.done = true;
      return { value: undefined, done: true };
    }
    entry.pos = i + 1;
    const value = entry.kind === "keys" ? mk[i] : entry.kind === "values" ? mv[i] : [mk[i], mv[i]];
    return { value, done: false };
  };
  const live = () => mk.filter((_, i) => ml[i] === 1).map((k) => [k, mv[slot[k]]]);
  const parked = open("entries");
  let mismatches = 0;
  for (const step of Array.from({ length: 24000 }, (_, k) => k)) {
    // every other block of 2,000 steps only sets and deletes: the lists the iterators are in are replaced over
    // and over with no iterator stepping or starting in between
    const op = Math.floor(step / 2000) % 2 === 1 ? random(750) : random(1000);
    const key = random(KEYS);
    if (op < 400) {
      const value = random(1 << 20);
      map.set(key, value);
      if (slot[key] >= 0) mv[slot[key]] = value;
      else {
        slot[key] = mk.length;
        mk.push(key);
        mv.push(value);
        ml.push(1);
      }
    } else if (op < 750) {
      const had = slot[key] >= 0;
      if (map.delete(key) !== had) mismatches++;
      if (had) {
        ml[slot[key]] = 0;
        slot[key] = -1;
      }
    } else if (op < 800) {
      // most iterators step often; a few seldom, so the list they are in is replaced many times over
      const pool = op < 798 ? often : seldom;
      const entry = open(kinds[random(3)]);
      if (pool.length < 8) pool.push(entry);
      else pool[random(8)] = entry;
    } else if (op < 998) {
      const pool = op < 990 ? often : seldom;
      if (pool.length > 0) {
        const entry = pool[random(pool.length)];
        const got = entry.it.next();
        const want = expected(entry);
        if (JSON.stringify(got) !== JSON.stringify(want)) mismatches++;
      }
    } else {
      map.clear();
      ml.fill(0);
      slot.fill(-1);
    }
    if (step % 2000 === 1999 && JSON.stringify([...map]) !== JSON.stringify(live())) mismatches++;
  }
  expect(mismatches).toBe(0);
  expect(map.size).toBe(ml.filter((f) => f === 1).length);
  for (const entry of [parked, ...often, ...seldom]) {
    const rest = [...entry.it];
    const want = [];
    for (const _ of mk) {
      const next = expected(entry);
      if (next.done) break;
      want.push(next.value);
    }
    expect(rest).toEqual(want);
  }
});
