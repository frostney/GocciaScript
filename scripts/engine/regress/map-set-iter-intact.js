// a Map or Set iterated with an iterator made directly only while the protocol is intact: @@iterator or the
// iterator prototype's next replaced (and restored), either one an accessor, own properties on the collection,
// a subclass, a deleted @@iterator; entries added, deleted and cleared during iteration; through for-of,
// destructuring, spread and Array.from, from compiled code
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function mk() { return new Map([['a', 1], ['b', 2], ['c', 3]]); }
function mkSet() { return new Set(['x', 'y', 'z']); }
// compiled consumers (warmed up below), so the checks run through compiled code's iteration
function forOfJoin(c) { let s = ''; for (const v of c) s += Array.isArray(v) ? v.join('=') : v; return s; }
function pairs(m) { let s = ''; for (const [k, v] of m) s += k + v; return s; }
function firstTwo(c) { const [a, b] = c; return String(a) + ':' + String(b); }
function spreadJoin(c) { return [...c].join(','); }
for (let w = 0; w < 3000; w++) { forOfJoin(mk()); pairs(mk()); firstTwo(mk()); forOfJoin(mkSet()); firstTwo(mkSet()); }
function all() {
  return [forOfJoin(mk()), pairs(mk()), firstTwo(mk()), spreadJoin(mk()), Array.from(mk()).length,
    forOfJoin(mkSet()), firstTwo(mkSet()), spreadJoin(mkSet())].join('|');
}
const plain = 'a=1b=2c=3|a1b2c3|a,1:b,2|a,1,b,2,c,3|3|xyz|x:y|x,y,z';
for (let r = 0; r < 200; r++) if (all() !== plain) { check('plain ' + r, all(), plain); break; }

// the iterator: the intrinsic next, the entries kind
{
  const m = mk(); const it = m[Symbol.iterator]();
  check('iterator next', it.next, Object.getPrototypeOf(m.entries()).next);
  check('iterator first', it.next().value.join(''), 'a1');
  check('set iterator first', mkSet()[Symbol.iterator]().next().value, 'x');
}

// Map.prototype[@@iterator] replaced, then restored
const mapIter = Map.prototype[Symbol.iterator];
Map.prototype[Symbol.iterator] = function* () { yield 'r'; };
check('map @@iterator replaced, for-of', forOfJoin(mk()), 'r');
check('map @@iterator replaced, pairs', pairs(new Map([['k', 'v']])), 'r' + 'undefined');
check('map @@iterator replaced, spread', spreadJoin(mk()), 'r');
Map.prototype[Symbol.iterator] = mapIter;
check('map @@iterator restored', all(), plain);

// Map.prototype[@@iterator] the values function (a data property, another intrinsic)
Map.prototype[Symbol.iterator] = Map.prototype.values;
check('map @@iterator values', forOfJoin(mk()), '123');
Map.prototype[Symbol.iterator] = mapIter;

// an accessor @@iterator
Object.defineProperty(Map.prototype, Symbol.iterator, { get() { return function* () { yield 'g'; }; }, configurable: true });
check('map @@iterator accessor', forOfJoin(mk()), 'g');
Object.defineProperty(Map.prototype, Symbol.iterator, { value: mapIter, writable: true, configurable: true });
check('map @@iterator accessor removed', all(), plain);

// %MapIteratorPrototype%.next replaced, then restored
const MapIterProto = Object.getPrototypeOf(new Map()[Symbol.iterator]());
const mapNext = MapIterProto.next;
MapIterProto.next = function () { const d = (this.k = (this.k || 0) + 1) > 2; return { value: d ? undefined : ['n', 0], done: d }; };
check('map next replaced, for-of', forOfJoin(mk()), 'n=0n=0');
check('map next replaced, pairs', pairs(mk()), 'n0n0');
check('map next replaced, destructuring', firstTwo(mk()), 'n,0:n,0');
MapIterProto.next = mapNext;
check('map next restored', all(), plain);

// an accessor next
Object.defineProperty(MapIterProto, 'next', { get() { return function () { return { value: undefined, done: true }; }; }, configurable: true });
check('map next accessor', forOfJoin(mk()), '');
Object.defineProperty(MapIterProto, 'next', { value: mapNext, writable: true, configurable: true });
check('map next accessor removed', all(), plain);

// own @@iterator on one map, and any other own property
{
  const m = mk();
  m[Symbol.iterator] = function* () { yield 'own'; };
  check('own @@iterator', forOfJoin(m), 'own');
  check('own @@iterator, other maps', forOfJoin(mk()), 'a=1b=2c=3');
  const n = mk(); n.extra = 1;
  check('own property', forOfJoin(n), 'a=1b=2c=3');
}

// @@iterator deleted: not iterable
delete Map.prototype[Symbol.iterator];
{ let msg = 'none'; try { forOfJoin(mk()); } catch (e) { msg = e.constructor.name; } check('map @@iterator deleted', msg, 'TypeError'); }
Map.prototype[Symbol.iterator] = mapIter;
check('map @@iterator back', all(), plain);

// an @@iterator on Object.prototype does not count while Map.prototype has its own
Object.prototype[Symbol.iterator] = function* () { yield 'o'; };
check('object @@iterator shadowed', forOfJoin(mk()), 'a=1b=2c=3');
delete Object.prototype[Symbol.iterator];

// a subclass, with and without its own @@iterator
class M2 extends Map { *[Symbol.iterator]() { yield 's'; } }
class M3 extends Map {}
check('subclass @@iterator', forOfJoin(new M2([['a', 1]])), 's');
check('subclass inherits', forOfJoin(new M3([['a', 1]])), 'a=1');
{ const m = mk(); Object.setPrototypeOf(m, { [Symbol.iterator]: function* () { yield 'p'; } }); check('other prototype', forOfJoin(m), 'p'); }

// Set.prototype[@@iterator] and %SetIteratorPrototype%.next replaced, then restored
const setIter = Set.prototype[Symbol.iterator];
Set.prototype[Symbol.iterator] = Set.prototype.entries;
check('set @@iterator entries', forOfJoin(mkSet()), 'x=xy=yz=z');
Set.prototype[Symbol.iterator] = setIter;
const SetIterProto = Object.getPrototypeOf(new Set()[Symbol.iterator]());
const setNext = SetIterProto.next;
SetIterProto.next = function () { const d = (this.k = (this.k || 0) + 1) > 1; return { value: d ? undefined : 'q', done: d }; };
check('set next replaced', forOfJoin(mkSet()), 'q');
check('set next replaced, map unaffected', forOfJoin(mk()), 'a=1b=2c=3');
SetIterProto.next = setNext;
check('set next restored', all(), plain);
{ const s = mkSet(); s[Symbol.iterator] = function* () { yield 'own'; }; check('set own @@iterator', forOfJoin(s), 'own'); }

// the collection changing while it is iterated
function mutate() {
  const m = mk(); let s = '';
  for (const [k, v] of m) {
    s += k;
    if (k === 'a') { m.delete('b'); m.set('d', 4); }
    if (k === 'c') m.set('a', 9);
  }
  const t = mk(); let u = '';
  for (const [k] of t) { u += k; if (k === 'b') t.clear(); }
  const st = mkSet(); let w = '';
  for (const v of st) { w += v; if (v === 'x') { st.delete('y'); st.add('w'); } }
  return s + '|' + u + '|' + w;
}
for (let r = 0; r < 200; r++) { const got = mutate(); if (got !== 'acd|ab|xzw') { check('mutate ' + r, got, 'acd|ab|xzw'); break; } }

// the same through many fresh maps (nursery moves while the iterator is made)
{
  let n = 0;
  for (let r = 0; r < 20000; r++) { const m = new Map([[r, 'x'.repeat(r % 7)]]); for (const [k, v] of m) n += k % 3 + v.length; }
  check('many maps', n, 79996);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
