// a for-of over a Map's entries that destructures each entry into two names steps the Map straight into the two
// names in compiled code, without making the [key, value] pair. It must give what the iterator protocol gives: on
// plain maps, while the map changes during the iteration (deletes, adds, a clear), on other iterator kinds, and
// once an intrinsic the pair's destructuring or the map's stepping relies on is replaced (the pair's @@iterator,
// %ArrayIteratorPrototype%.next or .return, %MapIteratorPrototype%.next), and again once it is restored
let bad = 0;
function check(what, got, want) {
  const g = JSON.stringify(got), w = JSON.stringify(want);
  if (g !== w) { bad++; if (bad < 20) console.log('FAIL', what, g, w); }
}

function pairsOf(src) { const out = []; for (const [k, v] of src) out.push(k, v); return out; }
function refPairs(m) { const out = []; m.forEach((v, k) => out.push(k, v)); return out; }
function sumOf(m) { let s = 0; for (let [k, v] of m) s += k * 3 + v; return s; }
function* entriesGen(m) { for (let [name, entry] of m) yield { name, entry }; }
function genPairs(m) { const out = []; for (const e of entriesGen(m)) out.push(e.name, e.entry); return out; }

const m = new Map();
for (let i = 0; i < 40; i++) m.set(i, i * i - 7);
m.set('s', undefined);
m.set(null, 'n');
const want = refPairs(m);
let refSum = 0;
for (let i = 0; i < 40; i++) refSum += i * 3 + (i * i - 7);

// hot: plain maps, from a function and from a generator body
for (let r = 0; r < 300; r++) {
  check('pairs ' + r, pairsOf(m), want);
  check('gen ' + r, genPairs(m), want);
}
const nums = new Map();
for (let i = 0; i < 40; i++) nums.set(i, i * i - 7);
for (let r = 0; r < 300; r++) check('sum ' + r, sumOf(nums), refSum);
check('empty', pairsOf(new Map()), []);

// the map changing during the iteration
function mutating(kind) {
  const mm = new Map([[1, 'a'], [2, 'b'], [3, 'c'], [4, 'd'], [5, 'e']]);
  const out = [];
  for (const [k, v] of mm) {
    out.push(k, v);
    if (kind === 'deleteAhead' && k === 1) mm.delete(3);
    if (kind === 'deleteCurrent' && k === 2) mm.delete(2);
    if (kind === 'add' && k < 8) mm.set(k + 10, 'x' + k);
    if (kind === 'clear' && k === 2) { mm.clear(); mm.set(9, 'z'); }
    if (kind === 'many' && k === 1) { for (let j = 100; j < 160; j++) mm.set(j, j); for (let j = 100; j < 150; j++) mm.delete(j); }
  }
  return out;
}
const wantMut = {
  deleteAhead: [1, 'a', 2, 'b', 4, 'd', 5, 'e'],
  deleteCurrent: [1, 'a', 2, 'b', 3, 'c', 4, 'd', 5, 'e'],
  add: [1, 'a', 2, 'b', 3, 'c', 4, 'd', 5, 'e', 11, 'x1', 12, 'x2', 13, 'x3', 14, 'x4', 15, 'x5'],
  clear: [1, 'a', 2, 'b', 9, 'z'],
};
const wantMany = [1, 'a'];
for (let j = 150; j < 160; j++) wantMany.push(j, j);
wantMany.splice(2, 0, 2, 'b', 3, 'c', 4, 'd', 5, 'e');
for (let r = 0; r < 200; r++) {
  for (const k in wantMut) check('mutating ' + k + ' ' + r, mutating(k), wantMut[k]);
  check('mutating many ' + r, mutating('many'), wantMany);
}

// break, a throw from the body, closures over the names
function firstTwo(mm) { const out = []; for (const [k, v] of mm) { out.push(k, v); if (out.length === 4) break; } return out; }
function throwing(mm) { try { for (const [k, v] of mm) if (k === 3) throw new Error('at ' + v); } catch (e) { return e.message; } return 'none'; }
function closures(mm) { const fns = []; for (const [k, v] of mm) fns.push(() => k + ':' + v); return fns.map(f => f()).join(','); }
const small = new Map([[1, 'a'], [2, 'b'], [3, 'c']]);
for (let r = 0; r < 300; r++) {
  check('break ' + r, firstTwo(small), [1, 'a', 2, 'b']);
  check('throw ' + r, throwing(small), 'at c');
  check('closures ' + r, closures(small), '1:a,2:b,3:c');
}

// other iterators at the same sites: keys and values (each value destructured itself), a Set's values and entries, an
// explicit entries(), an array of pairs, a generator of pairs
const strs = new Map([['xy', 'pq'], ['ab', 'cd']]);
function* pairGen() { yield [1, 2]; yield [3, 4]; }
for (let r = 0; r < 200; r++) {
  check('keys ' + r, pairsOf(strs.keys()), ['x', 'y', 'a', 'b']);
  check('values ' + r, pairsOf(strs.values()), ['p', 'q', 'c', 'd']);
  check('set values ' + r, pairsOf(new Set(['uv', 'wz'])), ['u', 'v', 'w', 'z']);
  check('set entries() ' + r, pairsOf(new Set(['uv', 'wz']).entries()), ['uv', 'uv', 'wz', 'wz']);
  check('entries() ' + r, pairsOf(small.entries()), [1, 'a', 2, 'b', 3, 'c']);
  check('array ' + r, pairsOf([[1, 2], [3]]), [1, 2, 3, undefined]);
  check('generator ' + r, pairsOf(pairGen()), [1, 2, 3, 4]);
  check('plain again ' + r, pairsOf(small), [1, 'a', 2, 'b', 3, 'c']);
}

// the pair's @@iterator replaced: destructuring a pair goes through it
const savedIter = Array.prototype[Symbol.iterator];
Array.prototype[Symbol.iterator] = function* () { yield 'I0'; yield 'I1'; };
for (let r = 0; r < 50; r++) check('array @@iterator ' + r, pairsOf(small), ['I0', 'I1', 'I0', 'I1', 'I0', 'I1']);
Array.prototype[Symbol.iterator] = savedIter;
for (let r = 0; r < 50; r++) check('array @@iterator restored ' + r, pairsOf(small), [1, 'a', 2, 'b', 3, 'c']);

// %ArrayIteratorPrototype%.next replaced
const AIP = Object.getPrototypeOf([][Symbol.iterator]());
const savedNext = AIP.next;
AIP.next = function () { const r = savedNext.call(this); if (!r.done) r.value = 'N' + r.value; return r; };
for (let r = 0; r < 50; r++) check('array next ' + r, pairsOf(small), ['N1', 'Na', 'N2', 'Nb', 'N3', 'Nc']);
AIP.next = savedNext;
for (let r = 0; r < 50; r++) check('array next restored ' + r, pairsOf(small), [1, 'a', 2, 'b', 3, 'c']);

// %ArrayIteratorPrototype%.return added: each pair's unfinished iterator is closed
let closes = 0;
AIP.return = function () { closes++; return {}; };
for (let r = 0; r < 50; r++) check('array return ' + r, pairsOf(small), [1, 'a', 2, 'b', 3, 'c']);
check('array return calls', closes, 150);
delete AIP.return;
for (let r = 0; r < 50; r++) check('array return removed ' + r, pairsOf(small), [1, 'a', 2, 'b', 3, 'c']);
check('array return calls after', closes, 150);

// %MapIteratorPrototype%.next replaced: the map's steps call it
const MIP = Object.getPrototypeOf(new Map()[Symbol.iterator]());
const savedMapNext = MIP.next;
MIP.next = function () { const r = savedMapNext.call(this); if (!r.done) r.value = [r.value[1], r.value[0]]; return r; };
for (let r = 0; r < 50; r++) check('map next ' + r, pairsOf(small), ['a', 1, 'b', 2, 'c', 3]);
MIP.next = savedMapNext;
for (let r = 0; r < 50; r++) check('map next restored ' + r, pairsOf(small), [1, 'a', 2, 'b', 3, 'c']);

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
