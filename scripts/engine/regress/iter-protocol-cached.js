// for-of over Maps, Sets and generators takes their iterators straight from compiled code, and a Map's entries
// destructured into two names step without the pair while a cached check holds that destructuring a fresh pair
// reads its two elements and closes nothing. The check must notice a "return" added anywhere on
// %ArrayIteratorPrototype%'s chain (%IteratorPrototype%, Object.prototype) and removed again; a Map's and a
// Set's iterators must keep their own prototypes (a break closes them through their own "return"); and a Map
// whose @@iterator is replaced must iterate through it
let bad = 0;
function check(what, got, want) {
  const g = JSON.stringify(got), w = JSON.stringify(want);
  if (g !== w) { bad++; if (bad < 20) console.log('FAIL', what, g, w); }
}
function pairsOf(src) { const out = []; for (const [k, v] of src) out.push(k, v); return out; }
const small = new Map([[1, 'a'], [2, 'b'], [3, 'c']]);
for (let r = 0; r < 300; r++) check('pairs ' + r, pairsOf(small), [1, 'a', 2, 'b', 3, 'c']);

// a "return" on %IteratorPrototype%, then on Object.prototype: each pair's unfinished iterator is closed
const AIP = Object.getPrototypeOf([][Symbol.iterator]());
for (const holder of [Object.getPrototypeOf(AIP), Object.prototype]) {
  let closes = 0;
  holder.return = function () { closes++; return {}; };
  for (let r = 0; r < 50; r++) check('chain return ' + r, pairsOf(small), [1, 'a', 2, 'b', 3, 'c']);
  delete holder.return;
  check('chain return calls', closes, 150);
  for (let r = 0; r < 50; r++) check('chain return removed ' + r, pairsOf(small), [1, 'a', 2, 'b', 3, 'c']);
  check('chain return calls after', closes, 150);
}

// a break closes a Map's and a Set's iterator through its own prototype's "return", taken in turns
const MIP = Object.getPrototypeOf(new Map()[Symbol.iterator]());
const SIP = Object.getPrototypeOf(new Set()[Symbol.iterator]());
let mapCloses = 0, setCloses = 0;
MIP.return = function () { mapCloses++; return {}; };
SIP.return = function () { setCloses++; return {}; };
const aSet = new Set(['x', 'y', 'z']);
function firstOf(src) { for (const v of src) return v; return 'none'; }
for (let r = 0; r < 200; r++) {
  check('map first ' + r, firstOf(small), [1, 'a']);
  check('set first ' + r, firstOf(aSet), 'x');
}
check('map closes', mapCloses, 200);
check('set closes', setCloses, 200);
delete MIP.return;
delete SIP.return;
for (let r = 0; r < 50; r++) { firstOf(small); firstOf(aSet); }
check('closes after', [mapCloses, setCloses], [200, 200]);

// Map.prototype[Symbol.iterator] replaced, then restored
const savedIter = Map.prototype[Symbol.iterator];
Map.prototype[Symbol.iterator] = function* () { yield ['k', 'v']; };
for (let r = 0; r < 50; r++) check('map @@iterator ' + r, pairsOf(small), ['k', 'v']);
Map.prototype[Symbol.iterator] = savedIter;
for (let r = 0; r < 50; r++) check('map @@iterator restored ' + r, pairsOf(small), [1, 'a', 2, 'b', 3, 'c']);

// a generator whose prototype gets an own next: the for-of calls it
function* gen() { yield 1; yield 2; }
function sumGen() { let s = 0; for (const v of gen()) s += v; return s; }
for (let r = 0; r < 200; r++) check('gen ' + r, sumGen(), 3);
gen.prototype.next = function () { return this.n = (this.n || 0) + 1, { done: this.n > 3, value: 10 }; };
for (let r = 0; r < 50; r++) check('gen own next ' + r, sumGen(), 30);
delete gen.prototype.next;
for (let r = 0; r < 50; r++) check('gen restored ' + r, sumGen(), 3);

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
