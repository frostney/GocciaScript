// an optimized function's stores to its own closure's upvalues, taken natively: a closed cell (after its scope
// returned) and an open one (its scope's frame still running and reading the variable after each call), with ints,
// doubles, strings and fresh objects (which the write barrier must remember: an old cell pointing into the nursery),
// and two upvalues stored in turn. Every result is checked against a reference computed without the closures
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

// closed cells: the hash of the benchmark this is modelled on (int arithmetic stored back on each line)
const hash = (function () {
  let seed = 49734321;
  return function () {
    seed = ((seed + 0x7ed55d16) + (seed << 12)) & 0xffffffff;
    seed = ((seed ^ 0xc761c23c) ^ (seed >>> 19)) & 0xffffffff;
    seed = ((seed + 0x165667b1) + (seed << 5)) & 0xffffffff;
    seed = ((seed + 0xd3a2646c) ^ (seed << 9)) & 0xffffffff;
    seed = ((seed + 0xfd7046c5) + (seed << 3)) & 0xffffffff;
    seed = ((seed ^ 0xb55a4f09) ^ (seed >>> 16)) & 0xffffffff;
    return (seed & 0xfffffff);
  };
})();
let ref = 49734321;
function hashRef() {
  ref = ((ref + 0x7ed55d16) + (ref << 12)) & 0xffffffff;
  ref = ((ref ^ 0xc761c23c) ^ (ref >>> 19)) & 0xffffffff;
  ref = ((ref + 0x165667b1) + (ref << 5)) & 0xffffffff;
  ref = ((ref + 0xd3a2646c) ^ (ref << 9)) & 0xffffffff;
  ref = ((ref + 0xfd7046c5) + (ref << 3)) & 0xffffffff;
  ref = ((ref ^ 0xb55a4f09) ^ (ref >>> 16)) & 0xffffffff;
  return (ref & 0xfffffff);
}
for (let i = 0; i < 30000; i++) check('hash ' + i, hash(), hashRef());
// the same closure inlined into a compiled loop (its cell closed: stored by the inlined code)
function fill(arr) { for (let i = 0; i < arr.length; ++i) arr[i] = hash(); }
for (let r = 0; r < 20; r++) {
  const arr = new Uint32Array(3000);
  fill(arr);
  let ok = 0;
  for (let i = 0; i < arr.length; i++) if (arr[i] === hashRef()) ok++;
  check('fill ' + r, ok, arr.length);
}

// a closed cell given doubles, strings and new objects in turn; the objects read back after collections
function makeBox() {
  let v = 0, w = 0;
  return {
    put(k) {
      const m = k % 4;
      if (m === 0) v = k * 1.5;
      else if (m === 1) v = 'k' + k;
      else if (m === 2) v = { k, arr: [k, k + 1] };
      else v = k | 0;
      w = w + 1;
      return w;
    },
    get() { return v; },
    count() { return w; },
  };
}
const boxes = [];
for (let b = 0; b < 8; b++) boxes.push(makeBox());
// make the cells old, then store young values into them
if (typeof GocciaHost !== 'undefined') { GocciaHost.gc(); GocciaHost.gc(); }
const keep = [];
for (let k = 0; k < 40000; k++) {
  const box = boxes[k % 8];
  box.put(k);
  if (k % 8 === 7 && k % 3 === 0) keep.push(box.get());   // (the box's last value, kind k % 4 = 3: an int)
  if (k % 1000 === 999) {
    // a minor collection first: the young values reach it only through the old cells (the write barrier)
    if (typeof GocciaHost !== 'undefined') GocciaHost.gc();
    for (let b = 0; b < 8; b++) {
      const kk = k - 7 + b, got = boxes[b].get();
      const m = kk % 4;
      if (m === 2) check('box obj ' + kk, got.k * 10 + got.arr[1], kk * 10 + kk + 1);
      else if (m === 0) check('box dbl ' + kk, got, kk * 1.5);
      else if (m === 1) check('box str ' + kk, got, 'k' + kk);
      else check('box int ' + kk, got, kk | 0);
    }
  }
  // allocation between stores: the young objects must survive a minor collection through the cell alone
  if (k % 500 === 0) { const junk = []; for (let j = 0; j < 200; j++) junk.push({ j }); }
}
for (let b = 0; b < 8; b++) check('box count ' + b, boxes[b].count(), 5000);
// the boxes' put inlined into a compiled loop, collections in between
function putAll(box, from, n) { let w = 0; for (let k = from; k < from + n; k++) w = box.put(k); return w; }
for (let r = 0; r < 40; r++) {
  const box = boxes[r % 8];
  check('putAll ' + r, putAll(box, r * 100, 100), 5000 + (Math.floor(r / 8) + 1) * 100);
  if (typeof GocciaHost !== 'undefined') GocciaHost.gc();
  const kk = r * 100 + 99, got = box.get();   // 99 % 4 = 3: an int
  check('putAll last ' + r, got, kk | 0);
}

// an open cell: the outer frame runs on and reads the variable after each call of its closure (inlined into the
// outer frame's region, whose register the cell is open on: the store leaves the region)
function outer(n) {
  let acc = 0, last = null;
  const add = (k) => { acc = acc + k * 2; last = { k }; return acc; };
  let seen = 0;
  for (let i = 0; i < n; i++) {
    add(i);
    seen += acc - (last.k === i ? 0 : 1000000);
  }
  return seen * 3 + acc;
}
function outerRef(n) {
  let acc = 0, seen = 0;
  for (let i = 0; i < n; i++) { acc = acc + i * 2; seen += acc; }
  return seen * 3 + acc;
}
for (let r = 0; r < 60; r++) check('outer ' + r, outer(500 + r), outerRef(500 + r));

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-upv-set: ' + bad + ' failures');
