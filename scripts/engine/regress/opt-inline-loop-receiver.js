// The optimizing tier inlines a call made inside a loop of an inlined callee through that callee's this or argument
// (this.score(x) in a heap method's loop), taking the callee from what the call site passes: heaps with other score
// functions, a score function replaced on a heap after the code is hot, a callee that reassigns the parameter it
// calls through, a callee given fewer arguments than it names, and a receiver that is not the one seen first
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function Heap(score) { this.items = []; this.score = score; }
Heap.prototype.sinkDown = function sinkDown(n) {
  const items = this.items;
  const el = items[n];
  while (n > 0) {
    const p = (n - 1) >> 1;
    const parent = items[p];
    if (this.score(el) < this.score(parent)) { items[p] = el; items[n] = parent; n = p; } else break;
  }
};
Heap.prototype.push = function push(x) { this.items.push(x); this.sinkDown(this.items.length - 1); };
Heap.prototype.min = function min() { return this.items[0]; };

function fill(h, n) {
  for (let i = 0; i < n; i++) h.push({ f: (i * 7919) % 1009, g: 1009 - ((i * 7919) % 1009) });
  return h.min();
}
const byF = function (o) { return o.f; };
const byG = function (o) { return o.g; };
for (let r = 0; r < 60; r++) {
  const a = fill(new Heap(byF), 300);
  const b = fill(new Heap(byG), 300);
  if (a.f !== 0 || b.g !== 3) { check('heap round ' + r, a.f + '/' + b.g, '0/3'); break; }
}

// the score function replaced on a heap once the code is hot: the inlined call's guard sends it to the new one
{
  const h = new Heap(byF);
  let calls = 0;
  for (let i = 0; i < 2000; i++) {
    if (i === 1000) h.score = function (o) { calls++; return -o.f; };
    h.push({ f: i % 1009 });
  }
  check('replaced score calls', calls > 0, true);
  check('replaced score min', h.min().f, 1008);
}

// a callee that reassigns the parameter it calls through, inside its loop
function sumWith(fn, n, other) {
  let s = 0;
  for (let i = 0; i < n; i++) { s += fn(i); if (i === 3) fn = other; }
  return s;
}
function drive(n) {
  let t = 0;
  for (let k = 0; k < n; k++) t += sumWith(function (x) { return x; }, 8, function (x) { return 100 * x; });
  return t;
}
for (let r = 0; r < 40; r++) { const v = drive(50); if (v !== 50 * (0 + 1 + 2 + 3 + 400 + 500 + 600 + 700)) { check('reassigned ' + r, v, 50 * 2206); break; } }

// fewer arguments than the callee names: the missing one undefined in its loop
function callEach(fn, n, extra) {
  let s = 0;
  for (let i = 0; i < n; i++) s += extra === undefined ? fn(i) : extra(i);
  return s;
}
function driveShort(n) { let t = 0; for (let k = 0; k < n; k++) t += callEach(function (x) { return x + 1; }, 5); return t; }
for (let r = 0; r < 40; r++) { const v = driveShort(50); if (v !== 50 * 15) { check('short args ' + r, v, 750); break; } }

// a receiver of another shape once hot: its own method runs
{
  const other = { items: [], score: function (o) { return -o.f; }, sinkDown: Heap.prototype.sinkDown, push: Heap.prototype.push, min: Heap.prototype.min };
  for (let r = 0; r < 30; r++) fill(new Heap(byF), 200);
  check('other receiver', fill(other, 200).f, 1005);
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
if (bad !== 0) throw new Error('opt-inline-loop-receiver: ' + bad + ' failures');
