// a method called on a call's result (d = make(...); d.dot(w)): the optimizing tier takes the callee from the
// method get's cache and inlines it, its guard checking the callee. Results must match the interpreter's (Node's
// values) when the result's class changes, a subclass and an object literal's own method come along, the receiver
// is a primitive (Number.prototype.dot), and the method is replaced or deleted after the code was optimized.
let bad = 0;
class V { constructor(x) { this.x = x; } dot(w) { return this.x * w.x; } }
class W { constructor(x) { this.x = x; this.y = 1; } dot(w) { return this.x + w.x; } }
class V2 extends V { constructor(x) { super(x); this.z = 2; } }
function make(k, x) { return k === 0 ? new V(x) : k === 1 ? new W(x) : k === 2 ? new V2(x) : k === 3 ? x : { x, dot(w) { return -w.x; } }; }
function use(k, x) { const d = make(k, x); const a = d.dot(new V(3)); const b = d.dot(d); return a * 1000 + b; }
Number.prototype.dot = function (w) { return 7 + w.x; };
const res = []; let s = 0;
for (let i = 0; i < 30000; i++) {
  const k = i < 10000 ? 0 : i < 15000 ? (i % 2 ? 0 : 2) : i < 20000 ? (i % 5) : 0;
  if (i === 25000) V.prototype.dot = function (w) { return this.x - w.x; };
  if (i === 27000) delete V.prototype.dot;
  let r; try { r = use(k, (i % 13) + 1); } catch (e) { r = e.constructor.name; }
  s = (s * 31 + (typeof r === 'number' ? r : r.length)) | 0;
  if (i % 2500 === 0 || i === 29999) res.push(r);
}
res.push(s);
const got = JSON.stringify(res), want = '[3001,15025,27081,39169,12016,24064,36144,9009,21049,33121,-1000,"TypeError","TypeError",828497851]';
if (got !== want) { bad++; console.log('FAIL', got, want); }
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
