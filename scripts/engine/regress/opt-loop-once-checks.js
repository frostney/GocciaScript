// inner loops that run no code check a get's prototype holders and a folded getter once per entry into the loop:
// a getter replaced, a prototype property deleted or a second getter replaced between two entries into the loop
// (each case after the loop is compiled), a getter replaced by a call before each entry that stays in the compiled
// code, and a getter replaced by a call inside the loop, which then is no such loop
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

const ROUNDS = 400;
const AT = 300;
const N = 50;

// a folded getter replaced between entries into the inner loop
class A { constructor(v) { this._v = v; } get v() { return this._v; } }
function redefineA() { Object.defineProperty(A.prototype, 'v', { get() { return this._v * 2; }, configurable: true }); }
function getterRounds(o) {
  let s = 0;
  for (let r = 0; r < ROUNDS; r++) {
    if (r === AT) redefineA();
    for (let i = 0; i < N; i++) s = s + o.v * (i & 3) + ((i * 7) ^ (i >> 1)) - (i | 2);
  }
  return s;
}
function mix(n) { let t = 0; for (let i = 0; i < n; i++) t = t + ((i * 7) ^ (i >> 1)) - (i | 2); return t; }
function quarters(n) { let t = 0; for (let i = 0; i < n; i++) t = t + (i & 3); return t; }
check('getter replaced', getterRounds(new A(3)), AT * (quarters(N) * 3 + mix(N)) + (ROUNDS - AT) * (quarters(N) * 6 + mix(N)));

// a prototype data property deleted between entries (the holder's shape changes)
class B { constructor(w) { this.w = w; } }
B.prototype.k = 7;
function deleteB() { delete B.prototype.k; }
function holderRounds(o) {
  let s = 0;
  let u = 0;
  for (let r = 0; r < ROUNDS; r++) {
    if (r === AT) deleteB();
    for (let i = 0; i < N; i++) { const k = o.k; if (k === undefined) u = u + 1; else s = s + k + o.w; }
  }
  return s + ':' + u;
}
check('holder deleted', holderRounds(new B(1)), (AT * N * 8) + ':' + ((ROUNDS - AT) * N));

// two getters in one loop, the second replaced between entries
class C { constructor() { this._a = 1; this._b = 10; } get a() { return this._a; } get b() { return this._b; } }
function redefineB() { Object.defineProperty(C.prototype, 'b', { get() { return this._b + 100; }, configurable: true }); }
function twoRounds(o) {
  let s = 0;
  for (let r = 0; r < ROUNDS; r++) {
    if (r === AT) redefineB();
    for (let i = 0; i < N; i++) s = s + o.a * (i & 3) + o.b + ((i * 7) ^ (i >> 1)) - (i | 2);
  }
  return s;
}
check('second getter replaced', twoRounds(new C()), AT * (quarters(N) + N * 10 + mix(N)) + (ROUNDS - AT) * (quarters(N) + N * 110 + mix(N)));

// a getter set by a call before every entry into the inner loop (the call runs in the compiled code, so the checks
// are made again at each entry, not only when the compiled code is entered); the same getter until round AT
class G { constructor(v) { this._v = v; } get v() { return this._v; } }
const gOne = Object.getOwnPropertyDescriptor(G.prototype, 'v').get;
function gTwo() { return this._v * 2; }
function setG(r) { Object.defineProperty(G.prototype, 'v', { get: r < AT ? gOne : gTwo, configurable: true }); }
function resetRounds(o) {
  let s = 0;
  for (let r = 0; r < ROUNDS; r++) {
    setG(r);
    for (let i = 0; i < N; i++) s = s + o.v * (i & 3) + ((i * 7) ^ (i >> 1)) - (i | 2);
  }
  return s;
}
check('getter set before each entry', resetRounds(new G(3)), AT * (quarters(N) * 3 + mix(N)) + (ROUNDS - AT) * (quarters(N) * 6 + mix(N)));

// a getter replaced by a call in the inner loop
class D { constructor(v) { this._v = v; } get v() { return this._v; } }
let swapped = false;
function maybeRedefineD(r, i) {
  if (r === AT && i === 25 && !swapped) {
    swapped = true;
    Object.defineProperty(D.prototype, 'v', { get() { return this._v * 3; }, configurable: true });
  }
}
function insideRounds(o) {
  let s = 0;
  for (let r = 0; r < ROUNDS; r++) {
    for (let i = 0; i < N; i++) { s = s + o.v; maybeRedefineD(r, i); }
  }
  return s;
}
check('getter replaced inside the loop', insideRounds(new D(2)), (AT * N + 26) * 2 + ((ROUNDS - AT) * N - 26) * 6);

// a quiet loop over a DataView's byteLength and a getter that returns it (sync-fs's swapByteOrder), entered many
// times; its byte order is a negated constant whose kind the compiler does not know (an embedded not)
function littleEndian() { return new Uint8Array(new Uint16Array([1]).buffer)[0] === 1; }
const BE = !littleEndian();
class F {
  constructor(n) { this._d = new DataView(new ArrayBuffer(n)); }
  get d() { return this._d; }
  bump() {
    let h = 0;
    for (let i = 0; i < Math.floor(this.d.byteLength / 8) * 8; i += 8) {
      const x = this.d.getFloat64(i, !BE);
      this.d.setFloat64(i, x + 1, !BE);
      h = h + x;
    }
    return h;
  }
}
function viewRounds(fs) {
  let s = 0;
  for (let round = 0; round < 4; round++) for (const f of fs) s = s + f.bump();
  return s;
}
const FS = [];
let count = 0;
for (let r = 0; r < 300; r++) { FS.push(new F(8 * (20 + r % 7) + 3)); count = count + 20 + r % 7; }
check('views', viewRounds(FS), (0 + 1 + 2 + 3) * count);

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
