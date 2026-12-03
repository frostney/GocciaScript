// a getter whose code is only `return this.<name>` read by compiled code without calling it, only while its own
// get's cache has the receiver's shape with an own data property: other shapes, a missing or inherited property,
// an accessor in its place, the property deleted and added again, dictionary-mode receivers, the getter
// replaced, primitive receivers, and values that change between reads
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

class F { constructor(d) { this._data = d; } get data() { return this._data; } }
// compiled readers (warmed up below), so the checks run through compiled code's getter calls
function read(o) { return o.data; }
function sum(arr) { let s = 0; for (const o of arr) s += o.data; return s; }
const warm = [new F(1), new F(2), new F(3)];
for (let w = 0; w < 3000; w++) { read(warm[w % 3]); sum(warm); }
check('plain', sum(warm), 6);

// the value read each time
{ const f = new F(1); let s = 0; for (let i = 0; i < 100; i++) { f._data = i; s += read(f); } check('live value', s, 4950); }

// a receiver of another shape (another order of properties, an extra one)
{
  const g = Object.create(F.prototype); g.extra = 1; g._data = 7;
  check('other shape', read(g), 7);
  const h = new F(5); h.more = 2;
  check('extra property', read(h), 5);
  check('mixed', sum([new F(1), g, h, new F(2)]), 15);
}

// the property missing or inherited
{
  const m = Object.create(F.prototype);
  check('missing', read(m), undefined);
  const base = { _data: 11 }; Object.setPrototypeOf(base, F.prototype);
  const child = Object.create(base);
  check('inherited', read(child), 11);
  check('missing then compiled sum', sum([new F(1), m].filter(x => x._data !== undefined)), 1);
}

// an accessor where the data property was
{
  const a = Object.create(F.prototype);
  let n = 0;
  Object.defineProperty(a, '_data', { get() { n++; return 40; }, configurable: true });
  check('own accessor', read(a) + read(a), 80);
  check('own accessor called', n, 2);
}

// deleted and added again; a receiver that went to dictionary mode
{
  const f = new F(3);
  check('before delete', read(f), 3);
  delete f._data;
  check('deleted', read(f), undefined);
  f._data = 9;
  check('added again', read(f), 9);
  const d = new F(4);
  for (let i = 0; i < 40; i++) d['k' + i] = i;
  for (let i = 0; i < 40; i++) delete d['k' + i];
  let s = 0;
  for (let i = 0; i < 50; i++) { s += read(d); if (i === 20) { delete d._data; d.other = 1; d._data = 100; } }
  check('dictionary', s, 4 * 21 + 100 * 29);
}

// the getter replaced, then a non-trivial one
{
  const f = new F(2);
  const orig = Object.getOwnPropertyDescriptor(F.prototype, 'data');
  Object.defineProperty(F.prototype, 'data', { get() { return this._data * 10; }, configurable: true });
  check('replaced', read(f), 20);
  Object.defineProperty(F.prototype, 'data', orig);
  check('restored', read(f), 2);
  class G extends F { get data() { return super.data + 1; } }
  check('subclass getter', read(new G(5)), 6);
  class H { get data() { return this._data; } }
  const hs = [new H(), new H()]; hs[0]._data = 1; hs[1]._data = 2;
  check('another class', sum(hs), 3);
}

// sloppy and strict getters made with defineProperty, on plain objects and on a primitive's prototype
{
  const sloppy = function () { return this._v; };
  const o = { _v: 6 }; Object.defineProperty(o, 'data', { get: sloppy });
  const p = { _v: 8 }; Object.defineProperty(p, 'data', { get: sloppy });
  check('sloppy getters', read(o) + read(p), 14);
  Object.defineProperty(Number.prototype, 'data', { get() { 'use strict'; return typeof this; }, configurable: true });
  check('primitive receiver', read(5), 'number');
  Object.defineProperty(String.prototype, 'data', { get: sloppy, configurable: true });
  String.prototype._v = 'proto';
  check('sloppy primitive receiver', read('s'), 'proto');
  delete Number.prototype.data; delete String.prototype.data; delete String.prototype._v;
}

// arrays and typed arrays as receivers of an inherited trivial getter
{
  Object.defineProperty(Array.prototype, 'data', { get() { return this.length; }, configurable: true });
  check('array receiver', read([1, 2, 3]), 3);
  delete Array.prototype.data;
  const ta = new Uint8Array(4);
  Object.defineProperty(Uint8Array.prototype, 'data', { get() { return this.length; }, configurable: true });
  check('typed array receiver', read(ta), 4);
  delete Uint8Array.prototype.data;
}

// a getter whose cache's first receiver finds the property on its prototype, or an own accessor, for the same shape
{
  class P1 { get data() { return this._data; } }
  P1.prototype._data = 'proto';
  const ps = [new P1(), new P1()];
  let s = '';
  for (let i = 0; i < 200; i++) s = read(ps[i % 2]);
  check('inherited first', s, 'proto');
  class P2 { get data() { return this._data; } }
  const mkAcc = () => { const o = new P2(); Object.defineProperty(o, '_data', { get() { return 'acc'; } }); return o; };
  const qs = [mkAcc(), mkAcc()];
  let t = '';
  for (let i = 0; i < 200; i++) t = read(qs[i % 2]);
  check('accessor first', t, 'acc');
}

// getters that start with a get from this but do more: called, every time
{
  class N1 { constructor() { this._data = 3; } get data() { return this._data * 10; } }
  class N2 { constructor() { this._data = 4; this.n = 0; } get data() { const v = this._data; this.n++; return v; } }
  const a = [new N1(), new N1()], b = [new N2(), new N2()];
  let s = 0;
  for (let i = 0; i < 200; i++) s += read(a[i % 2]) + read(b[i % 2]);
  check('more than the get', s, 200 * 34);
  check('side effect each call', b[0].n + b[1].n, 200);
}

// a property past the receiver's inline slots
{
  class W { constructor() { for (let i = 0; i < 30; i++) this['f' + i] = i; this._data = 'far'; } get data() { return this._data; } }
  const ws = [new W(), new W()];
  let s = '';
  for (let i = 0; i < 200; i++) s = read(ws[i % 2]);
  check('overflow slot', s, 'far');
}

// many fresh receivers (nursery moves around the read)
{
  let s = 0;
  for (let i = 0; i < 20000; i++) s += read(new F('x'.repeat(i % 5))).length;
  check('many receivers', s, 40000);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
