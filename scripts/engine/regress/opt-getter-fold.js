// The optimizing tier reads a getter that only returns a property of its this (get data() { return this._data; })
// as that property of the receiver, without calling it, while the getter's holder keeps its shape, its getter is
// still a function of that code and the receiver has the shape its cache saw: the getter replaced on the prototype
// (by one that does more, by another trivial one, by a data property) once the loop is hot, a receiver of another
// shape, values that change between reads, a property past the receiver's inline slots, and a setter replaced
// beside the getter
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

class F { constructor(d) { this._data = d; this._other = -d; } get data() { return this._data; } set data(v) { this._data = v; } }

// hot loops (the optimizing tier compiles them); `at` runs once, at iteration `when`
function sumData(f, n, when, at) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    if (i === when) at(f);
    s += f.data;
  }
  return s;
}
function sumArr(arr, n) {
  let s = 0;
  for (let i = 0; i < n; i++) s += arr[i % arr.length].data;
  return s;
}
const none = () => {};
for (let r = 0; r < 4; r++) check('plain ' + r, sumData(new F(2), 3000, -1, none), 6000);

// the value changes between reads
{
  const f = new F(0);
  let s = 0;
  for (let i = 0; i < 3000; i++) { f._data = i; s += f.data; }
  check('live value', s, 4498500);
}

const desc = Object.getOwnPropertyDescriptor(F.prototype, 'data');

// a getter that does more, once hot: called from then on
check('getter replaced', sumData(new F(1), 3000, 1500, () => {
  Object.defineProperty(F.prototype, 'data', { get() { return this._data * 10; }, configurable: true });
}), 1500 + 15000);
Object.defineProperty(F.prototype, 'data', desc);
check('restored', sumData(new F(1), 3000, -1, none), 3000);

// another trivial getter (another property of this), once hot
check('other trivial getter', sumData(new F(3), 3000, 1000, () => {
  Object.defineProperty(F.prototype, 'data', { get() { return this._other; }, configurable: true });
}), 3000 - 6000);
Object.defineProperty(F.prototype, 'data', desc);

// a data property in the accessor's place, once hot
check('data property', sumData(new F(4), 3000, 2000, () => {
  Object.defineProperty(F.prototype, 'data', { value: 7, writable: true, configurable: true });
}), 8000 + 7000);
Object.defineProperty(F.prototype, 'data', desc);

// the setter replaced beside the getter: the same getter still read
check('setter replaced', sumData(new F(5), 3000, 1000, () => {
  Object.defineProperty(F.prototype, 'data', { set(v) { this._data = -v; }, configurable: true });
}), 15000);
Object.defineProperty(F.prototype, 'data', desc);
check('setter restored', sumData(new F(5), 3000, -1, none), 15000);

// a receiver of another shape, once hot
{
  const g = new F(6); g.extra = 1;
  const arr = [new F(1), new F(1), new F(1), new F(1)];
  check('one shape', sumArr(arr, 3000), 3000);
  arr[3] = g;
  check('another shape', sumArr(arr, 3000), 750 * 3 + 750 * 6);
  const h = Object.create(F.prototype); h.z = 0; h._data = 2;
  arr[2] = h;
  check('a third shape', sumArr(arr, 3000), 750 * 2 + 750 * 2 + 750 * 6);
}

// an own data property shadowing the getter, once hot
check('own data property', sumData(new F(1), 3000, 1000, f => {
  Object.defineProperty(f, 'data', { value: 100, writable: true });
}), 1000 + 200000);

// a property past the receiver's inline slots
{
  class W { constructor() { for (let i = 0; i < 30; i++) this['f' + i] = i; this._data = 3; } get data() { return this._data; } }
  let s = 0;
  for (let r = 0; r < 3; r++) s = sumData(new W(), 3000, -1, none);
  check('overflow slot', s, 9000);
}

// a getter on the prototype's prototype
{
  class B { get data() { return this._data; } }
  class C extends B { constructor(d) { super(); this._data = d; } }
  let s = 0;
  for (let r = 0; r < 3; r++) s = sumData(new C(2), 3000, -1, none);
  check('two prototypes up', s, 6000);
  check('base getter replaced', sumData(new C(2), 3000, 1000, () => {
    Object.defineProperty(B.prototype, 'data', { get() { return 1; }, configurable: true });
  }), 2000 + 2000);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-getter-fold: ' + bad + ' failures');
