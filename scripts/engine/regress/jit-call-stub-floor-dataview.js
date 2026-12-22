// Math.floor and DataView.prototype.getFloat64 / setFloat64 called from compiled code, which computes their common
// cases in the call stub: floor of ints, of doubles in and out of int32 range, of -0 and negative fractions, NaN,
// infinities and non-Numbers; getFloat64 and setFloat64 at every littleEndian form (true, false, missing,
// undefined, other values), at the view's edges, with a byte offset, on views shorter than their buffer, on
// detached, resizable and immutable buffers, with non-int indexes and values, with a receiver that is not a
// DataView, on NaN bit patterns (a negative NaN read must stay a NaN), -0 and ints read back, and many fresh views
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// Math.floor
function floor1(x) { return Math.floor(x); }
function floor0() { return Math.floor(); }
function floor2(x) { return Math.floor(x, 99); }
const floorCases = [
  [0, 0], [7, 7], [-7, -7], [2147483647, 2147483647], [-2147483648, -2147483648],
  [0.5, 0], [1.5, 1], [-0.5, -1], [-1.5, -2], [-0, -0], [-1e-300, -1], [1e-300, 0],
  [2147483647.5, 2147483647], [2147483648.5, 2147483648], [-2147483647.5, -2147483648],
  [-2147483648.5, -2147483649], [3e9, 3e9], [-3e9, -3e9], [1e300, 1e300],
  [NaN, NaN], [Infinity, Infinity], [-Infinity, -Infinity], [4503599627370495.5, 4503599627370495],
  ['3.7', 3], [null, 0], [undefined, NaN], [true, 1], [{ valueOf() { return -2.5; } }, -3],
];
for (let r = 0; r < 300; r++) {
  for (const [x, want] of floorCases) {
    if (!Object.is(floor1(x), want)) { check('floor ' + String(x) + ' round ' + r, floor1(x), want); r = 1e9; break; }
  }
  if (!Object.is(floor0(), NaN) || floor2(2.5) !== 2) { check('floor arity ' + r, [floor0(), floor2(2.5)].join(), 'NaN,2'); break; }
}
{
  let msg = 'none';
  try { floor1(10n); } catch (e) { msg = e.constructor.name; }
  check('floor of a BigInt', msg, 'TypeError');
  const f = Math.floor;
  let s = 0;
  for (let i = 0; i < 1000; i++) s += f(i / 3) + f.call(null, -i / 7);
  let w = 0;
  for (let i = 0; i < 1000; i++) w += Math.trunc(i / 3) - Math.ceil(i / 7);
  check('floor unbound', s, w);
  // a floor result that is an int is one (as an array index, a switch case, a Map key against its int)
  const m = new Map([[3, 'three']]);
  check('floor int key', m.get(floor1(3.9)), 'three');
  check('floor int index', [0, 1, 2, 3][floor1(3.2)], 3);
}

// DataView getFloat64 / setFloat64
function get(dv, i, le) { return dv.getFloat64(i, le); }
function get1(dv, i) { return dv.getFloat64(i); }
function set(dv, i, v, le) { return dv.setFloat64(i, v, le); }
function set2(dv, i, v) { return dv.setFloat64(i, v); }
function bytes(dv) { return Array.from(new Uint8Array(dv.buffer, dv.byteOffset, dv.byteLength)).join(' '); }
function thrown(f) { try { f(); return 'none'; } catch (e) { return e.constructor.name; } }

for (let r = 0; r < 200; r++) {
  const dv = new DataView(new ArrayBuffer(24));
  const out = [];
  out.push(set(dv, 0, 1.5, true), set(dv, 8, 1.5, false), set2(dv, 16, -2.25));
  out.push(bytes(dv));
  out.push(get(dv, 0, true), get(dv, 8, false), get1(dv, 16), get(dv, 16, undefined), get(dv, 0, false));
  set(dv, 0, 7, true); set(dv, 8, -7, false); set(dv, 16, 2147483648, true);
  out.push(get(dv, 0, true), get(dv, 8, false), get(dv, 16, true));
  // other littleEndian values: ToBoolean (1 and 'x' little, 0 and null big)
  set(dv, 0, 3.25, 1); set(dv, 8, 3.25, null);
  out.push(get(dv, 0, 'x'), get(dv, 8, 0), get(dv, 0, {}), get(dv, 8, ''));
  // -0 read back, written from an int 0
  set(dv, 0, -0, true); set(dv, 8, 0, true);
  out.push(Object.is(get(dv, 0, true), -0), Object.is(get(dv, 8, true), 0));
  const got = out.map(String).join('|');
  const want = ['undefined', 'undefined', 'undefined',
    '0 0 0 0 0 0 248 63 63 248 0 0 0 0 0 0 192 2 0 0 0 0 0 0',
    '1.5', '1.5', '-2.25', '-2.25', '3.13984e-319',
    '7', '-7', '2147483648', '3.25', '3.25', '3.25', '3.25', 'true', 'true'].join('|');
  if (got !== want) { check('dataview round ' + r, got, want); break; }
}

// edges, offsets, short views, non-int indexes and values, other receivers
{
  const buf = new ArrayBuffer(40);
  const dv = new DataView(buf, 8, 16);
  for (let i = 0; i < 300; i++) { set(dv, 0, i, true); set(dv, 8, -i, false); }
  check('view offset first', get(dv, 0, true), 299);
  check('view offset last', get(dv, 8, false), -299);
  check('view offset bytes', new Float64Array(buf, 8, 1)[0], 299);
  check('past the end', thrown(() => get(dv, 9, true)), 'RangeError');
  check('set past the end', thrown(() => set(dv, 9, 1, true)), 'RangeError');
  check('negative index', thrown(() => get(dv, -1, true)), 'RangeError');
  check('index 1.5', (set(dv, 1.5, 4.5, true), get(dv, 1, true)), 4.5);
  check('index string', get(dv, '1', true), 4.5);
  check('index missing', (set(dv, undefined, 6.5, true), get(dv, NaN, true)), 6.5);
  check('value string', (set(dv, 0, '2.5', true), get(dv, 0, true)), 2.5);
  check('value object', (set(dv, 0, { valueOf() { return 9.5; } }, true), get(dv, 0, true)), 9.5);
  check('get no index', get1(dv, undefined), get(dv, 0, false));
  check('value missing', (dv.setFloat64(0), get(dv, 0, false)), NaN);
  check('value BigInt', thrown(() => set(dv, 0, 1n, true)), 'TypeError');
  check('receiver plain', thrown(() => DataView.prototype.getFloat64.call({}, 0)), 'TypeError');
  check('receiver typed array', thrown(() => DataView.prototype.setFloat64.call(new Float64Array(2), 0, 1)), 'TypeError');
  const g = DataView.prototype.getFloat64;
  const dv2 = new DataView(new ArrayBuffer(16));
  dv2.setFloat64(8, -299, false);
  let s = 0;
  for (let i = 0; i < 300; i++) s += g.call(dv2, 8, false);
  check('unbound get', s, -299 * 300);
}

// NaN bit patterns: any NaN read is a NaN (a negative one too, whose bits look like a tagged value), and one
// written is a NaN's bits
{
  const dv = new DataView(new ArrayBuffer(32));
  const u8 = new Uint8Array(dv.buffer);
  const pats = [[0x7f, 0xf0, 0, 0, 0, 0, 0, 1], [0xff, 0xf9, 0, 0, 0, 0, 0, 5], [0xff, 0xfb, 0, 0, 0x12, 0x34, 0, 0],
    [0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff], [0x7f, 0xf8, 0, 0, 0, 0, 0, 0], [0xff, 0xf8, 0, 0, 0, 0, 0, 0]];
  let ok = true;
  for (let r = 0; r < 300; r++) {
    for (const p of pats) {
      for (let k = 0; k < 8; k++) u8[k] = p[k];
      const x = get(dv, 0, false);
      if (x === x || typeof x !== 'number' || !Number.isNaN(x + 1)) { ok = false; break; }
      set(dv, 8, x, false);
      const hi = (u8[8] << 8) | u8[9];
      if ((hi & 0x7ff0) !== 0x7ff0 || u8.slice(9, 16).every((b, i) => i === 0 ? (b & 15) === 0 : b === 0)) { ok = false; break; }
      const y = get(dv, 0, true);
      if (typeof y !== 'number') { ok = false; break; }
    }
    if (!ok) break;
  }
  check('nan patterns', ok, true);
}

// detached, resizable, immutable and shared buffers (each the general path)
{
  const buf = new ArrayBuffer(16);
  const dv = new DataView(buf);
  for (let i = 0; i < 300; i++) set(dv, 0, i, true);
  buf.transfer();
  check('detached get', thrown(() => get(dv, 0, true)), 'TypeError');
  check('detached set', thrown(() => set(dv, 0, 1, true)), 'TypeError');
  const rb = new ArrayBuffer(16, { maxByteLength: 64 });
  const rv = new DataView(rb);
  for (let i = 0; i < 300; i++) set(rv, 8, i, true);
  rb.resize(32);
  check('resizable grown', (set(rv, 24, 5, true), get(rv, 24, true)), 5);
  rb.resize(8);
  check('resizable shrunk', thrown(() => get(rv, 8, true)), 'RangeError');
  if (typeof ArrayBuffer.prototype.transferToImmutable === 'function') {
    const src = new ArrayBuffer(16);
    new DataView(src).setFloat64(0, 1.25, true);
    const ib = src.transferToImmutable();
    const iv = new DataView(ib);
    for (let i = 0; i < 300; i++) get(iv, 0, true);
    check('immutable get', get(iv, 0, true), 1.25);
    check('immutable set', thrown(() => set(iv, 0, 1, true)), 'TypeError');
  }
  if (typeof SharedArrayBuffer === 'function') {
    const sv = new DataView(new SharedArrayBuffer(16));
    for (let i = 0; i < 300; i++) set(sv, 0, i + 0.5, false);
    check('shared', get(sv, 0, false), 299.5);
  }
}

// many fresh views and buffers (nursery moves around the calls)
{
  let s = 0;
  for (let i = 0; i < 20000; i++) {
    const dv = new DataView(new ArrayBuffer(16 + (i % 3) * 8));
    set(dv, 8, i + 0.25, i % 2 === 0);
    s += get(dv, 8, i % 2 === 0) + Math.floor(get(dv, 8, i % 2 === 0));
  }
  let w = 0;
  for (let i = 0; i < 20000; i++) w += i + 0.25 + i;
  check('many views', s, w);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
