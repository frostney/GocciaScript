// The optimizing tier computes DataView getFloat64 and setFloat64 calls and byteLength reads inline in hot loops:
// both byte orders, a littleEndian that is not a boolean, offset views, indexes at and past the end, -0 and NaNs,
// a stored value the loop never changes, a view over a detached or resizable buffer, the methods and the getter replaced once the loop is hot, and another
// receiver in the getter's or the method's place
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function fill(dv) { for (let i = 0; i + 8 <= dv.byteLength; i += 8) dv.setFloat64(i, i * 1.25 + 0.5, true); }
// hot loops: swap each value's byte order, summing what was read (the read's order `le`)
function swapSum(dv, le, n) {
  let s = 0;
  for (let r = 0; r < n; r++)
    for (let i = 0; i < Math.floor(dv.byteLength / 8) * 8; i += 8) {
      const v = dv.getFloat64(i, le);
      dv.setFloat64(i, v, !le);
      s += v;
    }
  return s;
}
function readAll(dv, le, at, when, step) {
  let s = 0;
  for (let i = 0; i < 4000; i++) {
    if (i === when) step();
    s += dv.getFloat64(at, le);
  }
  return s;
}

// both orders: two swaps bring the bytes back
{
  const dv = new DataView(new ArrayBuffer(800));
  fill(dv);
  let want = 0;
  for (let i = 0; i < 800; i += 8) want += i * 1.25 + 0.5;
  check('little first', swapSum(dv, true, 1), want);
  check('big second', swapSum(dv, false, 1), want);
  for (let k = 0; k < 20; k++) { swapSum(dv, true, 1); swapSum(dv, false, 1); }
  check('many rounds', swapSum(dv, true, 1) + swapSum(dv, false, 1), 2 * want);
  check('bytes back', dv.getFloat64(8, true), 8 * 1.25 + 0.5);
}

// littleEndian undefined, and values that are not booleans (ToBoolean)
{
  const dv = new DataView(new ArrayBuffer(16));
  dv.setFloat64(0, 3.5);
  dv.setFloat64(8, 3.5, true);
  check('undefined order', readAll(dv, undefined, 0, -1, () => {}), 4000 * 3.5);
  check('number order', readAll(dv, 1, 8, -1, () => {}), 4000 * 3.5);
  check('string order', readAll(dv, '', 0, -1, () => {}), 4000 * 3.5);
  const dv2 = new DataView(new ArrayBuffer(16));
  let s = 0;
  for (let i = 0; i < 4000; i++) { dv2.setFloat64(0, i, i & 1 ? {} : 0); s += dv2.getFloat64(0, !!(i & 1)); }
  check('object order', s, 4000 * 3999 / 2);
}

// an offset view; the last element and one past it
{
  const buf = new ArrayBuffer(64);
  const dv = new DataView(buf, 8, 24);
  new DataView(buf).setFloat64(8 + 16, 9.75, true);
  check('offset view last', readAll(dv, true, 16, -1, () => {}), 4000 * 9.75);
  let err = '';
  try { readAll(dv, true, 16, 2000, () => { throw new RangeError('x'); }); } catch (e) { err = e.message; }
  check('thrown from loop', err, 'x');
  let got = 0, caught = null;
  try { for (let i = 0; i < 4000; i++) got += dv.getFloat64(i < 3000 ? 16 : 17, true); } catch (e) { caught = e; }
  check('past the end throws', caught instanceof RangeError, true);
  check('past the end sum', got, 3000 * 9.75);
  caught = null;
  try { for (let i = 0; i < 4000; i++) dv.setFloat64(i < 3000 ? 0 : -1, 1, true); } catch (e) { caught = e; }
  check('negative index throws', caught instanceof RangeError, true);
  check('fractional index', readAll(dv, true, 16.75, -1, () => {}), 4000 * 9.75);
}

// a stored value the loop never changes: the loop variable's phi is dropped, the store keeps the value itself
{
  const dv = new DataView(new ArrayBuffer(8 * 64));
  function fillWith(a, le) {
    const x = a * 1.5;
    for (let i = 0; i < 64; i++) dv.setFloat64(i * 8, x, le);
  }
  let wrong = 0;
  for (let r = 0; r < 200; r++) {
    fillWith(r + 0.5, r & 1 ? true : false);
    for (let i = 0; i < 64; i++) if (dv.getFloat64(i * 8, !!(r & 1)) !== (r + 0.5) * 1.5) wrong++;
  }
  check('invariant value stored', wrong, 0);
}

// -0 and NaNs (a NaN whose bits are not the usual one reads as NaN; the value stays usable)
{
  const dv = new DataView(new ArrayBuffer(16));
  dv.setFloat64(0, -0, true);
  dv.setUint32(8, 0x00000001, true); dv.setUint32(12, 0x7ff80000, true);
  let negz = 0, nans = 0;
  for (let i = 0; i < 4000; i++) {
    if (Object.is(dv.getFloat64(0, true), -0)) negz++;
    const v = dv.getFloat64(8, true);
    if (v !== v) nans++;
  }
  check('-0 read', negz, 4000);
  check('NaN read', nans, 4000);
  const arr = [];
  for (let i = 0; i < 2000; i++) arr.push(dv.getFloat64(8, true));
  check('NaN kept', Number.isNaN(arr[1999]) && String(arr[0]), 'NaN');
  dv.setUint32(8, 0xffffffff, true); dv.setUint32(12, 0xffffffff, true);
  let t = 0;
  for (let i = 0; i < 4000; i++) t += Number.isNaN(dv.getFloat64(8, true)) ? 1 : 0;
  check('all-ones NaN', t, 4000);
}

// a detached buffer: byteLength and the methods throw TypeError
{
  if (typeof ArrayBuffer.prototype.transfer === 'function') {
    const buf = new ArrayBuffer(64);
    const dv = new DataView(buf);
    let err = null;
    try { readAll(dv, true, 0, 2000, () => { buf.transfer(); }); } catch (e) { err = e; }
    check('detached read throws', err instanceof TypeError, true);
    // what a detached view's byteLength gives outside compiled code (25.3.4.2 says TypeError)
    const probe = new DataView(new ArrayBuffer(8));
    probe.buffer.transfer();
    let after;
    try { after = probe.byteLength; } catch (e) { after = e.constructor.name; }
    const buf2 = new ArrayBuffer(64);
    const dv2 = new DataView(buf2);
    let s = 0;
    err = null;
    try { for (let i = 0; i < 4000; i++) { if (i === 3000) buf2.transfer(); s += dv2.byteLength; } } catch (e) { err = e.constructor.name; }
    if (after === 'TypeError') {
      check('byteLength until detached', s, 3000 * 64);
      check('then throws', err, 'TypeError');
    } else check('byteLength detached', s + '/' + err, (3000 * 64 + 1000 * after) + '/null');
  }
}

// a resizable buffer: a length-tracking view's byteLength follows it
{
  if (typeof ArrayBuffer.prototype.resize === 'function') {
    const buf = new ArrayBuffer(16, { maxByteLength: 64 });
    const dv = new DataView(buf);
    let s = 0;
    for (let i = 0; i < 4000; i++) { if (i === 2000) buf.resize(32); s += dv.byteLength; }
    check('tracking byteLength', s, 2000 * 16 + 2000 * 32);
    check('resizable read', readAll(dv, true, 24, -1, () => {}), 0);
  }
}

// the methods and the getter replaced once hot
{
  const dv = new DataView(new ArrayBuffer(16));
  dv.setFloat64(0, 2, true);
  const g = DataView.prototype.getFloat64;
  check('method replaced', readAll(dv, true, 0, 2000, () => { DataView.prototype.getFloat64 = function () { return 1; }; }),
    2000 * 2 + 2000);
  DataView.prototype.getFloat64 = g;
  const d = Object.getOwnPropertyDescriptor(DataView.prototype, 'byteLength');
  let s = 0;
  for (let i = 0; i < 4000; i++) {
    if (i === 2000) Object.defineProperty(DataView.prototype, 'byteLength', { get() { return 5; }, configurable: true });
    s += dv.byteLength;
  }
  check('getter replaced', s, 2000 * 16 + 2000 * 5);
  Object.defineProperty(DataView.prototype, 'byteLength', d);
  const own = new DataView(new ArrayBuffer(8));
  Object.defineProperty(own, 'getFloat64', { value() { return 7; } });
  own.setFloat64(0, 3, true);
  const views = [dv, own];
  let t = 0;
  for (let i = 0; i < 4000; i++) t += views[i < 3000 ? 0 : 1].getFloat64(0, true);
  check('own method', t, 3000 * 2 + 1000 * 7);
}

// this not a DataView (a typed array with the method on it)
{
  const ta = new Float64Array(2);
  ta.getFloat64 = DataView.prototype.getFloat64;
  const dv = new DataView(new ArrayBuffer(8));
  dv.setFloat64(0, 1, true);
  const rs = [dv, dv, dv, ta];
  let caught = null, s = 0;
  try { for (let i = 0; i < 4000; i++) s += rs[i < 3000 ? 0 : 3].getFloat64(0, true); } catch (e) { caught = e; }
  check('not a view throws', caught instanceof TypeError, true);
  check('not a view sum', s, 3000);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-dataview-f64: ' + bad + ' failures');
