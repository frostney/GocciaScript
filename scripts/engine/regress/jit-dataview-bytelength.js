// DataView.prototype.byteLength read by compiled code, which the call stub reads inline for a fixed-length view of
// a fixed, unshared buffer that holds it: views at offsets, a fixed-length view of a resizable buffer (shrunk
// past the view, then grown back), a length-tracking view, a detached buffer, and the getter called on things
// that are not DataViews (a TypeError), each after the read is hot
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }
function len(v) { return v.byteLength; }
function lenOr(v) { try { return v.byteLength; } catch (e) { return e.constructor.name; } }
const getter = Object.getOwnPropertyDescriptor(DataView.prototype, 'byteLength').get;
function callGetter(x) { try { return getter.call(x); } catch (e) { return e.constructor.name; } }

const ab = new ArrayBuffer(64);
const views = [new DataView(ab), new DataView(ab, 8), new DataView(ab, 8, 40), new DataView(ab, 64), new DataView(ab, 0, 0)];
const want = [64, 56, 40, 0, 0];
for (let r = 0; r < 400; r++) {
  for (let k = 0; k < views.length; k++) {
    if (len(views[k]) !== want[k]) { check('view ' + k + ' round ' + r, len(views[k]), want[k]); r = 1e9; break; }
  }
}

// a fixed-length view of a resizable buffer: out of bounds once the buffer shrinks under it, back after it grows
{
  const rab = new ArrayBuffer(32, { maxByteLength: 64 });
  const fixed = new DataView(rab, 8, 16);
  const tracking = new DataView(rab, 8);
  const seen = [];
  for (let i = 0; i < 3000; i++) {
    if (i === 1000) rab.resize(16);
    if (i === 2000) rab.resize(48);
    if (i % 500 === 0) seen.push(lenOr(fixed) + '/' + lenOr(tracking));
  }
  check('resizable', seen.join(), '16/24,16/24,0/8,0/8,16/40,16/40');
}

// a detached buffer
{
  const b = new ArrayBuffer(24);
  const v = new DataView(b, 4, 12);
  const seen = [];
  for (let i = 0; i < 2000; i++) {
    if (i === 1000) b.transfer();
    if (i % 500 === 0) seen.push(lenOr(v));
  }
  check('detached', seen.join(), '12,12,0,0');
}

// the getter on other receivers
{
  const dv = new DataView(new ArrayBuffer(8));
  for (let i = 0; i < 500; i++) callGetter(dv);
  check('getter on a DataView', callGetter(dv), 8);
  check('getter on a typed array', callGetter(new Uint8Array(8)), 'TypeError');
  check('getter on a plain object', callGetter({ byteLength: 3 }), 'TypeError');
  check('getter on undefined', callGetter(undefined), 'TypeError');
  check('getter on a buffer', callGetter(new ArrayBuffer(8)), 'TypeError');
  const sub = Object.create(dv);
  check('getter through a prototype', lenOr(sub), 'TypeError');
}
check('after', len(views[2]), 40);
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
if (bad !== 0) throw new Error('jit-dataview-bytelength: ' + bad + ' failures');
