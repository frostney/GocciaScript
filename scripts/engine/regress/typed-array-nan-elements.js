// The elements of a Float64Array and a Float32Array whose bytes are any NaN's, read in compiled code of both tiers: each
// is NaN, the one NaN value, however it is used afterwards (compared, passed on, kept in an array, an object or a
// captured variable, thrown, returned)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

const patterns64 = [
  0xffffffffffffffffn, 0xfffffffffffffff3n, 0xfff8000000000000n, 0xfff8000000000001n, 0xfff0000000000001n,
  0xfff9000000000000n, 0xfffa000000000010n, 0xfffb123456789abcn, 0xfffc000000000008n, 0xfffd000000000000n,
  0xfffe000000000001n, 0xffff000000000001n, 0x7ff0000000000001n, 0x7ff8000000000000n, 0x7ff8000000000001n,
  0x7fffffffffffffffn,
];
const patterns32 = [0xffffffff, 0xfffffff3, 0xffc00000, 0xffc00001, 0xff800001, 0xffd00000, 0xffe12345, 0x7f800001, 0x7fc00000, 0x7fffffff];
const f64 = new Float64Array(new BigUint64Array(patterns64).buffer);
const f32 = new Float32Array(new Uint32Array(patterns32).buffer);

function text(v) {
  return typeof v === 'string' ? JSON.stringify(v) : typeof v === 'bigint' ? v.toString(16) : Object.is(v, -0) ? '-0' : String(v);
}
// the element first in a register, then an exception raised beside it
function beside(t, i) {
  let s = '';
  try { s += text(t[i]) + missing; } catch (e) { s += e.name; }
  return s;
}
function kept(t, i) {
  const x = t[i];
  const o = { x, list: [x, x] };
  const read = () => x;
  return typeof x + ',' + (x === x) + ',' + (o.x === undefined) + ',' + o.list.includes(NaN) + ',' + Object.is(read(), NaN) + ',' + (x ? 1 : 0) + ',' + (x ?? 'none') + ',' + new Set([x, NaN]).size;
}
function caught(t, i) { try { throw t[i]; } catch (e) { return e; } }
function calls(t, i) { return text(t[i]); }
// a hot loop: the values it carries leave the compiled code as an array's elements, an object's field and its result
function loop(t, n) {
  const out = [];
  const o = { last: 0 };
  let x = 0;
  for (let k = 0; k < n; k++) {
    const v = t[k % t.length];
    x = v;
    o.last = v;
    if (k < 32) out.push(v);
    if (k === n - 1) out.push(x, o.last);
  }
  return out;
}

const want = 'number,false,false,true,true,0,NaN,1';
for (const t of [f64, f32])
  for (let r = 0; r < 400; r++)
    for (let i = 0; i < t.length; i++) {
      check('beside ' + i, beside(t, i), 'ReferenceError');
      check('kept ' + i, kept(t, i), want);
      check('caught ' + i, caught(t, i), NaN);
      check('calls ' + i, calls(t, i), 'NaN');
    }
for (const t of [f64, f32])
  for (let r = 0; r < 40; r++)
    for (const v of loop(t, 2000)) { check('loop', v, NaN); check('loop type', typeof v, 'number'); }

console.log(bad === 0 ? 'ok' : bad + ' failures');
