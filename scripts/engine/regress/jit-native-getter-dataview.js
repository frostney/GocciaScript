// native accessor getters read by compiled code (a DataView's byteLength and byteOffset, a typed array's length,
// Map and Set size, RegExp flags, a symbol's description, __proto__, %ThrowTypeError% for a sloppy function's
// caller and arguments, a getter on an incompatible receiver), and DataView get/set of every kind through each
// native: hot, with a resized and a detached buffer. Each must give what the interpreter gives (Node's values,
// except a detached view's byteLength: +0 under ECMA-262 25.3.4.2 step 5, where Node still throws).
let bad = 0;
function check(what, got, want) { if (got !== want) { bad++; console.log('FAIL', what, got, want); } }
function sloppyF() { return sloppyF.caller; }
function callsF() { return sloppyF(); }
const ab = new ArrayBuffer(64), dv = new DataView(ab, 8, 40), ta = new Float64Array(ab, 16, 4);
const m = new Map([[1, 2]]), st = new Set([1, 2, 3]), re = /a(b)?/giu, sym = Symbol('desc');
const sizeGet = Object.getOwnPropertyDescriptor(Map.prototype, 'size').get;
const fake = {}; Object.defineProperty(fake, 'size', { get: sizeGet });
class MyRe extends RegExp { get global() { cnt++; return true; } }
let cnt = 0; const myre = new MyRe('x', 'm');
const protoObj = Object.create({ hello: 1 });
function round(i) {
  const out = [dv.byteLength, dv.byteOffset, dv.buffer === ab, ta.length, ta.byteLength, ta.byteOffset, ab.byteLength,
    m.size, st.size, re.flags, re.source, re.global, re.unicode, sym.description, myre.flags,
    Object.getPrototypeOf(protoObj).hello, protoObj.__proto__.hello, typeof callsF(), [].__proto__ === Array.prototype];
  let e = 'none';
  try { out.push(fake.size); } catch (x) { e = x.constructor.name; }
  out.push(e);
  if (i === 2500) m.set(i, i);
  return out.join(',');
}
const natRes = [];
for (let i = 0; i < 4000; i++) { const r = round(i); if (i === 0 || i === 3999) natRes.push(r); }
const rab = new ArrayBuffer(16, { maxByteLength: 64 }); const tv = new DataView(rab); const lens = [];
for (let i = 0; i < 3000; i++) { if (i === 1000) rab.resize(48); if (i === 2000) rab.resize(8); if (i % 500 === 0) lens.push(tv.byteLength); else tv.byteLength; }
natRes.push(lens.join(','));
const tab = new ArrayBuffer(32); const tdv = new DataView(tab); const dl = [];
for (let i = 0; i < 3000; i++) { if (i === 1500) tab.transfer(); let v; try { v = tdv.byteLength; } catch (x) { v = x.constructor.name; } if (i % 500 === 0) dl.push(v); }
natRes.push(dl.join(','));
natRes.push(cnt);
check('native getters', JSON.stringify(natRes), '["40,8,true,4,32,16,64,1,3,giu,a(b)?,true,true,desc,gm,1,1,function,true,TypeError","40,8,true,4,32,16,64,2,3,giu,a(b)?,true,true,desc,gm,1,1,function,true,TypeError","16,16,48,48,8,8","32,32,32,0,0,0",4000]');

const kinds = ['Int8', 'Uint8', 'Int16', 'Uint16', 'Int32', 'Uint32', 'Float32', 'Float64', 'BigInt64', 'BigUint64'];
const vals = [0, -1, 1.5, 255, 65535, -129, 2 ** 31, -0, NaN, Infinity, '7', true, null, undefined, 3e9];
const abw = new ArrayBuffer(64), dw = new DataView(abw, 4, 32);
function hash(s) { let h = 0; for (let i = 0; i < s.length; i++) h = (h * 31 + s.charCodeAt(i)) | 0; return h; }
function round2(r) {
  let out = '';
  for (const k of kinds) {
    const get = dw['get' + k], set = dw['set' + k], big = k.startsWith('Big');
    for (let j = 0; j < vals.length; j++) {
      const off = (j * 3 + r) % 36 - 2, le = [true, false, undefined, 1, 0, 'x'][j % 6];
      const v = big ? BigInt.asIntN(64, BigInt(j * 1000003 - 7)) : vals[j];
      try { set.call(dw, off, v, le); out += 's'; } catch (e) { out += e.constructor.name[0]; }
      try { const g = get.call(dw, off, le); out += Object.is(g, -0) ? '-0' : String(g); } catch (e) { out += e.constructor.name[0]; }
      out += ';';
    }
  }
  return out;
}
const dvRes = [];
let acc = 0;
for (let r = 0; r < 400; r++) { const o = round2(r % 8); acc = (acc * 7 + hash(o)) | 0; if (r < 8) dvRes.push(hash(o)); }
dvRes.push(acc);
const fv = new DataView(new ArrayBuffer(80)); let s = 0;
for (let i = 0; i < 20000; i++) { const o = (i * 8) % 72; fv.setFloat64(o, i * 0.5, i & 1); s += fv.getFloat64(o, i & 1) + fv.getInt16(o + 1) + fv.getUint8(o + 7); fv.setInt32(o, i, true); s += fv.getUint32(o, true); }
dvRes.push(s);
const rab2 = new ArrayBuffer(16, { maxByteLength: 64 }), rv = new DataView(rab2); const rl = [];
for (let i = 0; i < 3000; i++) { if (i === 1000) rab2.resize(64); if (i === 2000) rab2.resize(4); let v; try { rv.setFloat64(8, i); v = rv.getFloat64(8); } catch (e) { v = e.constructor.name; } if (i % 500 === 0) rl.push(v); }
dvRes.push(rl.join(','));
const tb = new ArrayBuffer(16), tv2 = new DataView(tb); const tl = [];
for (let i = 0; i < 3000; i++) { if (i === 1500) tb.transfer(); let v; try { tv2.setFloat64(0, i); v = tv2.getFloat64(0); } catch (e) { v = e.constructor.name; } if (i % 500 === 0) tl.push(v); }
dvRes.push(tl.join(','));
check('DataView get/set', JSON.stringify(dvRes), '[-1637666593,-1269248253,-1981301657,-315126135,801553086,-1043756296,1331369420,-1945625938,405224548,120807710,"0,500,1000,1500,RangeError,RangeError","0,500,1000,TypeError,TypeError,TypeError"]');

function sl(a, b) { return [typeof sl.caller, sl.arguments === null ? 'null' : sl.arguments.length]; }
function outerSl() { return sl(1, 2, 3); }
const strictF = function () { 'use strict'; };
function readStrict() { try { return strictF.caller; } catch (e) { return e.constructor.name; } }
const thRes = []; let last;
for (let i = 0; i < 4000; i++) { last = outerSl().join('/') + ',' + sl.caller + ',' + sl.arguments + ',' + readStrict(); if (i === 0) thRes.push(last); }
thRes.push(last);
check('%ThrowTypeError%', JSON.stringify(thRes), '["function/3,null,null,TypeError","function/3,null,null,TypeError"]');

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
