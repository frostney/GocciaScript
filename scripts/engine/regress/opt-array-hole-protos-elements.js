// Hole reads and stores in the optimizing tier's array code (see opt-array-hole-protos.js), from a clean
// Array.prototype that then gains an element and later is frozen: reads and stores must give Node's results.
let bad = 0;
let log = '';
let out = '';
function holey(len) { const a = new Array(len); for (let i = 0; i < len; i += 3) a[i] = i; return a; }
function read0(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write0(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm0() { let r = 0; for (let k = 0; k < 300; k++) r += read0(holey(32)) + write0(holey(32)); return r; }
out += 'ap-elem ' + warm0();
Array.prototype[29] = 7;
{ let r = ''; for (let k = 0; k < 50; k++) { let w = 0; try { w = write0(holey(32)); } catch (e) { w = e.constructor.name; } r = read0(holey(32)) + ' ' + w; } out += ' ' + r; }
delete Array.prototype[29];
out += ' ' + warm0() + ' ' + log.length + log.slice(0, 3) + '\n'; log = '';
function read1(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write1(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm1() { let r = 0; for (let k = 0; k < 300; k++) r += read1(holey(32)) + write1(holey(32)); return r; }
out += 'ap-frozen ' + warm1();
Object.freeze(Array.prototype);
{ let r = ''; for (let k = 0; k < 50; k++) { let w = 0; try { w = write1(holey(32)); } catch (e) { w = e.constructor.name; } r = read1(holey(32)) + ' ' + w; } out += ' ' + r; }

out += ' ' + warm1() + ' ' + log.length + log.slice(0, 3) + '\n'; log = '';
const want = "ap-elem 49655100 172020 496 49655100 0\nap-frozen 49655100 165021 496 49655100 0\n";
if (out !== want) { bad++; console.log('FAIL', JSON.stringify(out)); }
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
