// Hole reads and stores in the optimizing tier's array code (see opt-array-hole-protos.js), from a clean
// Object.prototype that then gains an index accessor, an index data property or a read-only index, and later is
// frozen: reads and stores must give Node's results.
let bad = 0;
let log = '';
let out = '';
function holey(len) { const a = new Array(len); for (let i = 0; i < len; i += 3) a[i] = i; return a; }
function read0(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write0(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm0() { let r = 0; for (let k = 0; k < 300; k++) r += read0(holey(32)) + write0(holey(32)); return r; }
out += 'op-accessor ' + warm0();
Object.defineProperty(Object.prototype, '29', { get() { log += 'g'; return 7; }, set(v) { log += 's'; }, configurable: true });
{ let r = ''; for (let k = 0; k < 50; k++) { let w = 0; try { w = write0(holey(32)); } catch (e) { w = e.constructor.name; } r = read0(holey(32)) + ' ' + w; } out += ' ' + r; }
delete Object.prototype[29];
out += ' ' + warm0() + ' ' + log.length + log.slice(0, 3) + '\n'; log = '';
function read1(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write1(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm1() { let r = 0; for (let k = 0; k < 300; k++) r += read1(holey(32)) + write1(holey(32)); return r; }
out += 'op-data ' + warm1();
Object.prototype[29] = 7;
{ let r = ''; for (let k = 0; k < 50; k++) { let w = 0; try { w = write1(holey(32)); } catch (e) { w = e.constructor.name; } r = read1(holey(32)) + ' ' + w; } out += ' ' + r; }
delete Object.prototype[29];
out += ' ' + warm1() + ' ' + log.length + log.slice(0, 3) + '\n'; log = '';
function read2(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write2(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm2() { let r = 0; for (let k = 0; k < 300; k++) r += read2(holey(32)) + write2(holey(32)); return r; }
out += 'op-readonly ' + warm2();
Object.defineProperty(Object.prototype, '29', { value: 7, writable: false, configurable: true });
{ let r = ''; for (let k = 0; k < 50; k++) { let w = 0; try { w = write2(holey(32)); } catch (e) { w = e.constructor.name; } r = read2(holey(32)) + ' ' + w; } out += ' ' + r; }
delete Object.prototype[29];
out += ' ' + warm2() + ' ' + log.length + log.slice(0, 3) + '\n'; log = '';
function read3(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write3(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm3() { let r = 0; for (let k = 0; k < 300; k++) r += read3(holey(32)) + write3(holey(32)); return r; }
out += 'op-frozen ' + warm3();
Object.freeze(Object.prototype);
{ let r = ''; for (let k = 0; k < 50; k++) { let w = 0; try { w = write3(holey(32)); } catch (e) { w = e.constructor.name; } r = read3(holey(32)) + ' ' + w; } out += ' ' + r; }

out += ' ' + warm3() + ' ' + log.length + log.slice(0, 3) + '\n'; log = '';
const want = "op-accessor 49655100 172020 567 49655100 150sgg\nop-data 49655100 172020 496 49655100 0\nop-readonly 49655100 172020 567 49655100 0\nop-frozen 49655100 165021 496 49655100 0\n";
if (out !== want) { bad++; console.log('FAIL', JSON.stringify(out)); }
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
