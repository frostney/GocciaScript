// Hole reads and stores in the optimizing tier's array code (onArrGet, onArrSet) skip the call when the array's
// prototypes are Array.prototype and Object.prototype with no index key, element or element guard on the way.
// Each scenario has its own functions, optimized on plain arrays first. Then the array gets an own index accessor
// or another prototype (null, a proxy, an object with an index), Array.prototype gets another prototype, an index
// accessor or a read-only index, and reads and stores must give Node's results during and after the change.
// A prototype's index key or element outlives its delete (the code takes the call from then on), so the scenarios
// that leave a mark on Array.prototype come last; Array.prototype's elements and Object.prototype's index keys
// have scripts of their own (opt-array-hole-protos-elements.js, opt-array-hole-protos-object.js).
let bad = 0;
let log = '';
let out = '';
function holey(len) { const a = new Array(len); for (let i = 0; i < len; i += 3) a[i] = i; return a; }
function read0(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write0(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm0() { let r = 0; for (let k = 0; k < 300; k++) r += read0(holey(32)) + write0(holey(32)); return r; }
out += 'own-accessor ' + warm0();
{ const set = x => Object.defineProperty(x, '29', { get() { log += 'g'; return 7; }, set(v) { log += 's'; }, configurable: true }); let r = ''; for (let k = 0; k < 50; k++) { const a = holey(32); set(a); let w = 0; try { w = write0(a); } catch (e) { w = e.constructor.name; } const b = holey(32); set(b); r = read0(b) + ' ' + w; } out += ' ' + r + ' ' + warm0() + ' ' + log.length + log.slice(0, 3) + '\n'; log = ''; }
function read1(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write1(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm1() { let r = 0; for (let k = 0; k < 300; k++) r += read1(holey(32)) + write1(holey(32)); return r; }
out += 'own-null ' + warm1();
{ const set = x => Object.setPrototypeOf(x, null); let r = ''; for (let k = 0; k < 50; k++) { const a = holey(32); set(a); let w = 0; try { w = write1(a); } catch (e) { w = e.constructor.name; } const b = holey(32); set(b); r = read1(b) + ' ' + w; } out += ' ' + r + ' ' + warm1() + ' ' + log.length + log.slice(0, 3) + '\n'; log = ''; }
function read2(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write2(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm2() { let r = 0; for (let k = 0; k < 300; k++) r += read2(holey(32)) + write2(holey(32)); return r; }
out += 'own-proxy ' + warm2();
{ const set = x => Object.setPrototypeOf(x, new Proxy({}, { get(t, k) { return k === '29' ? 7 : undefined; }, set(t, k, v) { log += 'p'; return true; } })); let r = ''; for (let k = 0; k < 50; k++) { const a = holey(32); set(a); let w = 0; try { w = write2(a); } catch (e) { w = e.constructor.name; } const b = holey(32); set(b); r = read2(b) + ' ' + w; } out += ' ' + r + ' ' + warm2() + ' ' + log.length + log.slice(0, 3) + '\n'; log = ''; }
function read3(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write3(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm3() { let r = 0; for (let k = 0; k < 300; k++) r += read3(holey(32)) + write3(holey(32)); return r; }
out += 'own-proto ' + warm3();
{ const set = x => Object.setPrototypeOf(x, Object.setPrototypeOf({ 29: 7 }, Array.prototype)); let r = ''; for (let k = 0; k < 50; k++) { const a = holey(32); set(a); let w = 0; try { w = write3(a); } catch (e) { w = e.constructor.name; } const b = holey(32); set(b); r = read3(b) + ' ' + w; } out += ' ' + r + ' ' + warm3() + ' ' + log.length + log.slice(0, 3) + '\n'; log = ''; }
function read4(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write4(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm4() { let r = 0; for (let k = 0; k < 300; k++) r += read4(holey(32)) + write4(holey(32)); return r; }
out += 'ap-proto ' + warm4();
Object.setPrototypeOf(Array.prototype, Object.setPrototypeOf({ 29: 7 }, Object.prototype));
{ let r = ''; for (let k = 0; k < 50; k++) { let w = 0; try { w = write4(holey(32)); } catch (e) { w = e.constructor.name; } r = read4(holey(32)) + ' ' + w; } out += ' ' + r; }
Object.setPrototypeOf(Array.prototype, Object.prototype);
out += ' ' + warm4() + ' ' + log.length + log.slice(0, 3) + '\n'; log = '';
function read5(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write5(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm5() { let r = 0; for (let k = 0; k < 300; k++) r += read5(holey(32)) + write5(holey(32)); return r; }
out += 'ap-accessor ' + warm5();
Object.defineProperty(Array.prototype, '29', { get() { log += 'g'; return 7; }, set(v) { log += 's'; }, configurable: true });
{ let r = ''; for (let k = 0; k < 50; k++) { let w = 0; try { w = write5(holey(32)); } catch (e) { w = e.constructor.name; } r = read5(holey(32)) + ' ' + w; } out += ' ' + r; }
delete Array.prototype[29];
out += ' ' + warm5() + ' ' + log.length + log.slice(0, 3) + '\n'; log = '';
function read6(a) { let c = 0, u = 0; for (let i = 0; i < a.length; i++) { const v = a[i]; if (v === undefined) u++; else c += v; } return c * 1000 + u; }
function write6(a) { for (let i = 0; i < a.length; i++) a[i] = { v: i }; let s = 0; for (let i = 0; i < a.length; i++) s += typeof a[i] === 'object' ? a[i].v : 100; return s; }
function warm6() { let r = 0; for (let k = 0; k < 300; k++) r += read6(holey(32)) + write6(holey(32)); return r; }
out += 'ap-readonly ' + warm6();
Object.defineProperty(Array.prototype, '29', { value: 7, writable: false, configurable: true });
{ let r = ''; for (let k = 0; k < 50; k++) { let w = 0; try { w = write6(holey(32)); } catch (e) { w = e.constructor.name; } r = read6(holey(32)) + ' ' + w; } out += ' ' + r; }
delete Array.prototype[29];
out += ' ' + warm6() + ' ' + log.length + log.slice(0, 3) + '\n'; log = '';
const want = "own-accessor 49655100 172020 567 49655100 150sgg\nown-null 49655100 165021 496 49655100 0\nown-proxy 49655100 172020 2265 49655100 1050ppp\nown-proto 49655100 172020 496 49655100 0\nap-proto 49655100 172020 496 49655100 0\nap-accessor 49655100 172020 567 49655100 150sgg\nap-readonly 49655100 172020 567 49655100 0\n";
if (out !== want) { bad++; console.log('FAIL', JSON.stringify(out)); }
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
