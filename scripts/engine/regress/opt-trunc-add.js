// double adds and subtracts that only a ToInt32 reads (x | 0, x & 0xffffffff, x ^ y), taken as 32-bit wrapping int
// adds by the optimizing tier: chains with constants past 2^31, subtractions, deep chains, and the cases it must
// leave as doubles (a second use, a fraction, a value an exit or a phi reads). Each result is checked against
// BigInt arithmetic, which the tier does not take
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
const I32 = (b) => Number(BigInt.asIntN(32, b));
const B = BigInt;

function h1(s) { return ((s + 0x7ed55d16) + (s << 12)) & 0xffffffff; }
function h2(s) { return ((s + 0xd3a2646c) ^ (s << 9)) | 0; }
function h3(a, b) { return ((a - b) - 0x7fffffff) | 0; }
function h4(a, b) { return (a + b + a + b + a + b + a + b) | 0; }
function h5(a, b) { return (0xfd7046c5 - (a - b)) | 0; }
// a second use of the sum: it stays a double
function u1(a) { const s = a + 0x7fffffff; return (s | 0) + s; }
function u2(a) { const s = a + 0x7fffffff; const t = s * 2; return t + (s | 0); }
// a fraction: ToInt32 truncates the double sum
function f1(a) { return (a + 0.5) | 0; }
function f2(a) { const b = a | 0; return (b + 1.5) | 0; }
function z1(a) { return (a + -0) | 0; }
// the sum live across a property read (its exit reads it as the double)
function e1(a, o) { const s = a + 0x7fffffff; const t = o.v; return (s + t) | 0; }
// (an int sum: its int operand, the read's int, the exit when the read is a double)
// (the exit's baseline then adds a string: the sum's digits show)
function e3(a, o) { const b = a | 0; const s = b + 0x7fffffff; return (s + o.v) | 0; }
function e2(a, o) { const b = a | 0; const s = b + 0x7fffffff; const t = o.v | 0; return (s + t) | 0; }
// a product is not taken
function m1(a, b) { return (a * 3 + b) | 0; }
// a phi of the sum
function p1(a, c) { let s = a + 0x7fffffff; if (c) s = s + 1; return s | 0; }
function p2(a, c) { let s = a + 0x7fffffff; const r = (s + 1) | 0; if (c) s = 0.5; return r + s; }

const xs = [0, 1, -1, 2, 2147483647, -2147483648, 2147483646, -2147483647, 123456789, -987654321, 0x7ed55d16,
  1073741824, -1073741824, 65535, 49734321, 7];
const o1 = { v: 3 }, o2 = { w: 0, v: 2147483647 }, o3 = { v: 2.5 }, o4 = { v: '7' };
for (let r = 0; r < 4; r++) {
  for (let k = 0; k < 3000; k++) {
    const i = k % xs.length, a = xs[i], b = xs[(i * 7 + 3) % xs.length];
    const tag = r + ' ' + k;
    check('h1 ' + tag, h1(a), I32(B(a) + B(0x7ed55d16) + B(I32(B(a) << 12n))));
    check('h2 ' + tag, h2(a), I32(B(I32(B(a) + B(0xd3a2646c))) ^ B(I32(B(a) << 9n))));
    check('h3 ' + tag, h3(a, b), I32(B(a) - B(b) - B(0x7fffffff)));
    check('h4 ' + tag, h4(a, b), I32(B(a) * 4n + B(b) * 4n));
    check('h5 ' + tag, h5(a, b), I32(B(0xfd7046c5) - (B(a) - B(b))));
    check('u1 ' + tag, u1(a), I32(B(a) + B(0x7fffffff)) + (a + 0x7fffffff));
    check('u2 ' + tag, u2(a), (a + 0x7fffffff) * 2 + I32(B(a) + B(0x7fffffff)));
    check('f1 ' + tag, f1(a), a >= 0 ? a : (a === -2147483648 ? -2147483647 : a + 1));
    check('f2 ' + tag, f2(a), a >= -1 ? I32(B(a) + 1n) : a + 2);
    check('z1 ' + tag, z1(a), a);
    const o = (r === 3 && k > 2000) ? o2 : o1;
    check('e1 ' + tag, e1(a, o), I32(B(a) + B(0x7fffffff) + B(o.v)));
    const oo = (r === 3 && k > 2000) ? o3 : o1;
    const o5 = (r === 3 && k > 2000) ? o4 : o1;
    check('e3 ' + tag, e3(a, o5), typeof o5.v === 'string' ? I32(B(String(a + 0x7fffffff) + o5.v)) : I32(B(a) + B(0x7fffffff) + B(o5.v)));
    check('e2 ' + tag, e2(a, oo), I32(B(a) + B(0x7fffffff) + B(oo.v | 0)));
    check('m1 ' + tag, m1(a, b), I32(B(a) * 3n + B(b)));
    check('p1 ' + tag, p1(a, k & 1), I32(B(a) + B(0x7fffffff) + B(k & 1)));
    check('p2 ' + tag, p2(a, k & 1), I32(B(a) + B(0x7fffffff) + 1n) + ((k & 1) ? 0.5 : a + 0x7fffffff));
  }
}
if (bad > 0) { console.log('FAILED', bad); throw new Error('opt-trunc-add: ' + bad + ' failures'); }
console.log('ok');
