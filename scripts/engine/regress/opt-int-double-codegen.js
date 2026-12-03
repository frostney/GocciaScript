// The optimizing tier's integer and double code: an integer op with a constant operand takes the immediate
// form (add, subtract, and, or, xor, multiply), a shift by a constant shifts by its low five bits (>>> 0 still
// deopts on 2^31 and up), int <-> double conversions read the operand's register, and an op without a guard
// reuses the register of an operand that dies at it. Results must match Node's for constants of every size,
// shifts by 0, 31, 32, 33 and -1, multiplies and adds that overflow (their deopt needs the operands intact),
// -0, double -> int32 of NaN, infinities and large values, and non-commutative double ops.
let bad = 0;
function ints(n) {
  let h = 0, s = 0;
  for (let i = 0; i < n; i++) {
    const a = (i * 2654435761) | 0;
    const r = a & 0xff, g = (a >> 8) & 0xff, b = (a >> 16) & 0xff, al = (a >>> 24) & 0xff;
    s = (s + r + g * 3 + b * -7 + al) | 0;
    h ^= (a << 0) ^ (a << 31) ^ (a >> 31) ^ (a >>> 31) ^ (a << 32) ^ (a >> 33) ^ (a >>> -1) ^ (a << -1);
    h = (h + (a | 0x7fffffff) + (a & -2147483648) + (a ^ -1) + (a ^ 123456789)) | 0;
    h = (h - 0x12345) | 0;
  }
  return h + ":" + s;
}
function ushr0(n) { let s = 0; for (let i = 0; i < n; i++) { const v = (i - (n >> 1)) | 0; s += (v >>> 0) + (v >>> 1) + (v >>> 31); } return s; }
function mulc(n) { let s = 0; for (let i = 0; i < n; i++) { const v = i * 100003 * 3 + i * -5; s += v; } return s; }
function mulover(n) { let s = 0; for (let i = 0; i < n; i++) { const v = (i + 1000) * 3; const w = v * 1000003; s += w > 1e9 ? 1 : w; } return s; }
function addc(n) { let s = 0, t = 2147483000; for (let i = 0; i < n; i++) { t = t + 7; s += t - 2147483600; } return s; }
function negz(n) { let s = 0; for (let i = 0; i < n; i++) { const z = (i % 3 - 1) * 0; s += 1 / (z * -1 + 0) > 0 ? 1 : -1; } return s; }
function dbl(n, c0, c1, c4, c5) {
  let p1 = 0.5, p2 = 0.25, out = 0;
  for (let i = 0; i < n; i++) {
    const x = (i & 255);
    const y = x * c0 + p1 * c1 + p2 * c4 - c5 * x;   // mixed int->double, dying operands
    const q = (y - p1) / (p2 + 1.5);                     // non-commutative ops
    const r = c5 - q;                                    // constant-first-like order
    p2 = p1; p1 = r / 3;
    out += (q | 0) + (r * 1e6 | 0) + (y >>> 0) % 7 + (-y | 0);
  }
  return out + ":" + p1 + ":" + p2;
}
function d2i(n) { let s = 0; const vals = [NaN, Infinity, -Infinity, 2 ** 31, -(2 ** 31) - 1, 4294967296.5, -0.9, 1e300, 123.9]; for (let i = 0; i < n; i++) { s = (s + (vals[i % 9] * 1.0 | 0) + (vals[i % 9] >>> 0)) | 0; } return s; }
function notneg(n) { let s = 0, d = 0.5; for (let i = 0; i < n; i++) { s = (s + ~i + ~(i * 3)) | 0; d = -d * 1.0001 - (-i); } return s + ":" + d; }
const out = [];
const K = 77;
function subc(n) { let s = 0; for (let i = 0; i < n; i++) { const a = (i * 7) | 0; s = (s + (a - 0x7fffff) + (a - K) + (a - 2147483647) + (a - 128) + (a - (-5))) | 0; } return s; }
function subeq(n) { let s = 0; for (let i = 0; i < n; i++) { let b = i | 0; b -= 300000; s = (s ^ b) | 0; } return s; }
for (let r = 0; r < 3; r++) {
  out.push(ints(20000), ushr0(20000), mulc(20000), mulover(20000), addc(5000), negz(3000), dbl(20000, 0.3, -0.7, 1.9, 0.05), d2i(20000), notneg(20000), subc(5000), subeq(5000));
}

const got = out.join("\n");
const want = "-1548427161:-5091978\n64424509430000\n59997799960000\n20000\n84517500\n3000\n-198935930893:-1.3789531043025791:-0.4508401328250912\n542168\n-800000000:10004.791103262463\n1443055460\n0\n-1548427161:-5091978\n64424509430000\n59997799960000\n20000\n84517500\n3000\n-198935930893:-1.3789531043025791:-0.4508401328250912\n542168\n-800000000:10004.791103262463\n1443055460\n0\n-1548427161:-5091978\n64424509430000\n59997799960000\n20000\n84517500\n3000\n-198935930893:-1.3789531043025791:-0.4508401328250912\n542168\n-800000000:10004.791103262463\n1443055460\n0";
if (got !== want) { bad++; console.log("FAIL", JSON.stringify(got)); }
console.log(bad === 0 ? "ok" : "FAILED " + bad);
