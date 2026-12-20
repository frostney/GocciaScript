// Typed array accesses at one index run hot in optimized loops with other nodes between them, checked against plain
// arrays: arithmetic that keeps the index and address registers (adds, double math, conversions), a double's
// conversion to int past 2^63, NaN or an infinity (the conversion's slow path), and nodes that do use those
// registers between reads (a zero int product's -0 check, an int remainder, a shift by a variable count), each
// followed by arithmetic before the next read. (A compare's value written as a number, such as (a < b) + 0, takes
// the generic add, which keeps the loop from caching its views, so the compare here is a branch.)
let bad = 0, digest = 0, nchecks = 0;
function check(label, got, want) {
  // (NaN and the infinities each count as a fixed value, so the digest stays a number)
  digest += (got !== got ? 7 : got === 1 / 0 ? 11 : got === -1 / 0 ? 13 : got) * ((nchecks++ % 13) + 1);
  if (got !== want && !(got !== got && want !== want)) {
    bad++;
    if (bad < 10) console.log("bad " + label + " got " + String(got) + " want " + String(want));
  }
}
const N = 256;
const DIGEST = 5331392761854.959;

// doubles converted to int between reads: large ones (the slow path), NaN and infinities, ordinary ones
function convert(line, out, s, n) {
  let t = 0;
  for (let k = 0; k < n - 4; k++) {
    const a = line[k] * s + 1.5;
    const x = (line[k + 1] * 1e20) | 0;
    const b = line[k + 2] - a;
    const y = (line[k + 3] / s) | 0;
    out[k] = a + x;
    const z = ((line[k] - 0.5) * s) | 0;
    out[k + 1] = b + y + z;
    t += line[k + 3] + x + y + z;
  }
  return t;
}
// int nodes between reads of one int view: a product that is zero for some elements (its -0 check reads both
// operands), a remainder and a variable shift each followed by an add before the next read
function ints(v, w, m, n) {
  let t = 0;
  for (let i = 0; i < n - 3; i++) {
    const p = (v[i] * m) + 3;
    const q = v[i + 1] + p;
    const c = v[i] < m ? 2 : 1;
    const r = v[i + 2] + c;
    const d = ((v[i] % (m + 3)) + 1) | 0;
    const e = v[i + 1] + d;
    const f = ((v[i] << (m & 7)) + 2) | 0;
    w[i] = v[i + 2] + f;
    w[i + 1] = q + r + e;
    t = (t + q + r + e + f + v[i + 3]) | 0;
  }
  return t;
}

// the references, over plain arrays
function refConvert(line, out, s, n) {
  let t = 0;
  for (let k = 0; k < n - 4; k++) {
    const a = line[k] * s + 1.5;
    const x = (line[k + 1] * 1e20) | 0;
    const b = line[k + 2] - a;
    const y = (line[k + 3] / s) | 0;
    out[k] = a + x;
    const z = ((line[k] - 0.5) * s) | 0;
    out[k + 1] = b + y + z;
    t += line[k + 3] + x + y + z;
  }
  return t;
}
function refInts(v, w, m, n) {
  let t = 0;
  for (let i = 0; i < n - 3; i++) {
    const p = (v[i] * m) + 3;
    const q = v[i + 1] + p;
    const c = v[i] < m ? 2 : 1;
    const r = v[i + 2] + c;
    const d = ((v[i] % (m + 3)) + 1) | 0;
    const e = v[i + 1] + d;
    const f = ((v[i] << (m & 7)) + 2) | 0;
    w[i] = (v[i + 2] + f) | 0;
    w[i + 1] = (q + r + e) | 0;
    t = (t + q + r + e + f + v[i + 3]) | 0;
  }
  return t;
}

for (let round = 0; round < 60; round++) {
  const line = new Float64Array(N), lineRef = [];
  for (let k = 0; k < N; k++) {
    let x = ((k * 37 + round * 11) % 101) / 7 - 5;
    if (k % 17 === 3) x = x * 1e10;
    if (k % 29 === 5) x = 0 / 0;
    if (k % 31 === 7) x = (k & 1 ? 1 : -1) / 0;
    line[k] = x;
    lineRef.push(x);
  }
  const s = round % 4 === 0 ? 0 : 0.75 + round / 50;
  const out = new Float64Array(N), outRef = new Array(N).fill(0);
  check("convert " + round, convert(line, out, s, N), refConvert(lineRef, outRef, s, N));
  for (let k = 0; k < N; k += 7) check("convert out " + round + " " + k, out[k], outRef[k]);

  const v = new Int32Array(N), vRef = [];
  for (let i = 0; i < N; i++) {
    const x = i % 5 === 0 ? 0 : ((i * 2654435761 + round) % 1000) | 0;
    v[i] = x;
    vRef.push(x);
  }
  const m = round % 3 === 0 ? 0 : round % 9;
  const w = new Int32Array(N), wRef = new Array(N).fill(0);
  check("ints " + round, ints(v, w, m, N), refInts(vRef, wRef, m, N));
  for (let i = 0; i < N; i += 5) check("ints out " + round + " " + i, w[i], wRef[i]);
}
// the values themselves, as Node computes them (the references above run through the same compiler)
check("digest", digest, DIGEST);
console.log(bad === 0 ? "ok" : "FAILED " + bad);
