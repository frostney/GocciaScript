// Typed array accesses run hot in optimized loops, checked against plain arrays: float32 elements read into doubles
// (kept in registers and spilled under pressure), doubles and constants stored into float32 elements, ints spilled
// and converted to doubles, and runs of accesses next to each other that share an index and a view, or differ in
// the index (i and j), the view (two arrays) or the offset (i, i + 1, ...), stores and loads interleaved.
let bad = 0, digest = 0, nchecks = 0;
function check(label, got, want) {
  digest += got * ((nchecks++ % 13) + 1);
  if (got !== want && !(got !== got && want !== want)) {
    bad++;
    if (bad < 10) console.log("bad " + label + " got " + String(got) + " want " + String(want));
  }
}
const N = 512;
const DIGEST = -795717144543.9742;
function fill(a, seed) { for (let i = 0; i < a.length; i++) a[i] = Math.fround(((i * 7 + seed) % 97) / 8 - 3); }

// four channels (as gaussian-blur's line pass): a recurrence over many live doubles, stored as float32 runs
function channels(src, out, c0, c1, c2, c3, n) {
  let p0 = 0, p1 = 0, p2 = 0, p3 = 0, q0 = 0, q1 = 0, q2 = 0, q3 = 0, s0 = 0, s1 = 0, s2 = 0, s3 = 0;
  let k = 0;
  for (let i = 0; i < n; i++) {
    const v = src[i] | 0;
    const a = v & 0xff, b = (v >> 8) & 0xff, c = (v >> 16) & 0xff, d = (v >> 24) & 0xff;
    const n0 = a * c0 + s0 * c1 + p0 * c2 + q0 * c3;
    const n1 = b * c0 + s1 * c1 + p1 * c2 + q1 * c3;
    const n2 = c * c0 + s2 * c1 + p2 * c2 + q2 * c3;
    const n3 = d * c0 + s3 * c1 + p3 * c2 + q3 * c3;
    q0 = p0; q1 = p1; q2 = p2; q3 = p3;
    p0 = n0; p1 = n1; p2 = n2; p3 = n3;
    s0 = a; s1 = b; s2 = c; s3 = d;
    out[k] = p0; out[k + 1] = p1; out[k + 2] = p2; out[k + 3] = p3;
    k += 4;
  }
  return s0 + s1 * 2 + s2 * 3 + s3 * 4;
}
// the reverse pass: float32 runs read back, added, truncated and packed into an int array
function pack(line, dst, c0, c1, n) {
  let k = n * 4 - 4, a0 = 0, a1 = 0, a2 = 0, a3 = 0, b0 = 0, b1 = 0, b2 = 0, b3 = 0;
  for (let j = n - 1; j >= 0; j--) {
    const r = a0 * c0 + b0 * c1, g = a1 * c0 + b1 * c1, b = a2 * c0 + b2 * c1, w = a3 * c0 + b3 * c1;
    const x = (line[k] + r) & 0xff, y = (line[k + 1] + g) & 0xff, z = (line[k + 2] + b) & 0xff, u = (line[k + 3] + w) & 0xff;
    dst[j] = x | (y << 8) | (z << 16) | (u << 24);
    b0 = a0; b1 = a1; b2 = a2; b3 = a3;
    a0 = x; a1 = y; a2 = z; a3 = u;
    k -= 4;
  }
}
// neighbouring accesses that must not share an address: two views at one index, one view at two indices,
// loads after stores at the same index, a constant store, a float64 view and an int view in the same run
function mixed(f, g, d, ints, j, n) {
  let t = 0;
  for (let i = 0; i < n - 1; i++) {
    f[i] = g[i] * 2;
    g[i] = f[i + 1] + 0.25;
    t += f[i] + g[i];
    f[i + 1] = 0.5;
    t += f[j] - g[j];
    d[i] = f[i] / 3;
    d[i + 1] = d[i] + g[i];
    ints[i] = (ints[i + 1] + i) | 0;
    t += d[i + 1] + ints[i];
    // a variable shift (its count in cl) and an int remainder (idiv's rdx) between reads of one view at one index
    t += g[i] + ((i << (j & 7)) | 0) + g[i + 1] + ((i * 7) % (j + 2)) + g[i + 1] * g[i];
  }
  return t;
}
// many ints alive across a loop (spilled), each converted to a double
function spilled(arr, m, n) {
  let i0 = 1, i1 = 2, i2 = 3, i3 = 4, i4 = 5, i5 = 6, i6 = 7, i7 = 8, i8 = 9, i9 = 10, i10 = 11, i11 = 12;
  let acc = 0;
  for (let i = 0; i < n; i++) {
    const v = arr[i] | 0;
    i0 = (i0 + v) & 1023; i1 = (i1 ^ v) & 1023; i2 = (i2 + i0) & 1023; i3 = (i3 + i1) & 1023;
    i4 = (i4 + i2 * 3) & 1023; i5 = (i5 + i3) & 1023; i6 = (i6 ^ i4) & 1023; i7 = (i7 + i5) & 1023;
    i8 = (i8 + i6) & 1023; i9 = (i9 + i7) & 1023; i10 = (i10 ^ i8) & 1023; i11 = (i11 + i9) & 1023;
    acc += i0 * m + i1 * 0.5 + i2 * 0.25 + i3 * m + i4 / 8 + i5 * m + i6 * 1.5 + i7 + i8 * m + i9 / 3 + i10 * m + i11;
  }
  return acc;
}

// eighteen doubles alive across the loop (more than the registers hold), each stored into a float32 element
function many(src, out, c, n) {
  let a0 = 0, a1 = 0, a2 = 0, a3 = 0, a4 = 0, a5 = 0, a6 = 0, a7 = 0, a8 = 0;
  let b0 = 0, b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0, b6 = 0, b7 = 0, b8 = 0;
  for (let i = 0; i < n; i++) {
    const v = src[i] & 255;
    a0 = a0 * c + v; a1 = a1 * c + v * 2; a2 = a2 * c + v * 3; a3 = a3 * c + v * 4; a4 = a4 * c + v * 5;
    a5 = a5 * c + v * 6; a6 = a6 * c + v * 7; a7 = a7 * c + v * 8; a8 = a8 * c + v * 9;
    b0 = b0 * c - v; b1 = b1 * c - v * 2; b2 = b2 * c - v * 3; b3 = b3 * c - v * 4; b4 = b4 * c - v * 5;
    b5 = b5 * c - v * 6; b6 = b6 * c - v * 7; b7 = b7 * c - v * 8; b8 = b8 * c - v * 9;
    const k = i * 18;
    out[k] = a0; out[k + 1] = a1; out[k + 2] = a2; out[k + 3] = a3; out[k + 4] = a4; out[k + 5] = a5;
    out[k + 6] = a6; out[k + 7] = a7; out[k + 8] = a8; out[k + 9] = b0; out[k + 10] = b1; out[k + 11] = b2;
    out[k + 12] = b3; out[k + 13] = b4; out[k + 14] = b5; out[k + 15] = b6; out[k + 16] = b7; out[k + 17] = b8;
  }
  return a0 + b8;
}
function refMany(src, out, c, n) {
  const a = new Array(18).fill(0);
  for (let i = 0; i < n; i++) {
    const v = src[i] & 255;
    for (let m = 0; m < 9; m++) a[m] = a[m] * c + v * (m + 1);
    for (let m = 0; m < 9; m++) a[9 + m] = a[9 + m] * c - v * (m + 1);
    for (let m = 0; m < 18; m++) f32Store(out, i * 18 + m, a[m]);
  }
  return a[0] + a[17];
}

// the references, over plain arrays (float32 rounding by Math.fround)
function f32Store(arr, k, v) { arr[k] = Math.fround(v); }
function refChannels(src, out, c0, c1, c2, c3) {
  let p = [0, 0, 0, 0], q = [0, 0, 0, 0], s = [0, 0, 0, 0], k = 0;
  for (let i = 0; i < src.length; i++) {
    const v = src[i] | 0;
    const ch = [v & 0xff, (v >> 8) & 0xff, (v >> 16) & 0xff, (v >> 24) & 0xff];
    const n = [0, 1, 2, 3].map(c => ch[c] * c0 + s[c] * c1 + p[c] * c2 + q[c] * c3);
    q = p; p = n; s = ch;
    for (let c = 0; c < 4; c++) f32Store(out, k + c, p[c]);
    k += 4;
  }
  return s[0] + s[1] * 2 + s[2] * 3 + s[3] * 4;
}
function refPack(line, dst, c0, c1) {
  let k = line.length - 4, a = [0, 0, 0, 0], b = [0, 0, 0, 0];
  for (let j = dst.length - 1; j >= 0; j--) {
    const x = [0, 1, 2, 3].map(c => (line[k + c] + (a[c] * c0 + b[c] * c1)) & 0xff);
    dst[j] = (x[0] | (x[1] << 8) | (x[2] << 16) | (x[3] << 24)) | 0;
    b = a; a = x;
    k -= 4;
  }
}
function refMixed(f, g, d, ints, j) {
  let t = 0;
  for (let i = 0; i < f.length - 1; i++) {
    f32Store(f, i, g[i] * 2);
    f32Store(g, i, f[i + 1] + 0.25);
    t += f[i] + g[i];
    f32Store(f, i + 1, 0.5);
    t += f[j] - g[j];
    d[i] = f[i] / 3;
    d[i + 1] = d[i] + g[i];
    ints[i] = (ints[i + 1] + i) | 0;
    t += d[i + 1] + ints[i];
    // a variable shift (its count in cl) and an int remainder (idiv's rdx) between reads of one view at one index
    t += g[i] + ((i << (j & 7)) | 0) + g[i + 1] + ((i * 7) % (j + 2)) + g[i + 1] * g[i];
  }
  return t;
}

const src = new Int32Array(N), srcRef = [];
for (let i = 0; i < N; i++) { src[i] = (i * 2654435761) | 0; srcRef.push(src[i]); }
for (let round = 0; round < 60; round++) {
  const c0 = 0.25 + round / 100, c1 = 0.5 - round / 300, c2 = 0.125, c3 = -0.0625 + round / 1000;
  const out = new Float32Array(N * 4), outRef = new Array(N * 4).fill(0);
  check("channels sum " + round, channels(src, out, c0, c1, c2, c3, N), refChannels(srcRef, outRef, c0, c1, c2, c3));
  for (let i = 0; i < out.length; i += 61) check("channels out " + round + " " + i, out[i], outRef[i]);
  const dst = new Int32Array(N), dstRef = new Array(N).fill(0);
  pack(out, dst, c0, c1, N);
  refPack(outRef, dstRef, c0, c1);
  for (let i = 0; i < N; i += 37) check("pack " + round + " " + i, dst[i], dstRef[i]);

  const f = new Float32Array(64), g = new Float32Array(64), d = new Float64Array(64), ints = new Int32Array(64);
  const fr = [], gr = [], dr = new Array(64).fill(0), ir = new Array(64).fill(0);
  fill(f, round); fill(g, round + 5);
  for (let i = 0; i < 64; i++) { fr.push(f[i]); gr.push(g[i]); ints[i] = i * round; ir[i] = i * round; }
  const j = round % 63;
  check("mixed " + round, mixed(f, g, d, ints, j, 64), refMixed(fr, gr, dr, ir, j));
  for (let i = 0; i < 64; i += 5) {
    check("mixed f " + round + " " + i, f[i], fr[i]);
    check("mixed g " + round + " " + i, g[i], gr[i]);
    check("mixed d " + round + " " + i, d[i], dr[i]);
    check("mixed ints " + round + " " + i, ints[i], ir[i]);
  }
  const m = round % 3 === 0 ? 2 : 0.75;
  const want = (() => {
    let i0 = 1, i1 = 2, i2 = 3, i3 = 4, i4 = 5, i5 = 6, i6 = 7, i7 = 8, i8 = 9, i9 = 10, i10 = 11, i11 = 12, acc = 0;
    for (let i = 0; i < N; i++) {
      const v = srcRef[i] | 0;
      i0 = (i0 + v) & 1023; i1 = (i1 ^ v) & 1023; i2 = (i2 + i0) & 1023; i3 = (i3 + i1) & 1023;
      i4 = (i4 + i2 * 3) & 1023; i5 = (i5 + i3) & 1023; i6 = (i6 ^ i4) & 1023; i7 = (i7 + i5) & 1023;
      i8 = (i8 + i6) & 1023; i9 = (i9 + i7) & 1023; i10 = (i10 ^ i8) & 1023; i11 = (i11 + i9) & 1023;
      acc += i0 * m + i1 * 0.5 + i2 * 0.25 + i3 * m + i4 / 8 + i5 * m + i6 * 1.5 + i7 + i8 * m + i9 / 3 + i10 * m + i11;
    }
    return acc;
  })();
  check("spilled " + round, spilled(src, m, N), want);
  const mo = new Float32Array(N * 18), moRef = new Array(N * 18).fill(0), mc = 0.5 + round / 200;
  check("many " + round, many(src, mo, mc, N), refMany(srcRef, moRef, mc, N));
  for (let i = 0; i < mo.length; i += 53) check("many out " + round + " " + i, mo[i], moRef[i]);
}
// the values themselves, as Node computes them (the references above run through the same compiler)
check("digest", digest, DIGEST);
console.log(bad === 0 ? "ok" : "FAILED " + bad);
