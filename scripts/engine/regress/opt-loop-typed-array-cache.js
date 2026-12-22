// typed arrays read and written in inner loops whose outer loop allocates (a new view per outer iteration, a
// generator that yields it): the inner loop caches the view's length and bytes on each way into it. Views of
// another kind, a plain array, a detached buffer and a length-tracking view in its place, a view reassigned inside
// the inner loop, two views at once, and indexes past the end
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// a generator that fills a new view each step (sync-fs's randomFileContents)
function* views(kind) {
  let counter = 1;
  while (true) {
    const n = (counter * 37) % 301;
    counter++;
    const v = new kind(n);
    for (let i = 0; i < n; ++i) v[i] = (i + counter) % 256;
    yield v;
  }
}
function sumView(v) { let s = 0; for (let i = 0; i < v.length; i++) s = s + v[i] * (i % 7 + 1); return s; }
function wantView(counter, n, wrap) { let s = 0; for (let i = 0; i < n; i++) s = s + wrap((i + counter) % 256) * (i % 7 + 1); return s; }
for (const [name, kind, wrap] of [['u8', Uint8Array, x => x & 255], ['i8', Int8Array, x => (x << 24) >> 24],
  ['u16', Uint16Array, x => x], ['f64', Float64Array, x => x]]) {
  let c = 1;
  let k = 0;
  for (const v of views(kind)) {
    c++;
    check(name + ' step ' + k, sumView(v), wantView(c, (c - 1) * 37 % 301, wrap));
    if (++k === 400) break;
  }
}

// one inner loop per case (each its own feedback), its view a Uint8Array while the loop warms up, then from round
// 250 on another kind, a plain array, a shorter view, a detached one or a length-tracking one
function fillWant(rounds, late) {
  const out = [];
  for (let r = 0; r < rounds; r++) out.push(r < 250 ? r + (r & 255) + ((189 + r) & 255) + ((51 + r) & 255) : late(r));
  return out.join(',');
}
function viewsThen(late) {
  const vs = [];
  for (let r = 0; r < 300; r++) vs.push(r < 250 ? new Uint8Array(64) : late());
  return vs;
}
function fillI16(vs) {
  const out = [];
  for (let r = 0; r < vs.length; r++) {
    const v = vs[r];
    const box = { r };
    for (let i = 0; i < 64; i++) v[i] = i * 3 + r;
    out.push(box.r + v[0] + v[63] + v[17]);
  }
  return out.join(',');
}
check('fill i16', fillI16(viewsThen(() => new Int16Array(64))), fillWant(300, r => r + r + 189 + r + 51 + r));
function fillI8(vs) {
  const out = [];
  for (let r = 0; r < vs.length; r++) {
    const v = vs[r];
    const box = { r };
    for (let i = 0; i < 64; i++) v[i] = i * 3 + r;
    out.push(box.r + v[0] + v[63] + v[17]);
  }
  return out.join(',');
}
check('fill i8', fillI8(viewsThen(() => new Int8Array(64))),
  fillWant(300, r => r + ((r << 24) >> 24) + (((189 + r) << 24) >> 24) + (((51 + r) << 24) >> 24)));
function fillF64(vs) {
  const out = [];
  for (let r = 0; r < vs.length; r++) {
    const v = vs[r];
    const box = { r };
    for (let i = 0; i < 64; i++) v[i] = i * 3 + r;
    out.push(box.r + v[0] + v[63] + v[17]);
  }
  return out.join(',');
}
check('fill f64', fillF64(viewsThen(() => new Float64Array(64))), fillWant(300, r => r + r + 189 + r + 51 + r));
function fillArray(vs) {
  const out = [];
  for (let r = 0; r < vs.length; r++) {
    const v = vs[r];
    const box = { r };
    for (let i = 0; i < 64; i++) v[i] = i * 3 + r;
    out.push(box.r + v[0] + v[63] + v[17]);
  }
  return out.join(',');
}
check('fill array', fillArray(viewsThen(() => [])), fillWant(300, r => r + r + 189 + r + 51 + r));
function fillShort(vs) {
  const out = [];
  for (let r = 0; r < vs.length; r++) {
    const v = vs[r];
    const box = { r };
    for (let i = 0; i < 64; i++) v[i] = i * 3 + r;
    out.push(box.r + v[0] + v[63] + v[17]);
  }
  return out.join(',');
}
check('fill short', fillShort(viewsThen(() => new Uint8Array(20))), fillWant(300, r => NaN));
if (typeof ArrayBuffer.prototype.transfer === 'function') {
  const kept = [];
  const vs = viewsThen(() => { const b = new ArrayBuffer(64); const v = new Uint8Array(b); kept.push(b.transfer()); return v; });
  function fillDetached(vs) {
    const out = [];
    for (let r = 0; r < vs.length; r++) {
      const v = vs[r];
      const box = { r };
      for (let i = 0; i < 64; i++) v[i] = i * 3 + r;
      out.push(box.r + v[0] + v[63] + v[17]);
    }
    return out.join(',');
  }
  check('fill detached', fillDetached(vs), fillWant(300, r => NaN));
}
let resizable = false;
try { resizable = new ArrayBuffer(8, { maxByteLength: 16 }).resizable === true; } catch (e) { resizable = false; }
if (resizable) {
  const vs = viewsThen(() => new Uint8Array(new ArrayBuffer(64, { maxByteLength: 128 })));
  function fillTracking(vs) {
    const out = [];
    for (let r = 0; r < vs.length; r++) {
      const v = vs[r];
      const box = { r };
      for (let i = 0; i < 64; i++) v[i] = i * 3 + r;
      out.push(box.r + v[0] + v[63] + v[17]);
    }
    return out.join(',');
  }
  check('fill length-tracking', fillTracking(vs), fillWant(300, r => r + (r & 255) + ((189 + r) & 255) + ((51 + r) & 255)));
}

// the view reassigned inside the inner loop: the second half goes to the other view
function split(rounds) {
  let s = 0;
  for (let r = 0; r < rounds; r++) {
    const a = new Uint8Array(32);
    const b = new Uint8Array(32);
    const o = { r };
    let v = a;
    for (let i = 0; i < 32; i++) { if (i === 16) v = b; v[i] = i + o.r; }
    s = s + a[3] + a[20] * 2 + b[3] * 3 + b[20] * 5;
  }
  return s;
}
let splitWant = 0;
for (let r = 0; r < 2000; r++) splitWant = splitWant + ((3 + r) & 255) + 0 + 0 + ((20 + r) & 255) * 5;
check('split', split(2000), splitWant);

// the view swapped on every iteration of the inner loop: even indexes go to one view, odd ones to the other
function alternate(rounds) {
  let s = 0;
  for (let r = 0; r < rounds; r++) {
    const a = new Uint8Array(40);
    const b = new Uint8Array(40);
    const o = { r };
    let v = a;
    for (let i = 0; i < 40; i++) { v[i] = i + o.r; v = v === a ? b : a; }
    s = s + a[4] + a[5] * 2 + b[4] * 3 + b[5] * 5;
  }
  return s;
}
let alternateWant = 0;
for (let r = 0; r < 2000; r++) alternateWant = alternateWant + ((4 + r) & 255) + ((5 + r) & 255) * 5;
check('alternate', alternate(2000), alternateWant);

// two views in one loop, swapped each outer iteration
function pingpong(rounds) {
  let src = new Int32Array(50);
  let dst = new Int32Array(50);
  for (let i = 0; i < 50; i++) src[i] = i;
  for (let r = 0; r < rounds; r++) {
    const o = { r };
    for (let i = 0; i < 50; i++) dst[i] = src[(i + 1) % 50] + o.r;
    const t = src; src = dst; dst = t;
  }
  let s = 0;
  for (let i = 0; i < 50; i++) s = s + src[i] * (i + 1);
  return s;
}
function pingpongWant(rounds) {
  let src = [];
  for (let i = 0; i < 50; i++) src.push(i);
  for (let r = 0; r < rounds; r++) { const d = []; for (let i = 0; i < 50; i++) d.push(src[(i + 1) % 50] + r); src = d; }
  let s = 0;
  for (let i = 0; i < 50; i++) s = s + src[i] * (i + 1);
  return s;
}
check('pingpong', pingpong(400), pingpongWant(400));

// reads past the end (undefined), the loop's view from an outer loop that allocates
function overrun(rounds) {
  let u = 0; let s = 0;
  for (let r = 0; r < rounds; r++) {
    const v = new Uint16Array(10 + (r % 5));
    const o = { r };
    for (let i = 0; i < v.length; i++) v[i] = i + o.r;
    for (let i = 0; i <= 12; i++) { const x = v[i]; if (x === undefined) u++; else s = s + x; }
  }
  return u + ':' + s;
}
let ou = 0; let os = 0;
for (let r = 0; r < 300; r++) { const n = 10 + (r % 5); for (let i = 0; i <= 12; i++) { if (i >= n) ou++; else os = os + i + r; } }
check('overrun', overrun(300), ou + ':' + os);

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
