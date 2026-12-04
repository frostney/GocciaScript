// an optimized loop that allocates (a full nursery exits to the baseline, which collects) with enough values live
// across the allocation to use r14, then reads properties: the baseline code the exit jumps into reads r14 as the
// template's inline caches, so the exit loads them back
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }
function build(n, k) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, s = 0, last = null;
  for (let i = 0; i < n; i++) {
    const o = { x: i, y: a + b, z: k };
    a = (a + c) & 1023; b = (b + d) & 1023; c = (c + e) & 1023; d = (d + f) & 1023;
    e = (e + g) & 1023; f = (f + h) & 1023; g = (g + i) & 1023; h = (h + a) & 1023;
    s = (s + o.x + o.y + o.z + a + b + c + d + e + f + g + h) & 0xfffffff;
    last = o;
  }
  return s + (last === null ? 1 : 0);
}
function ref(n, k) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, s = 0, lx = 0;
  for (let i = 0; i < n; i++) {
    const y = a + b;
    a = (a + c) & 1023; b = (b + d) & 1023; c = (c + e) & 1023; d = (d + f) & 1023;
    e = (e + g) & 1023; f = (f + h) & 1023; g = (g + i) & 1023; h = (h + a) & 1023;
    s = (s + i + y + k + a + b + c + d + e + f + g + h) & 0xfffffff;
    lx = i;
  }
  return s + (n > 0 ? 0 : 1);
}
for (let r = 0; r < 40; r++) check('round ' + r, build(20000 + r, r), ref(20000 + r, r));
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
