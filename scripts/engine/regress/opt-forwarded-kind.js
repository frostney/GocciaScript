// a captured variable read back after a store takes the stored value without a read. The code after it was compiled
// for the type that instruction saw before, so a value of another type has to be checked there like any other: a
// double is no index, and unary plus makes a number of a boolean (#3867)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
let u;
const set = v => { u = v; };
function read(a, m) { let s; for (let i = 0; i < 8; i++) { u = i * 0.5 * m; s = a[u]; } return s; }
function readNext(a, m) { let s; for (let i = 0; i < 7; i++) { u = i * 0.5 * m; s = a[u + 1]; } return s; }
function write(a, m) { for (let i = 0; i < 8; i++) { u = i * 0.5 * m; a[u] = i; } return a.join(); }
function store(a, v) { for (let i = 0; i < 8; i++) { u = v > 1 ? i * 0.5 : i > 2; a[i] = u; } return a.join(); }
function plus(n) { let s; for (let i = 0; i < n; i++) { u = i > 2; s = +u; } return s; }
function sum(n) { let s = 0; for (let i = 0; i < n; i++) { u = i > 2; const v = u; s = s + v; } return s; }
function less(n) { let s = 0; for (let i = 0; i < n; i++) { u = i > 2; if (u < 1) s++; } return s; }
function round(n) { let s = 0; for (let i = 0; i < n; i++) { u = i > 2; s += Math.floor(u); } return s; }
const array = [10, 11, 12, 13, 14, 15, 16, 17], make = [n => new Float64Array(n), n => new Int32Array(n), n => Array(n).fill(0)];
// (what a register was taken for ends when other code writes it, here a read that the loop leaves to the baseline, and
// a number shared by two registers is of the kind each one's code expects: the product is past 32 bits and no index)
function rewritten(o, y, n) {
  let wrong = 0, t;
  for (let i = 0; i < n; i++) { u = i; t = u; t = o[i & 7].v; const w = t & 1; if (array[t * y] !== undefined) wrong++; }
  return wrong;
}
const doubles = new Float64Array(2);
function shared(o, y, n) {
  let wrong = 0, d = 0;
  for (let i = 0; i < n; i++) { const w = o[i & 7].v, t = w; d += w * 1.5; doubles[0] = t; if (array[t * y] !== undefined) wrong++; }
  return wrong;
}
const shapes = v => [{ v }, { a: 1, v }, { b: 1, v }, { c: 1, v }, { d: 1, v }, { e: 1, v }, { f: 1, v }, { g: 1, v }];
const ones = shapes(1), large = shapes(65536);
for (const [f, y] of [[rewritten, 1.5], [shared, 9]]) {
  for (let k = 0; k < 5; k++) f(ones, y, 4);
  for (let k = 0; k < 3; k++) f(ones, y === 9 ? 9 : 1, 300);
  for (let k = 0; k < 30; k++) check(f.name, f(large, 65536, 300), 0);
}
// (functions of their own: once compiled for an index that can be a double, a loop checks it)
for (let k = 0; k < 3000; k++) {
  check('read', read(array, 2), 17);
  check('read next', readNext(array, 2), 17);
  for (const m of make) write(m(8), 2);
  check('store', store(make[1](8), 2), '0,0,1,1,2,2,3,3');
  check('plus', plus(8), 1);
  check('sum', sum(8), 5);
  check('less', less(8), 3);
  check('round', round(8), 5);
}
for (let k = 0; k < 40; k++) {
  check('read a double', read(array, 1), undefined);
  check('read next to a double', readNext(array, 1), 14);
  check('write a double', write(make[0](8), 1), '0,2,4,6,0,0,0,0');
  check('write a double, integers', write(make[1](8), 1), '0,2,4,6,0,0,0,0');
  check('write a double, array', write(make[2](8), 1), '0,2,4,6,0,0,0,0');
  check('store a boolean', store(make[1](8), 0), '0,0,0,1,1,1,1,1');
}
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
