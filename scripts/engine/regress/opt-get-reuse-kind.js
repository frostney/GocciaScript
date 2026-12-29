// a property read that takes an earlier read's value has no guard of its own: it may take only a value of the kind
// that the code after it was compiled for, or a typeof folded for that kind goes the wrong way (#3864)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
function typeofValue(o, n) {
  let r = 0;
  for (let i = 0; i < n; i++) { const y = o.v; if (typeof o.v === 'string') r += 100; r += 1; }
  return r;
}
function adds(o, n) {
  let r = 0;
  for (let i = 0; i < n; i++) { const y = o.v; r = o.v + 1; }
  return r;
}
function isUndefined(o, n) {
  let r = 0;
  for (let i = 0; i < n; i++) { const y = o.v; if (o.v === undefined) r += 100; r += 1; }
  return r;
}
const number = { v: 1 }, double = { v: 1.5 }, string = { v: 's' }, none = { v: undefined };
for (let j = 0; j < 8; j++) {
  for (let k = 0; k < 400; k++) { typeofValue(number, 20); adds(number, 20); isUndefined(number, 20); }
  check('typeof', typeofValue(string, 20), 2020);
  check('typeof of a double', typeofValue(double, 20), 20);
  check('adds', adds(string, 20), 's1');
  check('adds a double', adds(double, 20), 2.5);
  check('undefined', isUndefined(none, 20), 2020);
}
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
