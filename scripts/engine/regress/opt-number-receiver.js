// a captured variable read back after a store, and a property read a second time, take the value that is already
// known without a read. When that is a number and the code after it uses it as an object, the number has to be put
// into the register which that code checks: else it finds the object an earlier pass of the loop left there (#3864)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
function captured(kind) {
  let u;
  const set = v => { u = v; };
  if (kind === 'get') return function get(o, q, n) {
    let wrong = 0, r, s;
    for (let i = 0; i < n; i++) { u = o.v; r = u.x; if (r !== undefined) wrong++; u = q.v; s = u.x; }
    return wrong;
  };
  if (kind === 'length') return function length(o, q, n) {
    let wrong = 0, r, s;
    for (let i = 0; i < n; i++) { u = o.v; r = u.length; if (r !== undefined) wrong++; u = q.v; s = u.length; }
    return wrong;
  };
  return function element(o, q, n) {
    let wrong = 0, r, s;
    for (let i = 0; i < n; i++) { u = o.v; r = u[i & 1]; if (r !== undefined) wrong++; u = q.v; s = u[i & 1]; }
    return wrong;
  };
}
const number = { v: 1 }, string = { v: 's' }, object = { v: { x: 5 } }, array = { v: [5, 6] };
for (const [kind, value] of [['get', object], ['length', array], ['element', array]]) {
  const run = captured(kind);
  for (let k = 0; k < 3; k++) run(value, value, 2);
  for (let k = 0; k < 400; k++) check('captured ' + kind, run(number, value, 40), 0);
}

// (the shared function's read sees numbers and strings first, so its feedback promises no number)
function getX(p) { return p.v.x; }
function getLength(p) { return p.v.length; }
function setX(p, x) { p.v.x = x; }
function hot(f, p, n) { for (let i = 0; i < n; i++) f(p, 5); }
function reusedGet(o, q, n) {
  let wrong = 0, r, s;
  for (let i = 0; i < n; i++) { const y = o.v; r = getX(o); if (r !== undefined) wrong++; s = getX(q); }
  return wrong;
}
function reusedLength(o, q, n) {
  let wrong = 0, r, s;
  for (let i = 0; i < n; i++) { const y = o.v; r = getLength(o); if (r !== undefined) wrong++; s = getLength(q); }
  return wrong;
}
// (a store to a number's property does nothing in sloppy code)
function reusedStore(o, q, n) {
  let wrong = 0;
  for (let i = 0; i < n; i++) { const y = o.v; setX(o, -1); if (q.v.x === -1) wrong++; setX(q, 5); }
  return wrong;
}
function warm(f, value) {
  for (let k = 0; k < 400; k++) hot(f, number, 40);
  for (let k = 0; k < 400; k++) hot(f, string, 40);
  for (let k = 0; k < 3; k++) f(value, 5);
}
warm(getX, object);
warm(getLength, array);
warm(setX, object);
for (let k = 0; k < 400; k++) check('reused get', reusedGet(number, object, 40), 0);
for (let k = 0; k < 400; k++) check('reused length', reusedLength(number, array, 40), 0);
for (let k = 0; k < 400; k++) check('reused store', reusedStore(number, object, 40), 0);
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
