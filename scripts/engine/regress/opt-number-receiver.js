// a captured variable read back after a store, and a property read a second time, take the value that is already
// known without a read. When that is a number and the code after it uses it as an object, the number has to be put
// into the register which that code checks: else it finds the object an earlier pass of the loop left there (#3864,
// #3867)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
const number = { v: 1 }, string = { v: 's' }, object = { v: { x: 5 } }, array = { v: [5, 6] };
const integers = { v: new Int32Array([5, 6]) }, doubles = { v: new Float64Array([5, 6]) };

// a captured variable. (The reader has seen numbers alone, and each function's own code objects alone, so the loop
// is compiled for a number that it takes for an object)
let u;
const set = v => { u = v; };
function readsV(p) { return p.v; }
for (let k = 0; k < 400; k++) { let s = 0; for (let i = 0; i < 40; i++) s = s + readsV(number) | 0; }
function get(o, q, n) {
  let wrong = 0, r, s;
  for (let i = 0; i < n; i++) { u = readsV(o); r = u.x; if (r !== undefined) wrong++; u = q.v; s = u.x; }
  return wrong;
}
function length(o, q, n) {
  let wrong = 0, r, s;
  for (let i = 0; i < n; i++) { u = readsV(o); r = u.length; if (r !== undefined) wrong++; u = q.v; s = u.length; }
  return wrong;
}
function store(o, q, n) {
  let wrong = 0;
  for (let i = 0; i < n; i++) { u = readsV(o); u.x = -1; u = q.v; if (u.x === -1) wrong++; u.x = 5; }
  return wrong;
}
function element(o, q, n) {
  let wrong = 0, r, s;
  for (let i = 0; i < n; i++) { u = readsV(o); r = u[i & 1]; if (r !== undefined) wrong++; u = q.v; s = u[i & 1]; }
  return wrong;
}
function typedElement(o, q, n) {
  let wrong = 0, r, s;
  for (let i = 0; i < n; i++) { u = readsV(o); r = u[i & 1]; if (r !== undefined) wrong++; u = q.v; s = u[i & 1]; }
  return wrong;
}
function elementStore(o, q, n) {
  let wrong = 0;
  for (let i = 0; i < n; i++) { u = readsV(o); u[0] = -1; u = q.v; if (u[0] === -1) wrong++; u[0] = 5; }
  return wrong;
}
function typedElementStore(o, q, n) {
  let wrong = 0;
  for (let i = 0; i < n; i++) { u = readsV(o); u[0] = -1; u = q.v; if (u[0] === -1) wrong++; u[0] = 5; }
  return wrong;
}
for (const [f, q] of [[get, object], [length, array], [store, object], [element, array], [typedElement, integers],
  [elementStore, array], [typedElementStore, doubles]]) {
  for (let k = 0; k < 3; k++) f(q, q, 2);
  check('captured ' + f.name, f(number, q, 4000), 0);
}
// (a native function called at the loop's last pass, where the variable is a number)
function call(o, q, n) {
  let s;
  for (let i = 0; i < n; i++) { u = q.v; s = u(2.5); if (i === n - 1) { u = readsV(o); s = u(2.5); } }
  return s;
}
const floor = { v: Math.floor };
for (let k = 0; k < 3; k++) call(floor, floor, 2);
let called = 'no error';
try { call(number, floor, 4000); } catch (e) { called = e.name; }
check('captured call', called, 'TypeError');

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
// (a DataView's littleEndian: false in one object, a number in the other)
const view = new DataView(new ArrayBuffer(8));
view.setFloat64(0, 1.5, false);
const big = view.getFloat64(0, false);
function readsBig(p) { let w = 0, r, s; const q = p; r = view.getFloat64(0, p.v); if (r === big) w++; return w; }
function littleEndian(o, q, n) {
  let w = 0;
  for (let i = 0; i < n; i++) { const y = o.v; w += readsBig(o); const z = q.v; w += readsBig(q); }
  return w;
}
const no = { v: false };
for (let k = 0; k < 3; k++) littleEndian(no, no, 40);
for (let k = 0; k < 300; k++) check('little endian', littleEndian(number, no, 40), 40);

// (one way into a join has an object that was just read, the other a number: #3866)
function joined(o, c, n) {
  let p = o, r = 0;
  for (let i = 0; i < n; i++) { if (i < c) { p = o; r += p.x; } else p = i; r = p.x; }
  return r;
}
function joinedStore(o, c, n) {
  let p = o, r = 0;
  for (let i = 0; i < n; i++) { if (i < c) { p = o; r += p.x; } else p = i; p.x = i; }
  return o.x;
}
for (const f of [joined, joinedStore]) for (let k = 0; k < 600; k++) f({ x: 7 }, 40, 40);
for (let k = 0; k < 100; k++) {
  check('joined', joined({ x: 7 }, 20, 40), undefined);
  check('joined store', joinedStore({ x: 7 }, 20, 40), 19);
}
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
