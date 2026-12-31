// a truth test that meets a value its compiled code does not decide itself (a string or a BigInt after objects) leaves
// that code: an object the code had not allocated must be made there, for the code that runs on. Each function is hot
// with values the test decides, then gets the others; literalFromBigInt gets BigInts from the start, so its test is
// compiled without having seen an object.
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
const HOT = 3000;
const text = (a, b) => a + b;

// the rest of the literal is stored into the object
function literal(v) { for (let i = 0; i < 3; i++) {} return { ...(v && { r: 1 }), a: 1 }; }
function literalFromBigInt(v) { for (let i = 0; i < 3; i++) {} return { ...(v && { r: 1 }), a: 1 }; }
// its fields are read
function fields(v) {
  let s = 0;
  for (let i = 0; i < 50; i++) { const p = { x: i, y: 2 }; if (v) s += p.x; else s += p.y; }
  return s;
}
// two registers hold one object
function twoNames(v) {
  let s = 0;
  for (let i = 0; i < 50; i++) { const p = { x: i }, q = p; if (v) q.x += 1; s += p.x; }
  return s;
}
// the test is in a function compiled into its caller
function pick(v, p) { return v ? p.x : p.y; }
function inlined(v) {
  let s = 0;
  for (let i = 0; i < 50; i++) { const p = { x: i, y: 2 }; s += pick(v, p); }
  return s;
}

const object = {};
for (let k = 0; k < HOT; k++) {
  const v = k % 2 ? object : undefined;
  check('literal, object', JSON.stringify(literal(v)), v ? '{"r":1,"a":1}' : '{"a":1}');
  check('fields, object', fields(v), v ? 1225 : 100);
  check('twoNames, object', twoNames(v), v ? 1275 : 1225);
  check('inlined, object', inlined(v), v ? 1225 : 100);
}
for (let k = 0; k < HOT; k++) {
  // (the true ones first: the first exit then runs twoNames' store through one name and its read through the other)
  const v = k % 2 ? text('', '') : text('te', 'xt'), n = k % 2 ? 0n : 1n;
  check('literal, string', JSON.stringify(literal(v)), v ? '{"r":1,"a":1}' : '{"a":1}');
  check('literalFromBigInt', JSON.stringify(literalFromBigInt(n)), n ? '{"r":1,"a":1}' : '{"a":1}');
  check('fields, BigInt', fields(n), n ? 1225 : 100);
  check('twoNames, string', twoNames(v), v ? 1275 : 1225);
  check('inlined, BigInt', inlined(n), n ? 1225 : 100);
}
// an exit in a class's field initializer compiled into its caller: the initializer's closure is in a register that one
// of the objects before it had, and the code that runs on reads yes and no through it
(function () {
  let flag, yes = 'yes', no = 'no', made;
  class Tested { r = flag ? yes : no; }
  function tested() {
    let s = 0;
    for (let i = 0; i < 50; i++) {
      {
        const a = { x: i }, b = { x: i }, c = { x: i }, d = { x: i }, e = { x: i }, f = { x: i }, g = { x: i };
        const h = { x: i }, j = { x: i }, k = { x: i }, l = { x: i }, m = { x: i }, n = { x: i }, p = { x: i };
        s += a.x + b.x + c.x + d.x + e.x + f.x + g.x + h.x + j.x + k.x + l.x + m.x + n.x + p.x;
      }
      made = new Tested();
    }
    return s;
  }
  for (let k = 0; k < 400; k++) {
    flag = k % 2 ? object : undefined;
    check('tested', tested(), 17150); check('Tested, object', made.r, flag ? yes : no);
  }
  for (let k = 0; k < 400; k++) {
    flag = k % 2 ? 0n : 1n;
    check('tested', tested(), 17150); check('Tested, BigInt', made.r, flag ? yes : no);
  }
})();
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
