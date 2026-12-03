// generators made by compiled calls without running their prologue in the interpreter: this as the call binds it
// (sloppy undefined and null the global object, a primitive boxed; strict as it is; a method's receiver; through
// .call), the parameters (fewer and more arguments than parameters, unused ones), the generator's prototype from
// the function's prototype property (replaced, not an object, changed between calls), the generator not started
// yet (return and throw before the first next), defaults, rest and arguments (which keep their prologue), closures
// over the parameters, and many generators over fresh objects (nursery moves while one is made)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }
const G = globalThis;

function* sloppyThis() { yield this; }
function* strictThis() { 'use strict'; yield this; }
function* params(a, b, c) { yield a; yield b; yield c; }
function* unused(a, b) { yield 1; yield 2; }
function* defaults(a, b = a + 1) { yield a + b; }
function* rest(a, ...r) { yield a + r.length; }
function* args() { yield arguments.length; }
function* captures(a) { const f = () => a * 2; yield f(); a = 10; yield f(); }
function* arrowThis() { const f = () => this; yield f(); }
const obj = { v: 7, *m() { yield this.v; } };
Number.prototype.gen = function* () { yield typeof this; };
Number.prototype.genStrict = function* () { 'use strict'; yield typeof this; };

function first(g) { return g.next().value; }
function all(g) { const out = []; for (const v of g) out.push(v); return out.join(','); }
function round(r) {
  const out = [];
  out.push(first(sloppyThis()) === G, first(sloppyThis.call(null)) === G, first(sloppyThis.call(undefined)) === G);
  out.push(typeof first(sloppyThis.call(5)), first(strictThis()) === undefined, first(strictThis.call(5)));
  out.push(all(params(1, 2, 3)), all(params(1)), all(params(1, 2, 3, 4, 5)), all(unused(9, 9)));
  out.push(all(defaults(r)), all(defaults(1, 5)), all(rest(1, 2, 3)), all(args(1, 2)), all(captures(r)));
  out.push(first(arrowThis.call(obj)) === obj, first(obj.m()), first((5).gen()), first((5).genStrict()));
  return out.join('|');
}
function want(r) {
  return ['true', 'true', 'true', 'object', 'true', '5', '1,2,3', '1,,', '1,2,3', '1,2', String(r + r + 1), '6',
    '3', '2', (r * 2) + ',20', 'true', '7', 'object', 'number'].join('|');
}
for (let r = 0; r < 400; r++) { const got = round(r); if (got !== want(r)) { check('round ' + r, got, want(r)); break; } }

// the generator's prototype: the function's prototype property, replaced, not an object, changed between calls
{
  function* p() { yield 1; }
  const make = () => p();
  for (let i = 0; i < 300; i++) make();
  check('own prototype', Object.getPrototypeOf(make()), p.prototype);
  const custom = { tag: 'custom' };
  Object.setPrototypeOf(custom, Object.getPrototypeOf(p.prototype));
  p.prototype = custom;
  let ok = true;
  for (let i = 0; i < 300; i++) if (Object.getPrototypeOf(make()) !== custom) ok = false;
  check('replaced prototype', ok, true);
  check('replaced prototype steps', make().next().value, 1);
  p.prototype = 5;
  const intrinsic = Object.getPrototypeOf(function* () {}.prototype);
  check('not an object', Object.getPrototypeOf(make()), intrinsic);
  check('not an object steps', all(make()), '1');
  const protos = [{ a: 1 }, { a: 2 }];
  for (const q of protos) Object.setPrototypeOf(q, intrinsic);
  let s = 0;
  for (let i = 0; i < 300; i++) { p.prototype = protos[i % 2]; s += make().a; }
  check('changing prototypes', s, 450);
}

// not started yet: return and throw before the first next, and a second next after done
{
  function* fin() { try { yield 1; } finally { yield 2; } }
  const mk = () => fin();
  for (let i = 0; i < 300; i++) mk();
  const a = mk();
  check('return before start', JSON.stringify(a.return(5)), '{"value":5,"done":true}');
  check('next after return', JSON.stringify(a.next()), '{"done":true}');
  const b = mk();
  let msg = 'none';
  try { b.throw(new Error('t')); } catch (e) { msg = e.message; }
  check('throw before start', msg, 't');
  check('next after throw', b.next().done, true);
  const c = mk();
  check('started', c.next().value, 1);
  check('finally on return', c.return(3).value, 2);
}

// many generators over fresh objects
{
  function* over(o, k) { yield o.x + k; yield o.y.length; }
  const mk = (i) => over({ x: i, y: 'z'.repeat(i % 4) }, i);
  let s = 0;
  for (let i = 0; i < 30000; i++) for (const v of mk(i)) s += v;
  let w = 0;
  for (let i = 0; i < 30000; i++) w += 2 * i + (i % 4);
  check('many', s, w);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
