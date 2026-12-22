// Array.prototype.push of one value called from compiled code, which the call stub appends inline: arrays with
// room and at their capacity, new elements (objects) into an old array across collections (the write barrier),
// the new length returned, and every array the inline append must leave to the native: frozen, sealed,
// non-extensible, a read-only length, a subclass, an index setter or element on Array.prototype or
// Object.prototype, an array-like receiver, a primitive receiver, other argument counts, and push from another
// function's pointer (push.call)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function push1(a, v) { return a.push(v); }
function fill(a, n) { let r = 0; for (let i = 0; i < n; i++) r = a.push({ i }); return r; }
function sum(a) { let s = 0; for (let i = 0; i < a.length; i++) s += a[i].i; return s; }

// warm up: the call stub's inline path, growth past the capacity, the returned length
for (let r = 0; r < 300; r++) {
  const a = [];
  check('fill length ' + r, fill(a, 50), 50);
  check('fill sum ' + r, sum(a), 50 * 49 / 2);
  if (bad) break;
}

// an old array that keeps getting young objects: each must survive the collections that follow
{
  const keep = [];
  for (let i = 0; i < 2000; i++) keep.push({ i });
  for (let g = 0; g < 20; g++) {
    for (let i = 0; i < 2000; i++) push1(keep, { i: 2000 + g * 2000 + i, pad: [i, i + 1, i + 2] });
    const junk = [];
    for (let i = 0; i < 3000; i++) junk.push([i, 'x' + i]);
  }
  let s = 0;
  for (let i = 0; i < keep.length; i++) s += keep[i].i;
  check('old array length', keep.length, 42000);
  check('old array sum', s, 42000 * 41999 / 2);
  check('old array last pad', keep[keep.length - 1].pad[2], 2001);
}

function threw(f) { try { f(); return 'none'; } catch (e) { return e.constructor.name; } }

// arrays the inline append must leave to the native
{
  const f = Object.freeze([1, 2]);
  check('frozen', threw(() => push1(f, 3)), 'TypeError');
  check('frozen length', f.length, 2);
  const s = Object.seal([1, 2]);
  check('sealed', threw(() => push1(s, 3)), 'TypeError');
  check('sealed length', s.length, 2);
  const n = Object.preventExtensions([1, 2]);
  check('non-extensible', threw(() => push1(n, 3)), 'TypeError');
  check('non-extensible length', n.length, 2);
  const ro = [1, 2];
  Object.defineProperty(ro, 'length', { writable: false });
  check('read-only length', threw(() => push1(ro, 3)), 'TypeError');
  check('read-only length length', ro.length, 2);
  check('read-only length element', ro[2], undefined);
}
{
  class Sub extends Array { push(v) { return super.push(v * 10); } }
  const s = new Sub();
  check('subclass', push1(s, 4), 1);
  check('subclass element', s[0], 40);
  class Plain extends Array {}
  const p = new Plain();
  check('plain subclass', push1(p, 5), 1);
  check('plain subclass element', p[0], 5);
}
{
  const like = { length: 2, 0: 'a', 1: 'b' };
  check('array-like', Array.prototype.push.call(like, 'c'), 3);
  check('array-like element', like[2], 'c');
  check('array-like via push1', (() => { like.push = Array.prototype.push; return push1(like, 'd'); })(), 4);
  check('array-like element 3', like[3], 'd');
  check('primitive', (() => { const pushIt = Array.prototype.push; return threw(() => pushIt.call(undefined, 1)); })(), 'TypeError');
  const str = Object('ab');
  check('string object', threw(() => Array.prototype.push.call(str, 'c')), 'TypeError');
}
{
  const a = [1];
  check('two values', a.push(2, 3), 3);
  check('no value', a.push(), 3);
  check('elements', a.join(), '1,2,3');
}

// an index setter on Array.prototype: the append must run it (and not store the element)
{
  const a = [0, 1, 2];
  let seen = 'none';
  Object.defineProperty(Array.prototype, '3', { set(v) { seen = 'set ' + v; }, configurable: true });
  check('proto setter length', push1(a, 9), 4);
  check('proto setter ran', seen, 'set 9');
  check('proto setter own', Object.prototype.hasOwnProperty.call(a, '3'), false);
  delete Array.prototype[3];
  const b = [0, 1, 2];
  check('after delete', push1(b, 8), 4);
  check('after delete element', b[3], 8);
}
{
  const a = [0, 1];
  let seen = 'none';
  Object.defineProperty(Object.prototype, '2', { set(v) { seen = 'oset ' + v; }, configurable: true });
  check('object proto setter length', push1(a, 7), 3);
  check('object proto setter ran', seen, 'oset 7');
  delete Object.prototype[2];
}
{
  const a = [0, 1];
  Object.defineProperty(Array.prototype, '2', { value: 'p', writable: false, configurable: true });
  check('proto read-only element', threw(() => push1(a, 6)), 'TypeError');
  delete Array.prototype[2];
  check('then fine', push1(a, 6), 3);
}

// still inline after all of that
{
  const a = [];
  check('after', fill(a, 100), 100);
  check('after sum', sum(a), 100 * 99 / 2);
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
if (bad !== 0) throw new Error('jit-array-push: ' + bad + ' failures');
