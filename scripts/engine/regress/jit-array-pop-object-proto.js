// Array.prototype.pop called from compiled code (the call stub's inline pop) when a hole reads through an index
// key on Object.prototype: a data property, a getter and a defined value each must come back. Its own script:
// an index key on Array.prototype or Object.prototype stays marked once deleted (HasIndexKeys), which would send
// every later pop to the native and hide a missing Object.prototype check. Also receivers of Array.prototype that
// are not arrays (an object, an arguments object) whose pop must still follow their own length
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }
function pop1(a) { return a.pop(); }

// warm up: the inline pop
for (let r = 0; r < 500; r++) {
  const a = [1, 2, 3];
  check('warm ' + r, pop1(a) + pop1(a), 5);
  if (bad) break;
}
{
  const o = Object.create(Array.prototype);
  o[0] = 'x'; o[1] = 'y'; o.length = 2;
  check('array-prototype object', pop1(o), 'y');
  check('array-prototype object length', o.length, 1);
  const q = Object.setPrototypeOf({ 0: 'a', 1: 'b', 2: 'c', length: 1 }, Array.prototype);
  check('short length', pop1(q), 'a');
  check('short length length', q.length, 0);
  check('short length kept', q[2], 'c');
  function args() { return arguments; }
  const g = Object.setPrototypeOf(args('x', 'y'), Array.prototype);
  check('arguments', pop1(g), 'y');
  check('arguments length', g.length, 1);
}
{
  const c = [0, , 2];
  Object.prototype[1] = 'o';
  check('object proto data last', pop1(c), 2);
  check('object proto data hole', pop1(c), 'o');
  delete Object.prototype[1];
  const d = [0, , 2];
  Object.defineProperty(Object.prototype, '1', { get() { return 'og'; }, configurable: true });
  pop1(d);
  check('object proto getter hole', pop1(d), 'og');
  delete Object.prototype[1];
  const e = [0, , 2];
  Object.defineProperty(Object.prototype, '1', { value: 'od', configurable: true, writable: true });
  pop1(e);
  check('object proto defined hole', pop1(e), 'od');
  delete Object.prototype[1];
  const f = [0, , 2];
  pop1(f);
  check('after delete hole', pop1(f), undefined);
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
if (bad !== 0) throw new Error('jit-array-pop-object-proto: ' + bad + ' failures');
