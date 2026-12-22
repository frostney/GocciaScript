// IteratorClose skips the "return" lookup of an array or string iterator whose prototype chain had none when it
// last looked (cached by shape): array destructuring that stops early must still call a return added later on
// %ArrayIteratorPrototype%, %IteratorPrototype%, Object.prototype or %StringIteratorPrototype%, one reached
// through a proxy put on the chain, and one removed again; with a throw (a default initializer that throws) the
// return runs and the first error wins
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function firstOf(a) { const [x] = a; return x; }
function firstTwo(a) { const [x, y] = a; return x + y; }
function pastEnd(a) { const [x, y, z] = a; return x + y + (z === undefined ? 0 : 100); }
function firstChar(s) { const [c] = s; return c; }
function withDefault(a, f) { const [x = f()] = a; return x; }

for (let r = 0; r < 300; r++) {
  check('warm ' + r, firstOf([r, 2, 3]) + firstTwo([1, 2, 3]) + firstChar('xyz').length, r + 4);
  if (bad) break;
}

const arrayIterProto = Object.getPrototypeOf([][Symbol.iterator]());
const iterProto = Object.getPrototypeOf(arrayIterProto);
const stringIterProto = Object.getPrototypeOf(''[Symbol.iterator]());
let calls = 0;
function ret() { calls++; return {}; }

function closes(where, obj, run) {
  calls = 0;
  obj.return = ret;
  const v = run();
  delete obj.return;
  check(where + ' value', v, 1);
  check(where + ' return called', calls, 1);
  calls = 0;
  run();
  check(where + ' removed', calls, 0);
}
closes('array iterator prototype', arrayIterProto, () => firstOf([1, 2]));
closes('iterator prototype', iterProto, () => firstOf([1, 2]));
closes('object prototype', Object.prototype, () => firstOf([1, 2]));
closes('string iterator prototype', stringIterProto, () => firstChar('1x').length);
closes('iterator prototype, strings', iterProto, () => firstChar('1x').length);

// read past the end (the iterator done): no close, even with a return in place
{
  calls = 0;
  arrayIterProto.return = ret;
  check('exhausted value', pastEnd([1, 2]), 3);
  check('exhausted no close', calls, 0);
  delete arrayIterProto.return;
}

// a proxy on the chain: its get trap is asked for "return"
{
  const asked = [];
  const proxy = new Proxy(Object.create(Object.prototype), {
    get(t, k, r) { if (k === 'return') { asked.push(k); return ret; } return Reflect.get(t, k, r); },
  });
  Object.setPrototypeOf(iterProto, proxy);
  calls = 0;
  check('proxy value', firstOf([1, 2]), 1);
  check('proxy asked', asked.join(), 'return');
  check('proxy return called', calls, 1);
  Object.setPrototypeOf(iterProto, Object.prototype);
  calls = 0;
  firstOf([1, 2]);
  check('proxy removed', calls, 0);
}

// a throw while destructuring: return runs, the first error wins; with no return the error still propagates
{
  function boom() { throw new RangeError('boom'); }
  let got = 'none';
  try { withDefault([undefined, 2], boom); } catch (e) { got = e.constructor.name; }
  check('throw no return', got, 'RangeError');
  calls = 0;
  arrayIterProto.return = function () { calls++; throw new TypeError('from return'); };
  got = 'none';
  try { withDefault([undefined, 2], boom); } catch (e) { got = e.constructor.name; }
  check('throw with return', got, 'RangeError');
  check('throw return called', calls, 1);
  delete arrayIterProto.return;
}

// a return that is not callable: TypeError on a normal close
{
  arrayIterProto.return = 5;
  let got = 'none';
  try { firstOf([1, 2]); } catch (e) { got = e.constructor.name; }
  check('not callable', got, 'TypeError');
  delete arrayIterProto.return;
  check('after', firstOf([7, 8]), 7);
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
if (bad !== 0) throw new Error('iter-close-return-absent: ' + bad + ' failures');
