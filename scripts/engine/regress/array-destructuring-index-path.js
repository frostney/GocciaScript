// a declaration's array pattern of plain names reads a plain array's first elements by index (opJNotArrIdx) instead
// of through an iterator. The index path must give exactly what the iterator protocol gives: every case below runs
// at one hot site, first warmed on plain arrays, then on a source or an intrinsic the index path must not take,
// then on plain arrays again once the change is undone
let bad = 0;
function check(what, got, want) {
  const g = JSON.stringify(got), w = JSON.stringify(want);
  if (g !== w) { bad++; console.log('FAIL', what, g, w); }
}

function pick3(src) { const [a, b, c] = src; return [a, b, c]; }
function pickSkip(src) { const [, b] = src; return b; }
function params([a, b]) { return a * 10 + b; }
function warm() {
  let t = 0;
  for (let i = 0; i < 3000; i++) {
    const r = pick3([i, i + 1, i + 2, i + 3]);
    t += r[0] + r[1] + r[2] + pickSkip([i, 5]) + params([1, 2]);
  }
  return t;
}
const warmWant = (() => { let t = 0; for (let i = 0; i < 3000; i++) t += 3 * i + 3 + 5 + 12; return t; })();
check('warm', warm(), warmWant);

check('plain', pick3([1, 2, 3]), [1, 2, 3]);
check('short array', pick3([1]), [1, undefined, undefined]);
check('empty array', pick3([]), [undefined, undefined, undefined]);
check('elision', pickSkip([1, 2]), 2);
check('frozen array', pick3(Object.freeze([7, 8, 9])), [7, 8, 9]);
check('string', pick3('xyz'), ['x', 'y', 'z']);
check('set', pick3(new Set([4, 5, 6])), [4, 5, 6]);

// a hole reads through the prototype chain, as the iterator's Get does
Array.prototype[1] = 'proto';
check('hole read from Array.prototype', pick3([1, , 3]), [1, 'proto', 3]);
delete Array.prototype[1];
check('hole', pick3([1, , 3]), [1, undefined, 3]);

// a getter the hole reaches runs between the steps: what it changes (here a return method it adds, which the
// closing then calls) is seen, so the index path, which checked the chain before reading, must not take a hole
{
  const AIP = Object.getPrototypeOf([][Symbol.iterator]());
  let n = 0;
  Object.defineProperty(Array.prototype, 1, {
    get() { AIP.return = function () { n++; return {}; }; return 'g'; }, configurable: true,
  });
  check('hole getter adding return', pick3([1, , 3, 4]), [1, 'g', 3]);
  check('return the hole getter added, called', n, 1);
  delete Array.prototype[1];
  delete AIP.return;
}

// an own index getter runs once, as the iterator's Get runs it
{
  const a = [1, 2, 3];
  let n = 0;
  Object.defineProperty(a, 1, { get() { n++; return 'got'; } });
  check('own index getter', pick3(a), [1, 'got', 3]);
  check('own index getter calls', n, 1);
}

// the iterator the array itself names
{
  const a = [1, 2, 3];
  a[Symbol.iterator] = function* () { yield 'own'; };
  check('own @@iterator', pick3(a), ['own', undefined, undefined]);
}

// a subclass with its own iteration, and an array whose prototype changed
{
  class Rev extends Array { *[Symbol.iterator]() { for (let i = this.length - 1; i >= 0; i--) yield this[i]; } }
  check('array subclass', pick3(Rev.from([1, 2, 3])), [3, 2, 1]);
  const a = [1, 2, 3];
  Object.setPrototypeOf(a, { *[Symbol.iterator]() { yield 'p'; } });
  check('changed prototype', pick3(a), ['p', undefined, undefined]);
}

// a proxy over an array: its traps run
{
  const log = [];
  const p = new Proxy([1, 2, 3], { get(t, k, r) { log.push(typeof k === 'symbol' ? k.description : k); return Reflect.get(t, k, r); } });
  check('proxy', pick3(p), [1, 2, 3]);
  check('proxy traps', log.slice(0, 3), ['Symbol.iterator', 'length', '0']);
}

// %Array.prototype%[@@iterator] replaced, then restored
{
  const saved = Array.prototype[Symbol.iterator];
  Array.prototype[Symbol.iterator] = function* () { yield 'replaced'; };
  check('Array.prototype[@@iterator] replaced', pick3([1, 2, 3]), ['replaced', undefined, undefined]);
  Array.prototype[Symbol.iterator] = saved;
  check('Array.prototype[@@iterator] restored', pick3([1, 2, 3]), [1, 2, 3]);
}

// %ArrayIteratorPrototype%.next replaced, then restored
{
  const AIP = Object.getPrototypeOf([][Symbol.iterator]());
  const saved = AIP.next;
  let n = 0;
  AIP.next = function () { n++; return saved.call(this); };
  check('%ArrayIteratorPrototype%.next replaced', pick3([1, 2, 3]), [1, 2, 3]);
  check('replaced next calls', n, 3);
  AIP.next = saved;
}

// a return method the closing finds: on %ArrayIteratorPrototype%, %IteratorPrototype% or Object.prototype. Three
// elements read from a longer array (and from one exactly as long: done is only seen on a fourth next) leave the
// iterator open, so it is closed
for (const [where, holder] of [
  ['%ArrayIteratorPrototype%', Object.getPrototypeOf([][Symbol.iterator]())],
  ['%IteratorPrototype%', Object.getPrototypeOf(Object.getPrototypeOf([][Symbol.iterator]()))],
  ['Object.prototype', Object.prototype],
]) {
  let n = 0;
  Object.defineProperty(holder, 'return', { value() { n++; return {}; }, configurable: true, writable: true });
  check('return on ' + where + ' (longer)', pick3([1, 2, 3, 4]), [1, 2, 3]);
  check('return on ' + where + ' (exact)', pick3([1, 2, 3]), [1, 2, 3]);
  check('return calls on ' + where, n, 2);
  check('return on ' + where + ' (short: done, not closed)', pick3([1]), [1, undefined, undefined]);
  check('return calls on ' + where + ' after a short one', n, 2);
  delete holder.return;
}

// both paths at one site bind the same per-iteration bindings that closures capture
{
  const fns = [];
  const srcs = [[1, 2, 3], new Set([4, 5, 6]), [7, 8, 9], 'abc'];
  for (let i = 0; i < 400; i++) {
    const [a, b, c] = srcs[i % 4];
    if (i < 4) fns.push(() => '' + a + b + c);
  }
  check('closures over both paths', fns.map(f => f()), ['123', '456', '789', 'abc']);
}

check('for-of entries', (() => { let s = ''; for (const [k, v] of new Map([['x', 1], ['y', 2]])) s += k + v; for (const [k, v] of [['z', 3]]) s += k + v; return s; })(), 'x1y2z3');
check('warm again', warm(), warmWant);

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('array-destructuring-index-path: ' + bad + ' failures');
