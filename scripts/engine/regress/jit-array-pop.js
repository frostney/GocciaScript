// Array.prototype.pop called from compiled code, which the call stub runs inline: the last element returned and
// the length one less, an empty array, a hole (undefined), the freed slot not left as an element, old arrays
// handing out their objects across collections, and every array the inline pop must leave to the native: frozen,
// sealed, a read-only length, an accessor element, a subclass prototype or Array.prototype or Object.prototype
// with an index key (a hole then reads through them), an array-like receiver, a primitive receiver, and pop from
// another function's pointer (pop.call). Object.prototype's index keys have their own script
// (jit-array-pop-object-proto.js)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function pop1(a) { return a.pop(); }
function drain(a) { let s = 0, n = 0, v; while ((v = a.pop()) !== undefined) { s += v.i; n++; } return s * 1000 + n; }

// warm up: the call stub's inline path down to an empty array
for (let r = 0; r < 300; r++) {
  const a = [];
  for (let i = 0; i < 50; i++) a.push({ i });
  check('drain ' + r, drain(a), (50 * 49 / 2) * 1000 + 50);
  check('drained length ' + r, a.length, 0);
  check('empty ' + r, pop1(a), undefined);
  check('empty length ' + r, a.length, 0);
  if (bad) break;
}

// values come back last first, and the freed slot is no element
{
  const a = [1, 'two', 3.5, null, { x: 4 }];
  check('object', pop1(a).x, 4);
  check('null', pop1(a), null);
  check('double', pop1(a), 3.5);
  check('string', pop1(a), 'two');
  check('length 1', a.length, 1);
  check('slot gone', Object.prototype.hasOwnProperty.call(a, 1), false);
  a.length = 3;
  check('regrown holes', 1 in a, false);
  check('regrown hole 2', 2 in a, false);
  check('regrown first', a[0], 1);
  check('pop hole', pop1(a), undefined);
  check('pop hole typeof', typeof pop1(a), 'undefined');
  check('pop first', pop1(a), 1);
  check('pop empty', pop1(a), undefined);
  const h = [1, , 3];
  check('hole last', pop1(h), 3);
  const v = pop1(h);
  check('hole middle', v, undefined);
  check('hole middle typeof', typeof v, 'undefined');
  check('hole middle in', [v].includes(undefined), true);
  check('hole length', h.length, 1);
  const g = [7];
  check('extra argument', g.pop(1), 7);
}

// an old array handing out its objects: each must survive the collections that follow
{
  const keep = [];
  for (let i = 0; i < 40000; i++) keep.push({ i, pad: [i, i + 1] });
  const got = [];
  for (let g = 0; g < 20; g++) {
    for (let i = 0; i < 1000; i++) got.push(pop1(keep));
    const junk = [];
    for (let i = 0; i < 3000; i++) junk.push([i, 'x' + i]);
  }
  let s = 0;
  for (let i = 0; i < got.length; i++) s += got[i].i + got[i].pad[1] - got[i].pad[0];
  check('old array length', keep.length, 20000);
  check('popped sum', s, (40000 * 39999 / 2 - 20000 * 19999 / 2) + 20000);
  check('popped first', got[0].i, 39999);
  check('old array last', keep[keep.length - 1].i, 19999);
}

function threw(f) { try { f(); return 'none'; } catch (e) { return e.constructor.name; } }

// arrays the inline pop must leave to the native
{
  const f = Object.freeze([1, 2]);
  check('frozen', threw(() => pop1(f)), 'TypeError');
  check('frozen length', f.length, 2);
  check('frozen element', f[1], 2);
  const s = Object.seal([1, 2]);
  check('sealed', threw(() => pop1(s)), 'TypeError');
  check('sealed length', s.length, 2);
  check('sealed element', s[1], 2);
  const n = Object.preventExtensions([1, 2]);
  check('non-extensible', pop1(n), 2);
  check('non-extensible length', n.length, 1);
  const ro = [1, 2];
  Object.defineProperty(ro, 'length', { writable: false });
  check('read-only length', threw(() => pop1(ro)), 'TypeError');
  check('read-only length length', ro.length, 2);
  const acc = [1, 2];
  let reads = 0;
  Object.defineProperty(acc, 1, { get() { reads++; return 'g'; }, configurable: true });
  check('accessor element', pop1(acc), 'g');
  check('accessor reads', reads, 1);
  check('accessor length', acc.length, 1);
}
{
  class Sub extends Array { pop() { return 'sub ' + super.pop(); } }
  const s = Sub.from([1, 2]);
  check('subclass', pop1(s), 'sub 2');
  class Plain extends Array {}
  const p = new Plain(3);
  p[0] = 1;
  p[2] = 3;
  check('plain subclass', pop1(p), 3);
  Plain.prototype[1] = 'sp';
  check('subclass prototype element', pop1(p), 'sp');
  check('subclass prototype length', p.length, 1);
  delete Plain.prototype[1];
}
{
  const like = { length: 2, 0: 'a', 1: 'b' };
  check('array-like', Array.prototype.pop.call(like), 'b');
  check('array-like length', like.length, 1);
  like.pop = Array.prototype.pop;
  check('array-like via pop1', pop1(like), 'a');
  check('array-like length 0', like.length, 0);
  check('array-like empty', pop1(like), undefined);
  const popIt = Array.prototype.pop;
  check('primitive', threw(() => popIt.call(undefined)), 'TypeError');
  check('bare call', threw(() => popIt()), 'TypeError');
}

// a hole reads through Array.prototype and Object.prototype
{
  const a = [0, , 2];
  Array.prototype[1] = 'p';
  check('proto element last', pop1(a), 2);
  check('proto element hole', pop1(a), 'p');
  check('proto element length', a.length, 1);
  delete Array.prototype[1];
  const b = [0, , 2];
  Object.defineProperty(Array.prototype, '1', { get() { return 'pg'; }, configurable: true });
  pop1(b);
  check('proto getter hole', pop1(b), 'pg');
  delete Array.prototype[1];
  const c = [0, , 2];
  Object.prototype[1] = 'o';
  pop1(c);
  check('object proto element hole', pop1(c), 'o');
  delete Object.prototype[1];
  const d = [0, , 2];
  pop1(d);
  check('after delete hole', pop1(d), undefined);
}

// still right after all of that (the index keys Array.prototype had now send each pop to the native)
for (let r = 0; r < 50; r++) {
  const a = [];
  for (let i = 0; i < 100; i++) a.push({ i });
  check('after ' + r, drain(a), (100 * 99 / 2) * 1000 + 100);
  if (bad) break;
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
if (bad !== 0) throw new Error('jit-array-pop: ' + bad + ' failures');
