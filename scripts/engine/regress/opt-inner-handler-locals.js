// a throw from optimized code gives the handler the value every local has then (#3737). First a loop inside an inner
// catch or finally block that throws to an outer handler, one to three handlers deep, in functions and generators:
// the locals are read in the outer handler only, after a throw from an embedded property read, from an inlined callee
// and after a guard's exit to the baseline. inFinally (a finally block entered without a throw is no handler) and
// tryInCatch (its region ends at the loop's try) gave the right values before too: they are here for the other side.
// Then a read that throws and writes the local itself, in a plain try too
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }
let armed = false;
const ok = { x: { y: 1 } }, no = { x: null };

function inCatch(n, o) {
  let acc = 0;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += o.x.y; }
    }
  } catch (e) { return acc; }
  return -1;
}
function inFinally(n, o) {
  let acc = 0;
  try {
    try { acc = 0; } finally {
      for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += o.x.y; }
    }
  } catch (e) { return acc; }
  return -1;
}
function inFinallyThrown(n, o) {
  let acc = 0;
  try {
    try { throw 1; } finally {
      for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += o.x.y; }
    }
  } catch (e) { return e === 1 ? -1 : acc; }
}
function threeDeep(n, o) {
  let acc = 0;
  try {
    try { throw 1; } catch (e) {
      try { throw 2; } catch (f) {
        try { throw 3; } finally {
          for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += o.x.y; }
        }
      }
    }
  } catch (e) { return e === 3 ? -1 : acc; }
}
// the inner handler's loop has a try of its own, which its throw leaves through
function tryInCatch(n, o) {
  let acc = 0, seen = 0;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { try { acc += i; if (i === n - 1) acc += o.x.y; } finally { seen += 2; } }
    }
  } catch (e) { return acc + seen; }
  return -1;
}
// a double, a string and an object
function kinds(n, o) {
  let d = 0.5, s = '', last = null;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { d += i; s = 's' + i; last = { v: i }; if (i === n - 1) d += o.x.y; }
    }
  } catch (e) { return d + ':' + s + ':' + last.v; }
  return '';
}
function read(o, k) { const t = o.x; return t.y + k; }
function callee(n, o) {
  let acc = 0;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += read(o, i); }
    }
  } catch (e) { return acc; }
  return -1;
}
// add sees a string for the first time in the last iteration: compiled code leaves for the baseline, and the throw
// comes from there
function leaves(n, o, v) {
  let acc = 0, t = 0, last = -1;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { acc += i; last = i; t = i === n - 1 ? v + i : i + 1; if (i === n - 1) t += o.x.y; }
    }
  } catch (e) { return acc + ':' + t + ':' + last; }
  return -1;
}
// the read that throws also writes the local: the handler reads what the loop gave it before
function assignInCatch(n, o) {
  let a = 0;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { a = i + 1; const p = i === n - 1 ? o.x : ok.x; a = p.y; }
    }
  } catch (e) { return a; }
  return -1;
}
function assignInFinally(n, o) {
  let a = 0;
  try {
    try { throw 1; } finally {
      for (let i = 0; i < n; i++) { a = i + 1; const p = i === n - 1 ? o.x : ok.x; a = p.y; }
    }
  } catch (e) { return a; }
}
function assignInTry(n, o) {
  let a = 0;
  try {
    for (let i = 0; i < n; i++) { a = i + 1; const p = i === n - 1 ? o.x : ok.x; a = p.y; }
  } catch (e) { return a; }
  return -1;
}
function assignFromCallee(n, o) {
  let a = 0;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { a = i + 1; a = read(i === n - 1 ? o : ok, i); }
    }
  } catch (e) { return a; }
  return -1;
}
// a and p are changed, written back for the array literal's allocation, and have their first values again when the
// call throws: those are written back too
const thrower = v => { const q = [v, v]; if (armed) throw 7; return q.length; };
function restored(n, o, v, p = 1) {
  let a = 1, c = null, s = 0;
  try {
    try { throw 1; } finally {
      for (let i = 0; i < 12; i++) {
        const t = a, u = p;
        p = i + 2; a = ((i * 3 + s) & 1023) + ((s * 5) & 255) + ((s * 7 + i) & 63) + 5;
        c = [i]; a = t; p = u; c = thrower(i);
        try { s += i; } finally { s++; }
      }
    }
  } catch (e) { return a + ':' + p; }
}
// another callee, which throws, at a call inlined for the one it always had: the guard leaves for the baseline's call
const twice = x => x * 2, throws = x => { throw x; };
function otherCallee(n, o) {
  let last = -1, acc = 0;
  try {
    for (let i = 0; i < n; i++) { last = i; const g = i === n - 1 && o === no ? throws : twice; acc = (acc + g(i)) | 0; last = -7; }
  } catch (e) { return last; }
  return acc;
}
function otherCalleeInCatch(n, o) {
  let a = 0;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { a = i; const g = i === n - 1 && o === no ? throws : twice; a = g(i); }
    }
  } catch (e) { return a; }
  return -1;
}
function* gen(n, o) {
  let acc = 0;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += o.x.y; }
      yield 0;
    }
  } catch (e) { return acc; }
}

const sum = n => (n * (n - 1)) / 2;
const cases = [
  ['catch', inCatch, sum], ['finally', inFinally, sum], ['finally of a throw', inFinallyThrown, sum],
  ['three deep', threeDeep, sum], ['try in catch', tryInCatch, n => sum(n) + 2 * n],
  ['kinds', kinds, n => (sum(n) + 0.5) + ':s' + (n - 1) + ':' + (n - 1)], ['callee', callee, sum],
  ['leaves', leaves, n => sum(n) + ':a' + (n - 1) + ':' + (n - 1), 'a'],
  ['generator', (n, o) => gen(n, o).next().value, sum],
  ['restored', restored, n => '1:1'], ['another callee', otherCallee, n => n - 1],
  ['another callee in catch', otherCalleeInCatch, n => n - 1],
  ['assigned in catch', assignInCatch, n => n], ['assigned in finally', assignInFinally, n => n],
  ['assigned in try', assignInTry, n => n], ['assigned from a callee', assignFromCallee, n => n],
];
for (const [name, f, want, v] of cases) {
  for (let k = 0; k < 400; k++) f(50 + (k % 7), ok, 1);
  armed = true;
  for (let k = 0; k < 20; k++) check(name, f(50 + (k % 7), no, v), want(50 + (k % 7)));
  armed = false;
}
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
