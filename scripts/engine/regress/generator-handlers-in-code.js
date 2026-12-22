// a compiled generator's yield inside a try or a for-of saves the frame's handlers in the code, and its resumption
// puts them back: after many compiled steps each handler must still catch, run its finally, or close its for-of's
// iterator, at the right depth, with the exception in the right register; a generator with more opTry than its
// state array has room for grows it as before
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// an iterable that counts how often it was closed (its return())
function closable(n, log) {
  let i = 0;
  return { [Symbol.iterator]() { return this; }, next() { return i < n ? { value: i++, done: false } : { value: undefined, done: true }; }, return() { log.closed++; return { done: true }; } };
}

// a for-of in a generator (the iterator-close handler): the consumer's break must close the inner iterator
function* overFor(it) { for (const x of it) yield x * 2; }
{
  const log = { closed: 0 }; let t = 0;
  for (let r = 0; r < 400; r++) for (const v of overFor(closable(10, log))) { if (v >= 8) break; t += v; }
  check('for-of in a generator: values', t, 12 * 400);
  check('for-of in a generator: closed on break', log.closed, 400);
  const log2 = { closed: 0 }; let t2 = 0;
  for (let r = 0; r < 400; r++) for (const v of overFor(closable(5, log2))) t2 += v;
  check('for-of in a generator: run to the end', t2, 20 * 400);
  check('for-of in a generator: not closed at its end', log2.closed, 0);
}

// a throw after many resumptions, caught inside the generator, the exception in the catch's register
function* catcher(n) {
  let caught = 0;
  for (let i = 0; i < n; i++) {
    try { const r = yield i; if (r === 'boom') throw new Error('e' + i); } catch (e) { caught++; yield e.message + '/' + caught; }
  }
}
{
  let s = '', t = 0;
  for (let r = 0; r < 300; r++) {
    const g = catcher(6); let step = g.next();
    let k = 0;
    while (!step.done) { if (typeof step.value === 'string') { if (r === 299) s += step.value + ' '; step = g.next(); } else { t += step.value; step = g.next(k++ % 3 === 2 ? 'boom' : undefined); } }
  }
  check('caught after resumptions: values', t, 15 * 300);
  check('caught after resumptions: messages', s, 'e2/1 e5/2 ');
  let n = 0;
  for (let r = 0; r < 300; r++) for (const v of catcher(8)) n += v;
  check('try in a hot for-of', n, 28 * 300);
}

// nested try/finally around a for-of: every finally once per generator, innermost first, on break and at the end
function* nested(n, log) {
  try {
    try {
      for (const x of closable(n, log)) { try { yield x; } finally { log.inner++; } }
    } finally { log.order += 'm'; }
  } finally { log.order += 'o'; }
}
{
  const log = { closed: 0, inner: 0, order: '' }; let t = 0;
  for (let r = 0; r < 300; r++) for (const v of nested(8, log)) { if (v === 5) break; t += v; }
  check('nested: values', t, 10 * 300);
  check('nested: inner finally per step', log.inner, 6 * 300);
  check('nested: iterator closed', log.closed, 300);
  check('nested: outer finallies in order', log.order, 'mo'.repeat(300));
  const log2 = { closed: 0, inner: 0, order: '' }; let t2 = 0;
  for (let r = 0; r < 300; r++) for (const v of nested(4, log2)) t2 += v;
  check('nested: to the end', t2 + log2.inner + log2.closed, 6 * 300 + 4 * 300);
}

// more opTry than the state array's room (five for-of loops and a try), a yield in each
function* many(log) {
  for (const a of closable(2, log)) yield a;
  for (const b of closable(2, log)) yield b + 10;
  for (const c of closable(2, log)) yield c + 20;
  for (const d of closable(2, log)) yield d + 30;
  for (const e of closable(2, log)) { for (const f of closable(2, log)) { try { yield e * 100 + f; } finally { log.fin++; } } }
}
{
  const log = { closed: 0, fin: 0 }; let t = 0;
  for (let r = 0; r < 200; r++) for (const v of many(log)) t += v;
  check('many handlers: values', t, (1 + 21 + 41 + 61 + 202) * 200);
  check('many handlers: finally', log.fin, 4 * 200);
  const log2 = { closed: 0, fin: 0 };
  for (let r = 0; r < 200; r++) for (const v of many(log2)) if (v === 101) break;
  check('many handlers: break deep closes both loops', log2.closed, 2 * 200);
  check('many handlers: break deep runs the finally', log2.fin, 4 * 200);
}

// a yield inside a catch and inside a finally, and return() from outside after compiled steps
function* inBlocks(log) {
  for (let i = 0; ; i++) {
    try { if (i % 2) throw i; yield 'try' + i; } catch (e) { yield 'catch' + e; } finally { log.f++; yield 'fin' + i; }
  }
}
{
  const log = { f: 0 }; let s = '';
  for (let r = 0; r < 200; r++) {
    const g = inBlocks(log); let k = 0;
    for (const v of g) { if (r === 199 && k < 6) s += v + ' '; if (++k === 12) break; }
  }
  check('yield in catch and finally', s, 'try0 fin0 catch1 fin1 try2 fin2 ');
  check('finally count with break inside a finally', log.f, 6 * 200);
  const log3 = { closed: 0 }; let rv = 0;
  for (let r = 0; r < 200; r++) {
    const g = overFor(closable(100, log3));
    for (let i = 0; i < 50; i++) g.next();
    rv += g.return(7).value;
  }
  check('return() from outside closes the inner iterator', log3.closed, 200);
  check('return() from outside: its value', rv, 1400);
}

// a generator that can both have handlers and capture its registers (a closure, a try, a for-of): its resume entry
// checks the most (handlers, upvalues, room for the handlers)
function* closing(n, log) {
  let k = 0; const bump = () => ++k;
  for (const x of closable(n, log)) { try { yield x + bump(); } finally { log.fin++; } }
  return k;
}
{
  const log = { closed: 0, fin: 0 }; let t = 0;
  for (let r = 0; r < 300; r++) for (const v of closing(6, log)) { if (v > 8) break; t += v; }
  check('handlers and captures: values', t, (1 + 3 + 5 + 7) * 300);
  check('handlers and captures: closed', log.closed, 300);
  check('handlers and captures: finally', log.fin, 5 * 300);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('generator-handlers-in-code: ' + bad + ' failures');
