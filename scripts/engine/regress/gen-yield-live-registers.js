// a compiled yield in a generator with no closure over its variables and no try saves only the registers read after
// it resumes, and a compiled step restores every register from the generator's state: values read only on a later
// branch, only after the loop, only in a later iteration, the parameters, the value sent by next(v), registers
// written before they are read again (left out), bindings declared after a resumption without an initializer
// (undefined, whatever an earlier suspension left in their registers), and generators resumed by for-of, next(),
// spread, return() and throw()
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function* branchy(n, k) {
  let a = 3, b = 5, c = 7;
  for (let i = 0; i < n; i++) {
    const t = i * 11 + a;
    yield t;
    if (i % 3 === 0) a += b; else if (i % 3 === 1) b += c % 13; else c += t % 17;
  }
  yield a * 7 + b * 3 + c + k;
}
function sumBranchy(n) { let s = 0; for (const v of branchy(n, 9)) s = (s * 31 + v) % 1000003; return s; }

function* afterLoop(n, tag) {
  const keep = n * 3 + tag.length;
  let x = 0;
  for (let i = 0; i < n; i++) { const tmp = i * i; x = tmp + 1; yield x; }
  yield keep + tag.length;
}
function sumAfterLoop(n) { let s = 0; for (const v of afterLoop(n, 'abc')) s = (s * 7 + v) % 1000003; return s; }

function* carried(n) {
  let prev = 1, cur = 1;
  for (let i = 0; i < n; i++) { const next = (prev + cur) % 10007; yield cur; prev = cur; cur = next; }
}
function sumCarried(n) { let s = 0; for (const v of carried(n)) s = (s + v) % 1000003; return s; }

function* scratch(n) {
  let acc = 0;
  for (let i = 0; i < n; i++) {
    let w = i * 5, y = w + 2, z = y * 3;
    yield z;
    w = 1; y = 2; z = 3;
    acc += w + y + z + i;
  }
  yield acc;
}
function sumScratch(n) { let s = 0; for (const v of scratch(n)) s = (s * 3 + v) % 1000003; return s; }

function* received(n) {
  let total = 0;
  for (let i = 0; i < n; i++) { const got = yield total; total += (got === undefined ? 1 : got) + i; }
  return total;
}
function sumReceived(n) {
  const g = received(n);
  let s = 0, r = g.next();
  for (let i = 0; !r.done; i++) { s = (s * 5 + r.value) % 1000003; r = g.next(i % 4 === 0 ? undefined : i * 2); }
  return s * 10 + (r.value % 10);
}

function* staleHigh(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    { const a = { i }, b = [i], c = 'c' + i, d = i * 2; yield a.i + b[0] + c.length + d; }
    yield i;
    let fresh;
    let other;
    if (fresh !== undefined || other !== undefined) s = -1e9;
    fresh = i;
    other = fresh + 1;
    s += other;
  }
  yield s;
}
function sumStaleHigh(n) { let s = 0; for (const v of staleHigh(n)) s = (s * 3 + v) % 1000003; return s; }

function* stepper(lo, hi, step = 1) { for (let i = lo; i < hi; i += step) yield i * step + lo; }
function spreads(n) { let s = 0; for (let i = 0; i < n; i++) s += [...stepper(i, i + 6, 2)].reduce((a, b) => a + b, 0); return s; }
function partial(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const g = stepper(i, i + 10);
    s += g.next().value + g.next().value;
    const r = g.return(5);
    s += r.value + (r.done ? 1 : 0) + (g.next().done ? 1 : 0);
  }
  return s;
}
function thrown(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const g = stepper(i, i + 10);
    s += g.next().value;
    try { g.throw(new RangeError('t' + i)); } catch (e) { s += e.message.length; }
    if (g.next().done) s++;
  }
  return s;
}

const cases = [
  ['branchy', () => sumBranchy(300)],
  ['afterLoop', () => sumAfterLoop(300)],
  ['carried', () => sumCarried(300)],
  ['scratch', () => sumScratch(300)],
  ['received', () => sumReceived(300)],
  ['staleHigh', () => sumStaleHigh(300)],
  ['spreads', () => spreads(300)],
  ['partial', () => partial(300)],
  ['thrown', () => thrown(300)],
];
const want = { branchy: 637300, afterLoop: 194964, carried: 429869, scratch: 534003, received: 5450765, staleHigh: 820546,
  spreads: 407250, partial: 181800, thrown: 91090 };
for (let r = 0; r < 20; r++) for (const [name, f] of cases) check(name + ' ' + r, f(), want[name]);
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
