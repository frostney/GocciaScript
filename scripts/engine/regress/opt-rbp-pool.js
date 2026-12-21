// an optimized region with more live ints than the other registers hold uses rbp, where the baseline keeps its
// frame's flags: every way out of the region into the baseline's code gives the flags back. Loops with many
// int accumulators leave their region (a double arrives, a loop ends, an exception) and then return to a compiled
// caller (flag 0: XJitCall's frame) or yield in a generator step (flag 1), many times over
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// twelve int accumulators live through the loop
function many(n, step) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, i2 = 9, j = 10, k = 11, l = 12;
  for (let i = 0; i < n; i++) {
    a += step; b += a; c += b & 7; d += c & 7; e += d & 7; f += e & 7;
    g += f & 7; h += g & 7; i2 += h & 7; j += i2 & 7; k += j & 7; l += k & 7;
  }
  return a + b + c + d + e + f + g + h + i2 + j + k + l;
}
// the same sums in a plain loop the tier does not take (no region: a try around it)
function manyRef(n, step) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, i2 = 9, j = 10, k = 11, l = 12;
  try {
    for (let i = 0; i < n; i++) {
      a += step; b += a; c += b & 7; d += c & 7; e += d & 7; f += e & 7;
      g += f & 7; h += g & 7; i2 += h & 7; j += i2 & 7; k += j & 7; l += k & 7;
    }
  } catch (x) { throw x; }
  return a + b + c + d + e + f + g + h + i2 + j + k + l;
}
// a compiled caller of many (its returns go back through the caller's code)
function caller(r) {
  let s = 0;
  for (let q = 0; q < 4; q++) s += many(20 + q + (r & 3), 1 + (q & 1));
  return s;
}
function callerRef(r) {
  let s = 0;
  for (let q = 0; q < 4; q++) s += manyRef(20 + q + (r & 3), 1 + (q & 1));
  return s;
}
for (let r = 0; r < 3000; r++) {
  const got = caller(r), want = callerRef(r);
  if (got !== want) check('caller ' + r, got, want);
}
// a double step leaves the region in the middle of the loop
check('double step', many(30, 0.5), manyRef(30, 0.5));
for (let r = 0; r < 200; r++) if (caller(r) !== callerRef(r)) check('caller after ' + r, caller(r), callerRef(r));

// a generator whose steps run a loop like many's, then yield
function* gen(n) {
  for (let t = 0; t < n; t++) {
    let a = t, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, i2 = 9, j = 10, k = 11, l = 12;
    for (let i = 0; i < 25; i++) {
      a += 1; b += a; c += b & 7; d += c & 7; e += d & 7; f += e & 7;
      g += f & 7; h += g & 7; i2 += h & 7; j += i2 & 7; k += j & 7; l += k & 7;
    }
    yield a + b + c + d + e + f + g + h + i2 + j + k + l;
  }
  return 'done';
}
function genRef(n) {
  const out = [];
  for (let t = 0; t < n; t++) {
    let a = t, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, i2 = 9, j = 10, k = 11, l = 12;
    try {
      for (let i = 0; i < 25; i++) {
        a += 1; b += a; c += b & 7; d += c & 7; e += d & 7; f += e & 7;
        g += f & 7; h += g & 7; i2 += h & 7; j += i2 & 7; k += j & 7; l += k & 7;
      }
    } catch (x) { throw x; }
    out.push(a + b + c + d + e + f + g + h + i2 + j + k + l);
  }
  return out;
}
for (let r = 0; r < 300; r++) {
  const it = gen(12);
  const got = [];
  let st = it.next();
  while (!st.done) { got.push(st.value); st = it.next(); }
  if (st.value !== 'done') check('gen done ' + r, st.value, 'done');
  const s = got.join(), w = genRef(12).join();
  if (s !== w) check('gen ' + r, s, w);
  let sum = 0;
  for (const v of gen(6)) sum += v;
  const ws = genRef(6).reduce((x, y) => x + y, 0);
  if (sum !== ws) check('gen for-of ' + r, sum, ws);
}

// an exception from a loop with many live ints, caught by a compiled caller
function thrower(n, o) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, i2 = 9, j = 10, k = 11, l = 12;
  for (let i = 0; i < n; i++) {
    a += 1; b += a; c += b & 7; d += c & 7; e += d & 7; f += e & 7;
    g += f & 7; h += g & 7; i2 += h & 7; j += i2 & 7; k += j & 7; l += k & 7;
    if (i === 17) l += o.x;
  }
  return a + b + c + d + e + f + g + h + i2 + j + k + l;
}
function catcher(r) {
  try { return thrower(30, r % 50 === 49 ? null : { x: 1 }); } catch (x) { return -1; }
}
let caught = 0;
for (let r = 0; r < 3000; r++) if (catcher(r) === -1) caught++;
check('caught', caught, 60);
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
