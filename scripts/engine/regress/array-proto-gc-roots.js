// Array prototype natives keep values rooted across getters, Proxy traps and length reads that trigger a minor
// collection:
// 1. AP_IndexOf re-reads the search value on entering its fast path (string, BigInt and object).
// 2. IsConcatSpreadable roots its argument across the Symbol.isConcatSpreadable lookup.
// 3. FlattenInto keeps its mapper rooted across HasIdx and GetIdx (element getter and Proxy has trap).
// 4. AP_Concat re-reads Args[I] after LengthOfArrayLike (array-like whose length getter collects and allocates
//    arrays; without the re-read, a new array landing at the stale address makes FastArr pass and faults on
//    the moved object's nil Elements pointer).
let bad = 0;
function check(what, got, want) {
  if (!Object.is(got, want)) {
    bad++;
    console.log('FAIL', what, got, want);
  }
}

let sink = null;
function padNursery(n) {
  for (let i = 0; i < n; i++) sink = { i, a: [i, i + 1] };
}
function churn() {
  for (let i = 0; i < 400; i++) sink = { i, pad: [i, i + 1, i + 2] };
}

// 1. Array.prototype.indexOf: string, BigInt and object search values under both forced GC and nursery churn
let indexOfOk = 0;
for (let r = 0; r < 30; r++) {
  padNursery(r % 17);
  const useGC = (r % 2) === 0;

  const arrStr = [, 's' + r, 2];
  Object.setPrototypeOf(arrStr, Object.create(Array.prototype, {
    0: { configurable: true, get() { if (useGC) GocciaHost.gc(); else churn(); Object.setPrototypeOf(arrStr, Array.prototype); return 0; } },
  }));
  if (arrStr.indexOf('s' + r) === 1) indexOfOk++;

  const arrBig = [, BigInt(r) + 100000000000000000000n, 2];
  Object.setPrototypeOf(arrBig, Object.create(Array.prototype, {
    0: { configurable: true, get() { if (useGC) GocciaHost.gc(); else churn(); Object.setPrototypeOf(arrBig, Array.prototype); return 0; } },
  }));
  if (arrBig.indexOf(BigInt(r) + 100000000000000000000n) === 1) indexOfOk++;

  const needleObj = { r };
  const arrObj = [, needleObj, 2];
  Object.setPrototypeOf(arrObj, Object.create(Array.prototype, {
    0: { configurable: true, get() { if (useGC) GocciaHost.gc(); else churn(); Object.setPrototypeOf(arrObj, Array.prototype); return 0; } },
  }));
  if (arrObj.indexOf(needleObj) === 1) indexOfOk++;
}
check('indexOf', indexOfOk, 90);

// 2. Array.prototype.concat: IsConcatSpreadable getter returning undefined
let concatSpreadableOk = 0;
for (let r = 0; r < 40; r++) {
  padNursery(r % 19);
  const useGC = (r % 2) === 0;

  const item = [r, r + 1];
  Object.defineProperty(item, Symbol.isConcatSpreadable, {
    configurable: true,
    get() { if (useGC) GocciaHost.gc(); else churn(); return undefined; },
  });
  const out = [].concat(item);
  if (out.length === 2 && out[0] === r && out[1] === r + 1) concatSpreadableOk++;
}
check('concat-spreadable', concatSpreadableOk, 40);

// 3. Array.prototype.flatMap: getter and Proxy has trap collecting before the mapper runs
let flatMapOk = 0;
let flatMapThrew = 0;
for (let r = 0; r < 30; r++) {
  padNursery(r % 13);
  const useGC = (r % 2) === 0;

  const arr = [, r + 10];
  Object.setPrototypeOf(arr, Object.create(Array.prototype, {
    0: { configurable: true, get() { if (useGC) GocciaHost.gc(); else churn(); return r; } },
  }));
  try {
    const out1 = arr.flatMap((x) => [x, x + 1]);
    if (out1.length === 4 && out1[0] === r && out1[1] === r + 1 && out1[2] === r + 10 && out1[3] === r + 11) flatMapOk++;
  } catch (e) {
    if (flatMapThrew++ === 0) console.log('flatMap threw', String(e));
  }

  const proxy = new Proxy([r, r + 10], {
    has(t, prop) {
      if (prop === '0') { if (useGC) GocciaHost.gc(); else churn(); }
      return prop in t;
    },
  });
  try {
    const out2 = Array.prototype.flatMap.call(proxy, (x) => [x, x + 1]);
    if (out2.length === 4 && out2[0] === r && out2[1] === r + 1 && out2[2] === r + 10 && out2[3] === r + 11) flatMapOk++;
  } catch (e) {
    if (flatMapThrew++ === 0) console.log('flatMap threw', String(e));
  }
}
check('flatMap', flatMapOk, 60);

// 4. Array.prototype.concat: array-like whose length getter collects and allocates arrays.
// This part sees the defect through one allocation layout only, so check it again when the size of an array
// record changes. A build with the defect faults (EAccessViolation) once a new array lands exactly at the
// argument's stale nursery address. The part assumes that a 5-element array is one 8-byte slot larger than a
// 4-element one (120 and 112 bytes today: a minimum capacity of four slots at most) and that a 4-element array
// is at most 24 slots long. Each padding array then moves the argument 8 bytes against the stride of the
// getter's arrays, and one round in 14 lines the two up. With padding and getter arrays of the same size this
// part prints ok on a build with the defect, and so can other pairs of sizes (5 and 8 elements do today) or a
// stride past 192 bytes.
let concatArrayLikeOk = 0;
for (let r = 0; r < 24; r++) {
  GocciaHost.gc();
  for (let p = 0; p < r; p++) sink = [p, 1, 2, 3, 4];
  const arrayLike = {
    0: 'v' + r,
    [Symbol.isConcatSpreadable]: true,
    get length() {
      GocciaHost.gc();
      for (let i = 0; i < 48; i++) sink = [i, i + 1, i + 2, i + 3];
      return 1;
    },
  };
  const out = [].concat(arrayLike);
  if (out.length === 1 && out[0] === 'v' + r) concatArrayLikeOk++;
}
check('concat-array-like', concatArrayLikeOk, 24);

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
