// Array prototype natives keep values rooted across getters, Proxy traps and length reads that trigger a minor
// collection: AP_IndexOf re-reads the search value on entering its fast path, IsConcatSpreadable roots the argument
// across its Symbol.isConcatSpreadable lookup, AP_Concat re-reads Args[I] after LengthOfArrayLike, and FlattenInto
// keeps its mapper rooted across HasProperty and Get.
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

// 2. Array.prototype.concat: IsConcatSpreadable getter returning undefined, and array-like length getter reusing nursery
let concatOk = 0;
for (let r = 0; r < 40; r++) {
  padNursery(r % 19);
  const useGC = (r % 2) === 0;

  const item = [r, r + 1];
  Object.defineProperty(item, Symbol.isConcatSpreadable, {
    configurable: true,
    get() { if (useGC) GocciaHost.gc(); else churn(); return undefined; },
  });
  const out1 = [].concat(item);
  if (out1.length === 2 && out1[0] === r && out1[1] === r + 1) concatOk++;

  if (useGC) GocciaHost.gc();
  for (let p = 0; p < (r % 16); p++) sink = [p];
  const arrayLike = {
    0: 'v' + r,
    [Symbol.isConcatSpreadable]: true,
    get length() {
      if (useGC) GocciaHost.gc();
      for (let i = 0; i < 64; i++) sink = [i, i + 1, i + 2, i + 3];
      return 1;
    },
  };
  const out2 = [].concat(arrayLike);
  if (out2.length === 1 && out2[0] === 'v' + r) concatOk++;
}
check('concat', concatOk, 80);

// 3. Array.prototype.flatMap: getter and Proxy has trap collecting before the mapper runs
let flatMapOk = 0;
for (let r = 0; r < 30; r++) {
  padNursery(r % 13);
  const useGC = (r % 2) === 0;

  const arr = [, r + 10];
  Object.setPrototypeOf(arr, Object.create(Array.prototype, {
    0: { configurable: true, get() { if (useGC) GocciaHost.gc(); else churn(); return r; } },
  }));
  const out1 = arr.flatMap((x) => [x, x + 1]);
  if (out1.length === 4 && out1[0] === r && out1[1] === r + 1 && out1[2] === r + 10 && out1[3] === r + 11) flatMapOk++;

  const proxy = new Proxy([r, r + 10], {
    has(t, prop) {
      if (prop === '0') { if (useGC) GocciaHost.gc(); else churn(); }
      return prop in t;
    },
  });
  const out2 = Array.prototype.flatMap.call(proxy, (x) => [x, x + 1]);
  if (out2.length === 4 && out2[0] === r && out2[1] === r + 1 && out2[2] === r + 10 && out2[3] === r + 11) flatMapOk++;
}
check('flatMap', flatMapOk, 60);

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
