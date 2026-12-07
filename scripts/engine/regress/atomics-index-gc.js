// Atomics operations must keep the typed array pointer current across ValidateAccess (which runs ToIndex and may
// collect) before OperandBits or WaitExpected reads its element kind (#2781). Prints ok.
const sab = new SharedArrayBuffer(16);
let sink = null;
function churn() {
  for (let i = 0; i < 4000; i++) sink = { i, pad: [i, i, i] };
}

const bigOps = [
  (ta, idx) => Atomics.add(ta, idx, 1n) === 0n && ta[0] === 1n,
  (ta, idx) => Atomics.sub(ta, idx, 1n) === 0n && ta[0] === -1n,
  (ta, idx) => { ta[0] = 3n; return Atomics.and(ta, idx, 1n) === 3n && ta[0] === 1n; },
  (ta, idx) => Atomics.or(ta, idx, 5n) === 0n && ta[0] === 5n,
  (ta, idx) => { ta[0] = 6n; return Atomics.xor(ta, idx, 3n) === 6n && ta[0] === 5n; },
  (ta, idx) => Atomics.exchange(ta, idx, 7n) === 0n && ta[0] === 7n,
  (ta, idx) => Atomics.store(ta, idx, 9n) === 9n && ta[0] === 9n,
  (ta, idx) => Atomics.compareExchange(ta, idx, 0n, 4n) === 0n && ta[0] === 4n,
  (ta, idx) => Atomics.wait(ta, idx, 5n, 0) === "not-equal",
  (ta, idx) => {
    const r = Atomics.waitAsync(ta, idx, 5n, 0);
    return r.async === false && r.value === "not-equal";
  },
];

const numOps = [
  (ta, idx) => Atomics.add(ta, idx, 1) === 0 && ta[0] === 1,
  (ta, idx) => Atomics.sub(ta, idx, 1) === 0 && ta[0] === -1,
  (ta, idx) => { ta[0] = 3; return Atomics.and(ta, idx, 1) === 3 && ta[0] === 1; },
  (ta, idx) => Atomics.or(ta, idx, 5) === 0 && ta[0] === 5,
  (ta, idx) => { ta[0] = 6; return Atomics.xor(ta, idx, 3) === 6 && ta[0] === 5; },
  (ta, idx) => Atomics.exchange(ta, idx, 7) === 0 && ta[0] === 7,
  (ta, idx) => Atomics.store(ta, idx, 9) === 9 && ta[0] === 9,
  (ta, idx) => Atomics.compareExchange(ta, idx, 0, 4) === 0 && ta[0] === 4,
  (ta, idx) => Atomics.wait(ta, idx, 5, 0) === "not-equal",
  (ta, idx) => {
    const r = Atomics.waitAsync(ta, idx, 5, 0);
    return r.async === false && r.value === "not-equal";
  },
];

let failed = 0;

// Pass 1: explicit GC during index conversion, reusing the nursery slot with the opposite typed-array kind
const bigIdxGC = { valueOf() { GocciaHost.gc(); new Int32Array(sab); return 0; } };
const numIdxGC = { valueOf() { GocciaHost.gc(); new BigInt64Array(sab); return 0; } };

for (let i = 0; i < bigOps.length; i++) {
  new BigInt64Array(sab)[0] = 0n;
  GocciaHost.gc();
  const ta = new BigInt64Array(sab);
  if (!bigOps[i](ta, bigIdxGC)) failed++;
}

for (let i = 0; i < numOps.length; i++) {
  new Int32Array(sab)[0] = 0;
  GocciaHost.gc();
  const ta = new Int32Array(sab);
  if (!numOps[i](ta, numIdxGC)) failed++;
}

// Pass 2: allocation churn during index conversion across nursery sizes
const churnIdx = { valueOf() { churn(); return 0; } };
for (let i = 0; i < bigOps.length; i++) {
  for (let r = 0; r < 4; r++) {
    const b = new SharedArrayBuffer(16);
    const ta = new BigInt64Array(b);
    if (!bigOps[i](ta, churnIdx)) failed++;
  }
}

console.log(failed === 0 ? "ok" : "FAIL " + failed);
