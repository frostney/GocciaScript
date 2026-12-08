// SettleAsync read a waiter's promise out of its rooted array and then allocated the outcome string: a minor
// collection inside that allocation moved a young promise, and the old address was resolved (#2781). The waiter
// then never settled, or the engine faulted. Each round starts from an empty nursery and fills it a little
// further before it registers its waiters, so that with a 16 KiB nursery some round's collection falls on a settle.
// A build with the defect ends with FAIL, without ok, or in a fault. Prints ok.
const sab = new SharedArrayBuffer(16);
const ia = new Int32Array(sab);
const waitCount = 40;
const rounds = 420;
let failed = 0;
let sink = null;

function round(r) {
  if (r === rounds) {
    console.log(failed === 0 ? "ok" : "FAIL " + failed);
    return;
  }
  let settled = 0;
  GocciaHost.gc();
  for (let j = 0; j < r; j++) sink = { j };
  for (let i = 0; i < waitCount; i++) {
    Atomics.waitAsync(ia, 0, 0, 1).value.then((v) => {
      if (v !== "timed-out") failed++;
      settled++;
    });
  }
  // Registered last with the same timeout, this waiter settles after the others of its round: expired waiters
  // settle in the order they were registered. So no check here depends on how long the round took.
  Atomics.waitAsync(ia, 0, 0, 1).value.then(() => {
    if (settled !== waitCount) failed++;
    round(r + 1);
  });
}
round(0);
