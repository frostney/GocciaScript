// Setting up a realm's intrinsics defines thousands of native functions; each Def roots its target, allocates the
// function and only then reads the target back (a call that read the root as an argument before the allocation
// wrote into the target's moved cell on i386-win32, which reads arguments in another order). Under a small
// nursery collections land inside that setup, for the engine's first realm and for every ShadowRealm. A 4 KB nursery
// moved InitPromise's async generator prototype under such a call (#2662). ShadowRealm is always enabled in
// build/engine/goccia script mode (pass --unsafe-shadowrealm if running under GocciaRunner). Prints ok.
let n = 0;
for (const i of [1, 2, 3, 4, 5, 6, 7, 8]) {
  const realm = new ShadowRealm();
  if (realm.evaluate("new Uint8Array([" + i + ", 2]).reduce((a, b) => a + b, 0)") !== i + 2) throw new Error("typed");
  if (realm.evaluate("[3, 1, 2].toSorted().join()") !== "1,2,3") throw new Error("array");
  if (realm.evaluate("Object.keys({ a: 1, b: 2 }).length") !== 2) throw new Error("object");
  n++;
}
if (n !== 8) throw new Error("count");
console.log("ok");
