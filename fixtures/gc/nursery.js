// One coarse step allocates 208 bytes on a 64-bit target, so this many steps reach the end of
// a nursery of up to about 277 MiB. The loops stop at the collection, so a smaller nursery
// costs only the steps it needs.
const coarseSteps = new Uint8Array(1400000);
const fineSteps = new Uint8Array(64);
const one = 1n;

// The number of bytes that fit in the nursery before a minor collection runs. Throws when no
// collection comes within the coarse steps: the tests that use it would otherwise pass
// without a collection at the element read.
export const measureNurseryBytes = () => {
  Goccia.gc();
  let base = Goccia.gc.bytesAllocated;
  let prev = base;
  let coarseMax = 0;
  let collected = false;
  for (const _ of coarseSteps) {
    const tmp = new Array(16);
    const now = Goccia.gc.bytesAllocated;
    if (now < prev) {
      collected = true;
      break;
    }
    if (now - base > coarseMax) coarseMax = now - base;
    prev = now;
  }
  if (!collected) {
    throw new Error(
      "measureNurseryBytes: no minor collection within " + coarseSteps.length +
        " allocations (" + coarseMax + " bytes); the nursery is larger than this helper measures"
    );
  }
  Goccia.gc();
  base = Goccia.gc.bytesAllocated;
  const start = base + coarseMax - 512;
  for (const _ of coarseSteps) {
    if (Goccia.gc.bytesAllocated >= start) break;
    const tmp = new Array(16);
  }
  prev = Goccia.gc.bytesAllocated;
  let exactMax = prev - base;
  for (const _ of fineSteps) {
    const tmp = one + one;
    const now = Goccia.gc.bytesAllocated;
    if (now < prev) return exactMax;
    if (now - base > exactMax) exactMax = now - base;
    prev = now;
  }
  return exactMax;
};

export const fillNurseryLeaving = (nurseryBytes, leaveBytes) => {
  Goccia.gc();
  const base = Goccia.gc.bytesAllocated;
  const target = base + nurseryBytes - leaveBytes;
  // For nurseries of 512 KiB and above, a 16 KiB array stays well below the nursery / 16
  // direct-to-old-space threshold while keeping large-nursery fills fast.
  if (nurseryBytes >= 512 * 1024) {
    const bigTarget = target - 32768;
    for (const _ of coarseSteps) {
      if (Goccia.gc.bytesAllocated >= bigTarget) break;
      const tmp = new Array(2048);
    }
  }
  for (const _ of coarseSteps) {
    if (Goccia.gc.bytesAllocated >= target - 512) break;
    const tmp = new Array(16);
  }
  for (const _ of fineSteps) {
    if (Goccia.gc.bytesAllocated >= target) break;
    const tmp = one + one;
  }
};
