// One coarse step allocates 208 bytes on a 64-bit target, so this many steps reach the end of
// a nursery of up to about 277 MiB. The loops stop at the collection, so a smaller nursery
// costs only the steps it needs.
const coarseSteps = new Uint8Array(1400000);
const fineSteps = new Uint8Array(64);
const one = 1n;

// The number of bytes that fit in the nursery before a minor collection runs. Throws when it
// cannot measure that, because the tests that use it would otherwise pass without a
// collection where they need one: when no collection comes within the coarse steps (the
// nursery is too large), and when more than half of the probe's bytes are still allocated
// after the collection, which means its arrays were too large to be allocated in this nursery
// (a nursery of 1 or 2 KiB). Under --gc-stress every allocation collects and there is no
// nursery to measure: the helper then throws or returns a meaningless size, and a test that
// needs a collection at one place fails there.
export const measureNurseryBytes = () => {
  Goccia.gc();
  let base = Goccia.gc.bytesAllocated;
  let prev = base;
  let coarseMax = 0;
  let postCollect = 0;
  let collected = false;
  for (const _ of coarseSteps) {
    const tmp = new Array(16);
    const now = Goccia.gc.bytesAllocated;
    if (now < prev) {
      collected = true;
      postCollect = now - base;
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
  if (postCollect * 2 > coarseMax) {
    throw new Error(
      "measureNurseryBytes: " + postCollect + " of the probe's " + coarseMax +
        " bytes were still allocated after the collection, so its arrays were not allocated in the nursery; " +
        "the nursery is too small for this helper to measure"
    );
  }
  fillNurseryLeaving(coarseMax, 512);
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
  // Each larger tier's chunk is just over half of the nursery / 16 size above which a cell
  // is allocated straight into old space (half plus the 16 bytes an array cell has before
  // its elements, at the tier's smallest nursery), so it stays young while a multi-megabyte
  // nursery still fills fast.
  if (nurseryBytes >= 128 * 1024 * 1024) {
    const giantTarget = target - 8 * 1024 * 1024;
    for (const _ of coarseSteps) {
      if (Goccia.gc.bytesAllocated >= giantTarget) break;
      const tmp = new Array(524288);
    }
  }
  if (nurseryBytes >= 32 * 1024 * 1024) {
    const hugeTarget = target - 2 * 1024 * 1024;
    for (const _ of coarseSteps) {
      if (Goccia.gc.bytesAllocated >= hugeTarget) break;
      const tmp = new Array(131072);
    }
  }
  if (nurseryBytes >= 4 * 1024 * 1024) {
    const medTarget = target - 256 * 1024;
    for (const _ of coarseSteps) {
      if (Goccia.gc.bytesAllocated >= medTarget) break;
      const tmp = new Array(16384);
    }
  }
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

let nurseryResult = null;
const getNurseryBytes = () => {
  if (nurseryResult === null) {
    try {
      nurseryResult = { bytes: measureNurseryBytes() };
    } catch (error) {
      nurseryResult = { error };
    }
  }
  if (nurseryResult.error) throw nurseryResult.error;
  return nurseryResult.bytes;
};

// Calibrates bytes allocated before and during the tracked store, then sweeps
// fillNurseryLeaving across that window in `step`-byte increments so a minor
// collection falls inside the store regardless of nursery size or surrounding
// allocations. Throws when none does, so no test passes without one.
export const sweepCollectionInStore = (body, step = 16) => {
  const nursery = getNurseryBytes();
  let beforeStore = 0;
  let afterStore = 0;
  const trackStore = (store) => {
    beforeStore = Goccia.gc.bytesAllocated;
    store();
    afterStore = Goccia.gc.bytesAllocated;
  };

  body(trackStore);

  Goccia.gc();
  const calStart = Goccia.gc.bytesAllocated;
  beforeStore = calStart;
  afterStore = calStart;
  body(trackStore);
  let collectionsInStore = afterStore < beforeStore ? 1 : 0;
  const setupBytes = beforeStore >= calStart ? beforeStore - calStart : 0;
  const storeBytes = afterStore > beforeStore ? afterStore - beforeStore : Math.min(nursery, 4096);

  const probe = (leave) => {
    fillNurseryLeaving(nursery, leave);
    body(trackStore);
    if (afterStore < beforeStore) collectionsInStore += 1;
  };

  const minLeave = Math.max(0, setupBytes - 48);
  const maxLeave = Math.min(nursery, setupBytes + storeBytes + 96);
  const stepCount = Math.floor((maxLeave - minLeave) / step) + 1;
  for (const leave of Array.from({ length: stepCount }, (_, i) => minLeave + i * step)) {
    probe(leave);
  }
  // If setup made direct old-space allocations (counted in bytesAllocated without
  // advancing the nursery), step below minLeave so the nursery still reaches the store.
  if (collectionsInStore === 0 && minLeave > 0) {
    const downCount = Math.floor((minLeave - step) / step) + 1;
    let remainingAfterHit = 8;
    for (const leave of Array.from({ length: downCount }, (_, i) => minLeave - (i + 1) * step)) {
      probe(leave);
      if (collectionsInStore > 0 && --remainingAfterHit <= 0) break;
    }
  }
  if (collectionsInStore === 0) {
    throw new Error(
      "sweepCollectionInStore: no minor collection fell inside the tracked store (nursery measured as " +
        nursery + " bytes), so the test did not reach the store it is about"
    );
  }
};
