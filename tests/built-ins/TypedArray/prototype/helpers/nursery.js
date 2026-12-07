const coarseSteps = new Uint8Array(60000);
const fineSteps = new Uint8Array(64);
const one = 1n;

export const measureNurseryBytes = () => {
  Goccia.gc();
  let base = Goccia.gc.bytesAllocated;
  let prev = base;
  let coarseMax = 0;
  for (const _ of coarseSteps) {
    const tmp = new Array(16);
    const now = Goccia.gc.bytesAllocated;
    if (now < prev) break;
    if (now - base > coarseMax) coarseMax = now - base;
    prev = now;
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
  for (const _ of coarseSteps) {
    if (Goccia.gc.bytesAllocated >= target - 512) break;
    const tmp = new Array(16);
  }
  for (const _ of fineSteps) {
    if (Goccia.gc.bytesAllocated >= target) break;
    const tmp = one + one;
  }
};
