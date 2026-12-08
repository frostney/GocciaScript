/*---
description: Truncating an array removes elements assigned at far indices even when garbage collection occurs during assignment
features: [Array]
---*/

import { fillNurseryLeaving, measureNurseryBytes } from "../../../fixtures/gc/nursery.js";

const FAR = 2 ** 30;
const PINNED_DESC = {
  value: "pinned",
  writable: true,
  enumerable: true,
  configurable: false,
};

const hasGocciaGc =
  typeof Goccia !== "undefined" &&
  typeof Goccia.gc === "function" &&
  typeof Goccia.gc.bytesAllocated === "number";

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
// fillNurseryLeaving across that window so a minor collection falls inside the store
// regardless of nursery size or surrounding allocations.
const sweepCollectionInStore = (body) => {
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
  const storeBytes = afterStore > beforeStore ? afterStore - beforeStore : 96;

  const probe = (leave) => {
    fillNurseryLeaving(nursery, leave);
    body(trackStore);
    if (afterStore < beforeStore) collectionsInStore += 1;
  };

  const step = 16;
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
  return collectionsInStore;
};

describe.runIf(hasGocciaGc)("Array far-index length truncation across garbage collection", () => {
  test("arr.length = 10 removes a far element when collection falls during assignment", () => {
    let badLength = 0;
    let surviving = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = [];
      trackStore(() => { arr[FAR] = "far"; });
      arr.length = 10;
      if (arr.length !== 10) badLength += 1;
      if (arr[FAR] !== undefined) surviving += 1;
    });
    expect(collections).toBeGreaterThan(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("Object.defineProperty on length removes a far element across collection", () => {
    let badLength = 0;
    let surviving = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = [];
      trackStore(() => { arr[FAR] = "far"; });
      Object.defineProperty(arr, "length", { value: 10 });
      if (arr.length !== 10) badLength += 1;
      if (arr[FAR] !== undefined) surviving += 1;
    });
    expect(collections).toBeGreaterThan(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("Reflect.defineProperty on length removes a far element across collection", () => {
    let badResult = 0;
    let badLength = 0;
    let surviving = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = [];
      trackStore(() => { arr[FAR] = "far"; });
      if (!Reflect.defineProperty(arr, "length", { value: 10 })) badResult += 1;
      if (arr.length !== 10) badLength += 1;
      if (arr[FAR] !== undefined) surviving += 1;
    });
    expect(collections).toBeGreaterThan(0);
    expect(badResult).toBe(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("Reflect.set on length removes a far element across collection", () => {
    let badResult = 0;
    let badLength = 0;
    let surviving = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = [];
      trackStore(() => { arr[FAR] = "far"; });
      if (!Reflect.set(arr, "length", 10)) badResult += 1;
      if (arr.length !== 10) badLength += 1;
      if (arr[FAR] !== undefined) surviving += 1;
    });
    expect(collections).toBeGreaterThan(0);
    expect(badResult).toBe(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("truncating an array with dense elements and a far index keeps dense elements and removes the far one", () => {
    let badDense = 0;
    let badLength = 0;
    let surviving = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = [1, 2, 3];
      trackStore(() => { arr[FAR] = "far"; });
      arr.length = 10;
      if (arr.length !== 10) badLength += 1;
      if (arr[0] !== 1 || arr[1] !== 2 || arr[2] !== 3 || arr[3] !== undefined) badDense += 1;
      if (arr[FAR] !== undefined) surviving += 1;
    });
    expect(collections).toBeGreaterThan(0);
    expect(badDense).toBe(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("arr.length = 0 removes a far element across collection", () => {
    let badLength = 0;
    let surviving = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = [];
      trackStore(() => { arr[FAR] = "far"; });
      arr.length = 0;
      if (arr.length !== 0) badLength += 1;
      if (arr[FAR] !== undefined) surviving += 1;
    });
    expect(collections).toBeGreaterThan(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("pop() removes and returns a far element across collection", () => {
    let badPop = 0;
    let badLength = 0;
    let surviving = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = [];
      trackStore(() => { arr[FAR] = "far"; });
      const popped = arr.pop();
      if (popped !== "far") badPop += 1;
      if (arr.length !== FAR) badLength += 1;
      if (arr[FAR] !== undefined) surviving += 1;
    });
    expect(collections).toBeGreaterThan(0);
    expect(badPop).toBe(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("shift() moves a far element down by one across collection", () => {
    let badShift = 0;
    let badLength = 0;
    let badElements = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = ["head"];
      trackStore(() => { arr[FAR] = "far"; });
      const shifted = arr.shift();
      if (shifted !== "head") badShift += 1;
      if (arr.length !== FAR) badLength += 1;
      if (arr[FAR - 1] !== "far" || arr[FAR] !== undefined) badElements += 1;
    });
    expect(collections).toBeGreaterThan(0);
    expect(badShift).toBe(0);
    expect(badLength).toBe(0);
    expect(badElements).toBe(0);
  });

  test("splice() removes a far element and shortens length across collection", () => {
    let badRemoved = 0;
    let badLength = 0;
    let surviving = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = [];
      trackStore(() => { arr[FAR] = "far"; });
      const removed = arr.splice(FAR, 1);
      if (removed.length !== 1 || removed[0] !== "far") badRemoved += 1;
      if (arr.length !== FAR) badLength += 1;
      if (arr[FAR] !== undefined) surviving += 1;
    });
    expect(collections).toBeGreaterThan(0);
    expect(badRemoved).toBe(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("fill() writing a far index after a length-shrinking coercion extends length and truncates cleanly", () => {
    let badExtended = 0;
    let surviving = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = new Array(FAR + 1);
      const start = {
        valueOf() {
          arr.length = 5;
          return FAR;
        },
      };
      trackStore(() => { arr.fill("filled", start, FAR + 1); });
      if (arr.length !== FAR + 1 || arr[FAR] !== "filled") badExtended += 1;
      arr.length = 10;
      if (arr.length !== 10 || arr[FAR] !== undefined) surviving += 1;
    });
    expect(collections).toBeGreaterThan(0);
    expect(badExtended).toBe(0);
    expect(surviving).toBe(0);
  });

  test("assigning a fifth far index extends length and removes that element on truncation across collection", () => {
    let badExtended = 0;
    let badAfter = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = [];
      arr[FAR] = "a";
      arr[FAR + 1] = "b";
      arr[FAR + 2] = "c";
      arr[FAR + 3] = "d";
      trackStore(() => { arr[FAR + 4] = "e"; });
      if (arr.length !== FAR + 5) badExtended += 1;
      arr.length = FAR + 4;
      if (
        arr.length !== FAR + 4 ||
        arr[FAR] !== "a" ||
        arr[FAR + 1] !== "b" ||
        arr[FAR + 2] !== "c" ||
        arr[FAR + 3] !== "d" ||
        arr[FAR + 4] !== undefined
      ) {
        badAfter += 1;
      }
    });
    expect(collections).toBeGreaterThan(0);
    expect(badExtended).toBe(0);
    expect(badAfter).toBe(0);
  });

  test("assigning further far indices past a non-configurable far element extends length across collection", () => {
    let badExtended = 0;
    let missingThrow = 0;
    let badState = 0;
    const collections = sweepCollectionInStore((trackStore) => {
      const arr = [];
      Object.defineProperty(arr, FAR, PINNED_DESC);
      arr[FAR + 1] = "a";
      arr[FAR + 2] = "b";
      arr[FAR + 3] = "c";
      trackStore(() => { arr[FAR + 4] = "d"; });
      if (arr.length !== FAR + 5) badExtended += 1;
      let threwTypeError = false;
      try {
        arr.length = 10;
      } catch (e) {
        threwTypeError = e instanceof TypeError;
      }
      if (!threwTypeError) missingThrow += 1;
      if (
        arr.length !== FAR + 1 ||
        arr[FAR] !== "pinned" ||
        arr[FAR + 1] !== undefined ||
        arr[FAR + 4] !== undefined
      ) {
        badState += 1;
      }
    });
    expect(collections).toBeGreaterThan(0);
    expect(badExtended).toBe(0);
    expect(missingThrow).toBe(0);
    expect(badState).toBe(0);
  });
});
