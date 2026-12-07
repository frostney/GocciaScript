/*---
description: Truncating an array removes elements assigned at far indices even when garbage collection occurs during assignment
features: [Array]
---*/

const FAR = 2 ** 30;
const POWS = [1, 2, 4, 8, 16, 32, 64, 128, 256, 512, 1024, 2048, 4096, 8192, 16384, 32768, 65536, 131072];
const RANGE_12 = Array.from({ length: 12 }, (_, i) => i);
const RANGE_48 = Array.from({ length: 48 }, (_, i) => i);
const RANGE_200 = Array.from({ length: 200 }, (_, i) => i);
const PHASES_21 = Array.from({ length: 21 }, (_, i) => i);
const PHASES_36 = Array.from({ length: 36 }, (_, i) => i);
const PINNED_DESC = {
  value: "pinned",
  writable: true,
  enumerable: true,
  configurable: false,
};

const fillToTarget = (base, target, descPows) => {
  let sink = null;
  for (const stepLen of descPows) {
    const stepBytes = stepLen * 8 + 80;
    const limit = target - stepBytes;
    for (const _i of RANGE_48) {
      if (Goccia.gc.bytesAllocated - base >= limit) {
        break;
      }
      sink = new Array(stepLen);
    }
  }
  return sink;
};

const measureCollectionWindow = () => {
  if (
    typeof Goccia === "undefined" ||
    typeof Goccia.gc !== "function" ||
    typeof Goccia.gc.bytesAllocated !== "number"
  ) {
    return null;
  }
  let sink = null;
  for (const len of POWS) {
    Goccia.gc();
    let prev = Goccia.gc.bytesAllocated;
    for (const _i of RANGE_48) {
      sink = new Array(len);
      const cur = Goccia.gc.bytesAllocated;
      if (cur < prev) {
        const stepBytes = len * 8 + 80;
        let best = prev - (cur - stepBytes);
        const descPows = POWS.filter((p) => p <= len).reverse();
        for (const refineLen of descPows) {
          Goccia.gc();
          const b = Goccia.gc.bytesAllocated;
          const rBytes = refineLen * 8 + 80;
          sink = fillToTarget(b, best - rBytes * 2, descPows);
          let p = Goccia.gc.bytesAllocated;
          for (const _j of RANGE_48) {
            sink = new Array(refineLen);
            const c = Goccia.gc.bytesAllocated;
            if (c < p) {
              const est = p - (c - rBytes);
              if (est > best) {
                best = est;
              }
              break;
            }
            p = c;
          }
        }
        return { windowBytes: best, descPows };
      }
      prev = cur;
    }
  }
  return null;
};

const gcWindow = measureCollectionWindow();

const sweepAcrossCollection = (fn, afterPhase) => {
  let sink = null;
  if (gcWindow === null) {
    for (const i of RANGE_200) {
      sink = new Array((i % 6) + 1);
      fn();
    }
    if (afterPhase) {
      afterPhase();
    }
    return;
  }
  const { windowBytes, descPows } = gcWindow;
  const small = windowBytes < 2048;
  const slots = small ? [0, 1, 2, 3] : [0, 1, 2, 3, 4, 5, 6];
  const phases = small ? PHASES_21 : PHASES_36;
  const margin = small ? 560 : 1408;
  for (const phase of phases) {
    Goccia.gc();
    const base = Goccia.gc.bytesAllocated;
    if (windowBytes > margin) {
      sink = fillToTarget(base, windowBytes - margin, descPows);
    }
    let rem = phase;
    for (const _s of slots) {
      const add = rem > 5 ? 5 : rem;
      sink = new Array(1 + add);
      rem -= add;
    }
    for (const _k of RANGE_12) {
      fn();
    }
    if (afterPhase) {
      afterPhase();
    }
  }
};

describe("Array far-index length truncation across garbage collection", () => {
  test("arr.length = 10 removes a far element when collection falls during assignment", () => {
    let badLength = 0;
    let surviving = 0;
    sweepAcrossCollection(() => {
      const arr = [];
      arr[FAR] = "far";
      arr.length = 10;
      if (arr.length !== 10) {
        badLength += 1;
      }
      if (arr[FAR] !== undefined) {
        surviving += 1;
      }
    });
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("Object.defineProperty on length removes a far element across collection", () => {
    let badLength = 0;
    let surviving = 0;
    sweepAcrossCollection(() => {
      const arr = [];
      arr[FAR] = "far";
      Object.defineProperty(arr, "length", { value: 10 });
      if (arr.length !== 10) {
        badLength += 1;
      }
      if (arr[FAR] !== undefined) {
        surviving += 1;
      }
    });
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("Reflect.defineProperty on length removes a far element across collection", () => {
    let badResult = 0;
    let badLength = 0;
    let surviving = 0;
    sweepAcrossCollection(() => {
      const arr = [];
      arr[FAR] = "far";
      if (!Reflect.defineProperty(arr, "length", { value: 10 })) {
        badResult += 1;
      }
      if (arr.length !== 10) {
        badLength += 1;
      }
      if (arr[FAR] !== undefined) {
        surviving += 1;
      }
    });
    expect(badResult).toBe(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("Reflect.set on length removes a far element across collection", () => {
    let badResult = 0;
    let badLength = 0;
    let surviving = 0;
    sweepAcrossCollection(() => {
      const arr = [];
      arr[FAR] = "far";
      if (!Reflect.set(arr, "length", 10)) {
        badResult += 1;
      }
      if (arr.length !== 10) {
        badLength += 1;
      }
      if (arr[FAR] !== undefined) {
        surviving += 1;
      }
    });
    expect(badResult).toBe(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("truncating an array with dense elements and a far index keeps dense elements and removes the far one", () => {
    let badDense = 0;
    let badLength = 0;
    let surviving = 0;
    sweepAcrossCollection(() => {
      const arr = [1, 2, 3];
      arr[FAR] = "far";
      arr.length = 10;
      if (arr.length !== 10) {
        badLength += 1;
      }
      if (arr[0] !== 1 || arr[1] !== 2 || arr[2] !== 3 || arr[3] !== undefined) {
        badDense += 1;
      }
      if (arr[FAR] !== undefined) {
        surviving += 1;
      }
    });
    expect(badDense).toBe(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("arr.length = 0 removes a far element across collection", () => {
    let badLength = 0;
    let surviving = 0;
    sweepAcrossCollection(() => {
      const arr = [];
      arr[FAR] = "far";
      arr.length = 0;
      if (arr.length !== 0) {
        badLength += 1;
      }
      if (arr[FAR] !== undefined) {
        surviving += 1;
      }
    });
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("Array.prototype.pop removes and returns a far element across collection", () => {
    let badPop = 0;
    let badLength = 0;
    let surviving = 0;
    sweepAcrossCollection(() => {
      const arr = [];
      arr[FAR] = "far";
      const popped = arr.pop();
      if (popped !== "far") {
        badPop += 1;
      }
      if (arr.length !== FAR) {
        badLength += 1;
      }
      if (arr[FAR] !== undefined) {
        surviving += 1;
      }
    });
    expect(badPop).toBe(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("Array.prototype.shift moves a far element down by one across collection", () => {
    let badShift = 0;
    let badLength = 0;
    let badElements = 0;
    sweepAcrossCollection(() => {
      const arr = ["head"];
      arr[FAR] = "far";
      const shifted = arr.shift();
      if (shifted !== "head") {
        badShift += 1;
      }
      if (arr.length !== FAR) {
        badLength += 1;
      }
      if (arr[FAR - 1] !== "far" || arr[FAR] !== undefined) {
        badElements += 1;
      }
    });
    expect(badShift).toBe(0);
    expect(badLength).toBe(0);
    expect(badElements).toBe(0);
  });

  test("Array.prototype.splice removes a far element and shortens length across collection", () => {
    let badRemoved = 0;
    let badLength = 0;
    let surviving = 0;
    sweepAcrossCollection(() => {
      const arr = [];
      arr[FAR] = "far";
      const removed = arr.splice(FAR, 1);
      if (removed.length !== 1 || removed[0] !== "far") {
        badRemoved += 1;
      }
      if (arr.length !== FAR) {
        badLength += 1;
      }
      if (arr[FAR] !== undefined) {
        surviving += 1;
      }
    });
    expect(badRemoved).toBe(0);
    expect(badLength).toBe(0);
    expect(surviving).toBe(0);
  });

  test("Array.prototype.fill writing a far index after a length-shrinking coercion extends length and truncates cleanly", () => {
    let badExtended = 0;
    let surviving = 0;
    sweepAcrossCollection(() => {
      const arr = [];
      arr[FAR] = "initial";
      const start = {
        valueOf() {
          arr.length = 5;
          return FAR;
        },
      };
      arr.fill("filled", start, FAR + 1);
      if (arr.length !== FAR + 1 || arr[FAR] !== "filled") {
        badExtended += 1;
      }
      arr.length = 10;
      if (arr.length !== 10 || arr[FAR] !== undefined) {
        surviving += 1;
      }
    });
    expect(badExtended).toBe(0);
    expect(surviving).toBe(0);
  });

  test("multiple far indices past initial property growth truncate selectively across collection", () => {
    let badExtended = 0;
    let badAfter = 0;
    sweepAcrossCollection(() => {
      const arr = [];
      arr[FAR] = "a";
      arr[FAR + 1] = "b";
      arr[FAR + 2] = "c";
      arr[FAR + 3] = "d";
      arr[FAR + 4] = "e";
      if (arr.length !== FAR + 5) {
        badExtended += 1;
      }
      arr.length = FAR + 2;
      if (
        arr.length !== FAR + 2 ||
        arr[FAR] !== "a" ||
        arr[FAR + 1] !== "b" ||
        arr[FAR + 2] !== undefined ||
        arr[FAR + 3] !== undefined ||
        arr[FAR + 4] !== undefined
      ) {
        badAfter += 1;
      }
    });
    expect(badExtended).toBe(0);
    expect(badAfter).toBe(0);
  });

  test("non-configurable far element stops length truncation and deletes higher configurable far elements", () => {
    let badExtended = 0;
    let missingThrow = 0;
    let badState = 0;
    const batch = [];
    sweepAcrossCollection(
      () => {
        const arr = [];
        Object.defineProperty(arr, FAR, PINNED_DESC);
        arr[FAR + 1] = "a";
        arr[FAR + 2] = "b";
        arr[FAR + 3] = "c";
        arr[FAR + 4] = "d";
        if (arr.length !== FAR + 5) {
          badExtended += 1;
        }
        batch.push(arr);
      },
      () => {
        for (const arr of batch) {
          let threwTypeError = false;
          try {
            arr.length = 10;
          } catch (e) {
            threwTypeError = e instanceof TypeError;
          }
          if (!threwTypeError) {
            missingThrow += 1;
          }
          if (
            arr.length !== FAR + 1 ||
            arr[FAR] !== "pinned" ||
            arr[FAR + 1] !== undefined ||
            arr[FAR + 4] !== undefined
          ) {
            badState += 1;
          }
        }
        batch.length = 0;
      }
    );
    expect(badExtended).toBe(0);
    expect(missingThrow).toBe(0);
    expect(badState).toBe(0);
  });
});
