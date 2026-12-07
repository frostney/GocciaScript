/*---
description: TypedArray views over an immutable ArrayBuffer
features: [TypedArray, ArrayBuffer, immutable-arraybuffer]
---*/

const immutableU8 = () => {
  const buf = new ArrayBuffer(4);
  const seed = new Uint8Array(buf);
  seed[0] = 10;
  seed[1] = 20;
  seed[2] = 30;
  seed[3] = 40;
  return new Uint8Array(buf.transferToImmutable());
};

describe("TypedArray over an immutable ArrayBuffer", () => {
  test("reads work normally", () => {
    const u8 = immutableU8();
    expect(u8[0]).toBe(10);
    expect(u8[3]).toBe(40);
    expect(u8.length).toBe(4);
  });

  // Immutable ArrayBuffer proposal, 10.4.5.5 [[Set]]: a canonical numeric key
  // of a typed array over an immutable buffer returns false at once, so strict
  // code (all GocciaScript code) throws a TypeError from PutValue.
  test("indexed writes throw a TypeError and leave the element", () => {
    const u8 = immutableU8();
    expect(() => {
      u8[0] = 99;
    }).toThrow(TypeError);
    expect(u8[0]).toBe(10);
  });

  test("refuses the write before coercing the value", () => {
    const u8 = immutableU8();
    let coerced = false;
    expect(() => {
      u8[0] = {
        valueOf() {
          coerced = true;
          return 99;
        },
      };
    }).toThrow(TypeError);
    expect(coerced).toBe(false);
    expect(u8[0]).toBe(10);
  });

  test("fill throws a TypeError", () => {
    expect(() => immutableU8().fill(0)).toThrow(TypeError);
  });

  test("set throws a TypeError", () => {
    expect(() => immutableU8().set([1, 2])).toThrow(TypeError);
  });

  test("sort throws a TypeError", () => {
    expect(() => immutableU8().sort()).toThrow(TypeError);
  });

  test("copyWithin throws a TypeError", () => {
    expect(() => immutableU8().copyWithin(0, 2)).toThrow(TypeError);
  });

  test("Object.defineProperty on an index throws a TypeError", () => {
    const u8 = immutableU8();
    expect(() => Object.defineProperty(u8, "0", { value: 99 })).toThrow(
      TypeError,
    );
    expect(u8[0]).toBe(10);
  });

  test("Reflect.defineProperty on an index returns false", () => {
    const u8 = immutableU8();
    expect(Reflect.defineProperty(u8, "0", { value: 99 })).toBe(false);
    expect(u8[0]).toBe(10);
  });

  const coarseIter = new Uint8Array(4096);
  const mediumIter = new Uint8Array(512);
  const fineIter = new Uint8Array(128);
  const underStress = typeof Goccia !== "undefined" && Goccia.build.gcStress;
  const leaves = Array.from({ length: underStress ? 10 : 24 }, (_, k) => k * 8);

  let cachedNurseryInfo = null;
  const getNurseryInfo = () => {
    if (cachedNurseryInfo !== null) return cachedNurseryInfo;
    // The arrays the loops below allocate reach the nursery only when it is at least sixteen times
    // their size: a smaller one sends them straight to old space, and the loops would measure that
    // instead. So a nursery that collects before 5 KiB of small values, like a collection at every
    // allocation, gets the plain sweep without the count.
    Goccia.gc();
    const probeStart = Goccia.gc.bytesAllocated;
    let probePrev = probeStart;
    const probeOne = 1n;
    for (const _ of mediumIter) {
      const tmp = probeOne + probeOne;
      const cur = Goccia.gc.bytesAllocated;
      if (cur <= probePrev) {
        cachedNurseryInfo = {
          measured: true,
          nursery: 0,
          plainSweep: true,
        };
        return cachedNurseryInfo;
      }
      if (cur - probeStart >= 5 * 1024) break;
      probePrev = cur;
      if (tmp !== 2n) break;
    }
    Goccia.gc();
    const start = Goccia.gc.bytesAllocated;
    let prev = start;
    let peak = start;
    let approx = 0;
    let sawCollection = false;
    // Grow chunk size only from already-observed nursery growth so each allocation
    // stays below the direct old-space threshold (nursery / 16).
    for (const _ of coarseIter) {
      const grown = peak - start;
      let chunkLen = 32;
      if (grown >= 4 * 1024 * 1024) chunkLen = 16384;
      else if (grown >= 1024 * 1024) chunkLen = 4096;
      else if (grown >= 256 * 1024) chunkLen = 1024;
      else if (grown >= 64 * 1024) chunkLen = 256;
      const tmp = new Array(chunkLen);
      const cur = Goccia.gc.bytesAllocated;
      if (cur <= prev) {
        sawCollection = true;
        approx = peak - start;
        break;
      }
      peak = cur;
      prev = cur;
      if (tmp.length !== chunkLen) break;
    }
    if (!sawCollection) {
      cachedNurseryInfo = {
        measured: false,
        nursery: 0,
        plainSweep: false,
      };
      return cachedNurseryInfo;
    }
    let nursery = Math.ceil(approx / 1024) * 1024;
    if (approx >= 64 * 1024) {
      Goccia.gc();
      const rStart = Goccia.gc.bytesAllocated;
      let rPrev = rStart;
      let rPeak = rStart;
      let rSaw = false;
      const coarseTarget = rStart + Math.max(0, approx - 256 * 1024);
      const coarseLen = Math.min(
        16384,
        Math.max(256, Math.floor(approx / 256)),
      );
      const coarseBytes = coarseLen * 8 + 128;
      for (const _ of coarseIter) {
        if (Goccia.gc.bytesAllocated >= coarseTarget - coarseBytes) break;
        const tmp = new Array(coarseLen);
        const cur = Goccia.gc.bytesAllocated;
        if (cur <= rPrev) {
          rSaw = true;
          break;
        }
        rPeak = cur;
        rPrev = cur;
        if (tmp.length !== coarseLen) break;
      }
      if (!rSaw) {
        for (const _ of coarseIter) {
          const tmp = new Array(32);
          const cur = Goccia.gc.bytesAllocated;
          if (cur <= rPrev) {
            rSaw = true;
            break;
          }
          rPeak = cur;
          rPrev = cur;
          if (tmp.length !== 32) break;
        }
      }
      if (rSaw) {
        nursery = Math.ceil((rPeak - rStart) / 1024) * 1024;
      }
    }
    cachedNurseryInfo = {
      measured: true,
      nursery,
      plainSweep: false,
    };
    return cachedNurseryInfo;
  };

  const makeImmutableBigInt = (Ctor, initial) => {
    const buf = new ArrayBuffer(16);
    new Ctor(buf)[0] = initial;
    return new Ctor(buf.transferToImmutable());
  };

  const fillNurseryTo = (nursery, start, leave) => {
    const target = start + nursery - leave;
    const chunkLen = Math.min(16384, Math.max(16, Math.floor(nursery / 256)));
    const chunkBytes = chunkLen * 8 + 128;
    const one = 1n;
    // Leave enough headroom before entering each for-of loop so its iterator
    // allocation cannot overflow the nursery and tenure the value prematurely.
    for (const _ of coarseIter) {
      if (Goccia.gc.bytesAllocated >= target - chunkBytes - 1024) break;
      const tmp = new Array(chunkLen);
      if (tmp.length !== chunkLen) break;
    }
    if (chunkLen > 256) {
      for (const _ of mediumIter) {
        if (Goccia.gc.bytesAllocated >= target - 3072) break;
        const tmp = new Array(256);
        if (tmp.length !== 256) break;
      }
    }
    for (const _ of mediumIter) {
      if (Goccia.gc.bytesAllocated >= target - 512) break;
      const tmp = [1, 2, 3, 4];
      if (tmp.length !== 4) break;
    }
    for (const _ of fineIter) {
      if (Goccia.gc.bytesAllocated + 24 > target) break;
      const tmp = one + one;
      if (tmp !== 2n) break;
    }
  };

  const sweepDefineAcrossElementCollection = (Ctor, makeValue, checkDefine) => {
    const info = getNurseryInfo();
    expect(
      info.measured
        ? "measured"
        : "nursery measurement observed no minor collection",
    ).toBe("measured");
    const ta = makeImmutableBigInt(Ctor, 9999n);
    const sweepLeaves = info.plainSweep ? [0, 8] : leaves;
    let collectionsDuringDefine = 0;
    for (const leave of sweepLeaves) {
      let start = 0;
      let bytesBeforeDefine = 0;
      const desc = {
        get value() {
          Goccia.gc();
          start = Goccia.gc.bytesAllocated;
          const v = makeValue();
          if (!info.plainSweep) {
            fillNurseryTo(info.nursery, start, leave);
          }
          bytesBeforeDefine = Goccia.gc.bytesAllocated;
          return v;
        },
      };
      // The collection is counted across a define that throws nothing: a TypeError allocates, so a drop
      // measured after Object.defineProperty refused the value would not show that the element read collected.
      Reflect.defineProperty(ta, "0", desc);
      if (
        !info.plainSweep &&
        bytesBeforeDefine >= start + info.nursery - 256 &&
        Goccia.gc.bytesAllocated < bytesBeforeDefine
      ) {
        collectionsDuringDefine++;
      }
      checkDefine(ta, desc);
    }
    if (!info.plainSweep) {
      expect(
        collectionsDuringDefine > 0
          ? "collected"
          : "no minor collection occurred during a define that throws nothing",
      ).toBe("collected");
    }
    expect(ta[0]).toBe(9999n);
  };

  test.each([
    [
      "Object.defineProperty",
      "BigInt64Array",
      "rejects a different value",
      BigInt64Array,
      (ta, desc) => {
        expect(() => Object.defineProperty(ta, "0", desc)).toThrow(TypeError);
      },
    ],
    [
      "Reflect.defineProperty",
      "BigInt64Array",
      "returns false for a different value",
      BigInt64Array,
      (ta, desc) => {
        expect(Reflect.defineProperty(ta, "0", desc)).toBe(false);
      },
    ],
    [
      "Object.defineProperty",
      "BigUint64Array",
      "rejects a different value",
      BigUint64Array,
      (ta, desc) => {
        expect(() => Object.defineProperty(ta, "0", desc)).toThrow(TypeError);
      },
    ],
    [
      "Reflect.defineProperty",
      "BigUint64Array",
      "returns false for a different value",
      BigUint64Array,
      (ta, desc) => {
        expect(Reflect.defineProperty(ta, "0", desc)).toBe(false);
      },
    ],
  ])(
    "%s on %s %s when element read collects",
    (_form, _typeName, _outcome, Ctor, checkDefine) => {
      const x = 41n;
      const one = 1n;
      sweepDefineAcrossElementCollection(Ctor, () => x + one, checkDefine);
    },
  );

  test("Object.defineProperty on BigInt64Array accepts the same runtime value when element read collects", () => {
    const x = 9998n;
    const one = 1n;
    let keep = 0n;
    sweepDefineAcrossElementCollection(
      BigInt64Array,
      () => {
        const pad = one + one;
        keep = x + one;
        return pad === 2n ? keep : 0n;
      },
      (ta, desc) => {
        expect(Object.defineProperty(ta, "0", desc)).toBe(ta);
      },
    );
  });
});
