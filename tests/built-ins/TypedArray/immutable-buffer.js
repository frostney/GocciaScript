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

  const coarseIter = new Uint8Array(16384);
  const mediumIter = new Uint8Array(512);
  const fineIter = new Uint8Array(128);
  const leaves = Array.from({ length: 24 }, (_, k) => k * 8);

  const measureNursery = () => {
    Goccia.gc();
    let prev = Goccia.gc.bytesAllocated;
    const start = prev;
    let peak = prev;
    for (const _ of coarseIter) {
      const tmp = new Array(64);
      const cur = Goccia.gc.bytesAllocated;
      if (cur < prev) {
        return Math.ceil((peak - start) / 1024) * 1024;
      }
      peak = cur;
      prev = cur;
      if (tmp.length !== 64) break;
    }
    return Math.ceil((peak - start) / 1024) * 1024;
  };

  const makeImmutableBigInt = (Ctor, initial) => {
    const buf = new ArrayBuffer(16);
    new Ctor(buf)[0] = initial;
    return new Ctor(buf.transferToImmutable());
  };

  const fillNurseryTo = (nursery, start, leave) => {
    const target = start + nursery - leave;
    const chunkLen = Math.min(4096, Math.max(16, Math.floor(nursery / 256)));
    const chunkBytes = chunkLen * 8 + 128;
    const one = 1n;
    for (const _ of coarseIter) {
      if (Goccia.gc.bytesAllocated >= target - chunkBytes) break;
      const tmp = new Array(chunkLen);
      if (tmp.length !== chunkLen) break;
    }
    for (const _ of mediumIter) {
      if (Goccia.gc.bytesAllocated >= target - 128) break;
      const tmp = [1, 2, 3, 4];
      if (tmp.length !== 4) break;
    }
    for (const _ of fineIter) {
      if (Goccia.gc.bytesAllocated >= target) break;
      const tmp = one + one;
      if (tmp !== 2n) break;
    }
  };

  test("Object.defineProperty on BigInt64Array rejects a different value when element read collects", () => {
    const nursery = measureNursery();
    const ta = makeImmutableBigInt(BigInt64Array, 9999n);
    const x = 41n;
    const one = 1n;
    for (const leave of leaves) {
      const desc = {
        get value() {
          Goccia.gc();
          const start = Goccia.gc.bytesAllocated;
          const v = x + one;
          fillNurseryTo(nursery, start, leave);
          return v;
        },
      };
      expect(() => Object.defineProperty(ta, "0", desc)).toThrow(TypeError);
    }
    expect(ta[0]).toBe(9999n);
  });

  test("Reflect.defineProperty on BigInt64Array returns false for a different value when element read collects", () => {
    const nursery = measureNursery();
    const ta = makeImmutableBigInt(BigInt64Array, 9999n);
    const x = 41n;
    const one = 1n;
    for (const leave of leaves) {
      const desc = {
        get value() {
          Goccia.gc();
          const start = Goccia.gc.bytesAllocated;
          const v = x + one;
          fillNurseryTo(nursery, start, leave);
          return v;
        },
      };
      expect(Reflect.defineProperty(ta, "0", desc)).toBe(false);
    }
    expect(ta[0]).toBe(9999n);
  });

  test("Object.defineProperty on BigUint64Array rejects a different value when element read collects", () => {
    const nursery = measureNursery();
    const ta = makeImmutableBigInt(BigUint64Array, 9999n);
    const x = 41n;
    const one = 1n;
    for (const leave of leaves) {
      const desc = {
        get value() {
          Goccia.gc();
          const start = Goccia.gc.bytesAllocated;
          const v = x + one;
          fillNurseryTo(nursery, start, leave);
          return v;
        },
      };
      expect(() => Object.defineProperty(ta, "0", desc)).toThrow(TypeError);
    }
    expect(ta[0]).toBe(9999n);
  });

  test("Reflect.defineProperty on BigUint64Array returns false for a different value when element read collects", () => {
    const nursery = measureNursery();
    const ta = makeImmutableBigInt(BigUint64Array, 9999n);
    const x = 41n;
    const one = 1n;
    for (const leave of leaves) {
      const desc = {
        get value() {
          Goccia.gc();
          const start = Goccia.gc.bytesAllocated;
          const v = x + one;
          fillNurseryTo(nursery, start, leave);
          return v;
        },
      };
      expect(Reflect.defineProperty(ta, "0", desc)).toBe(false);
    }
    expect(ta[0]).toBe(9999n);
  });

  test("Object.defineProperty on BigInt64Array accepts the same runtime value when element read collects", () => {
    const nursery = measureNursery();
    const ta = makeImmutableBigInt(BigInt64Array, 9999n);
    const x = 9998n;
    const one = 1n;
    for (const leave of leaves) {
      let keep = 0n;
      const desc = {
        get value() {
          Goccia.gc();
          const start = Goccia.gc.bytesAllocated;
          const pad = one + one;
          keep = x + one;
          fillNurseryTo(nursery, start, leave);
          if (pad !== 2n) return 0n;
          return keep;
        },
      };
      expect(Object.defineProperty(ta, "0", desc)).toBe(ta);
    }
    expect(ta[0]).toBe(9999n);
  });
});
