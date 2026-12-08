import { fillNurseryLeaving, measureNurseryBytes } from "../../../../fixtures/gc/nursery.js";

describe("TypedArray.prototype.indexOf", () => {
  describe.each([Int8Array, Uint8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array, Float16Array, Float32Array, Float64Array])("%s", (TA) => {
    test("finds element", () => {
      const ta = new TA([1, 2, 3, 2]);
      expect(ta.indexOf(2)).toBe(1);
    });

    test("returns -1 when not found", () => {
      const ta = new TA([1, 2, 3]);
      expect(ta.indexOf(99)).toBe(-1);
    });

    test("fromIndex parameter", () => {
      const ta = new TA([1, 2, 3, 2]);
      expect(ta.indexOf(2, 2)).toBe(3);
    });

    test("on empty returns -1", () => {
      expect(new TA(0).indexOf(1)).toBe(-1);
    });

    test("negative fromIndex", () => {
      const ta = new TA([1, 2, 3, 2, 1]);
      expect(ta.indexOf(2, -3)).toBe(3);
    });

    test("fromIndex beyond length returns -1", () => {
      const ta = new TA([1, 2, 3]);
      expect(ta.indexOf(1, 10)).toBe(-1);
    });
  });

  test("throws on non-TypedArray receiver", () => {
    expect(() => Int32Array.prototype.indexOf.call({}, 1)).toThrow(TypeError);
  });

  test("throws on detached buffer", () => {
    const ta = new Int32Array([1, 2, 3]);
    ta.buffer.transfer();
    expect(() => ta.indexOf(1)).toThrow(TypeError);
  });

  test("returns -1 when fromIndex detaches buffer", () => {
    const ta = new Int32Array(1);
    const fromIndex = {
      valueOf() {
        ta.buffer.transfer();
        return 0;
      }
    };
    expect(ta.indexOf(undefined, fromIndex)).toBe(-1);
  });

  test.each([BigInt64Array, BigUint64Array])("%s indexOf", (TA) => {
    const ta = new TA([1n, 2n, 3n, 2n]);
    expect(ta.indexOf(2n)).toBe(1);
    expect(ta.indexOf(4n)).toBe(-1);
    expect(ta.indexOf(2)).toBe(-1);
  });

  const expectSearchValueSurvivesCollection = (TA) => {
    const nursery = measureNurseryBytes();
    const present = new TA([1001n, 2n]);
    const absent = new TA([9999n, 2n]);
    const baseValue = 1000n;
    for (const leave of [0, 24, 48, 72]) {
      fillNurseryLeaving(nursery, leave);
      expect(present.indexOf(baseValue + 1n)).toBe(0);
      fillNurseryLeaving(nursery, leave);
      expect(absent.indexOf(baseValue + 1n)).toBe(-1);
    }
  };

  test("BigInt64Array preserves BigInt search value when element read triggers collection", () => {
    expectSearchValueSurvivesCollection(BigInt64Array);
  });

  test("BigUint64Array preserves BigInt search value when element read triggers collection", () => {
    expectSearchValueSurvivesCollection(BigUint64Array);
  });
});

describe("TypedArray.prototype.indexOf non-finite fromIndex", () => {
  test("Infinity fromIndex finds nothing", () => {
    expect(new Int8Array([1, 2]).indexOf(1, Infinity)).toBe(-1);
  });

  test("-Infinity fromIndex searches from the start", () => {
    expect(new Int8Array([1, 2]).indexOf(2, -Infinity)).toBe(1);
  });
});
