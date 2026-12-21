import { fillNurseryLeaving, measureNurseryBytes } from "../../../../fixtures/gc/nursery.js";

describe("TypedArray.prototype.reduce", () => {
  describe.each([Int8Array, Uint8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array, Float16Array, Float32Array, Float64Array])("%s", (TA) => {
    test("sums elements with initial value", () => {
      const ta = new TA([1, 2, 3]);
      const sum = ta.reduce((acc, x) => acc + x, 0);
      expect(sum).toBe(6);
    });

    test("without initial value", () => {
      const ta = new TA([1, 2, 3]);
      const sum = ta.reduce((acc, x) => acc + x);
      expect(sum).toBe(6);
    });

    test("on empty with initial value returns initial", () => {
      const ta = new TA(0);
      expect(ta.reduce((acc, x) => acc + x, 99)).toBe(99);
    });

    test("on empty without initial value throws TypeError", () => {
      const ta = new TA(0);
      expect(() => ta.reduce((acc, x) => acc + x)).toThrow(TypeError);
    });

    test("single element with no initial value", () => {
      const ta = new TA([5]);
      expect(ta.reduce((acc, x) => acc + x)).toBe(5);
    });

    test("without callback throws TypeError", () => {
      const ta = new TA([1, 2, 3]);
      expect(() => ta.reduce()).toThrow(TypeError);
    });
  });

  test.each([BigInt64Array, BigUint64Array])("%s reduce", (TA) => {
    const ta = new TA([1n, 2n, 3n]);
    const sum = ta.reduce((acc, x) => acc + x, 0n);
    expect(sum).toBe(6n);
  });

  const expectAccumulatorSurvivesCollection = (TA) => {
    const nursery = measureNurseryBytes();
    const ta = new TA([1n, 2n, 3n, 4n]);
    const headrooms = [72, 96, 120, 144, 168, 192, 216];
    for (const leave of headrooms) {
      const seenIndices = [];
      const result = ta.reduce((acc, value, index, array) => {
        expect(array).toBe(ta);
        seenIndices.push(index);
        if (index === 0) fillNurseryLeaving(nursery, leave);
        return { sum: acc.sum + value };
      }, { sum: 0n });
      expect(result.sum).toBe(10n);
      expect(seenIndices).toEqual([0, 1, 2, 3]);
    }
  };

  test("BigInt64Array preserves accumulator object when element read triggers collection", () => {
    expectAccumulatorSurvivesCollection(BigInt64Array);
  });

  test("BigUint64Array preserves accumulator object when element read triggers collection", () => {
    expectAccumulatorSurvivesCollection(BigUint64Array);
  });
});
