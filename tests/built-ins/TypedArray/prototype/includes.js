import { fillNurseryLeaving, measureNurseryBytes } from "../../../../fixtures/gc/nursery.js";

describe("TypedArray.prototype.includes", () => {
  test("NaN handling with Float64Array", () => {
    const ta = new Float64Array([1, NaN, 3]);
    expect(ta.includes(NaN)).toBe(true);
  });

  test("0 vs -0 with Float64Array", () => {
    const ta = new Float64Array([0]);
    expect(ta.includes(-0)).toBe(true);
  });

  describe.each([Int8Array, Uint8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array, Float16Array, Float32Array, Float64Array])("%s", (TA) => {
    test("returns true when element exists", () => {
      const ta = new TA([1, 2, 3]);
      expect(ta.includes(2)).toBe(true);
    });

    test("returns false when not found", () => {
      const ta = new TA([1, 2, 3]);
      expect(ta.includes(99)).toBe(false);
    });

    test("with fromIndex", () => {
      const ta = new TA([1, 2, 3]);
      expect(ta.includes(1, 1)).toBe(false);
    });

    test("on empty returns false", () => {
      const ta = new TA(0);
      expect(ta.includes(1)).toBe(false);
    });

    test("with negative fromIndex", () => {
      const ta = new TA([1, 2, 3]);
      expect(ta.includes(1, -2)).toBe(false);
      expect(ta.includes(2, -2)).toBe(true);
    });
  });

  test.each([BigInt64Array, BigUint64Array])("%s includes", (TA) => {
    const ta = new TA([1n, 2n, 3n]);
    expect(ta.includes(2n)).toBe(true);
    expect(ta.includes(4n)).toBe(false);
  });

  const expectSearchValueSurvivesCollection = (TA) => {
    const nursery = measureNurseryBytes();
    const present = new TA([1001n, 2n]);
    const absent = new TA([9999n, 2n]);
    const baseValue = 1000n;
    for (const leave of [0, 24, 48, 72]) {
      fillNurseryLeaving(nursery, leave);
      expect(present.includes(baseValue + 1n)).toBe(true);
      fillNurseryLeaving(nursery, leave);
      expect(absent.includes(baseValue + 1n)).toBe(false);
    }
  };

  test("BigInt64Array preserves BigInt search value when element read triggers collection", () => {
    expectSearchValueSurvivesCollection(BigInt64Array);
  });

  test("BigUint64Array preserves BigInt search value when element read triggers collection", () => {
    expectSearchValueSurvivesCollection(BigUint64Array);
  });

  test("throws on detached buffer", () => {
    const ta = new Int32Array([1, 2, 3]);
    ta.buffer.transfer();
    expect(() => ta.includes(1)).toThrow(TypeError);
  });

  test("reads undefined when fromIndex detaches buffer", () => {
    const ta = new Int32Array(1);
    const fromIndex = {
      valueOf() {
        ta.buffer.transfer();
        return 0;
      }
    };
    expect(ta.includes(undefined, fromIndex)).toBe(true);
  });
});

describe("TypedArray.prototype.includes non-finite fromIndex", () => {
  test("Infinity fromIndex finds nothing", () => {
    expect(new Int8Array([1, 2]).includes(1, Infinity)).toBe(false);
  });

  test("-Infinity fromIndex searches from the start", () => {
    expect(new Int8Array([1, 2]).includes(2, -Infinity)).toBe(true);
  });
});
