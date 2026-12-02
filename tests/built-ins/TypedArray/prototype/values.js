describe("TypedArray.prototype.values", () => {
  describe.each([Int8Array, Uint8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array, Float16Array, Float32Array, Float64Array])("%s", (TA) => {
    test("iterates over values", () => {
      const ta = new TA([1, 2, 3]);
      const vals = [...ta.values()];
      expect(vals).toEqual([1, 2, 3]);
    });

    test("empty array yields nothing", () => {
      const ta = new TA(0);
      const vals = [...ta.values()];
      expect(vals).toEqual([]);
    });

    test("iterator protocol", () => {
      const ta = new TA([1, 2]);
      const iter = ta.values();
      const first = iter.next();
      expect(first.done).toBe(false);
      expect(first.value).toBe(1);
      const second = iter.next();
      expect(second.done).toBe(false);
      expect(second.value).toBe(2);
      expect(iter.next().done).toBe(true);
    });

    test("iterator reads mutated elements live", () => {
      const ta = new TA([1, 2, 3]);
      const iter = ta.values();
      expect(iter.next().value).toBe(1);
      ta[1] = 9;
      expect(iter.next().value).toBe(9);
      expect(iter.next().value).toBe(3);
      expect(iter.next().done).toBe(true);
    });

    test("next throws on a detached buffer until the iterator is done, and stays done after", () => {
      const ta = new TA([1, 2]);
      const iter = ta.values();
      expect(iter.next().value).toBe(1);
      ta.buffer.transfer();
      expect(() => iter.next()).toThrow(TypeError);

      const done = new TA([1]);
      const finished = done.values();
      finished.next();
      expect(finished.next().done).toBe(true);
      done.buffer.transfer();
      expect(finished.next()).toEqual({ value: undefined, done: true });
    });
  });

  test.each([BigInt64Array, BigUint64Array])("%s values iterator", (TA) => {
    const ta = new TA([10n, 20n]);
    const iter = ta.values();
    expect(iter.next().value).toBe(10n);
    expect(iter.next().value).toBe(20n);
    expect(iter.next().done).toBe(true);
  });
});
