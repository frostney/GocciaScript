describe("TypedArray.prototype.keys", () => {
  describe.each([Int8Array, Uint8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array, Float16Array, Float32Array, Float64Array])("%s", (TA) => {
    test("iterates over indices", () => {
      const ta = new TA([1, 2, 3]);
      const keys = [...ta.keys()];
      expect(keys).toEqual([0, 1, 2]);
    });

    test("empty array yields nothing", () => {
      const ta = new TA(0);
      const keys = [...ta.keys()];
      expect(keys).toEqual([]);
    });

    test("iterator protocol", () => {
      const ta = new TA([1, 2]);
      const iter = ta.keys();
      const first = iter.next();
      expect(first.done).toBe(false);
      expect(first.value).toBe(0);
      const second = iter.next();
      expect(second.done).toBe(false);
      expect(second.value).toBe(1);
      expect(iter.next().done).toBe(true);
    });

    test("throws on non-TypedArray receiver", () => {
      expect(() => TA.prototype.keys.call({})).toThrow(TypeError);
    });
  });

  test("next throws on a detached buffer while the iterator is not done", () => {
    const ta = new Uint8Array([1, 2]);
    const iter = ta.keys();
    expect(iter.next().value).toBe(0);
    ta.buffer.transfer();
    expect(() => iter.next()).toThrow(TypeError);
  });

  test("a done iterator stays done after its buffer is detached", () => {
    const ta = new Uint8Array([1]);
    const iter = ta.keys();
    iter.next();
    expect(iter.next().done).toBe(true);
    ta.buffer.transfer();
    expect(iter.next()).toEqual({ value: undefined, done: true });
  });
});
