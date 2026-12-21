describe("Atomics.wait", () => {
  test("returns not-equal when the current value differs", () => {
    const i32 = new Int32Array(new SharedArrayBuffer(4));
    i32[0] = 1;
    expect(Atomics.wait(i32, 0, 2, 10)).toBe("not-equal");
  });

  test("returns timed-out for a matching value and zero timeout", () => {
    const i32 = new Int32Array(new SharedArrayBuffer(4));
    i32[0] = 1;
    expect(Atomics.wait(i32, 0, 1, 0)).toBe("timed-out");
  });

  test("accepts only Int32Array and BigInt64Array views", () => {
    expect(() => Atomics.wait(new Uint32Array(new SharedArrayBuffer(4)), 0, 0, 0)).toThrow(TypeError);
  });

  test("compares against the current block after the value's valueOf grew the buffer", () => {
    const sab = new SharedArrayBuffer(4, { maxByteLength: 64 });
    const i32 = new Int32Array(sab);
    const value = {
      valueOf() {
        sab.grow(64);
        new Int32Array(sab)[0] = 1;
        return 1;
      },
    };

    expect(Atomics.wait(i32, 0, value, 0)).toBe("timed-out");
  });

  test("handles garbage collection during index conversion on a BigInt64Array", () => {
    // The gc() before `ta` puts it at the start of the nursery. The gc() in valueOf moves it, and the array made
    // next takes its old place, so a pointer kept across the conversion reads the other element kind.
    const sab = new SharedArrayBuffer(16);
    const index = {
      valueOf() {
        Goccia.gc();
        new Int32Array(sab);
        return 0;
      },
    };
    Goccia.gc();
    const ta = new BigInt64Array(sab);

    expect(Atomics.wait(ta, index, 5n, 0)).toBe("not-equal");
  });

  test("handles garbage collection during index conversion on an Int32Array", () => {
    // The gc() before `ta` puts it at the start of the nursery. The gc() in valueOf moves it, and the array made
    // next takes its old place, so a pointer kept across the conversion reads the other element kind.
    const sab = new SharedArrayBuffer(16);
    const index = {
      valueOf() {
        Goccia.gc();
        new BigInt64Array(sab);
        return 0;
      },
    };
    Goccia.gc();
    const ta = new Int32Array(sab);

    expect(Atomics.wait(ta, index, 5, 0)).toBe("not-equal");
  });
});
