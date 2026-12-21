/*---
description: structuredClone's transfer option detaches each listed ArrayBuffer and moves its bytes to the clone
features: [structuredClone, ArrayBuffer, resizable-arraybuffer]
---*/

const expectDataCloneError = (fn) => {
  let error;
  try { fn(); } catch (e) { error = e; }
  expect(error instanceof DOMException).toBe(true);
  expect(error.name).toBe("DataCloneError");
};

describe("structuredClone transfer", () => {
  test("a transferred ArrayBuffer is detached and its bytes go to the clone", () => {
    const b = new Uint8Array([1, 2, 3]).buffer;
    const c = structuredClone(b, { transfer: [b] });
    expect(b.detached).toBe(true);
    expect(b.byteLength).toBe(0);
    expect(c.detached).toBe(false);
    expect(c.byteLength).toBe(3);
    expect([...new Uint8Array(c)]).toEqual([1, 2, 3]);
  });

  test("a resizable ArrayBuffer stays resizable with its maximum length", () => {
    const b = new ArrayBuffer(16, { maxByteLength: 1024 });
    const c = structuredClone(b, { transfer: [b] });
    expect(b.detached).toBe(true);
    expect(c.byteLength).toBe(16);
    expect(c.resizable).toBe(true);
    expect(c.maxByteLength).toBe(1024);
  });

  test("views in the value see the transferred buffer, and length-tracking ones keep tracking it", () => {
    const b = new ArrayBuffer(8, { maxByteLength: 64 });
    new Uint8Array(b).set([5, 6, 7, 8, 9, 10, 11, 12]);
    const tracking = new Uint8Array(b);
    const fixed = new DataView(b, 2, 4);
    const c = structuredClone({ tracking, fixed }, { transfer: [b] });
    expect(b.detached).toBe(true);
    expect(c.tracking.buffer).toBe(c.fixed.buffer);
    expect([...c.tracking]).toEqual([5, 6, 7, 8, 9, 10, 11, 12]);
    expect(c.fixed.getUint8(0)).toBe(7);
    c.tracking.buffer.resize(32);
    expect(c.tracking.length).toBe(32);
    expect(c.fixed.byteLength).toBe(4);
  });

  test("a buffer in the transfer list but not in the value is detached all the same", () => {
    const b = new ArrayBuffer(4);
    const c = structuredClone({ a: 1 }, { transfer: [b] });
    expect(c).toEqual({ a: 1 });
    expect(b.detached).toBe(true);
  });

  test("the clone holds the bytes as they are once serialization ends", () => {
    const b = new Uint8Array([1, 2]).buffer;
    const value = { buffer: b, get later() { new Uint8Array(b)[0] = 9; return 0; } };
    const c = structuredClone(value, { transfer: [b] });
    expect([...new Uint8Array(c.buffer)]).toEqual([9, 2]);
  });

  test("a resizable buffer resized during serialization is cloned at its final length", () => {
    const b = new ArrayBuffer(4, { maxByteLength: 16 });
    const value = { buffer: b, get later() { b.resize(10); return 0; } };
    const c = structuredClone(value, { transfer: [b] });
    expect(c.buffer.byteLength).toBe(10);
  });

  test("a view reached after a getter grew its resizable buffer fits the clone", () => {
    const b = new ArrayBuffer(4, { maxByteLength: 16 });
    const value = {
      buffer: b,
      get view() { b.resize(8); return new Uint8Array(b, 4, 4); },
      get dv() { return new DataView(b, 6); },
      get tracking() { return new Uint16Array(b, 2); },
    };
    const c = structuredClone(value, { transfer: [b] });
    expect(b.detached).toBe(true);
    expect(c.buffer.byteLength).toBe(8);
    expect(c.view.buffer).toBe(c.buffer);
    expect(c.view.length).toBe(4);
    expect(c.dv.byteLength).toBe(2);
    expect(c.tracking.length).toBe(3);
  });

  test("a DataView reached first after a getter grew its resizable buffer fits the clone", () => {
    const b = new ArrayBuffer(4, { maxByteLength: 16 });
    const value = { buffer: b, get view() { b.resize(8); return new DataView(b, 6, 2); } };
    const c = structuredClone(value, { transfer: [b] });
    expect(c.view.byteLength).toBe(2);
    expect(c.view.buffer).toBe(c.buffer);
    expect(c.buffer.byteLength).toBe(8);
  });

  test("a buffer shrunk and grown again during serialization clones at its final length", () => {
    const b = new ArrayBuffer(8, { maxByteLength: 16 });
    const value = {
      buffer: b,
      get shrink() { b.resize(2); return 0; },
      get grow() { b.resize(12); return new Uint8Array(b, 8, 4); },
    };
    const c = structuredClone(value, { transfer: [b] });
    expect(c.buffer.byteLength).toBe(12);
    expect(c.grow.length).toBe(4);
  });

  test("an ArrayBuffer that appears twice in the value clones to one buffer", () => {
    const b = new ArrayBuffer(4);
    const c = structuredClone([b, b], { transfer: [b] });
    expect(c[0]).toBe(c[1]);
  });

  test("a detached ArrayBuffer cannot be transferred", () => {
    const b = new ArrayBuffer(4);
    structuredClone(b, { transfer: [b] });
    expectDataCloneError(() => structuredClone(b, { transfer: [b] }));
  });

  test("a buffer listed twice is a DataCloneError and nothing is detached", () => {
    const b = new ArrayBuffer(4);
    expectDataCloneError(() => structuredClone(b, { transfer: [b, b] }));
    expect(b.detached).toBe(false);
  });

  test("a SharedArrayBuffer cannot be transferred, and nothing is detached", () => {
    const b = new ArrayBuffer(4);
    expectDataCloneError(() => structuredClone(1, { transfer: [b, new SharedArrayBuffer(4)] }));
    expect(b.detached).toBe(false);
  });

  test("a typed array cannot be transferred, only its buffer", () => {
    const b = new ArrayBuffer(4);
    expectDataCloneError(() => structuredClone(1, { transfer: [b, new Uint8Array(4)] }));
    expect(b.detached).toBe(false);
  });

  test("a plain object cannot be transferred", () => {
    const b = new ArrayBuffer(4);
    expectDataCloneError(() => structuredClone(1, { transfer: [b, {}] }));
    expect(b.detached).toBe(false);
  });

  test("a Blob, which is serializable but not transferable, cannot be transferred", () => {
    const b = new ArrayBuffer(4);
    expectDataCloneError(() => structuredClone(1, { transfer: [b, new Blob()] }));
    expect(b.detached).toBe(false);
  });

  test("a value that cannot be cloned leaves the transfer list attached", () => {
    const b = new ArrayBuffer(4);
    expectDataCloneError(() => structuredClone({ b, f() {} }, { transfer: [b] }));
    expect(b.detached).toBe(false);
  });

  test("a transferable detached during serialization is a DataCloneError; the ones before it stay detached", () => {
    const a = new ArrayBuffer(2);
    const b = new ArrayBuffer(2);
    const value = { get x() { b.transfer(); return 0; } };
    expectDataCloneError(() => structuredClone(value, { transfer: [a, b] }));
    expect(a.detached).toBe(true);
  });

  test("the transfer member is any iterable of objects", () => {
    const b = new ArrayBuffer(2);
    const c = structuredClone(b, { transfer: new Set([b]) });
    expect(c.byteLength).toBe(2);
    expect(b.detached).toBe(true);
  });

  test("a transfer list entry that is not an object is a TypeError", () => {
    expect(() => structuredClone(1, { transfer: [1] })).toThrow(TypeError);
  });

  test("a transfer member that is not iterable is a TypeError", () => {
    expect(() => structuredClone(1, { transfer: 1 })).toThrow(TypeError);
    expect(() => structuredClone(1, { transfer: {} })).toThrow(TypeError);
    expect(() => structuredClone(1, { transfer: null })).toThrow(TypeError);
  });

  test("options that are neither an object, undefined nor null are a TypeError", () => {
    expect(() => structuredClone(1, 1)).toThrow(TypeError);
    expect(() => structuredClone(1, "transfer")).toThrow(TypeError);
  });

  test("no options transfer nothing", () => {
    const b = new ArrayBuffer(2);
    structuredClone(b);
    structuredClone(b, undefined);
    expect(b.detached).toBe(false);
  });

  test("null options transfer nothing", () => {
    const b = new ArrayBuffer(2);
    structuredClone(b, null);
    expect(b.detached).toBe(false);
  });

  test("an absent or undefined transfer member transfers nothing", () => {
    const b = new ArrayBuffer(2);
    structuredClone(b, {});
    structuredClone(b, { transfer: undefined });
    expect(b.detached).toBe(false);
  });
});
