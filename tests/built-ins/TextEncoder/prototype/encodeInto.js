describe("TextEncoder.prototype.encodeInto", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(TextEncoder.prototype, "encodeInto");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("encodeInto");
    expect(desc.value.length).toBe(2);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(new TextEncoder(), "encodeInto")).toBe(false);
  });

  const enc = new TextEncoder();

  test("encodes ASCII into a Uint8Array that is large enough", () => {
    const dest = new Uint8Array(10);
    const result = enc.encodeInto("Hello", dest);
    expect(result.read).toBe(5);
    expect(result.written).toBe(5);
    expect(dest[0]).toBe(72);  // H
    expect(dest[4]).toBe(111); // o
  });

  test("stops when destination is full (ASCII)", () => {
    const dest = new Uint8Array(3);
    const result = enc.encodeInto("ABCDE", dest);
    expect(result.read).toBe(3);
    expect(result.written).toBe(3);
    expect(dest[0]).toBe(65); // A
    expect(dest[2]).toBe(67); // C
  });

  test("does not split a multibyte sequence across the boundary", () => {
    // é is 2 bytes (C3 A9). A 1-byte destination cannot hold it.
    const dest = new Uint8Array(1);
    const result = enc.encodeInto("\u00E9", dest);
    expect(result.read).toBe(0);
    expect(result.written).toBe(0);
  });

  test("encodes a 2-byte character when space is available", () => {
    const dest = new Uint8Array(2);
    const result = enc.encodeInto("\u00E9", dest);
    expect(result.read).toBe(1);
    expect(result.written).toBe(2);
    expect(dest[0]).toBe(0xC3);
    expect(dest[1]).toBe(0xA9);
  });

  test("returns {read:0, written:0} for empty source", () => {
    const dest = new Uint8Array(10);
    const result = enc.encodeInto("", dest);
    expect(result.read).toBe(0);
    expect(result.written).toBe(0);
  });

  test("a 4-byte emoji counts as 2 UTF-16 code units in read", () => {
    const dest = new Uint8Array(4);
    // U+1F600 is encoded as a surrogate pair in UTF-16: \uD83D\uDE00 = 2 code units
    const result = enc.encodeInto("\uD83D\uDE00", dest);
    expect(result.read).toBe(2);
    expect(result.written).toBe(4);
  });

  test("converts an undefined source to the string \"undefined\"", () => {
    const dest = new Uint8Array(16);
    expect(enc.encodeInto(undefined, dest)).toEqual({ read: 9, written: 9 });
    expect(new TextDecoder().decode(dest.subarray(0, 9))).toBe("undefined");
  });

  test("result object has read and written properties", () => {
    const dest = new Uint8Array(5);
    const result = enc.encodeInto("abc", dest);
    expect(typeof result.read).toBe("number");
    expect(typeof result.written).toBe("number");
  });

  test("throws TypeError when destination is not a Uint8Array", () => {
    expect(() => enc.encodeInto("hi", new Int8Array(10))).toThrow(TypeError);
  });

  // Web IDL §3.2.26: destination is an [AllowShared] Uint8Array without
  // [AllowResizable], so a view of a resizable ArrayBuffer or a growable
  // SharedArrayBuffer is a TypeError, whatever has happened to the buffer
  // since it was created, and nothing is written.
  test("throws TypeError for a Uint8Array over a resizable ArrayBuffer", () => {
    const rab = new ArrayBuffer(4, { maxByteLength: 16 });
    expect(() => enc.encodeInto("ok", new Uint8Array(rab))).toThrow(TypeError);
    expect(Array.from(new Uint8Array(rab))).toEqual([0, 0, 0, 0]);
  });

  test("throws TypeError for a fixed-length view of a resizable ArrayBuffer", () => {
    const rab = new ArrayBuffer(4, { maxByteLength: 16 });
    expect(() => enc.encodeInto("ok", new Uint8Array(rab, 0, 2))).toThrow(TypeError);
    expect(Array.from(new Uint8Array(rab))).toEqual([0, 0, 0, 0]);
  });

  test("throws TypeError for a view after its resizable buffer grew", () => {
    const rab = new ArrayBuffer(2, { maxByteLength: 8 });
    const view = new Uint8Array(rab);
    rab.resize(8);
    expect(() => enc.encodeInto("abcdefgh", view)).toThrow(TypeError);
    expect(Array.from(new Uint8Array(rab))).toEqual([0, 0, 0, 0, 0, 0, 0, 0]);
  });

  test("throws TypeError for a view after its resizable buffer shrank", () => {
    const rab = new ArrayBuffer(8, { maxByteLength: 8 });
    const view = new Uint8Array(rab);
    rab.resize(4);
    expect(() => enc.encodeInto("abcdefgh", view)).toThrow(TypeError);
    expect(Array.from(view)).toEqual([0, 0, 0, 0]);
  });

  test("throws TypeError for a view out of bounds of its shrunk resizable buffer", () => {
    const rab = new ArrayBuffer(4, { maxByteLength: 8 });
    const view = new Uint8Array(rab, 2, 2);
    rab.resize(1);
    expect(() => enc.encodeInto("ok", view)).toThrow(TypeError);
  });

  test("throws TypeError for a view of a detached resizable buffer", () => {
    const rab = new ArrayBuffer(4, { maxByteLength: 8 });
    const view = new Uint8Array(rab);
    rab.transfer();
    expect(() => enc.encodeInto("ok", view)).toThrow(TypeError);
  });

  test("throws TypeError for a Uint8Array over a growable SharedArrayBuffer", () => {
    const gsab = new SharedArrayBuffer(4, { maxByteLength: 16 });
    expect(() => enc.encodeInto("ok", new Uint8Array(gsab))).toThrow(TypeError);
    expect(Array.from(new Uint8Array(gsab))).toEqual([0, 0, 0, 0]);
  });

  test("throws TypeError for a fixed-length view of a growable SharedArrayBuffer", () => {
    const gsab = new SharedArrayBuffer(4, { maxByteLength: 16 });
    expect(() => enc.encodeInto("ok", new Uint8Array(gsab, 0, 2))).toThrow(TypeError);
    expect(Array.from(new Uint8Array(gsab))).toEqual([0, 0, 0, 0]);
  });

  test("converts source before refusing a resizable destination", () => {
    const rab = new ArrayBuffer(4, { maxByteLength: 16 });
    let calls = 0;
    const source = { toString: () => { calls++; return "ok"; } };
    expect(() => enc.encodeInto(source, new Uint8Array(rab))).toThrow(TypeError);
    expect(calls).toBe(1);
  });

  test("writes into a Uint8Array over a fixed-length SharedArrayBuffer", () => {
    const sab = new SharedArrayBuffer(4);
    expect(enc.encodeInto("ok", new Uint8Array(sab))).toEqual({ read: 2, written: 2 });
    expect(Array.from(new Uint8Array(sab))).toEqual([111, 107, 0, 0]);
  });

  test("writes nothing into a view of a detached fixed-length buffer", () => {
    const buffer = new ArrayBuffer(4);
    const view = new Uint8Array(buffer);
    buffer.transfer();
    expect(enc.encodeInto("ok", view)).toEqual({ read: 0, written: 0 });
  });

  test("writes nothing when source's toString detaches the fixed-length destination", () => {
    const buffer = new ArrayBuffer(4);
    const view = new Uint8Array(buffer);
    const source = { toString: () => { buffer.transfer(); return "ok"; } };
    expect(enc.encodeInto(source, view)).toEqual({ read: 0, written: 0 });
  });

  test("throws TypeError for a view of an immutable ArrayBuffer and writes nothing", () => {
    const buffer = new ArrayBuffer(4).transferToImmutable();
    expect(() => enc.encodeInto("ok", new Uint8Array(buffer))).toThrow(TypeError);
    expect(Array.from(new Uint8Array(buffer))).toEqual([0, 0, 0, 0]);
  });

  test("throws TypeError for a Uint8ClampedArray, a DataView and an ArrayBuffer", () => {
    expect(() => enc.encodeInto("ok", new Uint8ClampedArray(4))).toThrow(TypeError);
    expect(() => enc.encodeInto("ok", new DataView(new ArrayBuffer(4)))).toThrow(TypeError);
    expect(() => enc.encodeInto("ok", new ArrayBuffer(4))).toThrow(TypeError);
  });

  // the engine reads a text above 262,144 code units in pieces of that length
  const PREFIXES = [262_142, 262_143, 262_144].map((length) => "a".repeat(length));

  test("encodes a surrogate pair of a long string whole, also across two pieces", () => {
    for (const prefix of PREFIXES) {
      const target = new Uint8Array(prefix.length + 5);
      expect(enc.encodeInto(prefix + "\uD83D\uDE00z", target)).toEqual({ read: prefix.length + 3, written: prefix.length + 5 });
      expect(Array.from(target.subarray(prefix.length - 1))).toEqual([0x61, 0xF0, 0x9F, 0x98, 0x80, 0x7A]);
    }
  });

  test("leaves out a surrogate pair of a long string that does not fit whole", () => {
    for (const prefix of PREFIXES) {
      const target = new Uint8Array(prefix.length + 2);
      expect(enc.encodeInto(prefix + "\uD83D\uDE00z", target)).toEqual({ read: prefix.length, written: prefix.length });
    }
  });
});

describe("TextEncoder.prototype.encodeInto's argument conversion (Web IDL)", () => {
  test("a Symbol source is a TypeError, and nothing is written", () => {
    const d = new Uint8Array(4);
    expect(() => new TextEncoder().encodeInto(Symbol("a"), d)).toThrow(TypeError);
    expect(() => new TextEncoder().encodeInto(Object(Symbol("a")), d)).toThrow(TypeError);
    expect(Array.from(d)).toEqual([0, 0, 0, 0]);
  });

  test("the source converts before the destination is checked", () => {
    expect(() => new TextEncoder().encodeInto({ toString() { throw new RangeError("source"); } }, 5)).toThrow(RangeError);
    const log = [];
    expect(() => new TextEncoder().encodeInto({ toString() { log.push("source"); return "a"; } }, [])).toThrow(TypeError);
    expect(log).toEqual(["source"]);
  });

  test("fewer than two arguments is a TypeError before the source converts", () => {
    const log = [];
    const source = { toString() { log.push("source"); return "a"; } };
    expect(() => new TextEncoder().encodeInto()).toThrow("2 arguments required, but only 0 present");
    expect(() => new TextEncoder().encodeInto(source)).toThrow("2 arguments required, but only 1 present");
    expect(log).toEqual([]);
  });

  test("an undefined destination converts the source, then fails the destination check", () => {
    const log = [];
    const source = { toString() { log.push("source"); return "a"; } };
    expect(() => new TextEncoder().encodeInto(source, undefined)).toThrow("parameter 2 is not of type 'Uint8Array'");
    expect(log).toEqual(["source"]);
  });

  test("an undefined source is the string \"undefined\" when both arguments are given", () => {
    const d = new Uint8Array(16);
    expect(new TextEncoder().encodeInto(undefined, d)).toEqual({ read: 9, written: 9 });
    expect(new TextDecoder().decode(d.subarray(0, 9))).toBe("undefined");
  });

  test("the receiver is checked before the argument count", () => {
    expect(() => TextEncoder.prototype.encodeInto.call({})).toThrow("Illegal invocation");
  });
});
