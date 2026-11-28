/*---
description: Response.prototype.arrayBuffer
features: [fetch, Goccia.gc]
---*/

describe("Response.prototype.arrayBuffer", () => {
  test("returns a promise", () => {
    const r = new Response();
    const p = r.arrayBuffer();
    expect(p).toHaveProperty("then");
  });

  test("resolves to an ArrayBuffer", async () => {
    const r = new Response();
    const buf = await r.arrayBuffer();
    expect(buf).toBeInstanceOf(ArrayBuffer);
  });

  test("resolves to zero-length ArrayBuffer for empty body", async () => {
    const r = new Response();
    const buf = await r.arrayBuffer();
    expect(buf.byteLength).toBe(0);
  });

  test("sets bodyUsed to true after consumption", async () => {
    const r = new Response();
    expect(r.bodyUsed).toBe(false);
    await r.arrayBuffer();
    expect(r.bodyUsed).toBe(true);
  });

  test("rejects with TypeError on second consumption", async () => {
    const r = new Response();
    await r.arrayBuffer();
    let caught;
    await r.arrayBuffer().catch((e) => {
      caught = e;
    });
    expect(caught instanceof TypeError).toBe(true);
  });
});

const LIMIT = Goccia.gc.maxBytes;
const BODY = Math.floor(LIMIT * 0.3);

describe("Response.prototype.arrayBuffer under a memory limit", () => {
  test("reads the body while 55% of the limit is held, which a second copy would not leave room for", async () => {
    const response = new Response(new Uint8Array(BODY).fill(97));
    Goccia.gc();
    // one body (0.3) and this (0.55) fit; two bodies (0.6) and this do not
    const held = new ArrayBuffer(Math.floor(LIMIT * 0.55));
    const buffer = await response.arrayBuffer();
    expect(held.byteLength).toBe(Math.floor(LIMIT * 0.55));
    expect(buffer).toBeInstanceOf(ArrayBuffer);
    expect(buffer.byteLength).toBe(BODY);
    expect(new Uint8Array(buffer)[BODY - 1]).toBe(97);
    expect(response.bodyUsed).toBe(true);
    // the bytes were taken: a second read of the same response still rejects
    let caught;
    await response.arrayBuffer().catch((error) => {
      caught = error;
    });
    expect(caught).toBeInstanceOf(TypeError);
  });
});
